(** 纯 OCaml HTTP/1.1 客户端（http:// 与基于 ocaml-tls 的 https://）。
    供插件市场、远程图片缓存与在线翻译等共用；不依赖 WinHTTP/OpenSSL，
    TLS 信任策略与课堂 wss:// 共用 [Tls_support] / [Tls_transport]。 *)

type parsed_url = {
  pu_scheme : string;  (* "http" | "https" *)
  pu_secure : bool;
  pu_host : string;
  pu_port : int;
  pu_path : string;
}

type transport =
  | Plain of Unix.file_descr
  | Secure of Tls_transport.t

type conn = {
  sock : Unix.file_descr;
  transport : transport;
}

type read_result =
  | Data of string
  | Eof
  | Timed_out
  | Read_error of string

let max_header_bytes = 64 * 1024
let max_response_bytes = 16 * 1024 * 1024
let max_redirects = 5

let starts_with ~(prefix : string) (s : string) : bool =
  let pl = String.length prefix in
  String.length s >= pl && String.sub s 0 pl = prefix

let contains_ci haystack needle =
  let hay = String.lowercase_ascii haystack in
  let ndl = String.lowercase_ascii needle in
  let hl = String.length hay and nl = String.length ndl in
  if nl = 0 then true
  else if nl > hl then false
  else
    let rec loop i =
      if i + nl > hl then false
      else if String.sub hay i nl = ndl then true
      else loop (i + 1)
    in
    loop 0

let is_http_url (url : string) : bool =
  let lower = String.lowercase_ascii (String.trim url) in
  starts_with ~prefix:"http://" lower || starts_with ~prefix:"https://" lower

let truncate_chars s n =
  if String.length s <= n then s
  else String.sub s 0 n ^ "..."

let now () = Unix.gettimeofday ()

let parse_url (url : string) : (parsed_url, string) result =
  let url = String.trim url in
  let lower = String.lowercase_ascii url in
  let scheme, rest, secure, default_port =
    if starts_with ~prefix:"https://" lower then
      ("https", String.sub url 8 (String.length url - 8), true, 443)
    else if starts_with ~prefix:"http://" lower then
      ("http", String.sub url 7 (String.length url - 7), false, 80)
    else ("", "", false, 0)
  in
  if scheme = "" then Error "unsupported URL scheme (http/https only)"
  else
    let rest =
      match String.index_opt rest '#' with
      | Some i -> String.sub rest 0 i
      | None -> rest
    in
    let cut =
      let len = String.length rest in
      let rec loop i =
        if i >= len then len
        else if rest.[i] = '/' || rest.[i] = '?' then i
        else loop (i + 1)
      in
      loop 0
    in
    let authority = String.sub rest 0 cut in
    let raw_path =
      String.sub rest cut (String.length rest - cut)
    in
    let path =
      if raw_path = "" then "/"
      else if raw_path.[0] = '?' then "/" ^ raw_path
      else raw_path
    in
    if authority = "" then Error "URL missing host"
    else
      let host, port_str =
        if authority.[0] = '[' then
          match String.index_opt authority ']' with
          | Some close ->
              let host = String.sub authority 1 (close - 1) in
              let aft = close + 1 in
              if aft >= String.length authority then
                (host, string_of_int default_port)
              else if authority.[aft] = ':' then
                ( host,
                  String.sub authority (aft + 1)
                    (String.length authority - aft - 1) )
              else (host, string_of_int default_port)
          | None -> (authority, string_of_int default_port)
        else
          match String.rindex_opt authority ':' with
          | Some i ->
              ( String.sub authority 0 i,
                String.sub authority (i + 1)
                  (String.length authority - i - 1) )
          | None -> (authority, string_of_int default_port)
      in
      if host = "" then Error "URL missing host"
      else
        match int_of_string_opt port_str with
        | Some p when p > 0 && p <= 65535 ->
            Ok {
              pu_scheme = scheme;
              pu_secure = secure;
              pu_host = host;
              pu_port = p;
              pu_path = path;
            }
        | _ -> Error "URL has invalid port"

let origin_of_url (u : parsed_url) : string =
  let default_port = if u.pu_secure then 443 else 80 in
  if u.pu_port = default_port then
    Printf.sprintf "%s://%s" u.pu_scheme u.pu_host
  else
    Printf.sprintf "%s://%s:%d" u.pu_scheme u.pu_host u.pu_port

(* ── TCP 连接与底层读写（带绝对截止时间） ── *)

let connect_socket ~(host : string) ~(port : int) ~(timeout : float) :
    (Unix.file_descr, string) result =
  let addrs =
    try
      Unix.getaddrinfo host (string_of_int port)
        [Unix.AI_SOCKTYPE Unix.SOCK_STREAM]
    with _ -> []
  in
  let rec try_addrs = function
    | [] -> Error ("cannot resolve host: " ^ host)
    | ai :: rest ->
        let sock =
          try
            Some
              (Unix.socket ai.Unix.ai_family ai.Unix.ai_socktype
                 ai.Unix.ai_protocol)
          with _ -> None
        in
        (match sock with
         | None -> try_addrs rest
         | Some sock ->
             let connected =
               try
                 Unix.set_nonblock sock;
                 (try Unix.connect sock ai.Unix.ai_addr
                  with
                  | Unix.Unix_error
                      ((Unix.EINPROGRESS | Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
                      ()
                  | Unix.Unix_error (err, _, _) ->
                      Unix.close sock;
                      raise (Unix.Unix_error (err, "connect", "")));
                 let _, writable, except = Unix.select [] [sock] [sock] timeout in
                 if writable = [] && except = [] then begin
                   (try Unix.close sock with _ -> ());
                   Error "connection timed out"
                 end else begin
                   match Unix.getsockopt_error sock with
                   | None ->
                       (try Unix.setsockopt sock Unix.TCP_NODELAY true with _ -> ());
                       Ok sock
                   | Some err ->
                       (try Unix.close sock with _ -> ());
                       Error (Unix.error_message err)
                 end
               with exn -> Error (Printexc.to_string exn)
             in
             (match connected with
              | Ok _ as ok -> ok
              | Error _ ->
                  if rest = [] then connected else try_addrs rest))
  in
  try_addrs addrs

type wait_result =
  | Wait_ready
  | Wait_timeout
  | Wait_error of string

let wait_fd (sock : Unix.file_descr) ~(readable : bool) ~(writable : bool)
    (deadline : float option) : wait_result =
  let rec loop () =
    let timeout =
      match deadline with
      | None -> 1.0
      | Some d ->
          let left = d -. now () in
          if left <= 0.0 then -1.0 else left
    in
    if timeout < 0.0 then Wait_timeout
    else
      try
        let r, w, _ =
          Unix.select
            (if readable then [sock] else [])
            (if writable then [sock] else [])
            [] timeout
        in
        if r <> [] || w <> [] then Wait_ready
        else
          match deadline with
          | None -> loop ()
          | Some d -> if now () >= d then Wait_timeout else loop ()
      with
      | Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
      | Unix.Unix_error (err, _, _) ->
          Wait_error (Unix.error_message err)
      | exn -> Wait_error (Printexc.to_string exn)
  in
  loop ()

let rec plain_read_some (sock : Unix.file_descr) (deadline : float option) :
    read_result =
  match wait_fd sock ~readable:true ~writable:false deadline with
  | Wait_timeout -> Timed_out
  | Wait_error msg -> Read_error msg
  | Wait_ready ->
      let tmp = Bytes.create 65536 in
      let got =
        try Ok (Unix.recv sock tmp 0 65536 [])
        with
        | Unix.Unix_error (Unix.EINTR, _, _) -> Ok (-1)
        | Unix.Unix_error ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
            Ok (-2)
        | Unix.Unix_error
            ((Unix.ECONNRESET | Unix.ECONNABORTED | Unix.ENOTCONN
              | Unix.EBADF), _, _) ->
            Error `Eof
        | Unix.Unix_error (err, _, _) ->
            Error (`Msg (Unix.error_message err))
        | exn -> Error (`Msg (Printexc.to_string exn))
      in
      (match got with
       | Error `Eof -> Eof
       | Error (`Msg msg) -> Read_error msg
       | Ok (-1) -> plain_read_some sock deadline
       | Ok (-2) ->
           (try Unix.sleepf 0.002 with _ -> ());
           plain_read_some sock deadline
       | Ok 0 -> Eof
       | Ok n -> Data (Bytes.sub_string tmp 0 n))

let plain_write_all (sock : Unix.file_descr) (data : string)
    (deadline : float option) : (unit, string) result =
  let len = String.length data in
  let rec loop off =
    if off >= len then Ok ()
    else
      match wait_fd sock ~readable:false ~writable:true deadline with
      | Wait_timeout -> Error "request timed out"
      | Wait_error msg -> Error msg
      | Wait_ready ->
          (match
             try Ok (Unix.write_substring sock data off (len - off))
             with
             | Unix.Unix_error (Unix.EINTR, _, _) -> Ok (-1)
             | Unix.Unix_error ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
                 Ok (-2)
             | Unix.Unix_error (err, _, _) ->
                 Error ("write failed: " ^ Unix.error_message err)
             | exn -> Error ("write failed: " ^ Printexc.to_string exn)
           with
           | Error _ as e -> e
           | Ok (-1) -> loop off
           | Ok (-2) ->
               (try Unix.sleepf 0.002 with _ -> ());
               loop off
           | Ok 0 -> Error "connection closed while writing"
           | Ok n -> loop (off + n))
  in
  loop 0

let transport_write_all (conn : conn) (data : string)
    (deadline : float option) : (unit, string) result =
  match conn.transport with
  | Plain sock -> plain_write_all sock data deadline
  | Secure tls ->
      (match Tls_transport.write tls data ~deadline with
       | Ok () -> Ok ()
       | Error msg -> Error msg)

let transport_read_some (conn : conn) (deadline : float option) :
    read_result =
  match conn.transport with
  | Plain sock -> plain_read_some sock deadline
  | Secure tls ->
      (match Tls_transport.read_some tls ~deadline with
       | Ok s -> Data s
       | Error Tls_transport.Timeout -> Timed_out
       | Error Tls_transport.Closed -> Eof
       | Error (Tls_transport.Failure msg) -> Read_error msg)

let close_conn (conn : conn) : unit =
  (match conn.transport with
   | Secure tls -> (try Tls_transport.close tls with _ -> ())
   | Plain _ -> ());
  (try Unix.shutdown conn.sock Unix.SHUTDOWN_ALL with _ -> ());
  (try Unix.close conn.sock with _ -> ())

(* ── URL 与 HTTP 头解析 ── *)

let resolve_redirect (base : parsed_url) (location : string) :
    string =
  let loc = String.trim location in
  let lower = String.lowercase_ascii loc in
  if starts_with ~prefix:"http://" lower || starts_with ~prefix:"https://" lower
  then loc
  else if String.length loc >= 2 && String.sub loc 0 2 = "//" then
    Printf.sprintf "%s:%s" base.pu_scheme loc
  else
    let origin = origin_of_url base in
    if loc <> "" && loc.[0] = '/' then origin ^ loc
    else
      let path_only =
        match String.index_opt base.pu_path '?' with
        | Some i -> String.sub base.pu_path 0 i
        | None -> base.pu_path
      in
      if loc <> "" && loc.[0] = '?' then origin ^ path_only ^ loc
      else
        let dir =
          match String.rindex_opt path_only '/' with
          | Some i -> String.sub path_only 0 (i + 1)
          | None -> "/"
        in
        origin ^ dir ^ loc

let find_header_end (s : string) : int option =
  let len = String.length s in
  let rec loop i =
    if i + 3 >= len then None
    else if s.[i] = '\r' && s.[i + 1] = '\n' && s.[i + 2] = '\r'
            && s.[i + 3] = '\n'
    then Some (i + 4)
    else loop (i + 1)
  in
  loop 0

let parse_response_head (head : string) :
    (int * (string * string) list, string) result =
  let lines = String.split_on_char '\n' head in
  let strip_cr l =
    let n = String.length l in
    if n > 0 && l.[n - 1] = '\r' then String.sub l 0 (n - 1) else l
  in
  match lines with
  | status_line :: rest ->
      let status_line = strip_cr status_line in
      let code =
        match String.split_on_char ' ' (String.trim status_line) with
        | _ :: code_s :: _ -> int_of_string_opt code_s
        | _ -> None
      in
      (match code with
       | None -> Error ("invalid HTTP status line: " ^ status_line)
       | Some status ->
           let headers =
             List.filter_map (fun line ->
               let line = strip_cr line in
               if String.trim line = "" then None
               else
                 match String.index_opt line ':' with
                 | None -> None
                 | Some i ->
                     let k =
                       String.sub line 0 i |> String.trim
                       |> String.lowercase_ascii
                     in
                     let v =
                       String.sub line (i + 1)
                         (String.length line - i - 1)
                       |> String.trim
                     in
                     Some (k, v)) rest
           in
           Ok (status, headers))
  | [] -> Error "empty HTTP response"

let rec read_head (conn : conn) (buf : string) (deadline : float option) :
    (string * string, string) result =
  match find_header_end buf with
  | Some idx ->
      Ok (String.sub buf 0 idx,
          String.sub buf idx (String.length buf - idx))
  | None ->
      if String.length buf > max_header_bytes then
        Error "HTTP response headers too large"
      else
        match transport_read_some conn deadline with
        | Data chunk -> read_head conn (buf ^ chunk) deadline
        | Timed_out -> Error "request timed out"
        | Eof ->
            Error
              (if buf = "" then "connection closed by server"
               else "connection closed before HTTP headers completed")
        | Read_error msg -> Error msg

let read_exact_body (conn : conn) (buf : string) (len : int)
    (deadline : float option) : (string, string) result =
  if len < 0 || len > max_response_bytes then Error "response too large"
  else
    let out = Buffer.create (min len (1024 * 1024)) in
    let rec loop buf remaining =
      if remaining <= 0 then Ok (Buffer.contents out)
      else if String.length buf >= remaining then begin
        Buffer.add_substring out buf 0 remaining;
        Ok (Buffer.contents out)
      end else begin
        Buffer.add_string out buf;
        let remaining = remaining - String.length buf in
        match transport_read_some conn deadline with
        | Data chunk -> loop chunk remaining
        | Timed_out -> Error "request timed out"
        | Eof -> Error "connection closed before full response body"
        | Read_error msg -> Error msg
      end
    in
    loop buf len

let read_until_eof (conn : conn) (buf : string) (deadline : float option) :
    (string, string) result =
  let out = Buffer.create 1024 in
  if String.length buf > max_response_bytes then Error "response too large"
  else begin
    Buffer.add_string out buf;
    let rec loop () =
      match transport_read_some conn deadline with
      | Data chunk ->
          if Buffer.length out + String.length chunk > max_response_bytes then
            Error "response too large"
          else begin
            Buffer.add_string out chunk;
            loop ()
          end
      | Timed_out -> Error "request timed out"
      | Eof -> Ok (Buffer.contents out)
      | Read_error msg -> Error msg
    in
    loop ()
  end

let read_chunked (conn : conn) (buf : string) (deadline : float option) :
    (string, string) result =
  let out = Buffer.create 1024 in
  let buf_ref = ref buf in
  let read_more () =
    match transport_read_some conn deadline with
    | Data chunk -> buf_ref := !buf_ref ^ chunk; Ok ()
    | Timed_out -> Error "request timed out"
    | Eof -> Error "connection closed in chunked response"
    | Read_error msg -> Error msg
  in
  let ensure_line () =
    let rec loop () =
      let b = !buf_ref in
      match
        let rec find i =
          if i + 1 >= String.length b then None
          else if b.[i] = '\r' && b.[i + 1] = '\n' then Some i
          else find (i + 1)
        in
        find 0
      with
      | Some idx ->
          let line = String.sub b 0 idx in
          buf_ref := String.sub b (idx + 2) (String.length b - idx - 2);
          Ok line
      | None ->
          if String.length b > max_header_bytes then
            Error "chunk header too large"
          else
            match read_more () with
            | Ok () -> loop ()
            | Error _ as e -> e
    in
    loop ()
  in
  let ensure_bytes n =
    let rec loop () =
      if String.length !buf_ref >= n then Ok ()
      else
        match read_more () with
        | Ok () -> loop ()
        | Error _ as e -> e
    in
    loop ()
  in
  let rec chunks () =
    match ensure_line () with
    | Error _ as e -> e
    | Ok line ->
        let size_str =
          match String.index_opt line ';' with
          | Some i -> String.sub line 0 i |> String.trim
          | None -> String.trim line
        in
        (match int_of_string_opt ("0x" ^ size_str) with
         | None -> Error "invalid chunk size"
         | Some 0 -> Ok (Buffer.contents out)
         | Some size when size < 0 || size > max_response_bytes ->
             Error "response too large"
         | Some size ->
             if Buffer.length out + size > max_response_bytes then
               Error "response too large"
             else
               match ensure_bytes (size + 2) with
               | Error _ as e -> e
               | Ok () ->
                   let b = !buf_ref in
                   Buffer.add_substring out b 0 size;
                   buf_ref :=
                     String.sub b (size + 2)
                       (String.length b - size - 2);
                   chunks ())
  in
  chunks ()

let perform_request (conn : conn) ~(method_ : string) ~(url : parsed_url)
    ~(headers : (string * string) list) ~(body : string option)
    ~(deadline : float option) ~(proxy : Network_proxy.t option) :
    ((int * (string * string) list * string), string) result =
  let default_port = if url.pu_secure then 443 else 80 in
  let host_hdr =
    if url.pu_port = default_port then
      if String.contains url.pu_host ':' then "[" ^ url.pu_host ^ "]"
      else url.pu_host
    else
      let h =
        if String.contains url.pu_host ':' then
          "[" ^ url.pu_host ^ "]"
        else url.pu_host
      in
      Printf.sprintf "%s:%d" h url.pu_port
  in
  let has_header lst name =
    List.exists (fun (k, _) -> String.lowercase_ascii k = name) lst
  in
  let defaults =
    (if has_header headers "host" then [] else [("Host", host_hdr)])
    @ (if has_header headers "user-agent" then []
       else [("User-Agent", "LearningABook/1.2")])
    @ (if has_header headers "accept" then []
       else [("Accept", "application/json, text/plain, */*")])
    @ (if has_header headers "connection" then []
       else [("Connection", "close")])
    @ (if has_header headers "accept-encoding" then []
       else [("Accept-Encoding", "identity")])
  in
  let proxy_headers =
    match proxy with
    | Some p ->
        (match p.Network_proxy.auth_header with
         | Some auth when not (has_header headers "proxy-authorization") ->
             [("Proxy-Authorization", auth)]
         | _ -> [])
    | None -> []
  in
  let body_headers =
    match body with
    | None -> []
    | Some b ->
        (if has_header headers "content-length" then []
         else [("Content-Length", string_of_int (String.length b))])
  in
  let all_headers = defaults @ proxy_headers @ headers @ body_headers in
  let clean_header (k, v) =
    let bad_char c =
      c = '\r' || c = '\n' || c = '\000'
    in
    if String.exists bad_char k || String.exists bad_char v then None
    else Some (String.trim k, String.trim v)
  in
  let header_lines =
    all_headers
    |> List.filter_map clean_header
    |> List.filter (fun (k, _) -> k <> "")
    |> List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n")
    |> String.concat ""
  in
  let request_target =
    match proxy with
    | Some _ -> origin_of_url url ^ url.pu_path
    | None -> url.pu_path
  in
  let req =
    Printf.sprintf "%s %s HTTP/1.1\r\n%s\r\n" method_ request_target
      header_lines
    ^ (match body with Some b -> b | None -> "")
  in
  match transport_write_all conn req deadline with
  | Error _ as e -> e
  | Ok () ->
      (match read_head conn "" deadline with
       | Error _ as e -> e
       | Ok (head, rest) ->
           (match parse_response_head head with
            | Error _ as e -> e
            | Ok (status, resp_headers) ->
                let header name =
                  match List.assoc_opt name resp_headers with
                  | Some v -> Some v
                  | None -> None
                in
                if method_ = "HEAD" then Ok (status, resp_headers, "")
                else
                  let transfer_chunked =
                    match header "transfer-encoding" with
                    | Some v -> contains_ci v "chunked"
                    | None -> false
                  in
                  let body_res =
                    if transfer_chunked then read_chunked conn rest deadline
                    else
                      match header "content-length" with
                      | Some v ->
                          (match int_of_string_opt (String.trim v) with
                           | Some len ->
                               read_exact_body conn rest len deadline
                           | None -> Error "invalid Content-Length header")
                      | None -> read_until_eof conn rest deadline
                  in
                  (match body_res with
                   | Error _ as e -> e
                   | Ok body -> Ok (status, resp_headers, body))))

let request_with_redirects ~(method_ : string) ~(url : string)
    ~(headers : (string * string) list) ~(body : string option)
    ~(timeout_ms : int) : ((int * string), string) result =
  let timeout = max 0.2 (float_of_int timeout_ms /. 1000.0) in
  let deadline = Some (now () +. timeout) in
  let rec go redirects method_ current_url headers body =
    match parse_url current_url with
    | Error _ as e -> e
    | Ok u ->
        if redirects > max_redirects then Error "too many HTTP redirects"
        else
          let connect_timeout =
            match deadline with
            | Some d -> max 0.1 (min (d -. now ()) 10.0)
            | None -> 10.0
          in
          let proxy_cfg = Network_proxy.get_config () in
          let sock_res, proxy_for_request =
            match proxy_cfg with
            | None ->
                ( connect_socket ~host:u.pu_host ~port:u.pu_port
                    ~timeout:connect_timeout,
                  None )
            | Some p ->
                if u.pu_secure then
                  ( Network_proxy.open_tunnel ~proxy:p ~host:u.pu_host
                      ~port:u.pu_port ~timeout:connect_timeout,
                    None )
                else
                  ( Network_proxy.connect_tcp
                      ~host:p.Network_proxy.host
                      ~port:p.Network_proxy.port
                      ~timeout:connect_timeout,
                    Some p )
          in
          (match sock_res with
           | Error _ as e -> e
           | Ok sock ->
               (try Unix.set_nonblock sock with _ -> ());
               let transport_res =
                 if u.pu_secure then
                   match
                     Tls_transport.connect ~sock ~host:u.pu_host
                       ~timeout:connect_timeout
                   with
                   | Ok tls -> Ok (Secure tls)
                   | Error msg -> Error msg
                 else Ok (Plain sock)
               in
               (match transport_res with
                | Error msg ->
                    (try Unix.shutdown sock Unix.SHUTDOWN_ALL with _ -> ());
                    (try Unix.close sock with _ -> ());
                    Error msg
                | Ok transport ->
                    let conn = { sock; transport } in
                    let res =
                      try
                        perform_request conn ~method_ ~url:u ~headers
                          ~body ~deadline ~proxy:proxy_for_request
                      with exn ->
                        Error ("HTTP request error: " ^ Printexc.to_string exn)
                    in
                    close_conn conn;
                    (match res with
                     | Error _ as e -> e
                     | Ok (status, resp_headers, resp_body) ->
                         let location =
                           match List.assoc_opt "location" resp_headers with
                           | Some v when String.trim v <> "" -> Some v
                           | _ -> None
                         in
                         let is_redirect =
                           status = 301 || status = 302 || status = 303
                           || status = 307 || status = 308
                         in
                         (match is_redirect, location with
                          | true, Some loc when redirects < max_redirects ->
                              let new_url = resolve_redirect u loc in
                              let switch_to_get =
                                status = 303
                                || ((status = 301 || status = 302)
                                    && method_ = "POST")
                              in
                              let new_method =
                                if switch_to_get then "GET" else method_
                              in
                              let new_body =
                                if switch_to_get then None else body
                              in
                              let new_headers =
                                let cross_origin =
                                  match parse_url new_url with
                                  | Ok nu ->
                                      nu.pu_scheme <> u.pu_scheme
                                      || nu.pu_host <> u.pu_host
                                      || nu.pu_port <> u.pu_port
                                  | Error _ -> true
                                in
                                if cross_origin then
                                  List.filter (fun (k, _) ->
                                    let lk = String.lowercase_ascii k in
                                    lk <> "authorization" && lk <> "cookie")
                                    headers
                                else headers
                              in
                              let new_headers =
                                if switch_to_get then
                                  List.filter (fun (k, _) ->
                                    let lk = String.lowercase_ascii k in
                                    lk <> "content-type"
                                    && lk <> "content-length")
                                    new_headers
                                else new_headers
                              in
                              go (redirects + 1) new_method new_url
                                new_headers new_body
                          | _ -> Ok (status, resp_body)))))
  in
  go 0 method_ (String.trim url) headers body

(** 通用 HTTP/HTTPS 请求：返回 (status, body) 或传输错误。 *)
let request ~(method_ : string) ~(url : string)
    ~(headers : (string * string) list) ~(body : string option)
    ~(timeout_ms : int) : (int * string, string) result =
  if not (is_http_url url) then
    Error "unsupported URL scheme (http/https only)"
  else
    let method_ = String.uppercase_ascii (String.trim method_) in
    if method_ = "" then Error "HTTP method is empty"
    else request_with_redirects ~method_ ~url ~headers ~body ~timeout_ms

(** 解析 "Name: value\r\n..." 形式的请求头字符串。 *)
let parse_header_lines (s : string) : (string * string) list =
  String.split_on_char '\n' s
  |> List.filter_map (fun line ->
       let line = String.trim line in
       if line = "" then None
       else
         match String.index_opt line ':' with
         | None -> None
         | Some i ->
             let k = String.sub line 0 i |> String.trim in
             let v =
               String.sub line (i + 1) (String.length line - i - 1)
               |> String.trim
             in
             if k = "" then None else Some (k, v))

(** POST 兼容接口：headers 为多行请求头字符串，网络错误返回 status=0。 *)
let post_raw ~(url : string) ~(content_type : string) ~(headers : string)
    ~(body : string) ~(timeout_ms : int) : int * string =
  let extra = parse_header_lines headers in
  let all_headers =
    if List.exists (fun (k, _) ->
         String.lowercase_ascii k = "content-type") extra
    then extra
    else ("Content-Type", content_type) :: extra
  in
  match
    request ~method_:"POST" ~url ~headers:all_headers ~body:(Some body)
      ~timeout_ms
  with
  | Ok (status, body) -> (status, body)
  | Error msg -> (0, msg)

(** 发起 HTTP/HTTPS GET 请求；超时/网络错误返回 Error。仅用于 http(s) URL。 *)
let fetch ~(url : string) ~(timeout_ms : int) : (string, string) result =
  let url = String.trim url in
  if url = "" then Error "URL is empty"
  else if not (is_http_url url) then
    Error "unsupported URL scheme (http/https only)"
  else
    match request ~method_:"GET" ~url ~headers:[] ~body:None ~timeout_ms with
    | Error _ as e -> e
    | Ok (status, body) ->
        if status = 200 then Ok body
        else
          Error
            (Printf.sprintf "HTTP %d: %s" status
               (truncate_chars (String.trim body) 160))
