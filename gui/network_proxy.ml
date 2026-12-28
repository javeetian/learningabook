(** 手动 HTTP 代理配置与 HTTP CONNECT 隧道。
    支持 http://host:port 与 http://user:pass@host:port；
    HTTPS / WSS 通过 CONNECT 隧道，GET/POST 明文 HTTP 使用绝对 URI。
    不读取系统代理设置。 *)

type t = {
  host : string;
  port : int;
  auth_header : string option;  (* 完整 Proxy-Authorization 值，如 "Basic ..." *)
}

let config_ref : t option ref = ref None
let config_mutex = Mutex.create ()

let get_config () : t option =
  Mutex.lock config_mutex;
  let c = !config_ref in
  Mutex.unlock config_mutex;
  c

let set_config (p : t option) : unit =
  Mutex.lock config_mutex;
  config_ref := p;
  Mutex.unlock config_mutex

let starts_with ~prefix s =
  let lp = String.length prefix in
  String.length s >= lp
  && String.sub (String.lowercase_ascii s) 0 lp = prefix

let base64_encode (s : string) : string =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let n = String.length s in
  let out = Buffer.create (((n + 2) / 3) * 4) in
  let i = ref 0 in
  while !i < n do
    let b0 = Char.code s.[!i] in
    let has1 = !i + 1 < n in
    let has2 = !i + 2 < n in
    let b1 = if has1 then Char.code s.[!i + 1] else 0 in
    let b2 = if has2 then Char.code s.[!i + 2] else 0 in
    Buffer.add_char out alphabet.[b0 lsr 2];
    Buffer.add_char out
      alphabet.[((b0 land 3) lsl 4) lor (b1 lsr 4)];
    if has1 then
      Buffer.add_char out
        alphabet.[((b1 land 15) lsl 2) lor (b2 lsr 6)]
    else Buffer.add_char out '=';
    if has2 then Buffer.add_char out alphabet.[b2 land 63]
    else Buffer.add_char out '=';
    i := !i + 3
  done;
  Buffer.contents out

let hex_digit c =
  if c >= '0' && c <= '9' then Some (Char.code c - Char.code '0')
  else if c >= 'a' && c <= 'f' then Some (10 + Char.code c - Char.code 'a')
  else if c >= 'A' && c <= 'F' then Some (10 + Char.code c - Char.code 'A')
  else None

let percent_decode s =
  let n = String.length s in
  let out = Buffer.create n in
  let rec loop i =
    if i >= n then Buffer.contents out
    else if s.[i] = '%' && i + 2 < n then
      match hex_digit s.[i + 1], hex_digit s.[i + 2] with
      | Some hi, Some lo ->
          Buffer.add_char out (Char.chr ((hi lsl 4) lor lo));
          loop (i + 3)
      | _ ->
          Buffer.add_char out s.[i];
          loop (i + 1)
    else begin
      Buffer.add_char out s.[i];
      loop (i + 1)
    end
  in
  loop 0

let parse_url (s : string) : (t, string) result =
  let s = String.trim s in
  if s = "" then Error "proxy URL is empty"
  else
    let rest_opt =
      if starts_with ~prefix:"http://" s then
        Ok (String.sub s 7 (String.length s - 7))
      else if starts_with ~prefix:"https://" s then
        Error "only http:// proxy is supported"
      else if String.contains s ':' && not (String.contains s '/') then
        Ok s  (* 允许 host:port 简写 *)
      else Error "proxy URL must start with http://"
    in
    match rest_opt with
    | Error _ as e -> e
    | Ok rest ->
        let rest =
          match String.index_opt rest '/' with
          | Some i -> String.sub rest 0 i
          | None -> rest
        in
        if rest = "" then Error "proxy host is empty"
        else
          let userinfo, hostport =
            match String.rindex_opt rest '@' with
            | Some i ->
                (Some (String.sub rest 0 i),
                 String.sub rest (i + 1) (String.length rest - i - 1))
            | None -> (None, rest)
          in
          if hostport = "" then Error "proxy host is empty"
          else
            let host, port_s =
              if hostport.[0] = '[' then
                match String.index_opt hostport ']' with
                | Some close ->
                    let host = String.sub hostport 1 (close - 1) in
                    let after = close + 1 in
                    if after < String.length hostport
                       && hostport.[after] = ':'
                    then
                      ( host,
                        String.sub hostport (after + 1)
                          (String.length hostport - after - 1) )
                    else (host, "")
                | None -> (hostport, "")
              else
                match String.rindex_opt hostport ':' with
                | Some i ->
                    ( String.sub hostport 0 i,
                      String.sub hostport (i + 1)
                        (String.length hostport - i - 1) )
                | None -> (hostport, "")
            in
            if host = "" then Error "proxy host is empty"
            else if port_s = "" then
              Error "proxy URL must include port (host:port)"
            else
              match int_of_string_opt port_s with
              | Some port when port > 0 && port <= 65535 ->
                  let auth_header =
                    match userinfo with
                    | None -> None
                    | Some u ->
                        let decoded = percent_decode u in
                        let creds =
                          if String.contains decoded ':' then decoded
                          else decoded ^ ":"
                        in
                        Some ("Basic " ^ base64_encode creds)
                  in
                  Ok { host; port; auth_header }
              | _ -> Error "proxy port is invalid"

(** 设置手动代理；空字符串表示清除（直连）。失败时不修改现有配置。 *)
let set_url (s : string) : (unit, string) result =
  let s = String.trim s in
  if s = "" then begin
    set_config None;
    Ok ()
  end else
    match parse_url s with
    | Error _ as e -> e
    | Ok p ->
        set_config (Some p);
        Ok ()

(** 启动时加载：优先已保存的 proxy_url，其次环境变量 LABB_PROXY_URL。 *)
let load_from_setting (saved : string option) : unit =
  match saved with
  | Some s when String.trim s <> "" ->
      ignore (set_url s)
  | _ ->
      (match Sys.getenv_opt "LABB_PROXY_URL" with
       | Some s when String.trim s <> "" -> ignore (set_url s)
       | _ -> ignore (set_url ""))

(* ── TCP 连接与 HTTP CONNECT 隧道 ── *)

let now () = Unix.gettimeofday ()

let connect_tcp ~(host : string) ~(port : int) ~(timeout : float) :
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
                 let _, writable, except =
                   Unix.select [] [sock] [sock] timeout
                 in
                 if writable = [] && except = [] then begin
                   (try Unix.close sock with _ -> ());
                   Error "connection timed out"
                 end else begin
                   match Unix.getsockopt_error sock with
                   | None ->
                       Unix.clear_nonblock sock;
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

let remaining deadline =
  match deadline with
  | None -> 10.0
  | Some d -> d -. now ()

let write_all_deadline (sock : Unix.file_descr) (data : string)
    (deadline : float option) : (unit, string) result =
  let len = String.length data in
  let rec loop off =
    if off >= len then Ok ()
    else
      let left = remaining deadline in
      if left <= 0.0 then Error "proxy connection timed out"
      else
        let _, writable, _ = Unix.select [] [sock] [] left in
        if writable = [] then Error "proxy connection timed out"
        else
          match
            try Ok (Unix.write_substring sock data off (len - off))
            with
            | Unix.Unix_error (Unix.EINTR, _, _) -> Ok (-1)
            | Unix.Unix_error ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
                Ok (-2)
            | Unix.Unix_error (err, _, _) ->
                Error ("proxy write failed: " ^ Unix.error_message err)
            | exn -> Error ("proxy write failed: " ^ Printexc.to_string exn)
          with
          | Error _ as e -> e
          | Ok (-1) -> loop off
          | Ok (-2) ->
              (try Unix.sleepf 0.002 with _ -> ());
              loop off
          | Ok 0 -> Error "proxy connection closed while writing"
          | Ok n -> loop (off + n)
  in
  loop 0

let find_header_end s =
  let len = String.length s in
  let rec loop i =
    if i + 3 >= len then None
    else if s.[i] = '\r' && s.[i + 1] = '\n' && s.[i + 2] = '\r'
            && s.[i + 3] = '\n'
    then Some (i + 4)
    else loop (i + 1)
  in
  loop 0

let read_response_head (sock : Unix.file_descr) (deadline : float option) :
    (string, string) result =
  let tmp = Bytes.create 4096 in
  let rec loop buf =
    match find_header_end buf with
    | Some idx -> Ok (String.sub buf 0 idx)
    | None ->
        if String.length buf > 32 * 1024 then
          Error "proxy response too large"
        else
          let left = remaining deadline in
          if left <= 0.0 then Error "proxy connection timed out"
          else
            let readable, _, _ = Unix.select [sock] [] [] left in
            if readable = [] then Error "proxy connection timed out"
            else
              match
                try Ok (Unix.recv sock tmp 0 4096 [])
                with
                | Unix.Unix_error (Unix.EINTR, _, _) -> Ok (-1)
                | Unix.Unix_error ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
                    Ok (-2)
                | Unix.Unix_error (err, _, _) ->
                    Error ("proxy read failed: " ^ Unix.error_message err)
                | exn ->
                    Error ("proxy read failed: " ^ Printexc.to_string exn)
              with
              | Error _ as e -> e
              | Ok (-1) -> loop buf
              | Ok (-2) ->
                  (try Unix.sleepf 0.002 with _ -> ());
                  loop buf
              | Ok 0 -> Error "proxy connection closed during CONNECT"
              | Ok n -> loop (buf ^ Bytes.sub_string tmp 0 n)
  in
  loop ""

let open_tunnel ~(proxy : t) ~(host : string) ~(port : int)
    ~(timeout : float) : (Unix.file_descr, string) result =
  match
    connect_tcp ~host:proxy.host ~port:proxy.port ~timeout
  with
  | Error _ as e -> e
  | Ok sock ->
      let deadline = Some (now () +. max 0.5 timeout) in
      let target =
        if String.contains host ':' then
          Printf.sprintf "[%s]:%d" host port
        else Printf.sprintf "%s:%d" host port
      in
      let auth_line =
        match proxy.auth_header with
        | Some a -> "Proxy-Authorization: " ^ a ^ "\r\n"
        | None -> ""
      in
      let req =
        Printf.sprintf
          "CONNECT %s HTTP/1.1\r\nHost: %s\r\nUser-Agent: LearningABook/1.2\r\n%s\r\n"
          target target auth_line
      in
      (match write_all_deadline sock req deadline with
       | Error msg ->
           (try Unix.close sock with _ -> ());
           Error msg
       | Ok () ->
           (match read_response_head sock deadline with
            | Error msg ->
                (try Unix.close sock with _ -> ());
                Error msg
            | Ok head ->
                let status_line =
                  match String.split_on_char '\n' head with
                  | l :: _ -> String.trim l
                  | [] -> ""
                in
                let ok =
                  match String.split_on_char ' ' status_line with
                  | _ :: code :: _ ->
                      (match int_of_string_opt code with
                       | Some c -> c >= 200 && c < 300
                       | None -> false)
                  | _ -> false
                in
                if ok then Ok sock
                else begin
                  (try Unix.close sock with _ -> ());
                  Error ("proxy CONNECT failed: " ^ status_line)
                end))
