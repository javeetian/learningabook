(** 纯 OCaml RFC 6455 WebSocket 客户端（ws:// 与基于 ocaml-tls 的 wss://），
    用于课堂公网中继。实现握手（SHA-1/Base64 校验 Sec-WebSocket-Accept）、
    客户端掩码帧、分片重组、Ping/Pong/Close 以及带超时的消息读取。 *)

type transport =
  | Plain of Unix.file_descr
  | Secure of Tls_transport.t

type conn = {
  sock : Unix.file_descr;
  transport : transport;
  mutable closed : bool;
  mutable read_buf : string;
  mutable frag : (int * Buffer.t) option;
  send_mutex : Mutex.t;
  close_mutex : Mutex.t;
  rand : Random.State.t;
}

type recv_result =
  | Message of string
  | Timeout
  | Closed
  | Ws_error of string

type packet =
  | Text of string
  | Binary of string

type packet_result =
  | Packet of packet
  | P_timeout
  | P_closed
  | P_error of string

type parsed_url = {
  pu_host : string;
  pu_port : int;
  pu_path : string;
  pu_secure : bool;
}

type io_error =
  | Io_timeout
  | Io_closed
  | Io_error of string

let max_message_bytes = 1024 * 1024
let max_http_header_bytes = 16 * 1024

let starts_with ~prefix s =
  let lp = String.length prefix in
  String.length s >= lp
  && String.sub (String.lowercase_ascii s) 0 lp = prefix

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

(* ── 握手所需的 SHA-1 与 Base64 ── *)

let sha1 (s : string) : string =
  let rotl x n =
    Int32.logor (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n))
  in
  let msg_len = String.length s in
  let padded_len = ((msg_len + 9 + 63) / 64) * 64 in
  let buf = Bytes.make padded_len '\000' in
  Bytes.blit_string s 0 buf 0 msg_len;
  Bytes.set buf msg_len '\x80';
  let bit_len = Int64.mul (Int64.of_int msg_len) 8L in
  for i = 0 to 7 do
    let shift = (7 - i) * 8 in
    let byte =
      Int64.to_int
        (Int64.logand (Int64.shift_right_logical bit_len shift) 0xffL)
    in
    Bytes.set buf (padded_len - 8 + i) (Char.chr byte)
  done;
  let h0 = ref (Int32.of_int 0x67452301) in
  let h1 = ref (Int32.of_int 0xEFCDAB89) in
  let h2 = ref (Int32.of_int 0x98BADCFE) in
  let h3 = ref (Int32.of_int 0x10325476) in
  let h4 = ref (Int32.of_int 0xC3D2E1F0) in
  let k0 = Int32.of_int 0x5A827999 in
  let k1 = Int32.of_int 0x6ED9EBA1 in
  let k2 = Int32.of_int 0x8F1BBCDC in
  let k3 = Int32.of_int 0xCA62C1D6 in
  let w = Array.make 80 0l in
  let get_byte i = Int32.of_int (Char.code (Bytes.get buf i)) in
  for block = 0 to (padded_len / 64) - 1 do
    let off = block * 64 in
    for i = 0 to 15 do
      let j = off + i * 4 in
      w.(i) <-
        Int32.logor (Int32.shift_left (get_byte j) 24)
          (Int32.logor (Int32.shift_left (get_byte (j + 1)) 16)
             (Int32.logor (Int32.shift_left (get_byte (j + 2)) 8)
                (get_byte (j + 3))))
    done;
    for i = 16 to 79 do
      let x =
        Int32.logxor
          (Int32.logxor w.(i - 3) w.(i - 8))
          (Int32.logxor w.(i - 14) w.(i - 16))
      in
      w.(i) <- rotl x 1
    done;
    let a = ref !h0 and b = ref !h1 and c = ref !h2 in
    let d = ref !h3 and e = ref !h4 in
    for i = 0 to 79 do
      let f, k =
        if i < 20 then
          ( Int32.logor (Int32.logand !b !c)
              (Int32.logand (Int32.lognot !b) !d),
            k0 )
        else if i < 40 then
          (Int32.logxor (Int32.logxor !b !c) !d, k1)
        else if i < 60 then
          ( Int32.logor
              (Int32.logor (Int32.logand !b !c) (Int32.logand !b !d))
              (Int32.logand !c !d),
            k2 )
        else (Int32.logxor (Int32.logxor !b !c) !d, k3)
      in
      let temp =
        Int32.add (rotl !a 5)
          (Int32.add f (Int32.add !e (Int32.add k w.(i))))
      in
      e := !d;
      d := !c;
      c := rotl !b 30;
      b := !a;
      a := temp
    done;
    h0 := Int32.add !h0 !a;
    h1 := Int32.add !h1 !b;
    h2 := Int32.add !h2 !c;
    h3 := Int32.add !h3 !d;
    h4 := Int32.add !h4 !e
  done;
  let out = Bytes.create 20 in
  let write_word idx h =
    for j = 0 to 3 do
      let shift = (3 - j) * 8 in
      let byte =
        Int32.to_int
          (Int32.logand (Int32.shift_right_logical h shift) 0xffl)
      in
      Bytes.set out (idx * 4 + j) (Char.chr byte)
    done
  in
  write_word 0 !h0;
  write_word 1 !h1;
  write_word 2 !h2;
  write_word 3 !h3;
  write_word 4 !h4;
  Bytes.unsafe_to_string out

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

(** RFC 6455 规定的 Sec-WebSocket-Accept 计算；对外暴露便于单元测试。 *)
let websocket_accept_key (key : string) : string =
  base64_encode (sha1 (key ^ "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))

(* ── URL 解析与 TCP 连接 ── *)

let parse_url (url : string) : (parsed_url, string) result =
  let url = String.trim url in
  let rest, secure =
    if starts_with ~prefix:"ws://" url then
      (Some (String.sub url 5 (String.length url - 5)), Some false)
    else if starts_with ~prefix:"wss://" url then
      (Some (String.sub url 6 (String.length url - 6)), Some true)
    else (None, None)
  in
  match rest, secure with
  | None, _ -> Error "WebSocket URL must start with ws:// or wss://"
  | Some rest, Some secure ->
      let authority, path =
        match String.index_opt rest '/' with
        | Some i ->
            (String.sub rest 0 i, String.sub rest i (String.length rest - i))
        | None -> (rest, "/")
      in
      if authority = "" then Error "WebSocket URL missing host"
      else
        let default_port = if secure then "443" else "80" in
        let host, port =
          match String.rindex_opt authority ':' with
          | Some i when i > 0 && authority.[0] <> '[' ->
              let h = String.sub authority 0 i in
              let p =
                String.sub authority (i + 1)
                  (String.length authority - i - 1)
              in
              (h, p)
          | _ -> (authority, default_port)
        in
        if host = "" then Error "WebSocket URL missing host"
        else
          (match int_of_string_opt port with
           | Some p when p > 0 && p <= 65535 ->
               Ok {
                 pu_host = host;
                 pu_port = p;
                 pu_path = path;
                 pu_secure = secure;
               }
           | _ -> Error "WebSocket URL has invalid port")
  | Some _, None -> Error "WebSocket URL must start with ws:// or wss://"

let connect_socket ~(host : string) ~(port : int) ~(timeout : float) :
    (Unix.file_descr, string) result =
  let addrs =
    try
      Unix.getaddrinfo host (string_of_int port)
        [Unix.AI_SOCKTYPE Unix.SOCK_STREAM]
    with _ -> []
  in
  let rec try_addrs = function
    | [] -> Error ("cannot resolve WebSocket host: " ^ host)
    | ai :: rest ->
        let sock =
          try Some (Unix.socket ai.Unix.ai_family ai.Unix.ai_socktype ai.Unix.ai_protocol)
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

(* ── 读写辅助 ── *)

let is_closed conn =
  try conn.closed with _ -> true

let wait_readable sock deadline =
  match deadline with
  | None -> true
  | Some d ->
      let rec loop () =
        let left = d -. Unix.gettimeofday () in
        if left <= 0.0 then false
        else
          try
            let readable, _, _ = Unix.select [sock] [] [] left in
            readable <> []
          with
          | Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
          | _ -> false
      in
      loop ()

let rec read_some_transport (conn : conn) (deadline : float option) :
    (string, io_error) result =
  match conn.transport with
  | Plain sock ->
      if not (wait_readable sock deadline) then Error Io_timeout
      else
        let tmp = Bytes.create 65536 in
        (match
           try Ok (Unix.recv sock tmp 0 65536 [])
           with
           | Unix.Unix_error (Unix.EINTR, _, _) -> Ok (-1)
           | Unix.Unix_error
               ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
               Ok (-2)
           | Unix.Unix_error
               ((Unix.ECONNRESET | Unix.ECONNABORTED | Unix.ENOTCONN
                 | Unix.EBADF), _, _) ->
               Error Io_closed
           | Unix.Unix_error (err, _, _) ->
               Error (Io_error (Unix.error_message err))
           | exn -> Error (Io_error (Printexc.to_string exn))
         with
         | Error _ as e -> e
         | Ok (-1) -> read_some_transport conn deadline
         | Ok (-2) ->
             (try Unix.sleepf 0.002 with _ -> ());
             read_some_transport conn deadline
         | Ok 0 -> Error Io_closed
         | Ok got -> Ok (Bytes.sub_string tmp 0 got))
  | Secure tls ->
      (match Tls_transport.read_some tls ~deadline with
       | Ok chunk -> Ok chunk
       | Error Tls_transport.Timeout -> Error Io_timeout
       | Error Tls_transport.Closed -> Error Io_closed
       | Error (Tls_transport.Failure msg) -> Error (Io_error msg))

let ensure_bytes (conn : conn) (n : int) (deadline : float option) :
    (unit, io_error) result =
  let rec loop () =
    if String.length conn.read_buf >= n then Ok ()
    else if is_closed conn then Error Io_closed
    else
      match read_some_transport conn deadline with
      | Error _ as e -> e
      | Ok chunk ->
          conn.read_buf <- conn.read_buf ^ chunk;
          loop ()
  in
  loop ()

let drop_bytes (conn : conn) (n : int) : unit =
  conn.read_buf <-
    String.sub conn.read_buf n (String.length conn.read_buf - n)

let write_all_socket (sock : Unix.file_descr) (data : string) : bool =
  let len = String.length data in
  let rec loop off =
    if off >= len then true
    else
      match
        try Ok (Unix.write_substring sock data off (len - off))
        with
        | Unix.Unix_error (Unix.EINTR, _, _) -> Ok (-1)
        | Unix.Unix_error (_, _, _) -> Error ()
        | _ -> Error ()
      with
      | Error () -> false
      | Ok (-1) -> loop off
      | Ok 0 -> false
      | Ok n -> loop (off + n)
  in
  loop 0

let transport_write_all (conn : conn) (data : string) : bool =
  match conn.transport with
  | Plain sock -> write_all_socket sock data
  | Secure tls ->
      let deadline = Some (Unix.gettimeofday () +. 10.0) in
      (match Tls_transport.write tls data ~deadline with
       | Ok () -> true
       | Error _ -> false)

let send_frame (conn : conn) (opcode : int) (payload : string) : bool =
  if is_closed conn then false
  else if String.length payload > max_message_bytes then false
  else begin
    Mutex.lock conn.send_mutex;
    let ok =
      try
        if is_closed conn then false
        else
          let len = String.length payload in
          let header = Buffer.create (14 + len) in
          Buffer.add_char header (Char.chr (0x80 lor (opcode land 0x0f)));
          if len < 126 then
            Buffer.add_char header (Char.chr (0x80 lor len))
          else if len < 65536 then begin
            Buffer.add_char header (Char.chr (0x80 lor 126));
            Buffer.add_char header (Char.chr ((len lsr 8) land 0xff));
            Buffer.add_char header (Char.chr (len land 0xff))
          end else begin
            Buffer.add_char header (Char.chr (0x80 lor 127));
            for i = 7 downto 0 do
              Buffer.add_char header
                (Char.chr
                   (Int64.to_int
                      (Int64.logand
                         (Int64.shift_right_logical (Int64.of_int len) (i * 8))
                         0xffL)))
            done
          end;
          let mask = Bytes.create 4 in
          for i = 0 to 3 do
            Bytes.set mask i (Char.chr (Random.State.int conn.rand 256))
          done;
          Buffer.add_bytes header mask;
          for i = 0 to len - 1 do
            let m = Char.code (Bytes.get mask (i land 3)) in
            Buffer.add_char header
              (Char.chr (Char.code payload.[i] lxor m))
          done;
          transport_write_all conn (Buffer.contents header)
      with _ -> false
    in
    Mutex.unlock conn.send_mutex;
    ok
  end

let send_text (conn : conn) (text : string) : bool =
  send_frame conn 0x1 text

let send_binary (conn : conn) (data : string) : bool =
  send_frame conn 0x2 data

(** 发送 RFC 6455 Ping 帧；中继/服务端会回复 Pong，用于保持连接活跃。 *)
let send_ping ?(payload = "") (conn : conn) : bool =
  send_frame conn 0x9 payload

(* ── 帧读取 ── *)

let parse_frame (conn : conn) (deadline : float option) :
    ((bool * int * string), io_error) result =
  match ensure_bytes conn 2 deadline with
  | Error e -> Error e
  | Ok () ->
      let b1 = Char.code conn.read_buf.[0] in
      let b2 = Char.code conn.read_buf.[1] in
      let fin = b1 land 0x80 <> 0 in
      let rsv = b1 land 0x70 in
      let opcode = b1 land 0x0f in
      let masked = b2 land 0x80 <> 0 in
      let len7 = b2 land 0x7f in
      if rsv <> 0 then Error (Io_error "unsupported websocket extension bits")
      else if masked then Error (Io_error "server websocket frame must not be masked")
      else
        let header_len =
          if len7 < 126 then 2 else if len7 = 126 then 4 else 10
        in
        (match ensure_bytes conn header_len deadline with
         | Error e -> Error e
         | Ok () ->
             let payload_len =
               if len7 < 126 then len7
               else if len7 = 126 then
                 ((Char.code conn.read_buf.[2] lsl 8)
                  lor Char.code conn.read_buf.[3])
               else begin
                 let acc = ref 0L in
                 for i = 2 to 9 do
                   acc :=
                     Int64.logor (Int64.shift_left !acc 8)
                       (Int64.of_int (Char.code conn.read_buf.[i]))
                 done;
                 if !acc > Int64.of_int max_message_bytes then -1
                 else Int64.to_int !acc
               end
             in
             if payload_len < 0 || payload_len > max_message_bytes then
               Error (Io_error "websocket frame too large")
             else
               match ensure_bytes conn (header_len + payload_len) deadline with
               | Error e -> Error e
               | Ok () ->
                   let payload =
                     String.sub conn.read_buf header_len payload_len
                   in
                   drop_bytes conn (header_len + payload_len);
                   Ok (fin, opcode, payload))

(** 读取一条完整消息（文本或二进制）；支持分片和 Ping/Pong/Close。 *)
let recv_packet ?timeout (conn : conn) : packet_result =
  let deadline =
    match timeout with
    | None -> None
    | Some t -> Some (Unix.gettimeofday () +. t)
  in
  let rec loop () =
    if is_closed conn then P_closed
    else
      match parse_frame conn deadline with
      | Error Io_timeout -> P_timeout
      | Error Io_closed -> P_closed
      | Error (Io_error msg) -> P_error msg
      | Ok (fin, opcode, payload) ->
          (match opcode with
           | 0x9 ->
               ignore (send_frame conn 0xA payload);
               loop ()
           | 0xA -> loop ()
           | 0x8 ->
               ignore (send_frame conn 0x8 payload);
               P_closed
           | 0x1 | 0x2 ->
               (match conn.frag with
                | Some _ ->
                    P_error "new websocket message during fragmented message"
                | None ->
                    if fin then
                      Packet
                        (if opcode = 0x2 then Binary payload else Text payload)
                    else begin
                      let buf = Buffer.create (String.length payload + 256) in
                      Buffer.add_string buf payload;
                      conn.frag <- Some (opcode, buf);
                      loop ()
                    end)
           | 0x0 ->
               (match conn.frag with
                | None -> P_error "unexpected websocket continuation frame"
                | Some (frag_op, buf) ->
                    if Buffer.length buf + String.length payload > max_message_bytes
                    then begin
                      conn.frag <- None;
                      P_error "websocket message too large"
                    end else begin
                      Buffer.add_string buf payload;
                      if fin then begin
                        conn.frag <- None;
                        let s = Buffer.contents buf in
                        Packet (if frag_op = 0x2 then Binary s else Text s)
                      end else loop ()
                    end)
           | _ ->
               P_error
                 (Printf.sprintf "unsupported websocket opcode %d" opcode))
  in
  loop ()

(** 读取一条完整文本消息；兼容旧调用（二进制帧视为错误）。 *)
let recv_text ?timeout (conn : conn) : recv_result =
  match recv_packet ?timeout conn with
  | Packet (Text s) -> Message s
  | Packet (Binary _) -> Ws_error "unexpected binary websocket message"
  | P_timeout -> Timeout
  | P_closed -> Closed
  | P_error e -> Ws_error e

(* ── 握手与关闭 ── *)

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

let parse_http_headers (head : string) =
  let lines = String.split_on_char '\n' head in
  let lines = List.map (fun l ->
    let n = String.length l in
    if n > 0 && l.[n - 1] = '\r' then String.sub l 0 (n - 1) else l) lines
  in
  match lines with
  | status_line :: rest ->
      let headers =
        List.filter_map (fun line ->
          match String.index_opt line ':' with
          | None -> None
          | Some i ->
              let k =
                String.sub line 0 i |> String.trim |> String.lowercase_ascii
              in
              let v =
                String.sub line (i + 1) (String.length line - i - 1)
                |> String.trim
              in
              Some (k, v)) rest
      in
      (status_line, headers)
  | [] -> ("", [])

let connect ~(url : string) ?(timeout : float = 10.0) () :
    (conn, string) result =
  match parse_url url with
  | Error _ as e -> e
  | Ok u ->
      let connect_timeout = max 0.5 (min timeout 10.0) in
      let sock_res =
        match Network_proxy.get_config () with
        | None ->
            connect_socket ~host:u.pu_host ~port:u.pu_port
              ~timeout:connect_timeout
        | Some proxy ->
            Network_proxy.open_tunnel ~proxy ~host:u.pu_host
              ~port:u.pu_port ~timeout:connect_timeout
      in
      (match sock_res with
       | Error _ as e -> e
       | Ok sock ->
           let transport_res =
             if u.pu_secure then
               match
                 Tls_transport.connect ~sock ~host:u.pu_host ~timeout
               with
               | Ok tls -> Ok (Secure tls)
               | Error msg -> Error msg
             else Ok (Plain sock)
           in
           match transport_res with
           | Error msg ->
               (try Unix.shutdown sock Unix.SHUTDOWN_ALL with _ -> ());
               (try Unix.close sock with _ -> ());
               Error msg
           | Ok transport ->
           let conn = {
             sock;
             transport;
             closed = false;
             read_buf = "";
             frag = None;
             send_mutex = Mutex.create ();
             close_mutex = Mutex.create ();
             rand = Random.State.make_self_init ();
           } in
           let fail msg =
             (match transport with
              | Secure tls -> (try Tls_transport.close tls with _ -> ())
              | Plain _ -> ());
             (try Unix.shutdown sock Unix.SHUTDOWN_ALL with _ -> ());
             (try Unix.close sock with _ -> ());
             Error msg
           in
           try
             let key_bytes = Bytes.create 16 in
             for i = 0 to 15 do
               Bytes.set key_bytes i
                 (Char.chr (Random.State.int conn.rand 256))
             done;
             let key = base64_encode (Bytes.unsafe_to_string key_bytes) in
             let default_port = if u.pu_secure then 443 else 80 in
             let host_hdr =
               if u.pu_port = default_port then u.pu_host
               else Printf.sprintf "%s:%d" u.pu_host u.pu_port
             in
             let request =
               Printf.sprintf
                 "GET %s HTTP/1.1\r\nHost: %s\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: %s\r\nSec-WebSocket-Version: 13\r\nUser-Agent: LearningABook/1.2\r\n\r\n"
                 u.pu_path host_hdr key
             in
             if not (transport_write_all conn request) then
               fail "cannot send WebSocket handshake"
             else begin
               let deadline = Unix.gettimeofday () +. timeout in
               let rec read_head () =
                 match find_header_end conn.read_buf with
                 | Some idx -> Ok idx
                 | None ->
                     if String.length conn.read_buf > max_http_header_bytes then
                       Error "WebSocket handshake response too large"
                     else
                       match ensure_bytes conn (String.length conn.read_buf + 1)
                               (Some deadline) with
                       | Ok () -> read_head ()
                       | Error Io_timeout -> Error "WebSocket handshake timed out"
                       | Error Io_closed -> Error "connection closed during WebSocket handshake"
                       | Error (Io_error msg) -> Error msg
               in
               match read_head () with
               | Error msg -> fail msg
               | Ok head_len ->
                   let head = String.sub conn.read_buf 0 head_len in
                   drop_bytes conn head_len;
                   let status_line, headers = parse_http_headers head in
                   let status_ok =
                     match String.split_on_char ' ' (String.trim status_line) with
                     | _ :: code :: _ -> code = "101"
                     | _ -> false
                   in
                   let header k =
                     match List.assoc_opt k headers with
                     | Some v -> v
                     | None -> ""
                   in
                   let expected = websocket_accept_key key in
                   if not status_ok then
                     fail ("WebSocket handshake failed: " ^ String.trim status_line)
                   else if not (contains_ci (header "upgrade") "websocket") then
                     fail "WebSocket handshake failed: missing Upgrade header"
                   else if not (contains_ci (header "connection") "upgrade") then
                     fail "WebSocket handshake failed: missing Connection header"
                   else if String.trim (header "sec-websocket-accept") <> expected then
                     fail "WebSocket handshake failed: invalid Sec-WebSocket-Accept"
                   else Ok conn
             end
           with exn ->
             fail ("WebSocket handshake error: " ^ Printexc.to_string exn))

let close (conn : conn) : unit =
  Mutex.lock conn.close_mutex;
  let already = conn.closed in
  if not already then conn.closed <- true;
  Mutex.unlock conn.close_mutex;
  if not already then begin
    (match conn.transport with
     | Secure tls -> (try Tls_transport.close tls with _ -> ())
     | Plain _ -> ());
    (try Unix.shutdown conn.sock Unix.SHUTDOWN_ALL with _ -> ());
    (try Unix.close conn.sock with _ -> ())
  end
