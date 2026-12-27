(** 在非阻塞 Unix socket 上运行 ocaml-tls 引擎的 TLS 客户端流。
    使用显式 Unix.select 超时，不依赖 Lwt/Async，供 WebSocket wss:// 复用。 *)

type io_error =
  | Timeout
  | Closed
  | Failure of string

type t = {
  sock : Unix.file_descr;
  mutable state : Tls.Engine.state;
  mutable in_buf : string;      (* 已从 socket 读取、尚未交给 TLS 引擎的密文 *)
  mutable out_buf : string;     (* TLS 引擎产生、尚未写出的密文 *)
  mutable plain_buf : string;   (* 已解密、尚未交给上层的数据 *)
  mutable read_eof : bool;
  mutable closed : bool;
  mutable failure : string option;
  lock : Mutex.t;               (* 保护 state 和各缓冲区 *)
  write_lock : Mutex.t;         (* 串行化底层 socket 写操作 *)
}

let now () = Unix.gettimeofday ()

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
          | Some d ->
              if now () >= d then Wait_timeout else loop ()
      with
      | Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
      | Unix.Unix_error (err, _, _) ->
          Wait_error (Unix.error_message err)
      | exn -> Wait_error (Printexc.to_string exn)
  in
  loop ()

let is_closed (t : t) : bool = t.closed

let flush_out (t : t) (deadline : float option) : (unit, io_error) result =
  Mutex.lock t.write_lock;
  let rec loop () =
    if t.closed then Error Closed
    else
      let chunk =
        Mutex.lock t.lock;
        let s = t.out_buf in
        Mutex.unlock t.lock;
        s
      in
      if chunk = "" then Ok ()
      else
        match wait_fd t.sock ~readable:false ~writable:true deadline with
        | Wait_timeout -> Error Timeout
        | Wait_error msg ->
            Error (if t.closed then Closed else Failure msg)
        | Wait_ready ->
            let written =
              try
                Ok (Unix.write_substring t.sock chunk 0
                      (String.length chunk))
              with
              | Unix.Unix_error (Unix.EINTR, _, _) -> Ok (-1)
              | Unix.Unix_error
                  ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
                  Ok (-2)
              | Unix.Unix_error
                  ((Unix.ECONNRESET | Unix.EPIPE | Unix.ENOTCONN
                    | Unix.EBADF), _, _) ->
                  Error Closed
              | Unix.Unix_error (err, _, _) ->
                  Error (Failure (Unix.error_message err))
              | exn -> Error (Failure (Printexc.to_string exn))
            in
            (match written with
             | Error _ as e -> e
             | Ok (-1) -> loop ()
             | Ok (-2) ->
                 (try Unix.sleepf 0.002 with _ -> ());
                 loop ()
             | Ok 0 -> Error Closed
             | Ok n ->
                 Mutex.lock t.lock;
                 t.out_buf <-
                   String.sub t.out_buf n
                     (String.length t.out_buf - n);
                 Mutex.unlock t.lock;
                 loop ())
  in
  let res =
    try loop ()
    with exn -> Error (Failure (Printexc.to_string exn))
  in
  Mutex.unlock t.write_lock;
  res

(** 必须在持有 [t.lock] 时调用。 *)
let feed_in_locked (t : t) : (unit, io_error) result =
  if t.in_buf = "" then Ok ()
  else
    let buf = t.in_buf in
    t.in_buf <- "";
    match Tls.Engine.handle_tls t.state buf with
    | Error (failure, `Response resp) ->
        if resp <> "" then t.out_buf <- t.out_buf ^ resp;
        let msg = Tls.Engine.string_of_failure failure in
        t.failure <- Some msg;
        Error (Failure msg)
    | Ok (state, eof, `Response resp, `Data data) ->
        t.state <- state;
        (match resp with
         | Some r when r <> "" -> t.out_buf <- t.out_buf ^ r
         | _ -> ());
        (match data with
         | Some d when d <> "" -> t.plain_buf <- t.plain_buf ^ d
         | _ -> ());
        (match eof with
         | Some `Eof -> t.read_eof <- true
         | None -> ());
        Ok ()

let feed_in (t : t) : (unit, io_error) result =
  Mutex.lock t.lock;
  let res =
    if t.closed then Error Closed
    else
      match t.failure with
      | Some msg -> Error (Failure msg)
      | None -> feed_in_locked t
  in
  Mutex.unlock t.lock;
  res

let rec read_some (t : t) ~(deadline : float option) :
    (string, io_error) result =
  if t.closed then Error Closed
  else
    let failure, plain =
      Mutex.lock t.lock;
      let p = t.plain_buf in
      if p <> "" then t.plain_buf <- "";
      let f = t.failure in
      Mutex.unlock t.lock;
      (f, p)
    in
    match failure with
    | Some msg -> Error (Failure msg)
    | None when plain <> "" -> Ok plain
    | None ->
        (match flush_out t deadline with
         | Error _ as e -> e
         | Ok () ->
             let has_in =
               Mutex.lock t.lock;
               let b = t.in_buf in
               Mutex.unlock t.lock;
               b <> ""
             in
             if has_in then
               (match feed_in t with
                | Error _ as e -> e
                | Ok () -> read_some t ~deadline)
             else
               let closed, eof, failure =
                 Mutex.lock t.lock;
                 let x = (t.closed, t.read_eof, t.failure) in
                 Mutex.unlock t.lock;
                 x
               in
               if closed then Error Closed
               else
                 match failure with
                 | Some msg -> Error (Failure msg)
                 | None when eof -> Error Closed
                 | None ->
                     (match wait_fd t.sock ~readable:true ~writable:false
                              deadline with
                      | Wait_timeout -> Error Timeout
                      | Wait_error msg ->
                          Error (if t.closed then Closed else Failure msg)
                      | Wait_ready ->
                          let tmp = Bytes.create 65536 in
                          let got =
                            try
                              Ok (Unix.recv t.sock tmp 0 65536 [])
                            with
                            | Unix.Unix_error (Unix.EINTR, _, _) -> Ok (-1)
                            | Unix.Unix_error
                                ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
                                Ok (-2)
                            | Unix.Unix_error
                                ((Unix.ECONNRESET | Unix.ENOTCONN
                                  | Unix.EBADF), _, _) ->
                                Error Closed
                            | Unix.Unix_error (err, _, _) ->
                                Error (Failure (Unix.error_message err))
                            | exn ->
                                Error (Failure (Printexc.to_string exn))
                          in
                          (match got with
                           | Error _ as e -> e
                           | Ok (-1) -> read_some t ~deadline
                           | Ok (-2) ->
                               (try Unix.sleepf 0.002 with _ -> ());
                               read_some t ~deadline
                           | Ok 0 -> Error Closed
                           | Ok n ->
                               let chunk = Bytes.sub_string tmp 0 n in
                               Mutex.lock t.lock;
                               t.in_buf <- t.in_buf ^ chunk;
                               Mutex.unlock t.lock;
                               read_some t ~deadline)))

let write (t : t) (data : string) ~(deadline : float option) :
    (unit, string) result =
  if t.closed then Error "TLS connection is closed"
  else
    let encrypted =
      Mutex.lock t.lock;
      let r =
        if t.closed then Error "TLS connection is closed"
        else
          match t.failure with
          | Some msg -> Error msg
          | None ->
              (match Tls.Engine.send_application_data t.state [data] with
               | None -> Error "TLS handshake is not complete"
               | Some (state, out) ->
                   t.state <- state;
                   if out <> "" then t.out_buf <- t.out_buf ^ out;
                   Ok ())
      in
      Mutex.unlock t.lock;
      r
    in
    match encrypted with
    | Error _ as e -> e
    | Ok () ->
        (match flush_out t deadline with
         | Ok () -> Ok ()
         | Error Timeout -> Error "TLS write timed out"
         | Error Closed -> Error "TLS connection closed"
         | Error (Failure msg) -> Error msg)

let connect ~(sock : Unix.file_descr) ~(host : string) ~(timeout : float) :
    (t, string) result =
  try
    Tls_support.ensure_rng ();
    match Tls_support.system_authenticator () with
    | Error msg -> Error ("TLS trust store unavailable: " ^ msg)
    | Ok authenticator ->
        (match Tls_support.config_for_host ~host ~authenticator with
         | Error msg -> Error ("TLS configuration failed: " ^ msg)
         | Ok config ->
             (try Unix.set_nonblock sock with _ -> ());
             let state, init = Tls.Engine.client config in
             let t = {
               sock;
               state;
               in_buf = "";
               out_buf = init;
               plain_buf = "";
               read_eof = false;
               closed = false;
               failure = None;
               lock = Mutex.create ();
               write_lock = Mutex.create ();
             } in
             let deadline = Some (now () +. max 0.5 timeout) in
             let rec handshake () =
               match flush_out t deadline with
               | Error Timeout -> Error "TLS handshake timed out"
               | Error Closed -> Error "TLS connection closed during handshake"
               | Error (Failure msg) -> Error ("TLS handshake failed: " ^ msg)
               | Ok () ->
                   if not (Tls.Engine.handshake_in_progress t.state) then
                     Ok t
                   else
                     let has_in =
                       Mutex.lock t.lock;
                       let b = t.in_buf in
                       Mutex.unlock t.lock;
                       b <> ""
                     in
                     if has_in then
                       match feed_in t with
                       | Error Timeout -> Error "TLS handshake timed out"
                       | Error Closed -> Error "TLS connection closed during handshake"
                       | Error (Failure msg) -> Error ("TLS handshake failed: " ^ msg)
                       | Ok () -> handshake ()
                     else
                       match wait_fd t.sock ~readable:true ~writable:false
                                deadline with
                       | Wait_timeout -> Error "TLS handshake timed out"
                       | Wait_error msg -> Error ("TLS handshake failed: " ^ msg)
                       | Wait_ready ->
                           let tmp = Bytes.create 65536 in
                           let got =
                             try
                               Ok (Unix.recv t.sock tmp 0 65536 [])
                             with
                             | Unix.Unix_error (Unix.EINTR, _, _) -> Ok (-1)
                             | Unix.Unix_error
                                 ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
                                 Ok (-2)
                             | Unix.Unix_error
                                 ((Unix.ECONNRESET | Unix.ENOTCONN
                                   | Unix.EBADF), _, _) ->
                                 Error Closed
                             | Unix.Unix_error (err, _, _) ->
                                 Error (Failure (Unix.error_message err))
                             | exn ->
                                 Error (Failure (Printexc.to_string exn))
                           in
                           (match got with
                            | Error _ -> Error "TLS handshake failed: read error"
                            | Ok (-1) -> handshake ()
                            | Ok (-2) ->
                                (try Unix.sleepf 0.002 with _ -> ());
                                handshake ()
                            | Ok 0 ->
                                Error "TLS connection closed during handshake"
                            | Ok n ->
                                let chunk = Bytes.sub_string tmp 0 n in
                                Mutex.lock t.lock;
                                t.in_buf <- t.in_buf ^ chunk;
                                Mutex.unlock t.lock;
                                handshake ())
             in
             let res =
               try handshake ()
               with exn ->
                 Error ("TLS handshake error: " ^ Printexc.to_string exn)
             in
             (match res with
              | Ok _ -> res
              | Error msg ->
                  (try Unix.clear_nonblock sock with _ -> ());
                  Error msg))
  with exn -> Error ("TLS connect error: " ^ Printexc.to_string exn)

let close (t : t) : unit =
  Mutex.lock t.lock;
  let already = t.closed in
  if not already then begin
    t.closed <- true;
    (try
       if not (Tls.Engine.handshake_in_progress t.state) then begin
         let state, out = Tls.Engine.send_close_notify t.state in
         t.state <- state;
         if out <> "" then t.out_buf <- t.out_buf ^ out
       end
     with _ -> ())
  end;
  let pending = if already then "" else t.out_buf in
  Mutex.unlock t.lock;
  if pending <> "" then
    (try
       ignore (Unix.write_substring t.sock pending 0
                 (min (String.length pending) 512))
     with _ -> ())
