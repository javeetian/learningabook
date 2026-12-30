(** 课堂会话层：教师 TCP 服务端 / 学生客户端、房间状态、讨论、随堂测验收集。
    不直接依赖 Bogue；UI 通过 [snapshot] / [version] 轮询状态。 *)

open Classroom_protocol

type role = Teacher | Student

type status =
  | Disconnected
  | Connecting
  | Connected
  | Reconnecting
  | Failed of string

type submission = {
  sub_student_id : string;
  sub_student_name : string;
  sub_answers : answer option list;
  sub_score : int;
  sub_total : int;
}

type conn_kind =
  | Tcp_conn of {
      tcp_sock : Unix.file_descr;
      tcp_ic : in_channel;
      tcp_oc : out_channel;
    }
  | Relay_student of { relay_id : string }  (* 教师端：中继连接对应的虚拟学生连接 *)
  | Relay_client of Ws_client.conn          (* 学生端：到中继的 WebSocket 连接 *)

type conn = {
  mutable cn_id : string;
  mutable cn_name : string;
  mutable cn_known : bool;
  mutable cn_closed : bool;
  mutable cn_audio_token : string;       (* LAN 模式：教师分配给学生的 UDP token *)
  mutable cn_audio_addr : Unix.sockaddr option;
  mutable cn_audio_codecs : string list; (* 学生声明的音频编解码能力 *)
  mutable cn_audio_pubkey : string;      (* 学生 X25519 公钥 base64 *)
  cn_kind : conn_kind;
}

type transport = Lan_tcp | Relay_ws

type stats_record = {
  st_quiz_id : string;
  st_total_students : int;
  st_submissions : int;
  st_average : float;
  st_per_question : question_stat list;
}

type snapshot = {
  snap_role : role;
  snap_id : string;
  snap_name : string;
  snap_room : string;
  snap_host : string;
  snap_port : int;
  snap_transport : transport;
  snap_relay_url : string;
  snap_status : status;
  snap_error : string option;
  snap_members : member list;
  snap_teacher : string;
  snap_book : book_info;
  snap_page : int;
  snap_total_pages : int;
  snap_locked : bool;
  snap_follow : bool;
  snap_highlights : highlight list;
  snap_chat : chat_message list;
  snap_hands : hand list;
  snap_poll : poll option;
  snap_poll_voted : bool;
  snap_poll_my_vote : int list;
  snap_poll_stats : poll_stat option;
  snap_poll_ended : bool;
  snap_quiz : quiz option;
  snap_quiz_submitted : bool;
  snap_quiz_result : (bool list * int) option;
  snap_quiz_stats : stats_record option;
  snap_quiz_ended : bool;
  snap_audio : audio_state;
  snap_audio_available : bool;
  snap_audio_key_ready : bool;
  snap_audio_transport : string;
  snap_version : int;
}

type t = {
  role : role;
  my_name : string;
  my_id : string;
  mutable room_code : string;
  mutable host : string;
  mutable port : int;
  mutable transport : transport;
  mutable relay_url : string;
  mutable relay_ws : Ws_client.conn option;
  mutable status : status;
  mutable error : string option;
  mutable members : member list;
  mutable teacher_name : string;
  mutable book : book_info;
  mutable teacher_page : int;
  mutable teacher_total_pages : int;
  mutable locked : bool;
  mutable follow : bool;
  mutable remote_highlights : highlight list;
  mutable chat : chat_message list;
  mutable hands : hand list;
  mutable poll : poll option;
  mutable poll_votes : (string * int list) list;  (* 教师端：学生 id -> 选择 *)
  mutable poll_stats : poll_stat option;
  mutable poll_ended : bool;
  mutable poll_voted : bool;      (* 学生端：本次投票是否已提交 *)
  mutable poll_my_vote : int list option;
  mutable quiz : quiz option;
  mutable quiz_submitted : bool;
  mutable quiz_answers : answer option list;
  mutable quiz_result : (bool list * int) option;
  mutable quiz_stats : stats_record option;
  mutable quiz_ended : bool;
  mutable submissions : submission list;
  (* 实时语音控制状态与 UDP 传输 *)
  mutable audio_enabled : bool;
  mutable audio_teacher_muted : bool;
  mutable audio_all_muted : bool;
  mutable audio_allowed_student_id : string;
  mutable audio_allowed_student_name : string;
  mutable audio_muted_ids : string list;
  mutable audio_udp_port : int;
  mutable audio_udp_host : string;
  mutable audio_token : string;
  mutable audio_dest : Unix.sockaddr option;
  mutable audio_sock : Unix.file_descr option;
  mutable audio_seq : int;
  audio_in : Classroom_audio.frame Queue.t;
  mutable audio_hello_sent : bool;
  mutable audio_codec : string;
  mutable audio_encrypted : bool;
  mutable audio_priv_key : string;
  mutable audio_pub_key : string;
  mutable audio_room_key : string option;
  mutable audio_teacher_pubkey : string;
  mutable audio_udp_confirmed : bool;
  mutable audio_last_udp_ms : float;
  mutable audio_pending_key : (string * string * string) option;
  mutable version : int;
  mutable stop : bool;
  mutable server_sock : Unix.file_descr option;
  mutable student_conn : conn option;
  mutable teacher_clients : conn list;
  lock : Mutex.t;
  write_lock : Mutex.t;
  poll_lock : Mutex.t;  (* 串行化投票状态更新与统计广播，避免并发投票导致客户端收到旧统计 *)
  id_counter : int ref;
}

let max_line_bytes = 1024 * 1024
let max_chat_messages = 100
let max_students = 100

let with_lock t f =
  Mutex.lock t.lock;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.lock) (fun () -> f ())

let with_poll_lock t f =
  Mutex.lock t.poll_lock;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.poll_lock) (fun () -> f ())

let bump_locked t = t.version <- t.version + 1

let next_id t =
  incr t.id_counter;
  Printf.sprintf "%s-%d" t.my_id !(t.id_counter)

let status_to_string = function
  | Disconnected -> "disconnected"
  | Connecting -> "connecting"
  | Connected -> "connected"
  | Reconnecting -> "reconnecting"
  | Failed _ -> "failed"

let audio_state_locked (t : t) : audio_state =
  let speaking =
    if not t.audio_enabled then ""
    else if not t.audio_teacher_muted then t.teacher_name
    else if t.audio_allowed_student_id <> ""
            && not t.audio_all_muted
            && not (List.mem t.audio_allowed_student_id t.audio_muted_ids)
    then t.audio_allowed_student_name
    else ""
  in
  {
    ause_enabled = t.audio_enabled;
    ause_teacher_muted = t.audio_teacher_muted;
    ause_all_muted = t.audio_all_muted;
    ause_allowed_student_id = t.audio_allowed_student_id;
    ause_allowed_student_name = t.audio_allowed_student_name;
    ause_speaking = speaking;
    ause_codec = t.audio_codec;
    ause_udp_port = t.audio_udp_port;
    ause_muted_ids = t.audio_muted_ids;
    ause_encrypted = t.audio_encrypted;
    ause_pubkey = t.audio_teacher_pubkey;
  }

let audio_available_locked (t : t) : bool =
  t.audio_token <> ""
  && (t.transport = Relay_ws
      || (t.audio_udp_port > 0 && t.audio_sock <> None))

let audio_transport_locked (t : t) : string =
  if not (audio_available_locked t) then ""
  else if t.transport = Lan_tcp then "udp"
  else if t.audio_udp_port > 0 && t.audio_udp_confirmed
          && (Unix.gettimeofday () *. 1000.0 -. t.audio_last_udp_ms < 12000.0)
  then "udp"
  else "wss"

let audio_key_ready_locked (t : t) : bool =
  (not t.audio_encrypted) || t.audio_room_key <> None

let snapshot (t : t) : snapshot =
  with_lock t (fun () ->
    {
      snap_role = t.role;
      snap_id = t.my_id;
      snap_name = t.my_name;
      snap_room = t.room_code;
      snap_host = t.host;
      snap_port = t.port;
      snap_transport = t.transport;
      snap_relay_url = t.relay_url;
      snap_status = t.status;
      snap_error = t.error;
      snap_members = t.members;
      snap_teacher = t.teacher_name;
      snap_book = t.book;
      snap_page = t.teacher_page;
      snap_total_pages = t.teacher_total_pages;
      snap_locked = t.locked;
      snap_follow = t.follow;
      snap_highlights = t.remote_highlights;
      snap_chat = t.chat;
      snap_hands = t.hands;
      snap_poll = t.poll;
      snap_poll_voted = t.poll_voted;
      snap_poll_my_vote =
        (match t.poll_my_vote with Some xs -> xs | None -> []);
      snap_poll_stats = t.poll_stats;
      snap_poll_ended = t.poll_ended;
      snap_quiz = t.quiz;
      snap_quiz_submitted = t.quiz_submitted;
      snap_quiz_result = t.quiz_result;
      snap_quiz_stats = t.quiz_stats;
      snap_quiz_ended = t.quiz_ended;
      snap_audio = audio_state_locked t;
      snap_audio_available = audio_available_locked t;
      snap_audio_key_ready = audio_key_ready_locked t;
      snap_audio_transport = audio_transport_locked t;
      snap_version = t.version;
    })

let version (t : t) : int = with_lock t (fun () -> t.version)
let role (t : t) = t.role
let is_connected (t : t) =
  with_lock t (fun () -> match t.status with Connected -> true | _ -> false)

(* ── 连接读写 ── *)

let send_json_conn (t : t) (conn : conn) (json : Yojson.Basic.t) : bool =
  if conn.cn_closed then false
  else begin
    match conn.cn_kind with
    | Tcp_conn { tcp_oc; _ } ->
        Mutex.lock t.write_lock;
        let ok =
          try
            if conn.cn_closed then false
            else begin
              output_string tcp_oc (Yojson.Basic.to_string json);
              output_char tcp_oc '\n';
              flush tcp_oc;
              true
            end
          with _ -> false
        in
        Mutex.unlock t.write_lock;
        ok
    | Relay_client ws ->
        Mutex.lock t.write_lock;
        let ok =
          try
            if conn.cn_closed then false
            else Ws_client.send_text ws (Yojson.Basic.to_string json)
          with _ -> false
        in
        Mutex.unlock t.write_lock;
        ok
    | Relay_student { relay_id } ->
        let ws_opt = with_lock t (fun () -> t.relay_ws) in
        (match ws_opt with
         | None -> false
         | Some ws ->
             let envelope =
               `Assoc [
                 ("type", `String "relay_to");
                 ("to", `String relay_id);
                 ("payload", json);
               ]
             in
             Mutex.lock t.write_lock;
             let ok =
               try
                 Ws_client.send_text ws
                   (Yojson.Basic.to_string envelope)
               with _ -> false
             in
             Mutex.unlock t.write_lock;
             ok)
  end

let close_conn (conn : conn) : unit =
  if not conn.cn_closed then begin
    conn.cn_closed <- true;
    match conn.cn_kind with
    | Tcp_conn { tcp_sock; tcp_ic; tcp_oc } ->
        (try Unix.shutdown tcp_sock Unix.SHUTDOWN_ALL with _ -> ());
        (try close_in_noerr tcp_ic with _ -> ());
        (try close_out_noerr tcp_oc with _ -> ())
    | Relay_student _ -> ()
    | Relay_client ws ->
        (try Ws_client.close ws with _ -> ())
  end

(* ── 实时语音 UDP 传输 ── *)

let audio_now_ms () : int = int_of_float (Unix.gettimeofday () *. 1000.0)

let resolve_udp_dest (host : string) (port : int) : Unix.sockaddr option =
  if String.trim host = "" || port <= 0 || port > 65535 then None
  else
    try
      match
        Unix.getaddrinfo host (string_of_int port)
          [Unix.AI_SOCKTYPE Unix.SOCK_DGRAM; Unix.AI_FAMILY Unix.PF_INET]
      with
      | [] -> None
      | ai :: _ ->
          (match ai.Unix.ai_addr with
           | Unix.ADDR_INET _ as a -> Some a
           | _ -> None)
    with _ -> None

let create_udp_client_socket () : Unix.file_descr option =
  try
    let s = Unix.socket Unix.PF_INET Unix.SOCK_DGRAM 0 in
    (try Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_any, 0)) with _ -> ());
    Some s
  with _ -> None

let enqueue_audio_frame (t : t) (fr : Classroom_audio.frame) : unit =
  with_lock t (fun () ->
    Queue.push fr t.audio_in;
    while Queue.length t.audio_in > 200 do
      ignore (Queue.pop t.audio_in)
    done)

let audio_frame_audible_locked (t : t) (fr : Classroom_audio.frame) : bool =
  t.audio_enabled &&
  if fr.Classroom_audio.af_speaker = "teacher" then
    not t.audio_teacher_muted
  else
    fr.Classroom_audio.af_speaker = t.audio_allowed_student_id
    && not t.audio_all_muted
    && not (List.mem fr.Classroom_audio.af_speaker t.audio_muted_ids)

let poll_audio_frames (t : t) : Classroom_audio.frame list =
  with_lock t (fun () ->
    let acc = ref [] in
    while not (Queue.is_empty t.audio_in) do
      acc := Queue.pop t.audio_in :: !acc
    done;
    List.rev !acc)

let decrypt_audio_frame (t : t) (fr : Classroom_audio.frame) :
    Classroom_audio.frame option =
  let key_opt, expect_enc =
    with_lock t (fun () -> (t.audio_room_key, t.audio_encrypted))
  in
  let is_enc =
    fr.Classroom_audio.af_flags land Classroom_audio.flag_encrypted <> 0
  in
  if expect_enc then begin
    if not is_enc then None
    else
      match key_opt with
      | None -> None
      | Some key ->
          let nonce =
            Classroom_crypto.audio_nonce
              ~speaker:fr.Classroom_audio.af_speaker
              ~seq:fr.Classroom_audio.af_seq
          in
          let adata = Classroom_audio.frame_aad fr in
          (match
             Classroom_crypto.aead_decrypt ~key ~nonce ~adata
               fr.Classroom_audio.af_payload
           with
           | Some plain ->
               Some {
                 fr with
                 Classroom_audio.af_payload = plain;
                 af_flags =
                   fr.Classroom_audio.af_flags
                   land (lnot Classroom_audio.flag_encrypted);
               }
           | None -> None)
  end else if is_enc then None
  else Some fr

let process_incoming_audio_frame (t : t) (fr : Classroom_audio.frame) : unit =
  if fr.Classroom_audio.af_flags land Classroom_audio.flag_hello <> 0 then ()
  else
    match decrypt_audio_frame t fr with
    | None -> ()
    | Some plain ->
        let accept =
          with_lock t (fun () ->
            t.status = Connected && audio_frame_audible_locked t plain)
        in
        if accept then enqueue_audio_frame t plain

let handle_relay_ws_audio (t : t) (data : string) : unit =
  match Classroom_audio.decode_frame data with
  | None -> ()
  | Some fr ->
      if fr.Classroom_audio.af_flags land Classroom_audio.flag_hello <> 0 then ()
      else process_incoming_audio_frame t fr

let send_audio_hello_now (t : t) : unit =
  let plan =
    with_lock t (fun () ->
      match t.audio_sock, t.audio_dest with
      | Some sock, Some addr
        when not (t.transport = Lan_tcp && t.role = Teacher)
             && t.audio_udp_port > 0 && t.audio_token <> "" ->
          let frame : Classroom_audio.frame = {
            af_codec = Classroom_audio.codec_pcmu;
            af_flags = Classroom_audio.flag_hello;
            af_seq = t.audio_seq;
            af_ts_ms = audio_now_ms () land 0xFFFFFFFF;
            af_token = t.audio_token;
            af_speaker = t.my_id;
            af_payload = "";
          } in
          (match Classroom_audio.encode_frame frame with
           | Some raw -> Some (sock, raw, addr)
           | None -> None)
      | _ -> None)
  in
  match plan with
  | None -> ()
  | Some (sock, raw, addr) ->
      (try
         ignore
           (Unix.sendto_substring sock raw 0 (String.length raw) [] addr)
       with _ -> ())

let relay_ws_for_send_locked (t : t) : Ws_client.conn option =
  match t.relay_ws with
  | Some ws -> Some ws
  | None ->
      (match t.student_conn with
       | Some { cn_kind = Relay_client ws; _ } -> Some ws
       | _ -> None)

let send_binary_on_ws (t : t) (ws : Ws_client.conn) (raw : string) : bool =
  Mutex.lock t.write_lock;
  let ok =
    try Ws_client.send_binary ws raw with _ -> false
  in
  Mutex.unlock t.write_lock;
  ok

(** 采集线程送来的已编码 20ms 音频帧（PCMU 或 Opus）：按发言权限/加密状态封装，
    优先 UDP，未确认或公网 UDP 不可用时回退 WSS 二进制帧。 *)
let send_audio_packet (t : t) ~(codec_id : int) (payload : string) : bool =
  if String.length payload = 0 || String.length payload > 900 then false
  else
    let plan =
      with_lock t (fun () ->
        if t.status <> Connected || not (audio_available_locked t) then None
        else if not t.audio_enabled then None
        else
          let allowed =
            match t.role with
            | Teacher -> not t.audio_teacher_muted
            | Student ->
                t.audio_allowed_student_id = t.my_id
                && not t.audio_all_muted
                && not (List.mem t.my_id t.audio_muted_ids)
          in
          if not allowed then None
          else
            let seq = t.audio_seq in
            let ts_ms = audio_now_ms () land 0xFFFFFFFF in
            let frame0 : Classroom_audio.frame = {
              af_codec = codec_id;
              af_flags = 0;
              af_seq = seq;
              af_ts_ms = ts_ms;
              af_token = t.audio_token;
              af_speaker = t.my_id;
              af_payload = payload;
            } in
            let frame_opt =
              if t.audio_encrypted then begin
                match t.audio_room_key with
                | None -> None
                | Some key ->
                    let frame_enc =
                      { frame0 with
                        Classroom_audio.af_flags =
                          Classroom_audio.flag_encrypted }
                    in
                    let nonce =
                      Classroom_crypto.audio_nonce ~speaker:t.my_id ~seq
                    in
                    let adata = Classroom_audio.frame_aad frame_enc in
                    (match
                       Classroom_crypto.aead_encrypt ~key ~nonce ~adata payload
                     with
                     | None -> None
                     | Some ciphertext ->
                         Some {
                           frame_enc with
                           Classroom_audio.af_payload = ciphertext;
                         })
              end else Some frame0
            in
            match frame_opt with
            | None -> None
            | Some frame ->
                (match Classroom_audio.encode_frame frame with
                 | None -> None
                 | Some raw ->
                     t.audio_seq <- seq + 1;
                     if t.transport = Lan_tcp && t.role = Teacher then
                       (match t.audio_sock with
                        | None -> None
                        | Some sock ->
                            let targets =
                              List.filter_map (fun c ->
                                if c.cn_closed || not c.cn_known then None
                                else c.cn_audio_addr) t.teacher_clients
                            in
                            Some
                              (`Targets
                                 (sock, Classroom_audio.strip_token raw,
                                  targets)))
                     else if t.transport = Lan_tcp then
                       (match t.audio_sock, t.audio_dest with
                        | Some sock, Some addr ->
                            Some (`Single (sock, raw, addr))
                        | _ -> None)
                     else begin
                       let now_ms = Unix.gettimeofday () *. 1000.0 in
                       let udp_ok =
                         t.audio_udp_port > 0 && t.audio_udp_confirmed
                         && t.audio_last_udp_ms > 0.0
                         && now_ms -. t.audio_last_udp_ms < 12000.0
                       in
                       let use_udp () =
                         match t.audio_sock, t.audio_dest with
                         | Some sock, Some addr ->
                             Some (`Single (sock, raw, addr))
                         | _ -> None
                       in
                       if udp_ok then
                         (match use_udp () with
                          | Some p -> Some p
                          | None ->
                              (match relay_ws_for_send_locked t with
                               | Some ws -> Some (`Wss (ws, raw))
                               | None -> None))
                       else
                         (match relay_ws_for_send_locked t with
                          | Some ws -> Some (`Wss (ws, raw))
                          | None -> use_udp ())
                     end))
    in
    match plan with
    | None -> false
    | Some (`Targets (sock, raw, targets)) ->
        List.iter (fun addr ->
          try
            ignore
              (Unix.sendto_substring sock raw 0 (String.length raw) [] addr)
          with _ -> ()) targets;
        true
    | Some (`Single (sock, raw, addr)) ->
        (try
           ignore
             (Unix.sendto_substring sock raw 0 (String.length raw) [] addr);
           true
         with _ ->
           if t.transport = Relay_ws then
             match with_lock t (fun () -> relay_ws_for_send_locked t) with
             | Some ws -> send_binary_on_ws t ws raw
             | None -> false
           else false)
    | Some (`Wss (ws, raw)) -> send_binary_on_ws t ws raw

let send_audio_frame (t : t) (payload : string) : bool =
  send_audio_packet t ~codec_id:Classroom_audio.codec_pcmu payload

let handle_incoming_audio_datagram (t : t) (peer : Unix.sockaddr)
    (data : string) : unit =
  let expected = with_lock t (fun () -> t.audio_dest) in
  let peer_ok =
    match expected with Some addr -> addr = peer | None -> false
  in
  if peer_ok then
    match Classroom_audio.decode_frame data with
    | None -> ()
    | Some fr ->
        let now_ms = Unix.gettimeofday () *. 1000.0 in
        if fr.Classroom_audio.af_flags land Classroom_audio.flag_hello <> 0 then begin
          with_lock t (fun () ->
            if fr.Classroom_audio.af_token = t.audio_token
               && fr.Classroom_audio.af_speaker = t.my_id
            then begin
              let became = not t.audio_udp_confirmed in
              t.audio_udp_confirmed <- true;
              t.audio_last_udp_ms <- now_ms;
              (* 周期 hello 回显只刷新时间，不递增版本，避免界面反复重建输入框 *)
              if became then bump_locked t
            end)
        end else begin
          with_lock t (fun () ->
            if t.audio_udp_port > 0 then begin
              let became = not t.audio_udp_confirmed in
              t.audio_udp_confirmed <- true;
              t.audio_last_udp_ms <- now_ms;
              if became then bump_locked t
            end);
          process_incoming_audio_frame t fr
        end

let audio_udp_client_loop (t : t) : unit =
  let buf = Bytes.create 4096 in
  let last_hello = ref 0.0 in
  let last_token = ref "" in
  while not (with_lock t (fun () -> t.stop)) do
    let sock_opt = with_lock t (fun () -> t.audio_sock) in
    match sock_opt with
    | None -> (try Unix.sleepf 0.1 with _ -> ())
    | Some sock ->
        let now = Unix.gettimeofday () in
        let has_dest, token =
          with_lock t (fun () ->
            (t.audio_udp_port > 0 && t.audio_token <> ""
             && t.audio_dest <> None,
             t.audio_token))
        in
        if has_dest && (token <> !last_token || now -. !last_hello >= 3.0)
        then begin
          last_token := token;
          last_hello := now;
          send_audio_hello_now t
        end;
        let readable =
          try
            let r, _, _ = Unix.select [sock] [] [] 0.15 in
            r <> []
          with _ -> false
        in
        if readable then begin
          try
            let n, peer = Unix.recvfrom sock buf 0 (Bytes.length buf) [] in
            if n > 0 then
              handle_incoming_audio_datagram t peer
                (Bytes.sub_string buf 0 n)
          with _ -> ()
        end
  done

let handle_teacher_lan_audio_packet (t : t) (sock : Unix.file_descr)
    (peer : Unix.sockaddr) (data : string) : unit =
  match Classroom_audio.decode_frame data with
  | None -> ()
  | Some fr ->
      let hello =
        fr.Classroom_audio.af_flags land Classroom_audio.flag_hello <> 0
      in
      if hello && fr.Classroom_audio.af_payload <> "" then ()
      else
        let sender_ok, targets =
          with_lock t (fun () ->
            match
              List.find_opt (fun c ->
                c.cn_known && not c.cn_closed
                && c.cn_audio_token <> ""
                && c.cn_audio_token = fr.Classroom_audio.af_token
                && c.cn_id = fr.Classroom_audio.af_speaker) t.teacher_clients
            with
            | None -> (false, [])
            | Some sender ->
                sender.cn_audio_addr <- Some peer;
                if hello then (true, [])
                else
                  let targets =
                    List.filter_map (fun c ->
                      if c == sender || c.cn_closed || not c.cn_known then None
                      else c.cn_audio_addr) t.teacher_clients
                  in
                  (true, targets))
        in
        if sender_ok then begin
          if hello then
            (try
               ignore
                 (Unix.sendto_substring sock data 0 (String.length data) []
                    peer)
             with _ -> ())
          else begin
            let forwarded = Classroom_audio.strip_token data in
            List.iter (fun addr ->
              try
                ignore
                  (Unix.sendto_substring sock forwarded 0
                     (String.length forwarded) [] addr)
              with _ -> ()) targets;
            process_incoming_audio_frame t fr
          end
        end

let teacher_lan_audio_loop (t : t) (sock : Unix.file_descr) : unit =
  let buf = Bytes.create 4096 in
  while not (with_lock t (fun () -> t.stop)) do
    let readable =
      try
        let r, _, _ = Unix.select [sock] [] [] 0.2 in
        r <> []
      with _ -> false
    in
    if readable then begin
      try
        let n, peer = Unix.recvfrom sock buf 0 (Bytes.length buf) [] in
        if n > 0 then
          handle_teacher_lan_audio_packet t sock peer
            (Bytes.sub_string buf 0 n)
      with _ -> ()
    end
  done

let make_audio_identity () : string * string =
  match Classroom_crypto.x25519_gen_key () with
  | Some (priv, pub) -> (priv, pub)
  | None -> ("", "")

let read_line_limited (ic : in_channel) (max_len : int) :
    (string option, string) result =
  let buf = Buffer.create 128 in
  let rec loop () =
    match input_char ic with
    | '\n' ->
        let s = Buffer.contents buf in
        let n = String.length s in
        let s = if n > 0 && s.[n - 1] = '\r' then String.sub s 0 (n - 1) else s in
        if String.length s > max_len then Error "message too large"
        else Ok (Some s)
    | '\r' -> loop ()
    | c ->
        if Buffer.length buf >= max_len then Error "message too large"
        else begin Buffer.add_char buf c; loop () end
    | exception End_of_file ->
        if Buffer.length buf > 0 then Ok (Some (Buffer.contents buf))
        else Ok None
    | exception exn -> Error (Printexc.to_string exn)
  in
  loop ()

let broadcast_list (t : t) (conns : conn list) (msg : message) : unit =
  let json = message_to_json msg in
  List.iter (fun conn -> ignore (send_json_conn t conn json)) conns

let teacher_conns (t : t) : conn list =
  with_lock t (fun () -> t.teacher_clients)

let broadcast_teacher (t : t) (msg : message) : unit =
  broadcast_list t (teacher_conns t) msg

let send_to_student (t : t) (msg : message) : bool =
  let conn = with_lock t (fun () -> t.student_conn) in
  match conn with
  | Some c when not c.cn_closed ->
      send_json_conn t c (message_to_json msg)
  | _ -> false

(* ── 教师服务端 ── *)

let member_of_conn (conn : conn) (book : book_info) : member =
  {
    m_id = conn.cn_id;
    m_name = conn.cn_name;
    m_role = "student";
    m_book_hash = book.bi_hash;
    m_book_title = book.bi_title;
  }

let make_welcome_locked (t : t) (conn : conn) : message =
  let lan = t.transport = Lan_tcp in
  Welcome {
    w_teacher = t.teacher_name;
    w_room = t.room_code;
    w_page = t.teacher_page;
    w_total_pages = t.teacher_total_pages;
    w_book = t.book;
    w_locked = t.locked;
    w_members = t.members;
    w_highlights = t.remote_highlights;
    w_audio_token = (if lan then conn.cn_audio_token else "");
    w_audio_port = (if lan then t.audio_udp_port else 0);
  }

let broadcast_audio_state (t : t) : unit =
  let st = with_lock t (fun () -> audio_state_locked t) in
  broadcast_teacher t (Audio_state st)

let find_teacher_conn_by_id (t : t) (sid : string) : conn option =
  with_lock t (fun () ->
    List.find_opt (fun c -> c.cn_known && c.cn_id = sid) t.teacher_clients)

let local_audio_codecs () : string list =
  if Opus_codec.available () then ["opus"; "pcmu"] else ["pcmu"]

let recompute_audio_codec_locked (t : t) : bool =
  let local_opus = Opus_codec.available () in
  let known = List.filter (fun c -> c.cn_known) t.teacher_clients in
  let all_opus =
    List.for_all (fun c -> List.mem "opus" c.cn_audio_codecs) known
  in
  let codec = if local_opus && all_opus then "opus" else "pcmu" in
  let changed = codec <> t.audio_codec in
  t.audio_codec <- codec;
  changed

let make_audio_key_message_locked (t : t) (conn : conn) : message option =
  if not t.audio_enabled || not t.audio_encrypted then None
  else
    match t.audio_room_key with
    | None -> None
    | Some key ->
        if not conn.cn_known || conn.cn_audio_pubkey = "" then None
        else
          (match
             Classroom_crypto.wrap_room_key
               ~teacher_priv:t.audio_priv_key
               ~student_pub_b64:conn.cn_audio_pubkey
               ~student_id:conn.cn_id ~room:t.room_code ~key
           with
           | Ok (nonce, wrapped) ->
               Some (Audio_key {
                 ak_student_id = conn.cn_id;
                 ak_nonce = nonce;
                 ak_wrapped = wrapped;
               })
           | Error _ -> None)

let send_audio_keys_to (t : t) (conns : conn list) : unit =
  let msgs =
    with_lock t (fun () ->
      List.filter_map (fun c ->
        match make_audio_key_message_locked t c with
        | Some m -> Some (c, m)
        | None -> None) conns)
  in
  List.iter (fun (c, m) ->
    ignore (send_json_conn t c (message_to_json m))) msgs

let send_audio_keys_all (t : t) : unit =
  send_audio_keys_to t (teacher_conns t)

let send_audio_key_to_conn (t : t) (conn : conn) : unit =
  send_audio_keys_to t [conn]

let rotate_audio_room_key_locked (t : t) : bool =
  if t.audio_enabled && t.audio_encrypted then begin
    try
      let key = Classroom_crypto.generate_key () in
      t.audio_room_key <- Some key;
      true
    with _ -> false
  end else false

let set_audio_credentials (t : t) ~(host : string) ~(port : int)
    ~(token : string) : unit =
  let dest = if port > 0 && port <= 65535 then resolve_udp_dest host port else None in
  with_lock t (fun () ->
    t.audio_udp_host <- host;
    t.audio_token <- token;
    let udp_ok =
      port > 0 && port <= 65535 && t.audio_sock <> None && dest <> None
    in
    t.audio_udp_port <- (if udp_ok then port else 0);
    t.audio_dest <- (if udp_ok then dest else None);
    t.audio_enabled <- false;
    t.audio_teacher_muted <- true;
    t.audio_all_muted <- false;
    t.audio_allowed_student_id <- "";
    t.audio_allowed_student_name <- "";
    t.audio_muted_ids <- [];
    t.audio_udp_confirmed <- (t.transport = Lan_tcp && t.role = Teacher);
    t.audio_last_udp_ms <- 0.0;
    t.audio_room_key <- None;
    t.audio_encrypted <- false;
    t.audio_teacher_pubkey <- "";
    t.audio_pending_key <- None;
    Queue.clear t.audio_in;
    bump_locked t)

let set_audio_enabled (t : t) (enabled : bool) : bool =
  if t.role <> Teacher then false
  else
    let ok =
      with_lock t (fun () ->
        if enabled then begin
          if not (audio_available_locked t) then false
          else
            match Classroom_crypto.x25519_gen_key () with
            | None -> false
            | Some (priv, pub) ->
                let key =
                  try Classroom_crypto.generate_key () with _ -> ""
                in
                if key = "" then false
                else begin
                  t.audio_priv_key <- priv;
                  t.audio_pub_key <- pub;
                  t.audio_teacher_pubkey <- Classroom_crypto.b64_encode pub;
                  t.audio_room_key <- Some key;
                  t.audio_encrypted <- true;
                  t.audio_enabled <- true;
                  t.audio_teacher_muted <- true;
                  t.audio_all_muted <- false;
                  t.audio_allowed_student_id <- "";
                  t.audio_allowed_student_name <- "";
                  t.audio_muted_ids <- [];
                  Queue.clear t.audio_in;
                  ignore (recompute_audio_codec_locked t);
                  bump_locked t;
                  true
                end
        end else begin
          t.audio_enabled <- false;
          t.audio_teacher_muted <- true;
          t.audio_all_muted <- false;
          t.audio_allowed_student_id <- "";
          t.audio_allowed_student_name <- "";
          t.audio_muted_ids <- [];
          t.audio_room_key <- None;
          t.audio_encrypted <- false;
          t.audio_teacher_pubkey <- "";
          t.audio_pending_key <- None;
          Queue.clear t.audio_in;
          bump_locked t;
          true
        end)
    in
    if ok then begin
      broadcast_audio_state t;
      if enabled then send_audio_keys_all t
    end;
    ok

let set_teacher_muted (t : t) (muted : bool) : bool =
  if t.role <> Teacher || not (with_lock t (fun () -> t.audio_enabled)) then
    false
  else begin
    with_lock t (fun () -> t.audio_teacher_muted <- muted; bump_locked t);
    broadcast_audio_state t;
    true
  end

let set_all_audio_muted (t : t) (muted : bool) : bool =
  if t.role <> Teacher || not (with_lock t (fun () -> t.audio_enabled)) then
    false
  else begin
    with_lock t (fun () ->
      t.audio_all_muted <- muted;
      if muted then Queue.clear t.audio_in;
      bump_locked t);
    broadcast_teacher t (Audio_mute { am_target_id = ""; am_muted = muted });
    broadcast_audio_state t;
    true
  end

let mute_audio_student (t : t) (student_id : string) (muted : bool) : bool =
  let sid = String.trim student_id in
  if t.role <> Teacher || sid = "" then false
  else
    let ok =
      with_lock t (fun () ->
        if not t.audio_enabled then false
        else if not (List.exists (fun (m : member) -> m.m_id = sid) t.members)
        then false
        else begin
          t.audio_muted_ids <-
            if muted then
              if List.mem sid t.audio_muted_ids then t.audio_muted_ids
              else t.audio_muted_ids @ [sid]
            else List.filter (fun x -> x <> sid) t.audio_muted_ids;
          if muted && t.audio_allowed_student_id = sid then
            Queue.clear t.audio_in;
          bump_locked t;
          true
        end)
    in
    if ok then begin
      broadcast_teacher t (Audio_mute { am_target_id = sid; am_muted = muted });
      broadcast_audio_state t
    end;
    ok

let grant_audio_floor (t : t) (student_id : string) (allowed : bool) : bool =
  let sid = String.trim student_id in
  if t.role <> Teacher || sid = "" then false
  else
    let res =
      with_lock t (fun () ->
        if not t.audio_enabled then (false, false)
        else
          match List.find_opt (fun (m : member) -> m.m_id = sid) t.members with
          | None -> (false, false)
          | Some m ->
              if allowed then begin
                t.audio_allowed_student_id <- sid;
                t.audio_allowed_student_name <- m.m_name;
                t.audio_muted_ids <-
                  List.filter (fun x -> x <> sid) t.audio_muted_ids;
                let hands_before = List.length t.hands in
                t.hands <-
                  List.filter (fun h -> h.hand_student_id <> sid) t.hands;
                bump_locked t;
                (true, List.length t.hands <> hands_before)
              end else begin
                if t.audio_allowed_student_id = sid then begin
                  t.audio_allowed_student_id <- "";
                  t.audio_allowed_student_name <- "";
                  Queue.clear t.audio_in
                end;
                bump_locked t;
                (true, false)
              end)
    in
    match res with
    | (false, _) -> false
    | (true, hands_changed) ->
        broadcast_teacher t
          (Audio_floor_grant { afg_student_id = sid; afg_allowed = allowed });
        if hands_changed then
          broadcast_teacher t (Hands (with_lock t (fun () -> t.hands)));
        broadcast_audio_state t;
        true

let request_audio_floor (t : t) : bool =
  if t.role = Student then send_to_student t Audio_floor_request else false

let release_audio_floor (t : t) : bool =
  if t.role = Student then send_to_student t Audio_floor_release else false

let remove_teacher_client (t : t) (conn : conn) : unit =
  let audio_changed = ref false in
  let codec_changed = ref false in
  let rotate_key = ref false in
  let removed, was_known =
    with_lock t (fun () ->
      let was_known = conn.cn_known in
      if List.memq conn t.teacher_clients then begin
        t.teacher_clients <- List.filter (fun c -> c != conn) t.teacher_clients;
        conn.cn_audio_token <- "";
        conn.cn_audio_addr <- None;
        conn.cn_audio_codecs <- [];
        conn.cn_audio_pubkey <- "";
        if was_known then begin
          (* 同一学生重连时新连接可能已复用成员，避免旧连接退出误删新成员 *)
          let still_present =
            List.exists
              (fun c -> c.cn_known && c.cn_id = conn.cn_id)
              t.teacher_clients
          in
          if not still_present then begin
            t.members <- List.filter (fun m -> m.m_id <> conn.cn_id) t.members;
            t.hands <-
              List.filter (fun h -> h.hand_student_id <> conn.cn_id) t.hands;
            if t.audio_allowed_student_id = conn.cn_id then begin
              t.audio_allowed_student_id <- "";
              t.audio_allowed_student_name <- "";
              Queue.clear t.audio_in;
              audio_changed := true
            end;
            let muted_before = List.length t.audio_muted_ids in
            t.audio_muted_ids <-
              List.filter (fun x -> x <> conn.cn_id) t.audio_muted_ids;
            if List.length t.audio_muted_ids <> muted_before then
              audio_changed := true;
            if t.audio_enabled then begin
              if recompute_audio_codec_locked t then codec_changed := true;
              if rotate_audio_room_key_locked t then rotate_key := true
            end
          end;
          (match t.poll with
           | Some p ->
               let st =
                 compute_poll_stat ~total_students:(List.length t.members)
                   p t.poll_votes
               in
               t.poll_stats <- Some st
           | None -> ());
          bump_locked t
        end;
        (true, was_known)
      end else (false, false))
  in
  if removed && was_known then begin
    broadcast_teacher t (Participants (with_lock t (fun () -> t.members)));
    broadcast_teacher t (Hands (with_lock t (fun () -> t.hands)));
    if !audio_changed || !codec_changed then broadcast_audio_state t;
    if !rotate_key && t.audio_enabled then send_audio_keys_all t;
    with_poll_lock t (fun () ->
      match with_lock t (fun () -> (t.poll, t.poll_stats)) with
      | Some _, Some st -> broadcast_teacher t (Poll_stats st)
      | _ -> ())
  end;
  close_conn conn

let handle_teacher_message (t : t) (conn : conn) (msg : message) : unit =
  match msg with
  | Hello h ->
      if h.h_room <> with_lock t (fun () -> t.room_code) then begin
        ignore (send_json_conn t conn
          (message_to_json (Error_msg "invalid room code")));
        raise Exit
      end;
      if not conn.cn_known then begin
        let room_full = with_lock t (fun () -> List.length t.members >= max_students) in
        if room_full then begin
          ignore (send_json_conn t conn
            (message_to_json (Error_msg "classroom is full")));
          raise Exit
        end;
        let desired_id =
          let id = String.trim h.h_student_id in
          if id = "" then
            Printf.sprintf "stu-%d-%d" (Unix.getpid ())
              (Random.int 1000000)
          else id
        in
        conn.cn_known <- true;
        conn.cn_name <- h.h_name;
        if t.transport = Lan_tcp && conn.cn_audio_token = "" then
          conn.cn_audio_token <- generate_audio_token ();
        with_lock t (fun () ->
          let existing =
            List.find_opt (fun m -> m.m_id = desired_id) t.members
          in
          (match existing with
           | Some m ->
               conn.cn_id <- m.m_id;
               conn.cn_name <- m.m_name
           | None ->
               let used =
                 List.exists (fun m -> m.m_id = desired_id) t.members
               in
               let id =
                 if used then
                   Printf.sprintf "%s-%d" desired_id (Random.int 100000)
                 else desired_id
               in
               conn.cn_id <- id;
               t.members <-
                 t.members @ [member_of_conn conn h.h_book]
          );
          bump_locked t);
        ignore (send_json_conn t conn (message_to_json (make_welcome_locked t conn)));
        ignore (send_json_conn t conn
          (message_to_json (Hands (with_lock t (fun () -> t.hands)))));
        ignore (send_json_conn t conn
          (message_to_json (Audio_state (with_lock t (fun () -> audio_state_locked t)))));
        (* 发送当前测验状态与最近讨论；已结束的测验需补发 Quiz_end，避免重连学生被重新打开答题框 *)
        let quiz, quiz_ended, chat_list =
          with_lock t (fun () -> (t.quiz, t.quiz_ended, t.chat))
        in
        (match quiz with
         | Some q ->
             ignore (send_json_conn t conn (message_to_json (Quiz_start q)));
             if quiz_ended then
               ignore (send_json_conn t conn
                 (message_to_json (Quiz_end { qe_quiz_id = q.quiz_id })))
         | None -> ());
        List.iter (fun c ->
          ignore (send_json_conn t conn (message_to_json (Chat c)))) chat_list;
        broadcast_teacher t (Participants (with_lock t (fun () -> t.members)));
        let stats = with_lock t (fun () -> t.quiz_stats) in
        (match stats with
         | Some s ->
             ignore (send_json_conn t conn
               (message_to_json (Quiz_stats {
                  qst_quiz_id = s.st_quiz_id;
                  qst_total_students = s.st_total_students;
                  qst_submissions = s.st_submissions;
                  qst_average = s.st_average;
                  qst_per_question = s.st_per_question;
                })))
         | None -> ());
        (* 同步当前投票状态，支持中途重连 *)
        with_poll_lock t (fun () ->
          let poll, poll_stats, poll_ended =
            with_lock t (fun () -> (t.poll, t.poll_stats, t.poll_ended))
          in
          match poll with
          | Some p ->
              ignore (send_json_conn t conn (message_to_json (Poll_start p)));
              (match poll_stats with
               | Some st ->
                   ignore (send_json_conn t conn
                     (message_to_json (Poll_stats st)))
               | None -> ());
              if poll_ended then
                ignore (send_json_conn t conn
                  (message_to_json (Poll_end { pe_poll_id = p.poll_id })))
          | None -> ())
      end
  | Chat c when conn.cn_known ->
      let c =
        { c with
          c_from = conn.cn_name;
          c_role = "student";
          c_page = with_lock t (fun () -> t.teacher_page);
        }
      in
      with_lock t (fun () ->
        t.chat <- (t.chat @ [c]);
        while List.length t.chat > max_chat_messages do
          t.chat <- List.tl t.chat
        done;
        bump_locked t);
      broadcast_teacher t (Chat c)
  | Quiz_answer a when conn.cn_known ->
      let accepted =
        with_lock t (fun () ->
          match t.quiz with
          | Some quiz when quiz.quiz_id = a.qa_quiz_id ->
              if List.exists (fun s -> s.sub_student_id = conn.cn_id)
                   t.submissions then false
              else begin
                let _, score = grade_quiz quiz a.qa_answers in
                let sub = {
                  sub_student_id = conn.cn_id;
                  sub_student_name = conn.cn_name;
                  sub_answers = a.qa_answers;
                  sub_score = score;
                  sub_total = List.length quiz.quiz_questions;
                } in
                t.submissions <- t.submissions @ [sub];
                let qstats, avg =
                  compute_quiz_stats ~total_students:(List.length t.members)
                    quiz
                    (List.map (fun s -> s.sub_answers) t.submissions)
                in
                t.quiz_stats <- Some {
                  st_quiz_id = quiz.quiz_id;
                  st_total_students = List.length t.members;
                  st_submissions = List.length t.submissions;
                  st_average = avg;
                  st_per_question = qstats;
                };
                bump_locked t;
                true
              end
          | _ -> false)
      in
      if accepted then begin
        match with_lock t (fun () -> t.quiz_stats) with
        | Some s ->
            broadcast_teacher t (Quiz_stats {
              qst_quiz_id = s.st_quiz_id;
              qst_total_students = s.st_total_students;
              qst_submissions = s.st_submissions;
              qst_average = s.st_average;
              qst_per_question = s.st_per_question;
            })
        | None -> ()
      end
  | Hand_raise h when conn.cn_known ->
      let hands =
        with_lock t (fun () ->
          let others =
            List.filter
              (fun (x : hand) -> x.hand_student_id <> conn.cn_id) t.hands
          in
          t.hands <-
            (if h.hr_up then
               others @ [{ hand_student_id = conn.cn_id;
                           hand_student_name = conn.cn_name }]
             else others);
          bump_locked t;
          t.hands)
      in
      broadcast_teacher t (Hands hands)
  | Poll_vote v when conn.cn_known ->
      with_poll_lock t (fun () ->
        let stat_opt, accepted =
          with_lock t (fun () ->
            match t.poll with
            | Some p when p.poll_id = v.pv_poll_id && not t.poll_ended ->
                if List.exists (fun (sid, _) -> sid = conn.cn_id) t.poll_votes
                then (t.poll_stats, false)
                else
                  (match normalize_poll_vote p v.pv_options with
                   | None -> (t.poll_stats, false)
                   | Some opts ->
                       t.poll_votes <- t.poll_votes @ [(conn.cn_id, opts)];
                       let st =
                         compute_poll_stat
                           ~total_students:(List.length t.members)
                           p t.poll_votes
                       in
                       t.poll_stats <- Some st;
                       bump_locked t;
                       (Some st, true))
            | _ -> (None, false))
        in
        match stat_opt with
        | Some st when accepted -> broadcast_teacher t (Poll_stats st)
        | Some st ->
            ignore (send_json_conn t conn (message_to_json (Poll_stats st)))
        | None -> ())
  | Hands _ -> ()
  | Audio_hello h when conn.cn_known ->
      let codec_broadcast, was_enabled =
        with_lock t (fun () ->
          conn.cn_audio_codecs <- h.ah_codecs;
          let pk_ok =
            match Classroom_crypto.b64_decode h.ah_pubkey with
            | Some raw -> String.length raw = 32
            | None -> false
          in
          conn.cn_audio_pubkey <- (if pk_ok then h.ah_pubkey else "");
          let changed = recompute_audio_codec_locked t in
          (changed, t.audio_enabled))
      in
      if codec_broadcast then broadcast_audio_state t;
      ignore (send_json_conn t conn
        (message_to_json
           (Audio_state (with_lock t (fun () -> audio_state_locked t)))));
      if was_enabled then send_audio_key_to_conn t conn
  | Audio_floor_request when conn.cn_known ->
      let hands =
        with_lock t (fun () ->
          let others =
            List.filter
              (fun (x : hand) -> x.hand_student_id <> conn.cn_id) t.hands
          in
          t.hands <-
            others @ [{ hand_student_id = conn.cn_id;
                        hand_student_name = conn.cn_name }];
          bump_locked t;
          t.hands)
      in
      broadcast_teacher t (Hands hands)
  | Audio_floor_release when conn.cn_known ->
      let changed =
        with_lock t (fun () ->
          if t.audio_allowed_student_id = conn.cn_id then begin
            t.audio_allowed_student_id <- "";
            t.audio_allowed_student_name <- "";
            Queue.clear t.audio_in;
            bump_locked t;
            true
          end else false)
      in
      if changed then broadcast_audio_state t
  | Audio_mute _ | Audio_state _ | Audio_floor_grant _
  | Audio_key _ | Audio_floor_request | Audio_floor_release -> ()
  | Ping ->
      ignore (send_json_conn t conn (message_to_json Pong))
  | Leave ->
      raise Exit
  | _ -> ()

let handle_teacher_client (t : t) (conn : conn) : unit =
  match conn.cn_kind with
  | Tcp_conn { tcp_ic; _ } ->
      (try
         let rec loop () =
           match read_line_limited tcp_ic max_line_bytes with
           | Error _ -> ()
           | Ok None -> ()
           | Ok (Some line) ->
               let line = String.trim line in
               if line <> "" then begin
                 match Yojson.Basic.from_string line with
                 | json ->
                     (match message_of_json json with
                      | Ok msg -> handle_teacher_message t conn msg
                      | Error _ -> ());
                     loop ()
                 | exception _ -> ()
               end else loop ()
         in
         loop ()
       with Exit -> ()
          | _ -> ());
      remove_teacher_client t conn
  | _ -> ()

let rec accept_loop (t : t) (server_sock : Unix.file_descr) : unit =
  if not (with_lock t (fun () -> t.stop)) then begin
    let accepted =
      try
        let sock, _ = Unix.accept server_sock in
        Ok sock
      with exn -> Error exn
    in
    match accepted with
    | Error _ ->
        if not (with_lock t (fun () -> t.stop)) then
          (try Unix.sleepf 0.05 with _ -> ());
        accept_loop t server_sock
    | Ok sock ->
        let ic = Unix.in_channel_of_descr sock in
        let oc = Unix.out_channel_of_descr sock in
        let conn = {
          cn_id = "";
          cn_name = "";
          cn_known = false;
          cn_closed = false;
          cn_audio_token = "";
          cn_audio_addr = None;
          cn_audio_codecs = [];
          cn_audio_pubkey = "";
          cn_kind = Tcp_conn { tcp_sock = sock; tcp_ic = ic; tcp_oc = oc };
        } in
        (try
           with_lock t (fun () ->
             if List.length t.teacher_clients >= max_students then
               conn.cn_closed <- true
             else begin
               t.teacher_clients <- t.teacher_clients @ [conn];
               bump_locked t
             end);
           if conn.cn_closed then close_conn conn
           else ignore (Thread.create (fun () -> handle_teacher_client t conn) ())
         with _ -> close_conn conn);
        accept_loop t server_sock
  end

let create_teacher ~(name : string) ~(port : int) ~(book : book_info) :
    (t, string) result =
  let name = String.trim name in
  if name = "" then Error "name is empty"
  else if port <= 0 || port > 65535 then Error "invalid port"
  else
    try
      let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      (try Unix.setsockopt sock Unix.SO_REUSEADDR true with _ -> ());
      (try Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_any, port))
       with exn -> Unix.close sock; raise exn);
      Unix.listen sock 32;
      let udp_sock =
        try
          let us = Unix.socket Unix.PF_INET Unix.SOCK_DGRAM 0 in
          (try Unix.setsockopt us Unix.SO_REUSEADDR true with _ -> ());
          (try
             Unix.bind us (Unix.ADDR_INET (Unix.inet_addr_any, port));
             Some us
           with _ ->
             (try Unix.close us with _ -> ());
             None)
        with _ -> None
      in
      let audio_priv, audio_pub = make_audio_identity () in
      let t = {
        role = Teacher;
        my_name = name;
        my_id = "teacher";
        room_code = generate_room_code ();
        host = "0.0.0.0";
        port;
        transport = Lan_tcp;
        relay_url = "";
        relay_ws = None;
        status = Connected;
        error = None;
        members = [];
        teacher_name = name;
        book;
        teacher_page = 1;
        teacher_total_pages = 0;
        locked = false;
        follow = true;
        remote_highlights = [];
        chat = [];
        hands = [];
        poll = None;
        poll_votes = [];
        poll_stats = None;
        poll_ended = false;
        poll_voted = false;
        poll_my_vote = None;
        quiz = None;
        quiz_submitted = false;
        quiz_answers = [];
        quiz_result = None;
        quiz_stats = None;
        quiz_ended = false;
        submissions = [];
        audio_enabled = false;
        audio_teacher_muted = true;
        audio_all_muted = false;
        audio_allowed_student_id = "";
        audio_allowed_student_name = "";
        audio_muted_ids = [];
        audio_udp_port = (match udp_sock with Some _ -> port | None -> 0);
        audio_udp_host = "";
        audio_token =
          (match udp_sock with Some _ -> generate_audio_token () | None -> "");
        audio_dest = None;
        audio_sock = udp_sock;
        audio_seq = 0;
        audio_in = Queue.create ();
        audio_hello_sent = false;
        audio_codec = "pcmu";
        audio_encrypted = false;
        audio_priv_key = audio_priv;
        audio_pub_key = audio_pub;
        audio_room_key = None;
        audio_teacher_pubkey = "";
        audio_udp_confirmed = (match udp_sock with Some _ -> true | None -> false);
        audio_last_udp_ms = 0.0;
        audio_pending_key = None;
        version = 1;
        stop = false;
        server_sock = Some sock;
        student_conn = None;
        teacher_clients = [];
        lock = Mutex.create ();
        write_lock = Mutex.create ();
        poll_lock = Mutex.create ();
        id_counter = ref 0;
      } in
      (match udp_sock with
       | Some us ->
           ignore (Thread.create (fun () -> teacher_lan_audio_loop t us) ())
       | None -> ());
      ignore (Thread.create (fun () -> accept_loop t sock) ());
      Ok t
    with
    | Unix.Unix_error (err, _, _) ->
        Error ("cannot start classroom server: " ^ Unix.error_message err)
    | exn -> Error (Printexc.to_string exn)

(* ── 学生客户端 ── *)

let connect_socket ~(host : string) ~(port : int) ~(timeout : float) :
    (Unix.file_descr, string) result =
  try
    let addr = Unix.gethostbyname host in
    let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.set_nonblock sock;
    (try
       Unix.connect sock (Unix.ADDR_INET (addr.Unix.h_addr_list.(0), port))
     with
     | Unix.Unix_error ((Unix.EINPROGRESS | Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
         ()
     | Unix.Unix_error (err, _, _) ->
         Unix.close sock;
         raise (Unix.Unix_error (err, "connect", "")));
    let _, writable, _ = Unix.select [] [sock] [] timeout in
    if writable = [] then begin
      (try Unix.close sock with _ -> ());
      Error "connection timed out"
    end else begin
      match Unix.getsockopt_error sock with
      | None ->
          Unix.clear_nonblock sock;
          Ok sock
      | Some err ->
          (try Unix.close sock with _ -> ());
          Error (Unix.error_message err)
    end
  with
  | Not_found -> Error "host not found"
  | Unix.Unix_error (err, _, _) -> Error (Unix.error_message err)
  | exn -> Error (Printexc.to_string exn)

let append_chat_locked (t : t) (c : chat_message) : unit =
  t.chat <- t.chat @ [c];
  while List.length t.chat > max_chat_messages do
    t.chat <- List.tl t.chat
  done;
  bump_locked t

let student_audio_hello_message (t : t) : message =
  with_lock t (fun () ->
    Audio_hello {
      ah_codecs = local_audio_codecs ();
      ah_udp_port = t.audio_udp_port;
      ah_pubkey = Classroom_crypto.b64_encode t.audio_pub_key;
    })

let send_student_audio_hello (t : t) : bool =
  let msg = student_audio_hello_message t in
  let sent = send_to_student t msg in
  if sent then with_lock t (fun () -> t.audio_hello_sent <- true);
  sent

let try_student_audio_key (t : t) : unit =
  let data =
    with_lock t (fun () ->
      match t.audio_pending_key with
      | None -> None
      | Some (sid, nonce, wrapped) ->
          if sid <> t.my_id || t.audio_teacher_pubkey = ""
             || t.audio_priv_key = ""
          then None
          else
            Some (nonce, wrapped, t.audio_priv_key,
                  t.audio_teacher_pubkey, t.room_code, t.my_id))
  in
  match data with
  | None -> ()
  | Some (nonce, wrapped, priv, teacher_pub, room, my_id) ->
      (match
         Classroom_crypto.unwrap_room_key ~student_priv:priv
           ~teacher_pub_b64:teacher_pub ~student_id:my_id ~room
           ~nonce_b64:nonce ~wrapped_b64:wrapped
       with
       | Ok key ->
           with_lock t (fun () ->
             t.audio_pending_key <- None;
             t.audio_room_key <- Some key;
             bump_locked t)
       | Error _ ->
           with_lock t (fun () ->
             t.audio_pending_key <- None;
             bump_locked t))

let handle_student_message (t : t) (msg : message) : unit =
  match msg with
  | Welcome w ->
      with_lock t (fun () ->
        t.members <- w.w_members;
        t.teacher_name <- w.w_teacher;
        t.room_code <- (if w.w_room <> "" then w.w_room else t.room_code);
        t.teacher_page <- w.w_page;
        t.teacher_total_pages <- w.w_total_pages;
        t.book <- w.w_book;
        t.locked <- w.w_locked;
        t.remote_highlights <- w.w_highlights;
        t.status <- Connected;
        t.error <- None;
        t.audio_hello_sent <- false;
        bump_locked t);
      if w.w_audio_port > 0 && w.w_audio_token <> "" then begin
        let host = with_lock t (fun () -> t.host) in
        set_audio_credentials t ~host ~port:w.w_audio_port
          ~token:w.w_audio_token
      end;
      ignore (send_student_audio_hello t)
  | Beacon b ->
      with_lock t (fun () ->
        t.teacher_page <- b.b_page;
        t.teacher_total_pages <- b.b_total_pages;
        t.book <- b.b_book;
        t.locked <- b.b_locked;
        t.remote_highlights <- b.b_highlights;
        bump_locked t)
  | Participants ms ->
      with_lock t (fun () -> t.members <- ms; bump_locked t)
  | Hands hs ->
      with_lock t (fun () -> t.hands <- hs; bump_locked t)
  | Poll_start p ->
      with_lock t (fun () ->
        t.poll <- Some p;
        t.poll_stats <- None;
        t.poll_ended <- false;
        t.poll_voted <- false;
        t.poll_my_vote <- None;
        bump_locked t)
  | Poll_stats s ->
      with_lock t (fun () -> t.poll_stats <- Some s; bump_locked t)
  | Poll_end e ->
      with_lock t (fun () ->
        (match t.poll with
         | Some p when p.poll_id = e.pe_poll_id -> t.poll_ended <- true
         | None -> t.poll_ended <- true
         | Some _ -> ());
        bump_locked t)
  | Chat c ->
      with_lock t (fun () -> append_chat_locked t c)
  | Quiz_start q ->
      with_lock t (fun () ->
        t.quiz <- Some q;
        t.quiz_submitted <- false;
        t.quiz_answers <- [];
        t.quiz_result <- None;
        t.quiz_stats <- None;
        t.quiz_ended <- false;
        bump_locked t)
  | Quiz_stats s ->
      with_lock t (fun () ->
        t.quiz_stats <- Some {
          st_quiz_id = s.qst_quiz_id;
          st_total_students = s.qst_total_students;
          st_submissions = s.qst_submissions;
          st_average = s.qst_average;
          st_per_question = s.qst_per_question;
        };
        bump_locked t)
  | Quiz_end e ->
      with_lock t (fun () ->
        if match t.quiz with
           | Some q -> q.quiz_id = e.qe_quiz_id
           | None -> true
        then t.quiz_ended <- true;
        bump_locked t)
  | Error_msg msg ->
      with_lock t (fun () ->
        t.error <- Some msg;
        t.status <- Failed msg;
        bump_locked t)
  | Audio_state s ->
      let need_hello, need_key =
        with_lock t (fun () ->
          t.audio_enabled <- s.ause_enabled;
          t.audio_teacher_muted <- s.ause_teacher_muted;
          t.audio_all_muted <- s.ause_all_muted;
          t.audio_allowed_student_id <- s.ause_allowed_student_id;
          t.audio_allowed_student_name <- s.ause_allowed_student_name;
          t.audio_muted_ids <- s.ause_muted_ids;
          t.audio_codec <- s.ause_codec;
          t.audio_encrypted <- s.ause_encrypted;
          if s.ause_pubkey <> "" then begin
            if s.ause_pubkey <> t.audio_teacher_pubkey then begin
              t.audio_teacher_pubkey <- s.ause_pubkey;
              t.audio_room_key <- None
            end
          end else if not s.ause_encrypted then
            t.audio_teacher_pubkey <- "";
          if (not s.ause_enabled) || (not s.ause_encrypted) then
            t.audio_room_key <- None;
          if not s.ause_enabled then Queue.clear t.audio_in;
          bump_locked t;
          let need_hello = s.ause_enabled && not t.audio_hello_sent in
          if need_hello then t.audio_hello_sent <- true;
          let need_key =
            s.ause_encrypted && t.audio_room_key = None
            && t.audio_pending_key <> None
          in
          (need_hello, need_key))
      in
      if need_hello then ignore (send_student_audio_hello t);
      if need_key then try_student_audio_key t
  | Audio_key k ->
      with_lock t (fun () ->
        if k.ak_student_id = t.my_id then
          t.audio_pending_key <-
            Some (k.ak_student_id, k.ak_nonce, k.ak_wrapped);
        bump_locked t);
      try_student_audio_key t
  | Audio_floor_grant g ->
      with_lock t (fun () ->
        if g.afg_allowed && g.afg_student_id = t.my_id then
          t.audio_allowed_student_id <- t.my_id
        else if (not g.afg_allowed)
                && t.audio_allowed_student_id = g.afg_student_id then begin
          t.audio_allowed_student_id <- "";
          t.audio_allowed_student_name <- "";
          Queue.clear t.audio_in
        end;
        bump_locked t)
  | Audio_mute m ->
      with_lock t (fun () ->
        if m.am_target_id = "" then begin
          t.audio_all_muted <- m.am_muted;
          if m.am_muted then Queue.clear t.audio_in
        end else if m.am_target_id = t.my_id then begin
          if m.am_muted then begin
            if not (List.mem t.my_id t.audio_muted_ids) then
              t.audio_muted_ids <- t.audio_muted_ids @ [t.my_id]
          end else
            t.audio_muted_ids <-
              List.filter (fun x -> x <> t.my_id) t.audio_muted_ids
        end;
        bump_locked t)
  | Audio_floor_request | Audio_floor_release | Audio_hello _ -> ()
  | Leave ->
      with_lock t (fun () ->
        t.status <- Disconnected;
        bump_locked t)
  | Ping ->
      ignore (send_to_student t Pong)
  | _ -> ()

let student_read_loop (t : t) (conn : conn) : unit =
  match conn.cn_kind with
  | Tcp_conn { tcp_ic; _ } ->
      (try
         let rec loop () =
           if with_lock t (fun () -> t.stop) || conn.cn_closed then ()
           else
             match read_line_limited tcp_ic max_line_bytes with
             | Error _ -> ()
             | Ok None -> ()
             | Ok (Some line) ->
                 let line = String.trim line in
                 if line <> "" then begin
                   (try
                      match message_of_json (Yojson.Basic.from_string line) with
                      | Ok msg -> handle_student_message t msg
                      | Error _ -> ()
                    with _ -> ());
                   loop ()
                 end else loop ()
         in
         loop ()
       with _ -> ())
  | _ -> ()

let student_connect_loop (t : t) : unit =
  let max_retries = 5 in
  let rec attempt (attempts : int) : unit =
    if with_lock t (fun () -> t.stop) then ()
    else begin
      (match attempts with
       | 0 -> ()
       | _ -> ());
      with_lock t (fun () ->
        t.status <- (if attempts = 0 then Connecting else Reconnecting);
        bump_locked t);
      let host, port, room, name, book, my_id =
        with_lock t (fun () -> (t.host, t.port, t.room_code, t.my_name, t.book, t.my_id))
      in
      match connect_socket ~host ~port ~timeout:3.0 with
      | Error msg ->
          if attempts + 1 >= max_retries then
            with_lock t (fun () ->
              t.status <- Failed msg;
              t.error <- Some msg;
              bump_locked t)
          else begin
            let delay = min 8.0 (0.5 *. (2.0 ** float_of_int attempts)) in
            (try Unix.sleepf delay with _ -> ());
            attempt (attempts + 1)
          end
      | Ok sock ->
          let ic = Unix.in_channel_of_descr sock in
          let oc = Unix.out_channel_of_descr sock in
          let conn = {
            cn_id = my_id;
            cn_name = name;
            cn_known = true;
            cn_closed = false;
            cn_audio_token = "";
            cn_audio_addr = None;
            cn_audio_codecs = [];
            cn_audio_pubkey = "";
            cn_kind = Tcp_conn { tcp_sock = sock; tcp_ic = ic; tcp_oc = oc };
          } in
          with_lock t (fun () ->
            t.student_conn <- Some conn;
            t.status <- Connected;
            t.error <- None;
            bump_locked t);
          ignore (send_json_conn t conn (message_to_json (Hello {
            h_name = name;
            h_student_id = my_id;
            h_room = room;
            h_book = book;
          })));
          student_read_loop t conn;
          close_conn conn;
          with_lock t (fun () ->
            (match t.student_conn with
             | Some c when c == conn -> t.student_conn <- None
             | _ -> ());
            if not t.stop then begin
              t.status <- Reconnecting;
              bump_locked t
            end);
          if not (with_lock t (fun () -> t.stop)) then begin
            let wait = if attempts = 0 then 1.0 else min 8.0 (0.5 *. (2.0 ** float_of_int attempts)) in
            (try Unix.sleepf wait with _ -> ());
            attempt (if attempts + 1 >= max_retries then attempts else attempts + 1)
          end
    end
  in
  attempt 0

let join_student ~(name : string) ~(host : string) ~(port : int)
    ~(room : string) ~(book : book_info) : (t, string) result =
  let name = String.trim name in
  let host = String.trim host in
  let room = normalize_room_code room in
  if name = "" then Error "name is empty"
  else if host = "" then Error "host is empty"
  else if port <= 0 || port > 65535 then Error "invalid port"
  else if not (room_code_valid room) then Error "invalid room code"
  else begin
    let my_id =
      Printf.sprintf "stu-%d-%d" (Unix.getpid ()) (Random.int 1000000)
    in
    let audio_sock = create_udp_client_socket () in
    let audio_priv, audio_pub = make_audio_identity () in
    let t = {
      role = Student;
      my_name = name;
      my_id;
      room_code = room;
      host;
      port;
      transport = Lan_tcp;
      relay_url = "";
      relay_ws = None;
      status = Connecting;
      error = None;
      members = [];
      teacher_name = "";
      book;
      teacher_page = 1;
      teacher_total_pages = 0;
      locked = false;
      follow = true;
      remote_highlights = [];
      chat = [];
      hands = [];
      poll = None;
      poll_votes = [];
      poll_stats = None;
      poll_ended = false;
      poll_voted = false;
      poll_my_vote = None;
      quiz = None;
      quiz_submitted = false;
      quiz_answers = [];
      quiz_result = None;
      quiz_stats = None;
      quiz_ended = false;
      submissions = [];
      audio_enabled = false;
      audio_teacher_muted = true;
      audio_all_muted = false;
      audio_allowed_student_id = "";
      audio_allowed_student_name = "";
      audio_muted_ids = [];
      audio_udp_port = 0;
      audio_udp_host = host;
      audio_token = "";
      audio_dest = None;
      audio_sock;
      audio_seq = 0;
      audio_in = Queue.create ();
      audio_hello_sent = false;
      audio_codec = "pcmu";
      audio_encrypted = false;
      audio_priv_key = audio_priv;
      audio_pub_key = audio_pub;
      audio_room_key = None;
      audio_teacher_pubkey = "";
      audio_udp_confirmed = false;
      audio_last_udp_ms = 0.0;
      audio_pending_key = None;
      version = 1;
      stop = false;
      server_sock = None;
      student_conn = None;
      teacher_clients = [];
      lock = Mutex.create ();
      write_lock = Mutex.create ();
      poll_lock = Mutex.create ();
      id_counter = ref 0;
    } in
    (match audio_sock with
     | Some _ -> ignore (Thread.create (fun () -> audio_udp_client_loop t) ())
     | None -> ());
    ignore (Thread.create (fun () -> student_connect_loop t) ());
    Ok t
  end

(* ── 公网中继（WebSocket ws://） ── *)

let relay_json_type (fields : (string * Yojson.Basic.t) list) : string =
  match List.assoc_opt "type" fields with
  | Some (`String s) -> s
  | _ -> ""

let relay_field_string fields key default =
  match List.assoc_opt key fields with
  | Some (`String s) -> s
  | _ -> default

let send_ws_locked (t : t) (ws : Ws_client.conn) (json : Yojson.Basic.t) : bool =
  Mutex.lock t.write_lock;
  let ok =
    try Ws_client.send_text ws (Yojson.Basic.to_string json)
    with _ -> false
  in
  Mutex.unlock t.write_lock;
  ok

type relay_ok_info = {
  rok_audio_token : string;
  rok_audio_port : int;
}

let wait_for_relay_ok (ws : Ws_client.conn) (timeout : float) :
    (relay_ok_info, string) result =
  let deadline = Unix.gettimeofday () +. timeout in
  let rec loop () =
    let left = deadline -. Unix.gettimeofday () in
    if left <= 0.0 then Error "relay handshake timed out"
    else
      match Ws_client.recv_text ~timeout:left ws with
      | Ws_client.Message text ->
          (try
             match Yojson.Basic.from_string text with
             | `Assoc fields ->
                 (match relay_json_type fields with
                  | "relay_ok" ->
                      let token = relay_field_string fields "audio_token" "" in
                      let port =
                        match List.assoc_opt "audio_port" fields with
                        | Some (`Int p) -> p
                        | Some (`Float f) -> int_of_float f
                        | _ -> 0
                      in
                      Ok { rok_audio_token = token;
                           rok_audio_port = max 0 port }
                  | "relay_error" ->
                      Error (relay_field_string fields "message"
                               "relay rejected the room")
                  | _ -> loop ())
             | _ -> loop ()
           with _ -> loop ())
      | Ws_client.Timeout -> Error "relay handshake timed out"
      | Ws_client.Closed -> Error "relay closed during handshake"
      | Ws_client.Ws_error msg -> Error msg
  in
  loop ()

let find_relay_student (t : t) (relay_id : string) : conn option =
  with_lock t (fun () ->
    List.find_opt (fun c ->
      match c.cn_kind with
      | Relay_student { relay_id = rid } -> rid = relay_id
      | _ -> false) t.teacher_clients)

let find_or_create_relay_student (t : t) (relay_id : string) : conn =
  match find_relay_student t relay_id with
  | Some c -> c
  | None ->
      with_lock t (fun () ->
        match List.find_opt (fun c ->
          match c.cn_kind with
          | Relay_student { relay_id = rid } -> rid = relay_id
          | _ -> false) t.teacher_clients with
        | Some c -> c
        | None ->
            let c = {
              cn_id = "";
              cn_name = "";
              cn_known = false;
              cn_closed = false;
              cn_audio_token = "";
              cn_audio_addr = None;
              cn_audio_codecs = [];
              cn_audio_pubkey = "";
              cn_kind = Relay_student { relay_id };
            } in
            t.teacher_clients <- t.teacher_clients @ [c];
            bump_locked t;
            c)

let handle_teacher_relay_message (t : t) (ws : Ws_client.conn)
    (json : Yojson.Basic.t) : unit =
  match json with
  | `Assoc fields ->
      (match relay_json_type fields with
       | "relay_joined" ->
           (match List.assoc_opt "from" fields with
            | Some (`String id) when id <> "" ->
                ignore (find_or_create_relay_student t id)
            | _ -> ())
       | "relay_msg" ->
           (match List.assoc_opt "from" fields,
                  List.assoc_opt "payload" fields with
            | Some (`String relay_id), Some payload when relay_id <> "" ->
                let conn = find_or_create_relay_student t relay_id in
                (match message_of_json payload with
                 | Ok msg ->
                     (try handle_teacher_message t conn msg
                      with
                      | Exit ->
                          ignore (send_ws_locked t ws (`Assoc [
                            ("type", `String "relay_close");
                            ("to", `String relay_id);
                            ("reason", `String "closed");
                          ]));
                          remove_teacher_client t conn
                      | _ -> ())
                 | Error _ -> ())
            | _ -> ())
       | "relay_left" ->
           (match List.assoc_opt "from" fields with
            | Some (`String relay_id) when relay_id <> "" ->
                (match find_relay_student t relay_id with
                 | Some conn -> remove_teacher_client t conn
                 | None -> ())
            | _ -> ())
       | _ -> ())
  | _ -> ()

let cleanup_after_relay_disconnect (t : t) : unit =
  let conns =
    with_lock t (fun () ->
      let cs = t.teacher_clients in
      t.teacher_clients <- [];
      t.members <- [];
      t.hands <- [];
      t.audio_enabled <- false;
      t.audio_teacher_muted <- true;
      t.audio_all_muted <- false;
      t.audio_allowed_student_id <- "";
      t.audio_allowed_student_name <- "";
      t.audio_muted_ids <- [];
      t.audio_room_key <- None;
      t.audio_encrypted <- false;
      t.audio_teacher_pubkey <- "";
      t.audio_pending_key <- None;
      Queue.clear t.audio_in;
      (match t.poll with
       | Some p ->
           let st = compute_poll_stat ~total_students:0 p t.poll_votes in
           t.poll_stats <- Some st
       | None -> ());
      t.relay_ws <- None;
      cs)
  in
  List.iter close_conn conns

let set_relay_failed (t : t) (msg : string) : unit =
  if not (with_lock t (fun () -> t.stop)) then
    with_lock t (fun () ->
      t.status <- Failed msg;
      t.error <- Some msg;
      bump_locked t)

(* 中继连接保活：服务端默认 120 秒空闲断开，客户端每 10 秒发送 WebSocket Ping，
   避免纯文字课堂长时间无人发言时被中继按空闲连接关闭。 *)
let relay_ws_ping_interval = 10.0

let maybe_send_relay_ping (ws : Ws_client.conn) (last_ping : float ref) : unit =
  let now = Unix.gettimeofday () in
  if now -. !last_ping >= relay_ws_ping_interval then begin
    last_ping := now;
    ignore (Ws_client.send_ping ws)
  end

let teacher_relay_loop (t : t) : unit =
  let url, room, name =
    with_lock t (fun () -> (t.relay_url, t.room_code, t.my_name))
  in
  match Ws_client.connect ~url ~timeout:5.0 () with
  | Error msg -> set_relay_failed t msg
  | Ok ws ->
      let join_ok =
        send_ws_locked t ws (`Assoc [
          ("type", `String "relay_join");
          ("role", `String "teacher");
          ("room", `String room);
          ("name", `String name);
          ("student_id", `String "teacher");
        ])
      in
      let joined =
        if join_ok then wait_for_relay_ok ws 5.0
        else Error "cannot send relay join"
      in
      (match joined with
       | Error msg ->
           (try Ws_client.close ws with _ -> ());
           set_relay_failed t msg
       | Ok info ->
           let host = with_lock t (fun () -> t.host) in
           set_audio_credentials t ~host ~port:info.rok_audio_port
             ~token:info.rok_audio_token;
           if with_lock t (fun () -> t.stop) then
             (try Ws_client.close ws with _ -> ())
           else begin
             with_lock t (fun () ->
               t.relay_ws <- Some ws;
               t.status <- Connected;
               t.error <- None;
               bump_locked t);
             let last_ping = ref (Unix.gettimeofday ()) in
             let rec read_loop () =
               if with_lock t (fun () -> t.stop) then ()
               else begin
                 maybe_send_relay_ping ws last_ping;
                 match Ws_client.recv_packet ~timeout:0.5 ws with
                 | Ws_client.Packet (Ws_client.Text text) ->
                     (try
                        handle_teacher_relay_message t ws
                          (Yojson.Basic.from_string text)
                      with _ -> ());
                     read_loop ()
                 | Ws_client.Packet (Ws_client.Binary data) ->
                     handle_relay_ws_audio t data;
                     read_loop ()
                 | Ws_client.P_timeout -> read_loop ()
                 | Ws_client.P_closed -> ()
                 | Ws_client.P_error _ -> ()
               end
             in
             read_loop ();
             (try Ws_client.close ws with _ -> ());
             let was_stop = with_lock t (fun () -> t.stop) in
             cleanup_after_relay_disconnect t;
             if not was_stop then
               set_relay_failed t "relay connection closed"
           end)

let create_teacher_relay ~(name : string) ~(relay_url : string)
    ~(book : book_info) : (t, string) result =
  let name = String.trim name in
  let relay_url = String.trim relay_url in
  if name = "" then Error "name is empty"
  else
    match Ws_client.parse_url relay_url with
    | Error msg -> Error msg
    | Ok (u : Ws_client.parsed_url) ->
        let audio_sock = create_udp_client_socket () in
        let audio_priv, audio_pub = make_audio_identity () in
        let t = {
          role = Teacher;
          my_name = name;
          my_id = "teacher";
          room_code = generate_room_code ();
          host = u.pu_host;
          port = u.pu_port;
          transport = Relay_ws;
          relay_url;
          relay_ws = None;
          status = Connecting;
          error = None;
          members = [];
          teacher_name = name;
          book;
          teacher_page = 1;
          teacher_total_pages = 0;
          locked = false;
          follow = true;
          remote_highlights = [];
          chat = [];
          hands = [];
          poll = None;
          poll_votes = [];
          poll_stats = None;
          poll_ended = false;
          poll_voted = false;
          poll_my_vote = None;
          quiz = None;
          quiz_submitted = false;
          quiz_answers = [];
          quiz_result = None;
          quiz_stats = None;
          quiz_ended = false;
          submissions = [];
          audio_enabled = false;
          audio_teacher_muted = true;
          audio_all_muted = false;
          audio_allowed_student_id = "";
          audio_allowed_student_name = "";
          audio_muted_ids = [];
          audio_udp_port = 0;
          audio_udp_host = u.pu_host;
          audio_token = "";
          audio_dest = None;
          audio_sock;
          audio_seq = 0;
          audio_in = Queue.create ();
          audio_hello_sent = false;
          audio_codec = "pcmu";
          audio_encrypted = false;
          audio_priv_key = audio_priv;
          audio_pub_key = audio_pub;
          audio_room_key = None;
          audio_teacher_pubkey = "";
          audio_udp_confirmed = false;
          audio_last_udp_ms = 0.0;
          audio_pending_key = None;
          version = 1;
          stop = false;
          server_sock = None;
          student_conn = None;
          teacher_clients = [];
          lock = Mutex.create ();
          write_lock = Mutex.create ();
          poll_lock = Mutex.create ();
          id_counter = ref 0;
        } in
        (match audio_sock with
         | Some _ ->
             ignore (Thread.create (fun () -> audio_udp_client_loop t) ())
         | None -> ());
        ignore (Thread.create (fun () -> teacher_relay_loop t) ());
        Ok t

let student_relay_read_loop (t : t) (conn : conn) (ws : Ws_client.conn) : unit =
  let last_ping = ref (Unix.gettimeofday ()) in
  let rec loop () =
    if with_lock t (fun () -> t.stop) || conn.cn_closed then ()
    else begin
      maybe_send_relay_ping ws last_ping;
      match Ws_client.recv_packet ~timeout:0.5 ws with
      | Ws_client.Packet (Ws_client.Binary data) ->
          handle_relay_ws_audio t data;
          loop ()
      | Ws_client.Packet (Ws_client.Text text) ->
          let keep_going =
            try
              match Yojson.Basic.from_string text with
              | `Assoc fields ->
                  let mtype = relay_json_type fields in
                  if mtype = "relay_closed" then begin
                    let msg =
                      relay_field_string fields "message"
                        "relay room closed"
                    in
                    handle_student_message t (Error_msg msg);
                    false
                  end else if mtype = "relay_error" then begin
                    let msg =
                      relay_field_string fields "message" "relay error"
                    in
                    handle_student_message t (Error_msg msg);
                    false
                  end else begin
                    (match message_of_json (`Assoc fields) with
                     | Ok msg -> handle_student_message t msg
                     | Error _ -> ());
                    true
                  end
              | _ -> true
            with _ -> true
          in
          if keep_going then loop ()
      | Ws_client.P_timeout -> loop ()
      | Ws_client.P_closed -> ()
      | Ws_client.P_error _ -> ()
    end
  in
  loop ()

let student_relay_connect_loop (t : t) : unit =
  let max_retries = 5 in
  let set_failed msg =
    with_lock t (fun () ->
      t.status <- Failed msg;
      t.error <- Some msg;
      bump_locked t)
  in
  let fatal_join_error msg =
    msg = "invalid room code" || msg = "room not found"
    || msg = "classroom is full" || msg = "invalid role"
    || msg = "room already exists"
  in
  let rec attempt attempts =
    if with_lock t (fun () -> t.stop) then ()
    else begin
      with_lock t (fun () ->
        t.status <- (if attempts = 0 then Connecting else Reconnecting);
        bump_locked t);
      let url, room, name, book, my_id =
        with_lock t (fun () ->
          (t.relay_url, t.room_code, t.my_name, t.book, t.my_id))
      in
      match Ws_client.connect ~url ~timeout:3.0 () with
      | Error msg ->
          if attempts + 1 >= max_retries then set_failed msg
          else begin
            let delay = min 8.0 (0.5 *. (2.0 ** float_of_int attempts)) in
            (try Unix.sleepf delay with _ -> ());
            attempt (attempts + 1)
          end
      | Ok ws ->
          let join_ok =
            send_ws_locked t ws (`Assoc [
              ("type", `String "relay_join");
              ("role", `String "student");
              ("room", `String room);
              ("name", `String name);
              ("student_id", `String my_id);
            ])
          in
          let joined =
            if join_ok then wait_for_relay_ok ws 5.0
            else Error "cannot send relay join"
          in
          (match joined with
           | Error msg ->
               (try Ws_client.close ws with _ -> ());
               if fatal_join_error msg || attempts + 1 >= max_retries then
                 set_failed msg
               else begin
                 let delay = min 8.0 (0.5 *. (2.0 ** float_of_int attempts)) in
                 (try Unix.sleepf delay with _ -> ());
                 attempt (attempts + 1)
               end
           | Ok info ->
               let host = with_lock t (fun () -> t.host) in
               set_audio_credentials t ~host ~port:info.rok_audio_port
                 ~token:info.rok_audio_token;
               with_lock t (fun () -> t.audio_hello_sent <- false);
               let conn = {
                 cn_id = my_id;
                 cn_name = name;
                 cn_known = true;
                 cn_closed = false;
                 cn_audio_token = "";
                 cn_audio_addr = None;
                 cn_audio_codecs = [];
                 cn_audio_pubkey = "";
                 cn_kind = Relay_client ws;
               } in
               with_lock t (fun () ->
                 t.student_conn <- Some conn;
                 t.status <- Connected;
                 t.error <- None;
                 bump_locked t);
               ignore (send_json_conn t conn (message_to_json (Hello {
                 h_name = name;
                 h_student_id = my_id;
                 h_room = room;
                 h_book = book;
               })));
               student_relay_read_loop t conn ws;
               close_conn conn;
               with_lock t (fun () ->
                 (match t.student_conn with
                  | Some c when c == conn -> t.student_conn <- None
                  | _ -> ());
                 if not t.stop then begin
                   t.status <- Reconnecting;
                   bump_locked t
                 end);
               if not (with_lock t (fun () -> t.stop)) then begin
                 let delay =
                   min 8.0 (0.5 *. (2.0 ** float_of_int (min 3 attempts)))
                 in
                 (try Unix.sleepf delay with _ -> ());
                 if attempts + 1 >= max_retries then
                   set_failed "relay connection lost"
                 else attempt (attempts + 1)
               end)
    end
  in
  attempt 0

let join_student_relay ~(name : string) ~(url : string) ~(room : string)
    ~(book : book_info) : (t, string) result =
  let name = String.trim name in
  let url = String.trim url in
  let room = normalize_room_code room in
  if name = "" then Error "name is empty"
  else
    match Ws_client.parse_url url with
    | Error msg -> Error msg
    | Ok (u : Ws_client.parsed_url) ->
        if not (room_code_valid room) then Error "invalid room code"
        else begin
          let my_id =
            Printf.sprintf "stu-%d-%d" (Unix.getpid ())
              (Random.int 1000000)
          in
          let audio_sock = create_udp_client_socket () in
          let audio_priv, audio_pub = make_audio_identity () in
          let t = {
            role = Student;
            my_name = name;
            my_id;
            room_code = room;
            host = u.pu_host;
            port = u.pu_port;
            transport = Relay_ws;
            relay_url = url;
            relay_ws = None;
            status = Connecting;
            error = None;
            members = [];
            teacher_name = "";
            book;
            teacher_page = 1;
            teacher_total_pages = 0;
            locked = false;
            follow = true;
            remote_highlights = [];
            chat = [];
            hands = [];
            poll = None;
            poll_votes = [];
            poll_stats = None;
            poll_ended = false;
            poll_voted = false;
            poll_my_vote = None;
            quiz = None;
            quiz_submitted = false;
            quiz_answers = [];
            quiz_result = None;
            quiz_stats = None;
            quiz_ended = false;
            submissions = [];
            audio_enabled = false;
            audio_teacher_muted = true;
            audio_all_muted = false;
            audio_allowed_student_id = "";
            audio_allowed_student_name = "";
            audio_muted_ids = [];
            audio_udp_port = 0;
            audio_udp_host = u.pu_host;
            audio_token = "";
            audio_dest = None;
            audio_sock;
            audio_seq = 0;
            audio_in = Queue.create ();
            audio_hello_sent = false;
            audio_codec = "pcmu";
            audio_encrypted = false;
            audio_priv_key = audio_priv;
            audio_pub_key = audio_pub;
            audio_room_key = None;
            audio_teacher_pubkey = "";
            audio_udp_confirmed = false;
            audio_last_udp_ms = 0.0;
            audio_pending_key = None;
            version = 1;
            stop = false;
            server_sock = None;
            student_conn = None;
            teacher_clients = [];
            lock = Mutex.create ();
            write_lock = Mutex.create ();
            poll_lock = Mutex.create ();
            id_counter = ref 0;
          } in
          (match audio_sock with
           | Some _ ->
               ignore (Thread.create (fun () -> audio_udp_client_loop t) ())
           | None -> ());
          ignore (Thread.create (fun () -> student_relay_connect_loop t) ());
          Ok t
        end

(* ── 公共操作 ── *)

let close_session (t : t) : unit =
  let server_sock, student_conn, teacher_clients, relay_ws, audio_sock =
    with_lock t (fun () ->
      t.stop <- true;
      t.status <- Disconnected;
      bump_locked t;
      let ss = t.server_sock in
      t.server_sock <- None;
      let sc = t.student_conn in
      t.student_conn <- None;
      let tc = t.teacher_clients in
      t.teacher_clients <- [];
      let rw = t.relay_ws in
      t.relay_ws <- None;
      let aus = t.audio_sock in
      t.audio_sock <- None;
      t.audio_enabled <- false;
      t.audio_udp_port <- 0;
      t.audio_token <- "";
      Queue.clear t.audio_in;
      (ss, sc, tc, rw, aus))
  in
  (match server_sock with
   | Some s -> (try Unix.shutdown s Unix.SHUTDOWN_ALL with _ -> ());
       (try Unix.close s with _ -> ())
   | None -> ());
  (match student_conn with Some c -> close_conn c | None -> ());
  List.iter close_conn teacher_clients;
  (match relay_ws with
   | Some ws -> (try Ws_client.close ws with _ -> ())
   | None -> ());
  (match audio_sock with
   | Some s -> (try Unix.close s with _ -> ())
   | None -> ())

let leave_session (t : t) : unit =
  (match t.role with
   | Teacher -> broadcast_teacher t Leave
   | Student -> ignore (send_to_student t Leave));
  close_session t

let set_follow (t : t) (follow : bool) : unit =
  with_lock t (fun () -> t.follow <- follow; bump_locked t)

let set_locked (t : t) (locked : bool) : unit =
  with_lock t (fun () -> t.locked <- locked; bump_locked t)

let publish_beacon (t : t) ~(page : int) ~(total_pages : int)
    ~(book : book_info) ~(highlights : highlight list) : unit =
  if t.role = Teacher then begin
    with_lock t (fun () ->
      t.teacher_page <- page;
      t.teacher_total_pages <- total_pages;
      t.book <- book;
      t.remote_highlights <- highlights;
      bump_locked t);
    let locked = with_lock t (fun () -> t.locked) in
    broadcast_teacher t (Beacon {
      b_page = page;
      b_total_pages = total_pages;
      b_book = book;
      b_locked = locked;
      b_highlights = highlights;
    })
  end

let add_chat (t : t) ~(page : int) (text : string) : bool =
  let text = String.trim text in
  if not (chat_text_valid text) then false
  else
    let msg =
      with_lock t (fun () ->
        let id = next_id t in
        {
          c_id = id;
          c_from = t.my_name;
          c_role = (match t.role with Teacher -> "teacher" | Student -> "student");
          c_text = text;
          c_page = page;
          c_ts = Unix.gettimeofday ();
        })
    in
    match t.role with
    | Teacher ->
        with_lock t (fun () -> append_chat_locked t msg);
        broadcast_teacher t (Chat msg);
        true
    | Student ->
        send_to_student t (Chat msg)

let student_submit_quiz (t : t) (answers : answer option list) : bool =
  if t.role <> Student then false
  else
    let info =
      with_lock t (fun () ->
        match t.quiz with
        | Some quiz when not t.quiz_submitted && not t.quiz_ended ->
            let results, score = grade_quiz quiz answers in
            t.quiz_answers <- answers;
            let total = List.length quiz.quiz_questions in
            t.quiz_result <- Some (results, score);
            t.quiz_submitted <- true;
            bump_locked t;
            Some (quiz, results, score, total)
        | _ -> None)
    in
    match info with
    | None -> false
    | Some (quiz, _results, score, total) ->
        let student_id, student_name = with_lock t (fun () -> (t.my_id, t.my_name)) in
        ignore (send_to_student t (Quiz_answer {
          qa_student_id = student_id;
          qa_student_name = student_name;
          qa_quiz_id = quiz.quiz_id;
          qa_answers = answers;
          qa_score = score;
          qa_total = total;
        }));
        true

let teacher_start_quiz (t : t) (quiz : quiz) : unit =
  if t.role = Teacher then begin
    let stats, _ =
      compute_quiz_stats
        ~total_students:(with_lock t (fun () -> List.length t.members)) quiz []
    in
    with_lock t (fun () ->
      t.quiz <- Some quiz;
      t.submissions <- [];
      t.quiz_ended <- false;
      t.quiz_stats <- Some {
        st_quiz_id = quiz.quiz_id;
        st_total_students = List.length t.members;
        st_submissions = 0;
        st_average = 0.0;
        st_per_question = stats;
      };
      bump_locked t);
    broadcast_teacher t (Quiz_start quiz);
    broadcast_teacher t (Quiz_stats {
      qst_quiz_id = quiz.quiz_id;
      qst_total_students = with_lock t (fun () -> List.length t.members);
      qst_submissions = 0;
      qst_average = 0.0;
      qst_per_question = stats;
    })
  end

let teacher_end_quiz (t : t) : unit =
  if t.role = Teacher then begin
    let quiz_id =
      with_lock t (fun () ->
        t.quiz_ended <- true;
        bump_locked t;
        match t.quiz with Some q -> Some q.quiz_id | None -> None)
    in
    match quiz_id with
    | Some id -> broadcast_teacher t (Quiz_end { qe_quiz_id = id })
    | None -> ()
  end

let rec mkdir_p (dir : string) : unit =
  if Sys.file_exists dir then ()
  else begin
    mkdir_p (Filename.dirname dir);
    (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  end

let set_hand_raised (t : t) (up : bool) : bool =
  if t.role = Student then
    send_to_student t (Hand_raise { hr_up = up })
  else false

let clear_hands (t : t) : unit =
  if t.role = Teacher then begin
    with_lock t (fun () -> t.hands <- []; bump_locked t);
    broadcast_teacher t (Hands [])
  end

(* ── 课堂投票 ── *)

let teacher_start_poll (t : t) (poll : poll) : unit =
  if t.role = Teacher then begin
    let question = String.trim poll.poll_question in
    let options =
      List.map String.trim poll.poll_options
      |> List.filter (fun s -> s <> "")
    in
    let raw_id = String.trim poll.poll_id in
    if poll_within_limits ~question ~options
       && text_within_limit max_quiz_id_chars raw_id
    then begin
      with_poll_lock t (fun () ->
        let p, st =
          with_lock t (fun () ->
            let id =
              if raw_id <> "" then raw_id else next_id t
            in
            let p = {
              poll with
              poll_id = id;
              poll_question = question;
              poll_options = options;
            } in
            let st =
              compute_poll_stat ~total_students:(List.length t.members) p []
            in
            t.poll <- Some p;
            t.poll_votes <- [];
            t.poll_stats <- Some st;
            t.poll_ended <- false;
            t.poll_voted <- false;
            t.poll_my_vote <- None;
            bump_locked t;
            (p, st))
        in
        broadcast_teacher t (Poll_start p);
        broadcast_teacher t (Poll_stats st))
    end
  end

let teacher_end_poll (t : t) : unit =
  if t.role = Teacher then
    with_poll_lock t (fun () ->
      match
        with_lock t (fun () ->
          match t.poll with
          | Some p when not t.poll_ended ->
              t.poll_ended <- true;
              bump_locked t;
              Some p.poll_id
          | _ -> None)
      with
      | Some id -> broadcast_teacher t (Poll_end { pe_poll_id = id })
      | None -> ())

let student_vote_poll ?(poll_id = "") (t : t) (options : int list) : bool =
  if t.role <> Student then false
  else
    let info =
      with_lock t (fun () ->
        match t.poll with
        | Some p
          when not t.poll_ended && not t.poll_voted
               && (poll_id = "" || poll_id = p.poll_id) ->
            (match normalize_poll_vote p options with
             | Some opts -> Some (p.poll_id, opts)
             | None -> None)
        | _ -> None)
    in
    match info with
    | None -> false
    | Some (poll_id, opts) ->
        let sent =
          send_to_student t (Poll_vote { pv_poll_id = poll_id; pv_options = opts })
        in
        if sent then
          with_lock t (fun () ->
            t.poll_voted <- true;
            t.poll_my_vote <- Some opts;
            bump_locked t);
        sent

(* ── 课堂记录导出 ── *)

(** 导出课堂记录 Markdown 到数据目录 classroom/<room>/record-<ts>.md *)
let export_classroom_record (t : t) ~(data_dir : string) :
    (string, string) result =
  try
    let snap = snapshot t in
    let quiz, submissions, chat =
      with_lock t (fun () -> (t.quiz, t.submissions, t.chat))
    in
    let dir =
      Filename.concat (Filename.concat data_dir "classroom") snap.snap_room
    in
    mkdir_p dir;
    let ts = Printf.sprintf "%.0f" (Unix.gettimeofday ()) in
    let path = Filename.concat dir ("record-" ^ ts ^ ".md") in
    let buf = Buffer.create 2048 in
    let add fmt =
      Printf.ksprintf (fun s -> Buffer.add_string buf s) fmt
    in
    add "# Classroom Record\n\n";
    add "- Room: %s\n" snap.snap_room;
    add "- Role: %s\n"
      (match snap.snap_role with Teacher -> "teacher" | Student -> "student");
    add "- Name: %s\n" snap.snap_name;
    if String.trim snap.snap_teacher <> "" then
      add "- Teacher: %s\n" snap.snap_teacher;
    if String.trim snap.snap_book.bi_title <> "" then
      add "- Book: %s\n" snap.snap_book.bi_title;
    add "- Page: %d / %d\n" snap.snap_page snap.snap_total_pages;
    add "- Exported: %s\n\n"
      (let tm = Unix.localtime (Unix.gettimeofday ()) in
       Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d"
         (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
         tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec);
    add "## Participants\n\n";
    if snap.snap_members = [] then add "- (none)\n"
    else
      List.iter (fun (m : member) ->
        add "- %s\n" m.m_name) snap.snap_members;
    add "\n## Raised Hands\n\n";
    if snap.snap_hands = [] then add "- (none)\n"
    else
      List.iter (fun (h : hand) ->
        add "- %s\n" h.hand_student_name) snap.snap_hands;
    add "\n## Discussion\n\n";
    if chat = [] then add "- (none)\n"
    else
      List.iter (fun (c : chat_message) ->
        let tm = Unix.localtime c.c_ts in
        add "- [%02d:%02d] %s: %s\n"
          tm.Unix.tm_hour tm.Unix.tm_min c.c_from c.c_text) chat;
    add "\n## Poll\n\n";
    (match snap.snap_poll, snap.snap_poll_stats with
     | None, _ -> add "- (none)\n"
     | Some p, stats ->
         add "### %s\n\n" p.poll_question;
         let counts =
           match stats with Some st -> st.pst_counts | None -> []
         in
         List.iteri (fun i opt ->
           let count = Option.value ~default:0 (List.nth_opt counts i) in
           add "- %c. %s: %d\n"
             (Char.chr (Char.code 'A' + (i mod 26))) opt count)
           p.poll_options;
         let voters, total =
           match stats with
           | Some st -> (st.pst_voters, st.pst_total_students)
           | None -> (0, 0)
         in
         add "\n- Voted: %d / %d\n" voters total;
         add "- Ended: %s\n"
           (if snap.snap_poll_ended then "yes" else "no"));
    add "\n## Quiz\n\n";
    (match quiz with
     | None -> add "- (none)\n"
     | Some q ->
         add "### %s\n\n" q.quiz_title;
         List.iteri (fun i (question : question) ->
           add "%d. %s\n" (i + 1) question.q_prompt) q.quiz_questions;
         add "\n");
    (match quiz, snap.snap_quiz_result with
     | Some q, Some (_, score) ->
         add "- Score: %d / %d\n" score (List.length q.quiz_questions)
     | _ -> ());
    if submissions <> [] then begin
      add "\n### Submissions\n\n";
      List.iter (fun (s : submission) ->
        add "- %s: %d / %d\n"
          s.sub_student_name s.sub_score s.sub_total) submissions
    end;
    let oc = open_out_bin path in
    Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
      Buffer.output_buffer oc buf);
    Ok path
  with exn -> Error (Printexc.to_string exn)

(* ── 测验结果保存 ── *)

let save_teacher_results (t : t) ~(data_dir : string) : (string, string) result =
  if t.role <> Teacher then Error "not a teacher session"
  else
    let snap = snapshot t in
    let quiz, submissions, chat =
      with_lock t (fun () -> (t.quiz, t.submissions, t.chat))
    in
    match quiz with
    | None -> Error "no quiz"
    | Some quiz ->
        try
          let dir =
            Filename.concat (Filename.concat data_dir "classroom")
              snap.snap_room
          in
          mkdir_p dir;
          let path = Filename.concat dir (quiz.quiz_id ^ ".json") in
          let json =
            `Assoc [
              ("room", `String snap.snap_room);
              ("teacher", `String snap.snap_teacher);
              ("book", book_to_json snap.snap_book);
              ("quiz", quiz_to_json quiz);
              ("submissions",
               `List (List.map (fun (s : submission) ->
                 `Assoc [
                   ("student_id", `String s.sub_student_id);
                   ("student_name", `String s.sub_student_name);
                   ("score", `Int s.sub_score);
                   ("total", `Int s.sub_total);
                   ("answers", `List (List.map answer_tagged_to_json s.sub_answers));
                   ("saved_at", `Float (Unix.gettimeofday ()));
                 ]) submissions));
              ("poll",
               (match snap.snap_poll, snap.snap_poll_stats with
                | Some p, Some st ->
                    `Assoc [
                      ("poll", poll_to_json p);
                      ("stats", poll_stat_to_json st);
                      ("ended", `Bool snap.snap_poll_ended);
                    ]
                | Some p, None ->
                    `Assoc [
                      ("poll", poll_to_json p);
                      ("ended", `Bool snap.snap_poll_ended);
                    ]
                | None, _ -> `Null));
              ("chat",
               `List (List.map chat_to_json chat));
            ]
          in
          let oc = open_out_bin path in
          Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
            output_string oc (Yojson.Basic.pretty_to_string json);
            output_char oc '\n');
          Ok path
        with exn -> Error (Printexc.to_string exn)
