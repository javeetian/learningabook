(** OCaml TLS 支持探测与基础配置（跨平台 TLS 客户端基础）。
    TLS 引擎与证书校验使用 ocaml-tls / x509 / ca-certs，不依赖系统专用 TLS 库。 *)

let rng_lock = Mutex.create ()
let rng_ready = ref false

(** 初始化 Mirage_crypto_rng 默认生成器（首次调用时执行一次）。 *)
let ensure_rng () =
  Mutex.lock rng_lock;
  Fun.protect ~finally:(fun () -> Mutex.unlock rng_lock) (fun () ->
    if not !rng_ready then begin
      Mirage_crypto_rng_unix.use_default ();
      rng_ready := true
    end)

(** 使用给定信任锚创建 TLS 客户端配置并设置 SNI/主机名。 *)
let config_for_host ~(host : string) ~(authenticator : X509.Authenticator.t) :
    (Tls.Config.client, string) result =
  match Domain_name.of_string host with
  | Error (`Msg m) -> Error m
  | Ok raw ->
      (match Domain_name.host raw with
       | Error (`Msg m) -> Error m
       | Ok peer_name ->
           (match Tls.Config.client ~authenticator ~peer_name () with
            | Ok cfg -> Ok cfg
            | Error (`Msg m) -> Error m))

(** 操作系统信任库探测（ca-certs：Windows ROOT / macOS Keychain / Linux CA 文件）。 *)
let system_authenticator () : (X509.Authenticator.t, string) result =
  try
    match Ca_certs.authenticator () with
    | Ok auth -> Ok auth
    | Error (`Msg m) -> Error m
  with exn -> Error (Printexc.to_string exn)

let system_trust_available () : (unit, string) result =
  match system_authenticator () with
  | Ok _ -> Ok ()
  | Error msg -> Error msg

(* ── CA 信任策略：系统证书库 + 内置 Mozilla CA bundle 兜底 + 自定义 CA ── *)

let custom_ca_file : string option ref = ref None
let custom_ca_mutex = Mutex.create ()

(** 设置自定义 CA 文件（PEM）；空字符串或 None 表示仅使用系统/内置信任库。 *)
let set_custom_ca_file (path : string option) : unit =
  Mutex.lock custom_ca_mutex;
  custom_ca_file :=
    (match path with
     | Some p ->
         let p = String.trim p in
         if p = "" then None else Some p
     | None -> None);
  Mutex.unlock custom_ca_mutex

let get_custom_ca_file () : string option =
  Mutex.lock custom_ca_mutex;
  let p = !custom_ca_file in
  Mutex.unlock custom_ca_mutex;
  p

let effective_custom_ca_file () : string option =
  match get_custom_ca_file () with
  | Some p -> Some p
  | None ->
      (match Sys.getenv_opt "LABB_CA_FILE" with
       | Some p ->
           let p = String.trim p in
           if p = "" then None else Some p
       | None -> None)

let read_text_file (path : string) : (string, string) result =
  try
    let ic = open_in_bin path in
    Ok
      (Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
         really_input_string ic (in_channel_length ic)))
  with exn -> Error (Printexc.to_string exn)

let load_ca_file (path : string) : (X509.Certificate.t list, string) result =
  if not (Sys.file_exists path) then Error ("CA file not found: " ^ path)
  else
    match read_text_file path with
    | Error msg -> Error ("cannot read CA file: " ^ msg)
    | Ok data ->
        (match X509.Certificate.decode_pem_multiple data with
         | Ok (_ :: _ as certs) -> Ok certs
         | Ok [] -> Error ("CA file contains no certificates: " ^ path)
         | Error (`Msg msg) -> Error ("invalid CA certificate PEM: " ^ msg))

let validate_ca_file (path : string) : (unit, string) result =
  match load_ca_file path with
  | Ok _ -> Ok ()
  | Error msg -> Error msg

let find_bundled_ca_bundle () : string option =
  let rel =
    Filename.concat "assets" (Filename.concat "ca" "cacert.pem")
  in
  let rec find_up start =
    let dir =
      if Sys.file_exists start && not (Sys.is_directory start) then
        Filename.dirname start
      else start
    in
    let candidate = Filename.concat dir rel in
    if Sys.file_exists candidate && not (Sys.is_directory candidate) then
      Some candidate
    else
      let parent = Filename.dirname dir in
      if parent = dir || parent = "" then None else find_up parent
  in
  match find_up Sys.executable_name with
  | Some _ as p -> p
  | None when Sys.file_exists rel -> Some rel
  | None -> find_up (Sys.getcwd ())

let load_system_anchors () : (X509.Certificate.t list, string) result =
  try
    match Ca_certs.trust_anchors () with
    | Error (`Msg msg) -> Error msg
    | Ok pem ->
        if String.trim pem = "" then Error "system trust store is empty"
        else
          (match X509.Certificate.decode_pem_multiple pem with
           | Ok (_ :: _ as certs) -> Ok certs
           | Ok [] -> Error "system trust store contains no certificates"
           | Error (`Msg msg) ->
               Error ("invalid system trust store: " ^ msg))
  with exn -> Error (Printexc.to_string exn)

(** 构建客户端证书校验器：
    1. 优先使用系统信任库（ca-certs，支持 Windows ROOT / macOS Keychain / Linux CA 文件）；
    2. 系统信任库不可用时回退到内置 Mozilla CA bundle（assets/ca/cacert.pem）；
    3. 再叠加自定义 CA 文件（设置 tls_ca_file 或环境变量 LABB_CA_FILE）。 *)
let client_authenticator () : (X509.Authenticator.t, string) result =
  try
    ensure_rng ();
    let base_anchors =
      match load_system_anchors () with
      | Ok certs -> Ok certs
      | Error sys_msg ->
          (match find_bundled_ca_bundle () with
           | None ->
               Error
                 ("system trust store unavailable (" ^ sys_msg
                  ^ "); bundled CA bundle not found")
           | Some path ->
               (match load_ca_file path with
                | Ok certs -> Ok certs
                | Error msg ->
                    Error
                      ("system trust store unavailable (" ^ sys_msg
                       ^ "); bundled CA bundle: " ^ msg)))
    in
    match base_anchors with
    | Error _ as e -> e
    | Ok base ->
        let custom_anchors =
          match effective_custom_ca_file () with
          | None -> Ok []
          | Some path -> load_ca_file path
        in
        (match custom_anchors with
         | Error msg -> Error ("custom CA: " ^ msg)
         | Ok extra ->
             let anchors = base @ extra in
             if anchors = [] then Error "no CA certificates configured"
             else
               let time () = Some (Ptime_clock.now ()) in
               Ok (X509.Authenticator.chain_of_trust ~time anchors))
  with exn -> Error (Printexc.to_string exn)

(** 隔离验证：RNG 初始化、CA 信任策略、TLS 配置与 ClientHello 生成。 *)
let probe () : (string, string) result =
  try
    ensure_rng ();
    match client_authenticator () with
    | Error msg -> Error msg
    | Ok authenticator ->
        (match config_for_host ~host:"localhost" ~authenticator with
         | Error msg -> Error msg
         | Ok config ->
             let _state, hello = Tls.Engine.client config in
             if String.length hello = 0 then Error "empty TLS ClientHello"
             else Ok "tls-engine-ok")
  with exn -> Error (Printexc.to_string exn)
