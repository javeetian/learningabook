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

(** 隔离验证：RNG 初始化、系统信任库、TLS 配置与 ClientHello 生成。 *)
let probe () : (string, string) result =
  try
    ensure_rng ();
    let time = fun () -> Some (Ptime_clock.now ()) in
    let authenticator = X509.Authenticator.chain_of_trust ~time [] in
    match config_for_host ~host:"localhost" ~authenticator with
    | Error msg -> Error msg
    | Ok config ->
        let _state, hello = Tls.Engine.client config in
        if String.length hello = 0 then Error "empty TLS ClientHello"
        else
          match system_trust_available () with
          | Ok () -> Ok "tls-engine-ok"
          | Error msg -> Error ("system trust store: " ^ msg)
  with exn -> Error (Printexc.to_string exn)
