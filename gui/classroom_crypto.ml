(** 课堂实时语音加密：X25519 密钥交换 + HKDF-SHA256 + AES-256-GCM。
    - 教师生成随机 256-bit 房间音频密钥，并用每名学生的 X25519 公钥封装后经控制通道单播下发；
    - 中继只转发密文音频帧，无法解密；音频帧 nonce 由发送者 ID 哈希 + 单调 seq 组成，AAD 绑定帧头元数据；
    - 控制通道本身仍由现有 TCP/WSS 保护（公网使用 wss://）。 *)

module X25519 = Mirage_crypto_ec.X25519
module Gcm = Mirage_crypto.AES.GCM

let ensure_rng () = Tls_support.ensure_rng ()

let generate_key () : string =
  ensure_rng ();
  Mirage_crypto_rng.generate 32

let generate_nonce () : string =
  ensure_rng ();
  Mirage_crypto_rng.generate 12

(* ── Base64（标准字母表，带 = 填充） ── *)

let b64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let b64_encode (s : string) : string =
  let n = String.length s in
  let b = Buffer.create ((n + 2) / 3 * 4) in
  let i = ref 0 in
  while !i < n do
    let b0 = Char.code s.[!i] in
    let b1 = if !i + 1 < n then Char.code s.[!i + 1] else 0 in
    let b2 = if !i + 2 < n then Char.code s.[!i + 2] else 0 in
    Buffer.add_char b b64_alphabet.[b0 lsr 2];
    Buffer.add_char b b64_alphabet.[((b0 land 3) lsl 4) lor (b1 lsr 4)];
    if !i + 1 < n then
      Buffer.add_char b
        b64_alphabet.[((b1 land 15) lsl 2) lor (b2 lsr 6)]
    else Buffer.add_char b '=';
    if !i + 2 < n then Buffer.add_char b b64_alphabet.[b2 land 63]
    else Buffer.add_char b '=';
    i := !i + 3
  done;
  Buffer.contents b

let b64_val (c : char) : int =
  if c >= 'A' && c <= 'Z' then Char.code c - Char.code 'A'
  else if c >= 'a' && c <= 'z' then Char.code c - Char.code 'a' + 26
  else if c >= '0' && c <= '9' then Char.code c - Char.code '0' + 52
  else if c = '+' then 62
  else if c = '/' then 63
  else if c = '=' then -2
  else -1

let b64_decode (s : string) : string option =
  let n = String.length s in
  if n mod 4 <> 0 then None
  else
    let b = Buffer.create (n / 4 * 3) in
    let ok = ref true in
    let i = ref 0 in
    while !i < n && !ok do
      let c0 = b64_val s.[!i] in
      let c1 = b64_val s.[!i + 1] in
      let c2 = b64_val s.[!i + 2] in
      let c3 = b64_val s.[!i + 3] in
      if c0 < 0 || c1 < 0 then ok := false
      else begin
        Buffer.add_char b (Char.chr ((c0 lsl 2) lor (c1 lsr 4)));
        if c2 = -2 then begin
          if c3 <> -2 || !i + 4 <> n then ok := false
        end else if c2 < 0 then ok := false
        else begin
          Buffer.add_char b
            (Char.chr (((c1 land 15) lsl 4) lor (c2 lsr 2)));
          if c3 = -2 then begin
            if !i + 4 <> n then ok := false
          end else if c3 < 0 then ok := false
          else begin
            Buffer.add_char b (Char.chr (((c2 land 3) lsl 6) lor c3));
            if !i + 4 = n then ()
          end
        end
      end;
      i := !i + 4
    done;
    if !ok then Some (Buffer.contents b) else None

(* ── HKDF-SHA256 ── *)

let sha256_raw (s : string) : string =
  Digestif.SHA256.(to_raw_string (digest_string s))

let hmac_sha256 ~(key : string) (data : string) : string =
  let key =
    if String.length key > 64 then sha256_raw key else key
  in
  let key = key ^ String.make (max 0 (64 - String.length key)) '\000' in
  let ipad = Bytes.create 64 and opad = Bytes.create 64 in
  for i = 0 to 63 do
    let k = Char.code key.[i] in
    Bytes.set ipad i (Char.chr (k lxor 0x36));
    Bytes.set opad i (Char.chr (k lxor 0x5c))
  done;
  let inner =
    Digestif.SHA256.(
      to_raw_string
        (digest_string (Bytes.unsafe_to_string ipad ^ data)))
  in
  Digestif.SHA256.(
    to_raw_string (digest_string (Bytes.unsafe_to_string opad ^ inner)))

let hkdf_sha256 ~(salt : string) ~(info : string) ~(len : int)
    (ikm : string) : string =
  let salt = if salt = "" then String.make 32 '\000' else salt in
  let prk = hmac_sha256 ~key:salt ikm in
  let out = Buffer.create (max len 32) in
  let t = ref "" in
  let counter = ref 1 in
  while Buffer.length out < len && !counter <= 255 do
    let data =
      !t ^ info ^ String.make 1 (Char.chr !counter)
    in
    t := hmac_sha256 ~key:prk data;
    Buffer.add_string out !t;
    incr counter
  done;
  let s = Buffer.contents out in
  if String.length s >= len then String.sub s 0 len else s

(* ── AES-256-GCM ── *)

let aead_encrypt ~(key : string) ~(nonce : string)
    ~(adata : string) (plaintext : string) : string option =
  try
    let k = Gcm.of_secret key in
    Some (Gcm.authenticate_encrypt ~key:k ~nonce ~adata plaintext)
  with _ -> None

let aead_decrypt ~(key : string) ~(nonce : string)
    ~(adata : string) (ciphertext : string) : string option =
  try
    let k = Gcm.of_secret key in
    Gcm.authenticate_decrypt ~key:k ~nonce ~adata ciphertext
  with _ -> None

(* ── X25519 与房间音频密钥封装 ── *)

let x25519_gen_key () : (string * string) option =
  try
    ensure_rng ();
    let secret, pub = X25519.gen_key () in
    Some (X25519.secret_to_octets secret, pub)
  with _ -> None

let x25519_shared ~(priv : string) ~(pub : string) : string option =
  try
    match X25519.secret_of_octets priv with
    | Ok (secret, _) ->
        (match X25519.key_exchange secret pub with
         | Ok shared -> Some shared
         | Error _ -> None)
    | Error _ -> None
  with _ -> None

let x25519_pub_of_priv (priv : string) : string option =
  try
    match X25519.secret_of_octets priv with
    | Ok (_, pub) -> Some pub
    | Error _ -> None
  with _ -> None

let wrap_info ~room ~student_id ~student_pub_raw ~teacher_pub_raw =
  "labb-audio-wrap-v1\000" ^ room ^ "\000" ^ student_id ^ "\000"
  ^ student_pub_raw ^ "\000" ^ teacher_pub_raw

let wrap_room_key ~(teacher_priv : string) ~(student_pub_b64 : string)
    ~(student_id : string) ~(room : string) ~(key : string) :
    (string * string, string) result =
  match b64_decode student_pub_b64 with
  | None -> Error "invalid student public key"
  | Some student_pub_raw ->
      (match x25519_pub_of_priv teacher_priv with
       | None -> Error "invalid teacher private key"
       | Some teacher_pub_raw ->
           (match x25519_shared ~priv:teacher_priv ~pub:student_pub_raw with
            | None -> Error "key exchange failed"
            | Some shared ->
                let wrap_key =
                  hkdf_sha256 ~salt:"labb-audio-salt-v1"
                    ~info:(wrap_info ~room ~student_id ~student_pub_raw
                              ~teacher_pub_raw)
                    ~len:32 shared
                in
                let nonce = generate_nonce () in
                let adata = "labb-audio-key-v1\000" ^ room ^ "\000" ^ student_id in
                (match aead_encrypt ~key:wrap_key ~nonce ~adata key with
                 | None -> Error "encrypt room key failed"
                 | Some wrapped ->
                     Ok (b64_encode nonce, b64_encode wrapped))))

let unwrap_room_key ~(student_priv : string) ~(teacher_pub_b64 : string)
    ~(student_id : string) ~(room : string) ~(nonce_b64 : string)
    ~(wrapped_b64 : string) : (string, string) result =
  match b64_decode teacher_pub_b64, b64_decode nonce_b64,
        b64_decode wrapped_b64 with
  | Some teacher_pub_raw, Some nonce, Some wrapped ->
      (match x25519_pub_of_priv student_priv with
       | None -> Error "invalid student private key"
       | Some student_pub_raw ->
           (match x25519_shared ~priv:student_priv ~pub:teacher_pub_raw with
            | None -> Error "key exchange failed"
            | Some shared ->
                let wrap_key =
                  hkdf_sha256 ~salt:"labb-audio-salt-v1"
                    ~info:(wrap_info ~room ~student_id ~student_pub_raw
                              ~teacher_pub_raw)
                    ~len:32 shared
                in
                let adata = "labb-audio-key-v1\000" ^ room ^ "\000" ^ student_id in
                (match aead_decrypt ~key:wrap_key ~nonce ~adata wrapped with
                 | Some key when String.length key = 32 -> Ok key
                 | Some _ -> Error "invalid room key length"
                 | None -> Error "cannot decrypt room key")))
  | _ -> Error "invalid key message encoding"

(** 音频帧 nonce：SHA-256(speaker) 前 8 字节 + seq 大端 4 字节（共 12 字节，
    每个发送者的 seq 单调递增，因此同一房间密钥下 nonce 不重复）。 *)
let audio_nonce ~(speaker : string) ~(seq : int) : string =
  let h = Digestif.SHA256.(to_raw_string (digest_string speaker)) in
  let b = Bytes.create 12 in
  Bytes.blit_string h 0 b 0 8;
  let s = seq land 0xFFFFFFFF in
  Bytes.set b 8 (Char.chr ((s lsr 24) land 0xFF));
  Bytes.set b 9 (Char.chr ((s lsr 16) land 0xFF));
  Bytes.set b 10 (Char.chr ((s lsr 8) land 0xFF));
  Bytes.set b 11 (Char.chr (s land 0xFF));
  Bytes.unsafe_to_string b
