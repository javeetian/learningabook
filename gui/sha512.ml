(** 纯 OCaml SHA-512 实现（用于 Ed25519 插件包签名校验）。 *)

let k : int64 array = [|
  0x428a2f98d728ae22L; 0x7137449123ef65cdL; 0xb5c0fbcfec4d3b2fL;
  0xe9b5dba58189dbbcL; 0x3956c25bf348b538L; 0x59f111f1b605d019L;
  0x923f82a4af194f9bL; 0xab1c5ed5da6d8118L; 0xd807aa98a3030242L;
  0x12835b0145706fbeL; 0x243185be4ee4b28cL; 0x550c7dc3d5ffb4e2L;
  0x72be5d74f27b896fL; 0x80deb1fe3b1696b1L; 0x9bdc06a725c71235L;
  0xc19bf174cf692694L; 0xe49b69c19ef14ad2L; 0xefbe4786384f25e3L;
  0x0fc19dc68b8cd5b5L; 0x240ca1cc77ac9c65L; 0x2de92c6f592b0275L;
  0x4a7484aa6ea6e483L; 0x5cb0a9dcbd41fbd4L; 0x76f988da831153b5L;
  0x983e5152ee66dfabL; 0xa831c66d2db43210L; 0xb00327c898fb213fL;
  0xbf597fc7beef0ee4L; 0xc6e00bf33da88fc2L; 0xd5a79147930aa725L;
  0x06ca6351e003826fL; 0x142929670a0e6e70L; 0x27b70a8546d22ffcL;
  0x2e1b21385c26c926L; 0x4d2c6dfc5ac42aedL; 0x53380d139d95b3dfL;
  0x650a73548baf63deL; 0x766a0abb3c77b2a8L; 0x81c2c92e47edaee6L;
  0x92722c851482353bL; 0xa2bfe8a14cf10364L; 0xa81a664bbc423001L;
  0xc24b8b70d0f89791L; 0xc76c51a30654be30L; 0xd192e819d6ef5218L;
  0xd69906245565a910L; 0xf40e35855771202aL; 0x106aa07032bbd1b8L;
  0x19a4c116b8d2d0c8L; 0x1e376c085141ab53L; 0x2748774cdf8eeb99L;
  0x34b0bcb5e19b48a8L; 0x391c0cb3c5c95a63L; 0x4ed8aa4ae3418acbL;
  0x5b9cca4f7763e373L; 0x682e6ff3d6b2b8a3L; 0x748f82ee5defb2fcL;
  0x78a5636f43172f60L; 0x84c87814a1f0ab72L; 0x8cc702081a6439ecL;
  0x90befffa23631e28L; 0xa4506cebde82bde9L; 0xbef9a3f7b2c67915L;
  0xc67178f2e372532bL; 0xca273eceea26619cL; 0xd186b8c721c0c207L;
  0xeada7dd6cde0eb1eL; 0xf57d4f7fee6ed178L; 0x06f067aa72176fbaL;
  0x0a637dc5a2c898a6L; 0x113f9804bef90daeL; 0x1b710b35131c471bL;
  0x28db77f523047d84L; 0x32caab7b40c72493L; 0x3c9ebe0a15c9bebcL;
  0x431d67c49c100d4cL; 0x4cc5d4becb3e42b6L; 0x597f299cfc657e2aL;
  0x5fcb6fab3ad6faecL; 0x6c44198c4a475817L;
|]

let rotr x n =
  Int64.logor (Int64.shift_right_logical x n) (Int64.shift_left x (64 - n))

let ch x y z =
  Int64.logxor (Int64.logand x y) (Int64.logand (Int64.lognot x) z)

let maj x y z =
  Int64.logxor
    (Int64.logxor (Int64.logand x y) (Int64.logand x z))
    (Int64.logand y z)

let big_sigma0 x =
  Int64.logxor (rotr x 28) (Int64.logxor (rotr x 34) (rotr x 39))

let big_sigma1 x =
  Int64.logxor (rotr x 14) (Int64.logxor (rotr x 18) (rotr x 41))

let small_sigma0 x =
  Int64.logxor (rotr x 1)
    (Int64.logxor (rotr x 8) (Int64.shift_right_logical x 7))

let small_sigma1 x =
  Int64.logxor (rotr x 19)
    (Int64.logxor (rotr x 61) (Int64.shift_right_logical x 6))

let init_state = [|
  0x6a09e667f3bcc908L; 0xbb67ae8584caa73bL; 0x3c6ef372fe94f82bL;
  0xa54ff53a5f1d36f1L; 0x510e527fade682d1L; 0x9b05688c2b3e6c1fL;
  0x1f83d9abfb41bd6bL; 0x5be0cd19137e2179L;
|]

let load_be64 (s : string) (off : int) : int64 =
  let get i = Int64.of_int (Char.code s.[off + i]) in
  let acc = ref 0L in
  for i = 0 to 7 do
    acc := Int64.logor (Int64.shift_left !acc 8) (get i)
  done;
  !acc

let store_be64 (buf : bytes) (off : int) (v : int64) : unit =
  for i = 0 to 7 do
    let shift = (7 - i) * 8 in
    let byte = Int64.to_int (Int64.logand (Int64.shift_right_logical v shift) 0xffL) in
    Bytes.set buf (off + i) (Char.chr byte)
  done

let digest_string (msg : string) : string =
  let len = String.length msg in
  (* 填充到 128 的倍数：消息 + 0x80 + 零 + 16 字节长度 *)
  let rem = (len + 1) mod 128 in
  let pad_zero = if rem <= 112 then 112 - rem else 128 - rem + 112 in
  let total = len + 1 + pad_zero + 16 in
  let buf = Bytes.make total '\000' in
  Bytes.blit_string msg 0 buf 0 len;
  Bytes.set buf len '\x80';
  let bit_len_low = Int64.mul (Int64.of_int len) 8L in
  let bit_len_high = Int64.shift_right_logical (Int64.of_int len) 61 in
  store_be64 buf (total - 16) bit_len_high;
  store_be64 buf (total - 8) bit_len_low;
  let h = Array.copy init_state in
  let w = Array.make 80 0L in
  let a = ref 0L and b = ref 0L and c = ref 0L and d = ref 0L in
  let e = ref 0L and f = ref 0L and g = ref 0L and hh = ref 0L in
  let blocks = total / 128 in
  for blk = 0 to blocks - 1 do
    let off = blk * 128 in
    for i = 0 to 15 do
      w.(i) <- load_be64 (Bytes.unsafe_to_string buf) (off + i * 8)
    done;
    for i = 16 to 79 do
      let w15 = w.(i - 15) and w2 = w.(i - 2) in
      w.(i) <-
        Int64.add
          (Int64.add (small_sigma1 w2) w.(i - 7))
          (Int64.add (small_sigma0 w15) w.(i - 16))
    done;
    a := h.(0); b := h.(1); c := h.(2); d := h.(3);
    e := h.(4); f := h.(5); g := h.(6); hh := h.(7);
    for i = 0 to 79 do
      let t1 =
        Int64.add !hh
          (Int64.add (big_sigma1 !e)
             (Int64.add (ch !e !f !g)
                (Int64.add k.(i) w.(i))))
      in
      let t2 = Int64.add (big_sigma0 !a) (maj !a !b !c) in
      hh := !g; g := !f; f := !e;
      e := Int64.add !d t1;
      d := !c; c := !b; b := !a;
      a := Int64.add t1 t2
    done;
    h.(0) <- Int64.add h.(0) !a;
    h.(1) <- Int64.add h.(1) !b;
    h.(2) <- Int64.add h.(2) !c;
    h.(3) <- Int64.add h.(3) !d;
    h.(4) <- Int64.add h.(4) !e;
    h.(5) <- Int64.add h.(5) !f;
    h.(6) <- Int64.add h.(6) !g;
    h.(7) <- Int64.add h.(7) !hh
  done;
  let out = Bytes.create 64 in
  for i = 0 to 7 do
    store_be64 out (i * 8) h.(i)
  done;
  Bytes.unsafe_to_string out

let hex_char = "0123456789abcdef"

let hex_of_string (s : string) : string =
  let out = Bytes.create (String.length s * 2) in
  String.iteri (fun i c ->
    let v = Char.code c in
    Bytes.set out (i * 2) hex_char.[v lsr 4];
    Bytes.set out (i * 2 + 1) hex_char.[v land 0xf]
  ) s;
  Bytes.unsafe_to_string out

let digest_string_hex (s : string) : string = hex_of_string (digest_string s)

let digest_file (path : string) : string =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    let len = in_channel_length ic in
    digest_string (really_input_string ic len))
