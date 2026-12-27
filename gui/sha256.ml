(** 纯 OCaml SHA-256 实现：用于校验外部插件入口文件完整性。 *)

let k = [|
  0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l;
  0x3956c25bl; 0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l;
  0xd807aa98l; 0x12835b01l; 0x243185bel; 0x550c7dc3l;
  0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l; 0xc19bf174l;
  0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl;
  0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal;
  0x983e5152l; 0xa831c66dl; 0xb00327c8l; 0xbf597fc7l;
  0xc6e00bf3l; 0xd5a79147l; 0x06ca6351l; 0x14292967l;
  0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl; 0x53380d13l;
  0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
  0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l;
  0xd192e819l; 0xd6990624l; 0xf40e3585l; 0x106aa070l;
  0x19a4c116l; 0x1e376c08l; 0x2748774cl; 0x34b0bcb5l;
  0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl; 0x682e6ff3l;
  0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l;
  0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l;
|]

let rotr (x : int32) (n : int) : int32 =
  Int32.logor (Int32.shift_right_logical x n)
    (Int32.shift_left x (32 - n))

let digest_string (msg : string) : string =
  let len = String.length msg in
  let total = ((len + 9 + 63) / 64) * 64 in
  let buf = Bytes.make total '\000' in
  Bytes.blit_string msg 0 buf 0 len;
  Bytes.set buf len '\x80';
  let bit_len = Int64.mul (Int64.of_int len) 8L in
  for i = 0 to 7 do
    let shift = (7 - i) * 8 in
    let byte =
      Int64.to_int
        (Int64.logand (Int64.shift_right_logical bit_len shift) 0xFFL)
    in
    Bytes.set buf (total - 8 + i) (Char.chr byte)
  done;
  let h = [|
    0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al;
    0x510e527fl; 0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l;
  |] in
  let w = Array.make 64 0l in
  let blocks = total / 64 in
  for blk = 0 to blocks - 1 do
    let off = blk * 64 in
    for i = 0 to 15 do
      let j = off + 4 * i in
      let b0 = Int32.of_int (Char.code (Bytes.get buf j)) in
      let b1 = Int32.of_int (Char.code (Bytes.get buf (j + 1))) in
      let b2 = Int32.of_int (Char.code (Bytes.get buf (j + 2))) in
      let b3 = Int32.of_int (Char.code (Bytes.get buf (j + 3))) in
      w.(i) <-
        Int32.logor
          (Int32.logor (Int32.shift_left b0 24) (Int32.shift_left b1 16))
          (Int32.logor (Int32.shift_left b2 8) b3)
    done;
    for i = 16 to 63 do
      let s0 =
        Int32.logxor
          (Int32.logxor (rotr w.(i - 15) 7) (rotr w.(i - 15) 18))
          (Int32.shift_right_logical w.(i - 15) 3)
      in
      let s1 =
        Int32.logxor
          (Int32.logxor (rotr w.(i - 2) 17) (rotr w.(i - 2) 19))
          (Int32.shift_right_logical w.(i - 2) 10)
      in
      w.(i) <-
        Int32.add (Int32.add w.(i - 16) s0)
          (Int32.add w.(i - 7) s1)
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2)
    and d = ref h.(3) and e = ref h.(4) and f = ref h.(5)
    and g = ref h.(6) and hh = ref h.(7) in
    for i = 0 to 63 do
      let s1 =
        Int32.logxor
          (Int32.logxor (rotr !e 6) (rotr !e 11)) (rotr !e 25)
      in
      let ch =
        Int32.logxor (Int32.logand !e !f)
          (Int32.logand (Int32.lognot !e) !g)
      in
      let temp1 =
        Int32.add
          (Int32.add (Int32.add !hh s1) (Int32.add ch k.(i)))
          w.(i)
      in
      let s0 =
        Int32.logxor
          (Int32.logxor (rotr !a 2) (rotr !a 13)) (rotr !a 22)
      in
      let maj =
        Int32.logxor
          (Int32.logxor (Int32.logand !a !b) (Int32.logand !a !c))
          (Int32.logand !b !c)
      in
      let temp2 = Int32.add s0 maj in
      hh := !g;
      g := !f;
      f := !e;
      e := Int32.add !d temp1;
      d := !c;
      c := !b;
      b := !a;
      a := Int32.add temp1 temp2
    done;
    h.(0) <- Int32.add h.(0) !a;
    h.(1) <- Int32.add h.(1) !b;
    h.(2) <- Int32.add h.(2) !c;
    h.(3) <- Int32.add h.(3) !d;
    h.(4) <- Int32.add h.(4) !e;
    h.(5) <- Int32.add h.(5) !f;
    h.(6) <- Int32.add h.(6) !g;
    h.(7) <- Int32.add h.(7) !hh
  done;
  let out = Bytes.create 32 in
  for i = 0 to 7 do
    let v = h.(i) in
    for j = 0 to 3 do
      let shift = (3 - j) * 8 in
      let byte =
        Int32.to_int
          (Int32.logand (Int32.shift_right_logical v shift) 0xFFl)
      in
      Bytes.set out (i * 4 + j) (Char.chr byte)
    done
  done;
  Bytes.to_string out

let hex_of_string (raw : string) : string =
  let n = String.length raw in
  let out = Bytes.create (n * 2) in
  let digits = "0123456789abcdef" in
  for i = 0 to n - 1 do
    let b = Char.code raw.[i] in
    Bytes.set out (i * 2) digits.[b lsr 4];
    Bytes.set out (i * 2 + 1) digits.[b land 0xF]
  done;
  Bytes.to_string out

let digest_string_hex (s : string) : string =
  hex_of_string (digest_string s)

let digest_file (path : string) : string =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    let len = in_channel_length ic in
    digest_string (really_input_string ic len))

let digest_file_hex (path : string) : string =
  hex_of_string (digest_file path)
