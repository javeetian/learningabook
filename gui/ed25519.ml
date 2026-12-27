(** 纯 OCaml Ed25519 签名实现（基于 TweetNaCl 的 16x16 位域元素算法），
    用于验证插件包签名（manifest.signature）。 *)

type gf = int64 array

let gf_of_ints (xs : int array) : gf =
  Array.map Int64.of_int xs

let gf_zero () : gf = Array.make 16 0L

let gf_one () : gf =
  let a = Array.make 16 0L in
  a.(0) <- 1L;
  a

let d_const : gf = gf_of_ints [|
  0x78a3; 0x1359; 0x4dca; 0x75eb; 0xd8ab; 0x4141; 0x0a4d; 0x0070;
  0xe898; 0x7779; 0x4079; 0x8cc7; 0xfe73; 0x2b6f; 0x6cee; 0x5203;
|]

let d2_const : gf = gf_of_ints [|
  0xf159; 0x26b2; 0x9b94; 0xebd6; 0xb156; 0x8283; 0x149a; 0x00e0;
  0xd130; 0xeef3; 0x80f2; 0x198e; 0xfce7; 0x56df; 0xd9dc; 0x2406;
|]

let x_const : gf = gf_of_ints [|
  0xd51a; 0x8f25; 0x2d60; 0xc956; 0xa7b2; 0x9525; 0xc760; 0x692c;
  0xdc5c; 0xfdd6; 0xe231; 0xc0a4; 0x53fe; 0xcd6e; 0x36d3; 0x2169;
|]

let y_const : gf = gf_of_ints [|
  0x6658; 0x6666; 0x6666; 0x6666; 0x6666; 0x6666; 0x6666; 0x6666;
  0x6666; 0x6666; 0x6666; 0x6666; 0x6666; 0x6666; 0x6666; 0x6666;
|]

let i_const : gf = gf_of_ints [|
  0xa0b0; 0x4a0e; 0x1b27; 0xc4ee; 0xe478; 0xad2f; 0x1806; 0x2f43;
  0xd7a7; 0x3dfb; 0x0099; 0x2b4d; 0xdf0b; 0x4fc1; 0x2480; 0x2b83;
|]

let l_const : int64 array = [|
  0xedL; 0xd3L; 0xf5L; 0x5cL; 0x1aL; 0x63L; 0x12L; 0x58L;
  0xd6L; 0x9cL; 0xf7L; 0xa2L; 0xdeL; 0xf9L; 0xdeL; 0x14L;
  0L; 0L; 0L; 0L; 0L; 0L; 0L; 0L;
  0L; 0L; 0L; 0L; 0L; 0L; 0L; 0x10L;
|]

let g_a (o : gf) (a : gf) (b : gf) : unit =
  for i = 0 to 15 do
    o.(i) <- Int64.add a.(i) b.(i)
  done

let g_z (o : gf) (a : gf) (b : gf) : unit =
  for i = 0 to 15 do
    o.(i) <- Int64.sub a.(i) b.(i)
  done

let car25519 (o : gf) : unit =
  for i = 0 to 15 do
    o.(i) <- Int64.add o.(i) (Int64.shift_left 1L 16);
    let c = Int64.shift_right o.(i) 16 in
    let idx = if i < 15 then i + 1 else 0 in
    let delta =
      if i = 15 then
        Int64.mul 38L (Int64.sub c 1L)
      else Int64.sub c 1L
    in
    o.(idx) <- Int64.add o.(idx) delta;
    o.(i) <- Int64.sub o.(i) (Int64.shift_left c 16)
  done

let sel25519 (p : gf) (q : gf) (b : int) : unit =
  let c = if b <> 0 then -1L else 0L in
  for i = 0 to 15 do
    let t = Int64.logand c (Int64.logxor p.(i) q.(i)) in
    p.(i) <- Int64.logxor p.(i) t;
    q.(i) <- Int64.logxor q.(i) t
  done

let g_m (o : gf) (a : gf) (b : gf) : unit =
  let t = Array.make 31 0L in
  for i = 0 to 15 do
    let ai = a.(i) in
    for j = 0 to 15 do
      t.(i + j) <- Int64.add t.(i + j) (Int64.mul ai b.(j))
    done
  done;
  for i = 0 to 14 do
    t.(i) <- Int64.add t.(i) (Int64.mul 38L t.(i + 16))
  done;
  for i = 0 to 15 do
    o.(i) <- t.(i)
  done;
  car25519 o;
  car25519 o

let g_s (o : gf) (a : gf) : unit = g_m o a a

let pack25519 (n : gf) : string =
  let t = Array.copy n in
  car25519 t;
  car25519 t;
  car25519 t;
  let m = Array.make 16 0L in
  for _ = 1 to 2 do
    m.(0) <- Int64.sub t.(0) 0xffedL;
    for i = 1 to 14 do
      m.(i) <-
        Int64.sub (Int64.sub t.(i) 0xffffL)
          (Int64.logand (Int64.shift_right m.(i - 1) 16) 1L);
      m.(i - 1) <- Int64.logand m.(i - 1) 0xffffL
    done;
    m.(15) <-
      Int64.sub (Int64.sub t.(15) 0x7fffL)
        (Int64.logand (Int64.shift_right m.(14) 16) 1L);
    let b =
      Int64.to_int
        (Int64.logand (Int64.shift_right m.(15) 16) 1L)
    in
    m.(14) <- Int64.logand m.(14) 0xffffL;
    sel25519 t m (1 - b)
  done;
  let buf = Bytes.create 32 in
  for i = 0 to 15 do
    Bytes.set buf (2 * i)
      (Char.chr (Int64.to_int (Int64.logand t.(i) 0xffL)));
    Bytes.set buf (2 * i + 1)
      (Char.chr
         (Int64.to_int (Int64.logand (Int64.shift_right t.(i) 8) 0xffL)))
  done;
  Bytes.unsafe_to_string buf

let unpack25519 (s : string) : gf =
  let o = Array.make 16 0L in
  for i = 0 to 15 do
    let lo = Char.code s.[2 * i] in
    let hi = Char.code s.[2 * i + 1] in
    o.(i) <- Int64.of_int (lo + (hi lsl 8))
  done;
  o.(15) <- Int64.logand o.(15) 0x7fffL;
  o

let inv25519 (i : gf) : gf =
  let c = Array.copy i in
  for a = 253 downto 0 do
    g_s c c;
    if a <> 2 && a <> 4 then g_m c c i
  done;
  c

let pow2523 (i : gf) : gf =
  let c = Array.copy i in
  for a = 250 downto 0 do
    g_s c c;
    if a <> 1 then g_m c c i
  done;
  c

let verify_32 (x : string) (y : string) : int =
  if String.length x <> 32 || String.length y <> 32 then -1
  else begin
    let d = ref 0 in
    for i = 0 to 31 do
      d := !d lor (Char.code x.[i] lxor Char.code y.[i])
    done;
    if !d = 0 then 0 else -1
  end

let neq25519 (a : gf) (b : gf) : bool =
  verify_32 (pack25519 a) (pack25519 b) <> 0

let par25519 (a : gf) : int =
  Char.code (pack25519 a).[0] land 1

type point = gf array

let point_zero () : point =
  [| gf_zero (); gf_one (); gf_one (); gf_zero () |]

let point_copy (p : point) : point =
  Array.init 4 (fun i -> Array.copy p.(i))

let cswap (p : point) (q : point) (b : int) : unit =
  for i = 0 to 3 do
    sel25519 p.(i) q.(i) b
  done

let point_add (p : point) (q : point) : unit =
  let a = gf_zero () in
  let b = gf_zero () in
  let c = gf_zero () in
  let d = gf_zero () in
  let t = gf_zero () in
  let e = gf_zero () in
  let f = gf_zero () in
  let g = gf_zero () in
  let h = gf_zero () in
  g_z a p.(1) p.(0);
  g_z t q.(1) q.(0);
  g_m a a t;
  g_a b p.(0) p.(1);
  g_a t q.(0) q.(1);
  g_m b b t;
  g_m c p.(3) q.(3);
  g_m c c d2_const;
  g_m d p.(2) q.(2);
  g_a d d d;
  g_z e b a;
  g_z f d c;
  g_a g d c;
  g_a h b a;
  g_m p.(0) e f;
  g_m p.(1) h g;
  g_m p.(2) g f;
  g_m p.(3) e h

let pack (p : point) : string =
  let zi = inv25519 p.(2) in
  let tx = Array.make 16 0L in
  let ty = Array.make 16 0L in
  g_m tx p.(0) zi;
  g_m ty p.(1) zi;
  let r = Bytes.of_string (pack25519 ty) in
  let parity = par25519 tx in
  Bytes.set r 31
    (Char.chr (Char.code (Bytes.get r 31) lxor (parity lsl 7)));
  Bytes.unsafe_to_string r

let scalarmult (q : point) (s : string) : point =
  let p = point_zero () in
  let q = point_copy q in
  for i = 255 downto 0 do
    let b = ((Char.code s.[i / 8]) lsr (i land 7)) land 1 in
    cswap p q b;
    point_add q p;
    point_add p p;
    cswap p q b
  done;
  p

let scalarbase (s : string) : point =
  let q =
    [| Array.copy x_const; Array.copy y_const; gf_one (); gf_zero () |]
  in
  g_m q.(3) x_const y_const;
  scalarmult q s

let unpackneg (pk : string) : point option =
  if String.length pk <> 32 then None
  else begin
    let r = [| gf_zero (); gf_zero (); gf_one (); gf_zero () |] in
    unpack25519 pk |> fun v -> r.(1) <- v;
    let num = Array.make 16 0L in
    let den = Array.make 16 0L in
    let t = Array.make 16 0L in
    g_s num r.(1);
    g_m den num d_const;
    g_z num num r.(2);
    g_a den r.(2) den;
    let den2 = Array.make 16 0L in
    let den4 = Array.make 16 0L in
    let den6 = Array.make 16 0L in
    g_s den2 den;
    g_s den4 den2;
    g_m den6 den4 den2;
    g_m t den6 num;
    g_m t t den;
    let t2 = pow2523 t in
    g_m t2 t2 num;
    g_m t2 t2 den;
    g_m t2 t2 den;
    r.(0) <- Array.make 16 0L;
    g_m r.(0) t2 den;
    let chk = Array.make 16 0L in
    g_s chk r.(0);
    g_m chk chk den;
    if neq25519 chk num then g_m r.(0) r.(0) i_const;
    g_s chk r.(0);
    g_m chk chk den;
    if neq25519 chk num then None
    else begin
      if par25519 r.(0) = (Char.code pk.[31] lsr 7) then
        g_z r.(0) (gf_zero ()) r.(0);
      g_m r.(3) r.(0) r.(1);
      Some r
    end
  end

let mod_l (x : int64 array) : string =
  for i = 63 downto 32 do
    let carry = ref 0L in
    let xi = x.(i) in
    for j = i - 32 to i - 13 do
      x.(j) <-
        Int64.add x.(j)
          (Int64.sub !carry
             (Int64.mul 16L
                (Int64.mul xi l_const.(j - (i - 32)))));
      carry := Int64.shift_right (Int64.add x.(j) 128L) 8;
      x.(j) <- Int64.sub x.(j) (Int64.shift_left !carry 8)
    done;
    x.(i - 12) <- Int64.add x.(i - 12) !carry;
    x.(i) <- 0L
  done;
  let carry = ref 0L in
  let x31_hi = Int64.shift_right x.(31) 4 in
  for j = 0 to 31 do
    x.(j) <-
      Int64.add x.(j)
        (Int64.sub !carry (Int64.mul x31_hi l_const.(j)));
    carry := Int64.shift_right x.(j) 8;
    x.(j) <- Int64.logand x.(j) 255L
  done;
  for j = 0 to 31 do
    x.(j) <- Int64.sub x.(j) (Int64.mul !carry l_const.(j))
  done;
  let r = Bytes.create 32 in
  for i = 0 to 31 do
    x.(i + 1) <- Int64.add x.(i + 1) (Int64.shift_right x.(i) 8);
    Bytes.set r i
      (Char.chr (Int64.to_int (Int64.logand x.(i) 255L)))
  done;
  Bytes.unsafe_to_string r

let reduce (r : string) : string =
  let x = Array.init 64 (fun i -> Int64.of_int (Char.code r.[i])) in
  mod_l x

let expand_seed (seed : string) : string * string =
  if String.length seed <> 32 then
    invalid_arg "Ed25519: seed must be 32 bytes";
  let d = Bytes.of_string (Sha512.digest_string seed) in
  Bytes.set d 0 (Char.chr (Char.code (Bytes.get d 0) land 248));
  Bytes.set d 31
    (Char.chr ((Char.code (Bytes.get d 31) land 127) lor 64));
  let d = Bytes.unsafe_to_string d in
  let pk = pack (scalarbase (String.sub d 0 32)) in
  (d, pk)

let public_key_of_seed (seed : string) : string =
  snd (expand_seed seed)

let sign ~(seed : string) ~(msg : string) : string =
  let d, pk = expand_seed seed in
  let prefix = String.sub d 32 32 in
  let r = reduce (Sha512.digest_string (prefix ^ msg)) in
  let cap_r = pack (scalarbase r) in
  let h = reduce (Sha512.digest_string (cap_r ^ pk ^ msg)) in
  let x = Array.make 64 0L in
  for i = 0 to 31 do
    x.(i) <- Int64.of_int (Char.code r.[i])
  done;
  let d0 = String.sub d 0 32 in
  for i = 0 to 31 do
    let hi = Int64.of_int (Char.code h.[i]) in
    for j = 0 to 31 do
      x.(i + j) <-
        Int64.add x.(i + j)
          (Int64.mul hi (Int64.of_int (Char.code d0.[j])))
    done
  done;
  cap_r ^ mod_l x

let verify ~(public_key : string) ~(signature : string) ~(msg : string) :
    bool =
  if String.length public_key <> 32 || String.length signature <> 64 then
    false
  else
    match unpackneg public_key with
    | None -> false
    | Some q ->
        let r_bytes = String.sub signature 0 32 in
        let s_bytes = String.sub signature 32 32 in
        let h =
          reduce (Sha512.digest_string (r_bytes ^ public_key ^ msg))
        in
        let p = scalarmult q h in
        let q2 = scalarbase s_bytes in
        point_add p q2;
        let t = pack p in
        verify_32 r_bytes t = 0

let hex_of_string = Sha512.hex_of_string

let string_of_hex (hex : string) : string option =
  let n = String.length hex in
  if n mod 2 <> 0 then None
  else
    let decode c =
      if c >= '0' && c <= '9' then Some (Char.code c - Char.code '0')
      else if c >= 'a' && c <= 'f' then Some (Char.code c - Char.code 'a' + 10)
      else if c >= 'A' && c <= 'F' then Some (Char.code c - Char.code 'A' + 10)
      else None
    in
    let out = Bytes.create (n / 2) in
    let ok = ref true in
    let i = ref 0 in
    while !ok && !i < n do
      match decode hex.[!i], decode hex.[!i + 1] with
      | Some hi, Some lo ->
          Bytes.set out (!i / 2) (Char.chr ((hi lsl 4) lor lo));
          i := !i + 2
      | _ -> ok := false
    done;
    if !ok then Some (Bytes.unsafe_to_string out) else None
