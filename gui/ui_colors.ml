(** GUI 颜色工具：RGB 运算、十六进制颜色解析/格式化与通用色盘。 *)

let clamp_byte v = max 0 (min 255 v)
let rgb_is_dark ((r, g, b) : int * int * int) = r + g + b < 360
let rgb_luminance ((r, g, b) : int * int * int) =
  0.299 *. float r +. 0.587 *. float g +. 0.114 *. float b
let readable_text_rgb ((r, g, b) : int * int * int) : int * int * int =
  if rgb_luminance (r, g, b) < 150.0 then (255, 255, 255) else (24, 24, 24)
let rgb_shift ((r, g, b) : int * int * int) d =
  (clamp_byte (r + d), clamp_byte (g + d), clamp_byte (b + d))
let rgb_mix ((r1, g1, b1) : int * int * int)
    ((r2, g2, b2) : int * int * int) t =
  let f x y = clamp_byte (int_of_float (float x *. t +. float y *. (1. -. t) +. 0.5)) in
  (f r1 r2, f g1 g2, f b1 b2)

let hex_char_val c =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> -1

let parse_hex_color (s : string) : (int * int * int) option =
  let s = String.trim s in
  let s =
    if String.length s > 0 && s.[0] = '#'
    then String.sub s 1 (String.length s - 1)
    else s
  in
  if String.length s <> 6 then None
  else
    let v = Array.init 6 (fun i -> hex_char_val s.[i]) in
    if Array.exists (fun x -> x < 0) v then None
    else
      Some ((v.(0) * 16 + v.(1)), (v.(2) * 16 + v.(3)), (v.(4) * 16 + v.(5)))

let hex_of_rgb ((r, g, b) : int * int * int) =
  Printf.sprintf "#%02X%02X%02X" (clamp_byte r) (clamp_byte g) (clamp_byte b)

(** 通用色盘（自定义主题与高亮颜色共用）：10 列，包含灰阶、红/橙/黄、
    棕/肤色、绿、蓝、紫/粉及浅色高亮常用色 *)
let color_palette = [|
  (0,0,0); (26,26,26); (51,51,51); (77,77,77); (102,102,102);
  (128,128,128); (153,153,153); (179,179,179); (217,217,217); (255,255,255);
  (139,0,0); (178,34,34); (220,20,60); (255,69,0); (255,99,71);
  (255,140,0); (255,165,0); (255,215,0); (255,255,0); (255,250,205);
  (92,64,51); (139,69,19); (160,82,45); (205,133,63); (222,184,135);
  (245,222,179); (210,180,140); (192,160,128); (230,210,181); (250,235,215);
  (0,77,0); (0,100,0); (34,139,34); (46,139,87); (60,179,113);
  (107,142,35); (143,188,143); (144,238,144); (199,217,168); (230,242,214);
  (0,0,128); (0,0,139); (30,58,95); (47,79,79); (70,130,180);
  (100,149,237); (135,206,235); (173,216,230); (176,224,230); (224,242,247);
  (75,0,130); (106,90,205); (138,43,226); (147,112,219); (186,85,211);
  (218,112,214); (221,160,221); (255,182,193); (240,230,140); (232,183,165);
|]

let default_highlight_color = "#FFE066"

let highlight_palette = [
  "#FFE066"; (* 黄 *)
  "#A8E6A3"; (* 绿 *)
  "#A3D5FF"; (* 蓝 *)
  "#FFB3C7"; (* 粉 *)
  "#FFC078"; (* 橙 *)
  "#D0B3FF"; (* 紫 *)
]

let normalize_highlight_color (color : string) : string option =
  match parse_hex_color color with
  | Some rgb -> Some (hex_of_rgb rgb)
  | None -> None
