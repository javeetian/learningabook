(** 将 HTML 遗留字符集字节转换为 UTF-8。Windows 上使用系统代码页 API。 *)

external win_convert_codepage : int -> string -> string =
  "lab_html_convert_codepage"

let utf8_add (buf : Buffer.t) (cp : int) : unit =
  if cp < 0 || cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF) then ()
  else if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end else if cp < 0x10000 then begin
    Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end else begin
    Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end

let latin1_to_utf8 (s : string) : string =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> utf8_add buf (Char.code c)) s;
  Buffer.contents buf

let decode_bytes (cp : int) (s : string) : string =
  if s = "" then ""
  else if cp = 65001 then s
  else if Sys.win32 then begin
    let r = win_convert_codepage cp s in
    if r <> "" then r else latin1_to_utf8 s
  end else latin1_to_utf8 s
