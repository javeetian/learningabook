(** 共享 HTTP GET 客户端（WinHTTP stub 封装），供插件市场与远程图片缓存使用。 *)

external http_get : string -> string -> int -> int * string = "caml_http_get"

let starts_with ~(prefix : string) (s : string) : bool =
  let pl = String.length prefix in
  String.length s >= pl && String.sub s 0 pl = prefix

let is_http_url (url : string) : bool =
  let lower = String.lowercase_ascii (String.trim url) in
  starts_with ~prefix:"http://" lower || starts_with ~prefix:"https://" lower

let truncate_chars s n =
  if String.length s <= n then s
  else String.sub s 0 n ^ "..."

(** 发起 HTTP/HTTPS GET 请求；超时/网络错误 returns Error。仅用于 http(s) URL。 *)
let fetch ~(url : string) ~(timeout_ms : int) : (string, string) result =
  let url = String.trim url in
  if url = "" then Error "URL is empty"
  else if not (is_http_url url) then Error "unsupported URL scheme (http/https only)"
  else begin
    let status, body = http_get url "" timeout_ms in
    if status = 200 then Ok body
    else if status = 0 then
      let msg = String.trim body in
      Error (if msg = "" then "network request failed" else msg)
    else
      Error (Printf.sprintf "HTTP %d: %s" status
               (truncate_chars (String.trim body) 160))
  end
