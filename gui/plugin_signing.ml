(** 插件包 Ed25519 签名负载构造与校验。
    与 tools/plugin_signing.py 完全一致的 canonical JSON 与文件哈希格式：
      "labb-plugin-signature-v1\n" ^ canonical(manifest without signature) ^ "\n"
      ^ 每个打包文件一行 "<sha256>  <relpath>\n"（按 relpath 排序）。 *)

type verify_result =
  | Unsigned
  | Valid of string   (* 公钥 hex *)
  | Invalid of string

let hex_digits = "0123456789abcdef"

let escape_json_string (s : string) : string =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter (fun c ->
    let code = Char.code c in
    match c with
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | '\b' -> Buffer.add_string buf "\\b"
    | '\012' -> Buffer.add_string buf "\\f"
    | _ when code < 0x20 ->
        Buffer.add_string buf "\\u00";
        Buffer.add_char buf hex_digits.[code lsr 4];
        Buffer.add_char buf hex_digits.[code land 0xf]
    | _ -> Buffer.add_char buf c
  ) s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let rec canonical_json (json : Yojson.Basic.t) : string =
  match json with
  | `Null -> "null"
  | `Bool true -> "true"
  | `Bool false -> "false"
  | `Int i -> string_of_int i
  | `String s -> escape_json_string s
  | `List xs -> "[" ^ String.concat "," (List.map canonical_json xs) ^ "]"
  | `Assoc fields ->
      let fields = List.sort (fun (a, _) (b, _) -> String.compare a b) fields in
      let parts =
        List.map (fun (k, v) ->
          escape_json_string k ^ ":" ^ canonical_json v) fields
      in
      "{" ^ String.concat "," parts ^ "}"
  | `Float _ -> failwith "floating point values are not supported in signed manifests"

let skip_dirs = ["__pycache__"; ".git"; "dist"; ".idea"; ".vscode"]

let skip_file_name name =
  name = "plugin.log" || name = ".DS_Store"
  || Filename.check_suffix name ".pyc"

let rec collect_files_walk (root : string) (rel_dir : string)
    (acc : (string * string) list) : (string * string) list =
  let dir =
    if rel_dir = "" then root else Filename.concat root rel_dir
  in
  let names =
    try Sys.readdir dir |> Array.to_list |> List.sort String.compare
    with _ -> []
  in
  List.fold_left (fun acc name ->
    if List.mem name skip_dirs then acc
    else
      let rel = if rel_dir = "" then name else rel_dir ^ "/" ^ name in
      let full = Filename.concat root rel in
      let is_dir = try Sys.is_directory full with _ -> false in
      if is_dir then collect_files_walk root rel acc
      else if skip_file_name name || rel = "manifest.json" then acc
      else (rel, Sha256.digest_file_hex full) :: acc
  ) acc names

let collect_files (dir : string) : (string * string) list =
  collect_files_walk dir "" []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

let signature_payload ~(manifest_json : Yojson.Basic.t) ~(dir : string) :
    string =
  let stripped =
    match manifest_json with
    | `Assoc fields ->
        `Assoc (List.filter (fun (k, _) -> k <> "signature") fields)
    | other -> other
  in
  let canon = canonical_json stripped in
  let files = collect_files dir in
  let buf = Buffer.create (64 + String.length canon + List.length files * 80) in
  Buffer.add_string buf "labb-plugin-signature-v1\n";
  Buffer.add_string buf canon;
  Buffer.add_char buf '\n';
  List.iter (fun (rel, digest) ->
    Buffer.add_string buf digest;
    Buffer.add_string buf "  ";
    Buffer.add_string buf rel;
    Buffer.add_char buf '\n') files;
  Buffer.contents buf

let verify_dir (dir : string) : verify_result =
  let manifest_path = Filename.concat dir "manifest.json" in
  if not (Sys.file_exists manifest_path) then
    Invalid "manifest.json not found"
  else
    try
      let json = Yojson.Basic.from_file manifest_path in
      match json with
      | `Assoc fields ->
          (match List.assoc_opt "signature" fields with
           | None -> Unsigned
           | Some (`Assoc sf) ->
               let get k =
                 match List.assoc_opt k sf with
                 | Some (`String s) -> String.trim s
                 | _ -> ""
               in
               let alg = String.lowercase_ascii (get "algorithm") in
               let pk_hex = String.lowercase_ascii (get "public_key") in
               let sig_hex = String.lowercase_ascii (get "value") in
               if alg <> "ed25519" then
                 Invalid ("unsupported signature algorithm: " ^ alg)
               else
                 (match Ed25519.string_of_hex pk_hex,
                        Ed25519.string_of_hex sig_hex with
                  | Some pk, Some sigv
                    when String.length pk = 32 && String.length sigv = 64 ->
                      let payload = signature_payload ~manifest_json:json ~dir in
                      if Ed25519.verify ~public_key:pk ~signature:sigv
                           ~msg:payload
                      then Valid pk_hex
                      else Invalid "signature does not match plugin contents"
                  | _ -> Invalid "malformed signature hex")
           | Some _ -> Invalid "signature must be a JSON object")
      | _ -> Invalid "manifest root must be a JSON object"
    with exn -> Invalid (Printexc.to_string exn)

let fingerprint (pk_hex : string) : string =
  let raw =
    match Ed25519.string_of_hex pk_hex with
    | Some b -> b
    | None -> pk_hex
  in
  let h = Sha256.digest_string_hex raw in
  if String.length h >= 16 then String.sub h 0 16 else h
