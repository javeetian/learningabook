(** 外部插件市场：索引获取/解析、插件包下载与 SHA-256 校验。 *)

let setting_key = "plugin_market_url"

type entry = {
  e_id : string;
  e_name : string;
  e_version : string;
  e_description : string;
  e_author : string;
  e_api_version : int;
  e_min_app_version : string;
  e_download_url : string;
  e_sha256 : string;
  e_size : int;
  e_changelog : string;
  e_category : string;
  e_tags : string list;
  e_rating : float;
  e_downloads : int;
  e_homepage : string;
  e_signed : bool;
  e_signer : string option;
}

let starts_with ~(prefix : string) (s : string) : bool =
  let pl = String.length prefix in
  String.length s >= pl && String.sub s 0 pl = prefix

let contains_ci_sub (hay : string) (needle : string) : bool =
  let h = String.lowercase_ascii hay in
  let n = String.lowercase_ascii needle in
  let hl = String.length h and nl = String.length n in
  if nl = 0 then true
  else if nl > hl then false
  else
    let rec loop i =
      if i + nl > hl then false
      else if String.sub h i nl = n then true
      else loop (i + 1)
    in
    loop 0

let truncate_chars s n =
  if String.length s <= n then s
  else String.sub s 0 n ^ "..."

let read_all path =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    really_input_string ic (in_channel_length ic))

let fetch_text ~(url : string) ~(timeout_ms : int) : (string, string) result =
  let url = String.trim url in
  if url = "" then Error "market URL is empty"
  else if Http_client.is_http_url url then
    Http_client.fetch ~url ~timeout_ms
  else begin
    let path =
      if starts_with ~prefix:"file://" (String.lowercase_ascii url) then
        String.sub url 7 (String.length url - 7)
      else url
    in
    try Ok (read_all path)
    with exn -> Error ("cannot read market index: " ^ Printexc.to_string exn)
  end

let resolve_url ~(base : string) ~(rel : string) : string =
  let base = String.map (fun c -> if c = '\\' then '/' else c) base in
  let rel = String.trim rel in
  if rel = "" then ""
  else
    let lower = String.lowercase_ascii rel in
    if starts_with ~prefix:"http://" lower
       || starts_with ~prefix:"https://" lower
       || starts_with ~prefix:"file://" lower then rel
    else if rel.[0] = '/' then begin
      let scheme_end =
        try Some (String.index base ':')
        with Not_found -> None
      in
      match scheme_end with
      | Some i ->
          let after_scheme = i + 3 in
          if after_scheme <= String.length base
             && String.sub base i (min 3 (String.length base - i)) = "://"
          then
            let host_end =
              let rest =
                String.sub base after_scheme
                  (String.length base - after_scheme)
              in
              try Some (after_scheme + String.index rest '/')
              with Not_found -> None
            in
            (match host_end with
             | Some j -> String.sub base 0 j ^ rel
             | None -> String.sub base 0 (String.length base) ^ rel)
          else String.sub base 0 (String.length base) ^ rel
      | None -> rel
    end else begin
      let base_clean =
        match String.index_opt base '?' with
        | Some i -> String.sub base 0 i
        | None -> base
      in
      let dir =
        match String.rindex_opt base_clean '/' with
        | Some i -> String.sub base_clean 0 (i + 1)
        | None -> base_clean ^ "/"
      in
      dir ^ rel
    end

let valid_sha256_hex (s : string) : bool =
  let h = String.lowercase_ascii s in
  String.length h = 64
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       h

let entry_of_json ~base_url (json : Yojson.Basic.t) : entry option =
  match json with
  | `Assoc f ->
      let str k = match List.assoc_opt k f with Some (`String s) -> Some s | _ -> None in
      let int k def = match List.assoc_opt k f with Some (`Int i) -> i | _ -> def in
      let float_field k def =
        match List.assoc_opt k f with
        | Some (`Float x) -> x
        | Some (`Int i) -> float_of_int i
        | Some (`String s) ->
            Option.value ~default:def (float_of_string_opt (String.trim s))
        | _ -> def
      in
      let bool_field k def =
        match List.assoc_opt k f with
        | Some (`Bool b) -> b
        | _ -> def
      in
      let string_list k =
        match List.assoc_opt k f with
        | Some (`List xs) ->
            List.filter_map
              (function `String s -> Some (String.trim s) | _ -> None) xs
        | Some (`String s) ->
            String.split_on_char ',' s
            |> List.map String.trim
            |> List.filter (fun x -> x <> "")
        | _ -> []
      in
      let id = Option.map String.trim (str "id") in
      let name = Option.map String.trim (str "name") in
      let version = Option.map String.trim (str "version") in
      let dl = Option.map String.trim (str "download_url") in
      let sha = Option.map (fun s -> String.lowercase_ascii (String.trim s)) (str "sha256") in
      (match id, name, version, dl, sha with
       | Some id, Some name, Some version, Some dl, Some sha
         when id <> "" && name <> "" && version <> "" && dl <> ""
              && valid_sha256_hex sha ->
           let api_version = int "api_version" 1 in
           let min_app_version =
             Option.value ~default:"0.0.0.0" (str "min_app_version")
             |> String.trim
           in
           Some {
             e_id = id;
             e_name = name;
             e_version = version;
             e_description = Option.value ~default:"" (str "description");
             e_author = Option.value ~default:"" (str "author");
             e_api_version = api_version;
             e_min_app_version = min_app_version;
             e_download_url = resolve_url ~base:base_url ~rel:dl;
             e_sha256 = sha;
             e_size = int "size" 0;
             e_changelog = Option.value ~default:"" (str "changelog");
             e_category =
               (match str "category" with
                | Some s when String.trim s <> "" -> String.trim s
                | _ -> "other");
             e_tags = string_list "tags";
             e_rating = max 0.0 (min 5.0 (float_field "rating" 0.0));
             e_downloads = max 0 (int "downloads" 0);
             e_homepage =
               Option.value ~default:"" (str "homepage") |> String.trim;
             e_signed = bool_field "signed" false;
             e_signer =
               (match str "signer_public_key" with
                | Some s when String.trim s <> "" -> Some (String.trim s)
                | _ -> None);
           }
       | _ -> None)
  | _ -> None

let parse_index ~(base_url : string) (body : string) : (entry list, string) result =
  try
    let json = Yojson.Basic.from_string body in
    let items =
      match json with
      | `Assoc fields ->
          (match List.assoc_opt "plugins" fields with
           | Some (`List xs) -> xs
           | _ -> [])
      | `List xs -> xs
      | _ -> []
    in
    let entries =
      List.filter_map (entry_of_json ~base_url) items
      |> List.sort (fun a b ->
           String.compare (String.lowercase_ascii a.e_name)
             (String.lowercase_ascii b.e_name))
    in
    Ok entries
  with exn ->
    Error ("invalid market index JSON: " ^ Printexc.to_string exn)

let fetch_index ~(url : string) ~(timeout_ms : int) :
    (entry list, string) result =
  match fetch_text ~url ~timeout_ms with
  | Error msg -> Error msg
  | Ok body -> parse_index ~base_url:(String.trim url) body

let write_file path data =
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
    output_string oc data)

let download_package ~(url : string) ~(timeout_ms : int)
    ~(expected_sha256 : string) : (string, string) result =
  match fetch_text ~url ~timeout_ms with
  | Error msg -> Error msg
  | Ok data ->
      let expected = String.lowercase_ascii (String.trim expected_sha256) in
      let actual = Sha256.digest_string_hex data in
      if expected <> actual then
        Error
          (Printf.sprintf "package sha256 mismatch: expected %s, got %s"
             expected actual)
      else
        let path =
          Filename.concat (Filename.get_temp_dir_name ())
            (Printf.sprintf "labb_plugin_%d_%d.zip" (Unix.getpid ())
               (int_of_float (Unix.gettimeofday () *. 1000.0)))
        in
        (try write_file path data; Ok path
         with exn -> Error ("cannot write downloaded package: " ^ Printexc.to_string exn))

let entry_compatible ~(app_version : string) (e : entry) : bool =
  e.e_api_version = 1
  && External_plugins.compare_versions e.e_min_app_version app_version <= 0

let compare_versions = External_plugins.compare_versions
