type paragraph = {
  p_text : string;
  p_tag : string;
}

type chapter = {
  c_title : string;
  c_paragraphs : paragraph list;
  c_depth : int;
  c_is_cover : bool;
}

type document = {
  title : string;
  author : string;
  chapters : chapter list;
  total_chars : int;
  cover_image : (string * string) option;
}

module type PARSER = sig
  val name : string
  val version : string
  val description : string
  val extensions : string list
  val parse : string -> (document, string) result
end

(** 已注册的静态格式插件（按注册顺序） *)
let registered : (module PARSER) list ref = ref []

let register (p : (module PARSER)) : unit =
  let module P = (val p : PARSER) in
  let kept =
    List.filter (fun q ->
      let module Q = (val q : PARSER) in
      Q.name <> P.name
    ) !registered
  in
  registered := kept @ [p];
  Printf.eprintf "[Format] registered static plugin %s %s (%s): %s\n%!"
    P.name P.version (String.concat ", " P.extensions) P.description

let parsers () : (module PARSER) list = !registered

let extensions_of (p : (module PARSER)) : string list =
  let module P = (val p : PARSER) in
  List.map String.lowercase_ascii P.extensions

let supported_extensions () : string list =
  let seen = Hashtbl.create 8 in
  List.concat_map (fun p ->
    List.filter_map (fun ext ->
      let ext = String.lowercase_ascii ext in
      if Hashtbl.mem seen ext then None
      else begin
        Hashtbl.add seen ext ();
        Some ext
      end
    ) (extensions_of p)
  ) !registered

let extension_of_path (path : string) : string =
  String.lowercase_ascii (Filename.extension path)

let looks_like_supported (path : string) : bool =
  let ext = extension_of_path path in
  ext <> "" && List.mem ext (supported_extensions ())

let find_for_path (path : string) : (module PARSER) option =
  let ext = extension_of_path path in
  if ext = "" then None
  else
    List.find_opt (fun p -> List.mem ext (extensions_of p)) !registered

let parse_file (path : string) : (document, string) result =
  match find_for_path path with
  | None ->
      let ext = Filename.extension path in
      Error
        (Printf.sprintf "Unsupported book format: %s"
           (if ext = "" then "(no extension)" else ext))
  | Some p ->
      let module P = (val p : PARSER) in
      (try P.parse path with exn -> Error (Printexc.to_string exn))
