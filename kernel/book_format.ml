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

type fixed_outline_entry = {
  fo_title : string;
  fo_page : int;
  fo_depth : int;
}

type fixed_page_info = {
  fp_index : int;
  fp_width : float;
  fp_height : float;
  fp_label : string;
  fp_text : string;
}

type fixed_page_image = {
  fi_ext : string;
  fi_data : string;
  fi_width : int;
  fi_height : int;
}

type fixed_text_box = {
  ftb_start : int;
  ftb_end : int;
  ftb_x0 : float;
  ftb_y0 : float;
  ftb_x1 : float;
  ftb_y1 : float;
}

type fixed_text_layout = {
  ftl_width : float;
  ftl_height : float;
  ftl_boxes : fixed_text_box array;
}

type fixed_link_kind =
  | Fl_goto of int
  | Fl_uri of string

type fixed_link = {
  fl_x0 : float;
  fl_y0 : float;
  fl_x1 : float;
  fl_y1 : float;
  fl_kind : fixed_link_kind;
}

type fixed_document = {
  fd_title : string;
  fd_author : string;
  fd_pages : fixed_page_info array;
  fd_outline : fixed_outline_entry list;
  fd_render_page :
    page:int -> max_width:int -> max_height:int ->
    (fixed_page_image, string) result;
  fd_render_page_theme :
    (page:int -> max_width:int -> max_height:int ->
     theme_bg:int * int * int -> theme_fg:int * int * int ->
     (fixed_page_image, string) result) option;
  fd_close : unit -> unit;
  fd_page_layout :
    (page:int -> (fixed_text_layout, string) result) option;
  fd_page_links :
    (page:int -> (fixed_link list, string) result) option;
  fd_page_text :
    (page:int -> (string, string) result) option;
}

module type PARSER = sig
  val name : string
  val version : string
  val description : string
  val extensions : string list
  val parse : string -> (document, string) result
end

module type FIXED_PARSER = sig
  val name : string
  val version : string
  val description : string
  val extensions : string list
  val open_document :
    ?password:string -> string -> (fixed_document, string) result
  val probe_open : ?password:string -> string -> (unit, string) result
end

type parsed_document =
  | Reflow_document of document
  | Fixed_document of fixed_document

type entry =
  | Text_parser of (module PARSER)
  | Fixed_parser of (module FIXED_PARSER)

(** 已注册的静态格式插件（按注册顺序） *)
let entries : entry list ref = ref []

let entry_name = function
  | Text_parser p ->
      let module P = (val p : PARSER) in
      P.name
  | Fixed_parser p ->
      let module P = (val p : FIXED_PARSER) in
      P.name

let register_entry (e : entry) : unit =
  let name = entry_name e in
  let kept = List.filter (fun q -> entry_name q <> name) !entries in
  entries := kept @ [e]

let register (p : (module PARSER)) : unit =
  let module P = (val p : PARSER) in
  register_entry (Text_parser p);
  Printf.eprintf "[Format] registered format plugin %s %s (%s): %s\n%!"
    P.name P.version (String.concat ", " P.extensions) P.description

let register_fixed (p : (module FIXED_PARSER)) : unit =
  let module P = (val p : FIXED_PARSER) in
  register_entry (Fixed_parser p);
  Printf.eprintf "[Format] registered format plugin %s %s (%s): %s\n%!"
    P.name P.version (String.concat ", " P.extensions) P.description

let unregister (name : string) : unit =
  entries := List.filter (fun e -> entry_name e <> name) !entries

type format_kind =
  | Text_format
  | Fixed_format

type format_info = {
  f_name : string;
  f_version : string;
  f_description : string;
  f_extensions : string list;
  f_kind : format_kind;
}

let info_of_entry = function
  | Text_parser p ->
      let module P = (val p : PARSER) in
      { f_name = P.name;
        f_version = P.version;
        f_description = P.description;
        f_extensions = List.map String.lowercase_ascii P.extensions;
        f_kind = Text_format }
  | Fixed_parser p ->
      let module P = (val p : FIXED_PARSER) in
      { f_name = P.name;
        f_version = P.version;
        f_description = P.description;
        f_extensions = List.map String.lowercase_ascii P.extensions;
        f_kind = Fixed_format }

let list_formats () : format_info list =
  List.map info_of_entry !entries

let parsers () : (module PARSER) list =
  List.filter_map (function
    | Text_parser p -> Some p
    | Fixed_parser _ -> None
  ) !entries

let fixed_parsers () : (module FIXED_PARSER) list =
  List.filter_map (function
    | Fixed_parser p -> Some p
    | Text_parser _ -> None
  ) !entries

let extensions_of_entry = function
  | Text_parser p ->
      let module P = (val p : PARSER) in
      List.map String.lowercase_ascii P.extensions
  | Fixed_parser p ->
      let module P = (val p : FIXED_PARSER) in
      List.map String.lowercase_ascii P.extensions

let supported_extensions () : string list =
  let seen = Hashtbl.create 8 in
  List.concat_map (fun e ->
    List.filter_map (fun ext ->
      let ext = String.lowercase_ascii ext in
      if Hashtbl.mem seen ext then None
      else begin
        Hashtbl.add seen ext ();
        Some ext
      end
    ) (extensions_of_entry e)
  ) !entries

let extension_of_path (path : string) : string =
  String.lowercase_ascii (Filename.extension path)

let looks_like_supported (path : string) : bool =
  let ext = extension_of_path path in
  ext <> "" && List.mem ext (supported_extensions ())

let find_entry_for_path (path : string) : entry option =
  let ext = extension_of_path path in
  if ext = "" then None
  else
    List.find_opt (fun e -> List.mem ext (extensions_of_entry e)) !entries

let find_for_path (path : string) : (module PARSER) option =
  match find_entry_for_path path with
  | Some (Text_parser p) -> Some p
  | Some (Fixed_parser _) | None -> None

let unsupported_error (path : string) : string =
  let ext = Filename.extension path in
  Printf.sprintf "Unsupported book format: %s"
    (if ext = "" then "(no extension)" else ext)

let parse_file (path : string) : (document, string) result =
  match find_entry_for_path path with
  | None -> Error (unsupported_error path)
  | Some (Fixed_parser p) ->
      let module P = (val p : FIXED_PARSER) in
      Error (Printf.sprintf "Fixed-layout book format (%s) requires parse_file_any" P.name)
  | Some (Text_parser p) ->
      let module P = (val p : PARSER) in
      (try P.parse path with exn -> Error (Printexc.to_string exn))

let parse_file_any ?(password = "") (path : string) : (parsed_document, string) result =
  match find_entry_for_path path with
  | None -> Error (unsupported_error path)
  | Some (Text_parser p) ->
      let module P = (val p : PARSER) in
      (try
         match P.parse path with
         | Ok doc -> Ok (Reflow_document doc)
         | Error msg -> Error msg
       with exn -> Error (Printexc.to_string exn))
  | Some (Fixed_parser p) ->
      let module P = (val p : FIXED_PARSER) in
      (try
         match P.open_document ~password path with
         | Ok doc -> Ok (Fixed_document doc)
         | Error msg -> Error msg
       with exn -> Error (Printexc.to_string exn))

let probe_file_any ?(password = "") (path : string) : (unit, string) result =
  match find_entry_for_path path with
  | None -> Error (unsupported_error path)
  | Some (Text_parser p) ->
      let module P = (val p : PARSER) in
      (try
         match P.parse path with
         | Ok _ -> Ok ()
         | Error msg -> Error msg
       with exn -> Error (Printexc.to_string exn))
  | Some (Fixed_parser p) ->
      let module P = (val p : FIXED_PARSER) in
      (try P.probe_open ~password path
       with exn -> Error (Printexc.to_string exn))
