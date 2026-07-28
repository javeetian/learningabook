(** Custom EPUB text layout & rendering engine.
    SDL_ttf font measurement → word-wrap → pagination → Bogue Sdl_area. *)

open Printf

(* ── Font ── *)

type font = {
  ttf : Tsdl_ttf.Ttf.font;
  size : int;
  line_skip : int;
  height : int;
}

let init_ttf =
  let done_ref = ref false in
  fun () ->
    if not !done_ref then begin
      done_ref := true;
      ignore (Tsdl_ttf.Ttf.init ())
    end

let default_font_path = "/usr/share/fonts/truetype/wqy/wqy-microhei.ttc"

let open_font ?(size = 18) path : font =
  init_ttf ();
  match Tsdl_ttf.Ttf.open_font path size with
  | Ok ttf ->
      { ttf; size;
        line_skip = Tsdl_ttf.Ttf.font_line_skip ttf;
        height = Tsdl_ttf.Ttf.font_height ttf }
  | Error (`Msg msg) ->
      failwith (sprintf "Engine: cannot open font %s: %s" path msg)

let measure_width (f : font) (text : string) : int =
  if text = "" then 0
  else match Tsdl_ttf.Ttf.size_utf8 f.ttf text with
    | Ok (w, _) -> w
    | Error _ -> String.length text * (f.size / 2)

(* ── Line Layout ── *)

type line = { text : string; width : int; height : int }
type page = { lines : line list; total_height : int }

let layout_text (f : font) ~(max_width : int) (text : string) : line list =
  let lines = ref [] in
  let cur_buf = Buffer.create 256 in
  let cur_width = ref 0 in
  let space_w = measure_width f " " in

  let flush () =
    if Buffer.length cur_buf > 0 then
      let s = Buffer.contents cur_buf in
      lines := { text = s; width = measure_width f s; height = f.line_skip } :: !lines;
    Buffer.clear cur_buf;
    cur_width := 0
  in

  let paragraphs = String.split_on_char '\n' text in
  List.iter (fun para ->
    let tokens = String.split_on_char ' ' para in
    List.iter (fun token ->
      let w = measure_width f token in
      if token = "" then ()
      else if !cur_width + w <= max_width then begin
        if !cur_width > 0 then begin
          Buffer.add_char cur_buf ' ';
          cur_width := !cur_width + space_w
        end;
        Buffer.add_string cur_buf token;
        cur_width := !cur_width + w
      end else if !cur_width = 0 then begin
        Buffer.add_string cur_buf token;
        cur_width := w
      end else begin
        flush ();
        Buffer.add_string cur_buf token;
        cur_width := w
      end
    ) tokens;
    flush ();
  ) paragraphs;
  List.rev !lines

let paginate ~(lines : line list) ~(viewport_height : int) : page list =
  let pages = ref [] in
  let cur_lines = ref [] in
  let cur_h = ref 0 in
  List.iter (fun l ->
    if !cur_h + l.height > viewport_height && !cur_lines <> [] then begin
      pages := { lines = List.rev !cur_lines; total_height = !cur_h } :: !pages;
      cur_lines := [l];
      cur_h := l.height
    end else begin
      cur_lines := l :: !cur_lines;
      cur_h := !cur_h + l.height
    end
  ) lines;
  if !cur_lines <> [] then
    pages := { lines = List.rev !cur_lines; total_height = !cur_h } :: !pages;
  List.rev !pages

(* ── Canvas Rendering ── *)

type canvas = {
  widget : Bogue.Widget.t;
  area : Bogue.Sdl_area.t;
  mutable width : int;
  mutable height : int;
}

let create_canvas ~(width : int) ~(height : int) () : canvas =
  let bg = Bogue.Style.of_bg (Bogue.Style.opaque_bg (255, 255, 255)) in
  let w = Bogue.Widget.sdl_area ~w:width ~h:height ~style:bg () in
  let area = Bogue.Widget.get_sdl_area w in
  { widget = w; area; width; height }

(** 销毁并重建 canvas *)
let resize_canvas ~(width : int) ~(height : int) () : canvas =
  create_canvas ~width ~height ()

let render_page (c : canvas) (f : font) (page : page) (color : Tsdl.Sdl.color) : unit =
  Bogue.Sdl_area.clear c.area;
  let y = ref 0 in
  let margin = 10 in
  List.iter (fun l ->
    let x = margin in
    let text = l.text in
    let line_y = !y in
    let line_h = l.height in
    Bogue.Sdl_area.add c.area ~name:"line" (fun renderer ->
      match Tsdl_ttf.Ttf.render_utf8_blended f.ttf text color with
      | Ok surface ->
          (match Tsdl.Sdl.create_texture_from_surface renderer surface with
           | Ok tex ->
               (match Tsdl.Sdl.query_texture tex with
                | Ok (_, _, (tw, th)) ->
                    let dst = Tsdl.Sdl.Rect.create ~x ~y:line_y ~w:tw ~h:th in
                    ignore (Tsdl.Sdl.render_copy renderer tex ~dst)
                | Error _ -> ());
               Tsdl.Sdl.destroy_texture tex
           | Error _ -> ());
          Tsdl.Sdl.free_surface surface
      | Error (`Msg e) ->
          eprintf "[Engine] render fail: %s\n%!" e);
    y := !y + line_h
  ) page.lines;
  Bogue.Sdl_area.update c.area

let widget (c : canvas) = c.widget
