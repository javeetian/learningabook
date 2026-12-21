(** CBZ 解析器：读取 ZIP 内图片条目并按自然顺序生成固定版式页面。 *)

open Comic_common

let skipped_entry (filename : string) : bool =
  let p = normalize_sep filename in
  if p = "" then true
  else
    let parts = String.split_on_char '/' p in
    List.exists (fun seg ->
      seg = "__MACOSX"
      || (String.length seg > 0 && seg.[0] = '.')
    ) parts

let open_document (path : string) : (Book_format.fixed_document, string) result =
  try
    let z = Zip.open_in path in
    let entries =
      Zip.entries z
      |> List.filter (fun (e : Zip.entry) ->
           not e.is_directory
           && is_image_name e.filename
           && not (skipped_entry e.filename))
      |> List.sort (fun (a : Zip.entry) b ->
           natural_compare a.filename b.filename)
      |> Array.of_list
    in
    if Array.length entries = 0 then begin
      (try Zip.close_in z with _ -> ());
      Error "CBZ archive contains no supported image pages"
    end else begin
      let closed = ref false in
      let close () =
        if not !closed then begin
          closed := true;
          try Zip.close_in z with _ -> ()
        end
      in
      let pages = Array.map (fun (e : Zip.entry) ->
        {
          ps_name = e.filename;
          ps_load = (fun () ->
            if !closed then Error "CBZ archive is closed"
            else
              try Ok (Zip.read_entry z e)
              with exn -> Error (Printexc.to_string exn));
        }
      ) entries in
      let base = Filename.basename path in
      let title =
        try Filename.chop_extension base with Invalid_argument _ -> base
      in
      Printf.eprintf "[CBZ] opened %s: pages=%d\n%!" path (Array.length pages);
      Ok (make_document ~title ~author:"Unknown" ~pages ~close)
    end
  with
  | Failure msg -> Error msg
  | e -> Error (Printexc.to_string e)
