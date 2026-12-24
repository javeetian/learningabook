(** 将具体 PDF 后端适配为 [Book_format.fixed_document]。

    具体后端实现见 Pdf_backend.S；本模块不关心底层库，只负责页元数据
    读取、目录/元数据转换以及资源生命周期管理。 *)

open Book_format

let open_with ?(password = "") (module B : Pdf_backend.S) (path : string)
    : (fixed_document, string) result =
  match B.open_document ~password path with
  | Error msg -> Error msg
  | Ok doc ->
      let closed = ref false in
      let close_once () =
        if not !closed then begin
          closed := true;
          (try B.close doc with _ -> ())
        end
      in
      (try
         let n = B.page_count doc in
         let pages = Array.init n (fun i ->
           match B.page_info doc i with
           | Ok p -> { p with fp_index = i }
           | Error msg -> raise (Failure msg)
         ) in
         let outline = B.outline doc in
         let title, author = B.metadata doc in
         let title =
           if title <> "" then title
           else
             let base = Filename.basename path in
             (try Filename.chop_extension base with Invalid_argument _ -> base)
         in
         let author = if author <> "" then author else "Unknown" in
         let fd : fixed_document = {
           fd_title = title;
           fd_author = author;
           fd_pages = pages;
           fd_outline = outline;
           fd_render_page = (fun ~page ~max_width ~max_height ->
             if !closed then Error "PDF document is closed"
             else if page < 0 || page >= n then
               Error (Printf.sprintf "Page index out of range: %d" page)
             else
               B.render_page doc ~page ~max_width ~max_height);
           fd_render_page_theme =
             Some (fun ~page ~max_width ~max_height ~theme_bg ~theme_fg ->
               if !closed then Error "PDF document is closed"
               else if page < 0 || page >= n then
                 Error (Printf.sprintf "Page index out of range: %d" page)
               else
                 B.render_page_theme doc ~page ~max_width ~max_height
                   ~theme_bg ~theme_fg);
           fd_close = close_once;
           fd_page_layout =
             Some (fun ~page ->
               if !closed then Error "PDF document is closed"
               else if page < 0 || page >= n then
                 Error (Printf.sprintf "Page index out of range: %d" page)
               else
                 B.page_layout doc page);
           fd_page_links =
             Some (fun ~page ->
               if !closed then Error "PDF document is closed"
               else if page < 0 || page >= n then
                 Error (Printf.sprintf "Page index out of range: %d" page)
               else
                 B.page_links doc page);
           fd_page_text =
             Some (fun ~page ->
               if !closed then Error "PDF document is closed"
               else if page < 0 || page >= n then
                 Error (Printf.sprintf "Page index out of range: %d" page)
               else
                 B.page_text doc page);
         } in
         Ok fd
       with exn ->
         close_once ();
         Error (Printexc.to_string exn))
