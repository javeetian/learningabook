(** 插件 UI 动作钩子：由 GUI 层在启动时注入，Kernel 插件通过它触发宿主界面操作
    （导出、信息弹窗等），避免内核插件反向依赖 GUI 模块。 *)

let export_notes_markdown_ref : (unit -> unit) ref = ref (fun () -> ())
let export_notes_pdf_ref : (unit -> unit) ref = ref (fun () -> ())
let show_info_ref : (string -> unit) ref = ref (fun _ -> ())
let translate_ref : (string -> string) ref = ref (fun s -> s)

let export_notes_markdown () = !export_notes_markdown_ref ()
let export_notes_pdf () = !export_notes_pdf_ref ()
let show_info (msg : string) = !show_info_ref msg
let tr (key : string) : string = !translate_ref key
