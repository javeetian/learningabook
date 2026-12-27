(** 测试用原生 OCaml .cmxs 插件（由 test_core 加载验证）。 *)

let () =
  let open Plugin_sdk in
  let menu_action (ctx : context) =
    ctx.notify ("Native menu: " ^ ctx.selection_text)
  in
  let plugin = {
    (empty_plugin ~name:"Native Test Plugin" ~version:"1.0.0"
       ~description:"Native .cmxs test plugin" ()) with
    menu = [
      menu_item ~id:"native_menu" ~label:"Native Menu"
        ~section:"plugins" ~order:70 menu_action;
    ];
    toolbar = [
      toolbar_item ~id:"native_toolbar" ~label:"Native" ~order:140
        ~active:(fun ctx -> ctx.page >= 0) menu_action;
    ];
    shortcuts = [
      shortcut_item ~id:"native_shortcut" ~key:"F9" ~ctrl:true ~shift:true
        menu_action;
    ];
    selection = [
      selection_item ~id:"native_selection" ~label:"Native Selection"
        ~order:170 menu_action;
    ];
    right_tabs = [
      panel ~id:"native_panel" ~title:"Native Panel"
        (fun ctx width ->
          let open Bogue in
          let w = max 60 width in
          Layout.tower ~name:"native_test_panel" ~sep:4 ~hmargin:8 ~vmargin:8
            ~align:Draw.Min [
            Layout.resident ~w ~h:20
              (Widget.label ~size:12 ~align:Draw.Min
                 (Printf.sprintf "Native page %d/%d" ctx.page
                    ctx.total_pages));
          ]);
    ];
    on_load = Some (fun ctx ->
      Printf.eprintf "[NativeTest] loaded language=%s\n%!" ctx.language);
  } in
  register plugin
