(** 事件处理函数类型：接收 topic 和 payload（JSON 字符串） *)
type handler = string -> string -> unit

(** 事件总线内部状态 *)
type t = (string, handler list) Hashtbl.t

let create () : t =
  Hashtbl.create 16

let publish (bus : t) (topic : string) (payload : string) : unit =
  match Hashtbl.find_opt bus topic with
  | None -> ()
  | Some handlers ->
      List.iter (fun h ->
        (* 每个 handler 用 try...with 包裹，单个插件异常不影响其他订阅者 *)
        try h topic payload
        with exn ->
          Printf.eprintf "[EventBus] handler for '%s' raised: %s\n%!"
            topic (Printexc.to_string exn)
      ) handlers

let subscribe (bus : t) (topic : string) (h : handler) : unit =
  let existing = Option.value (Hashtbl.find_opt bus topic) ~default:[] in
  Hashtbl.replace bus topic (h :: existing)

let unsubscribe (bus : t) (topic : string) (h : handler) : unit =
  match Hashtbl.find_opt bus topic with
  | None -> ()
  | Some handlers ->
      let filtered = List.filter (fun f -> f != h) handlers in
      if filtered = [] then
        Hashtbl.remove bus topic
      else
        Hashtbl.replace bus topic filtered
