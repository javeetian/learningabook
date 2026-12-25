(** 格式插件适配器：把书籍格式解析器包装成统一的内核插件。

    通过适配器注册的格式插件与其它内核插件共享：
    - 统一元数据（name / version / description / name_key / description_key）；
    - 启用/禁用状态与 settings 持久化（键 [plugin.kernel.<NAME>]）；
    - 生命周期（启用调用 [on_load] 注册解析器，禁用调用 [on_unload] 注销）；
    - 插件管理弹窗展示与请求通道：
      [Kernel.request k "<NAME>" "extensions"] 返回逗号分隔扩展名，
      [Kernel.request k "<NAME>" "kind"] 返回 "text" 或 "fixed"。 *)

val format_plugin_name : string -> string
(** 解析器名转换为内核插件名（转大写，如 "epub" -> "EPUB"）。 *)

module Make_text (_ : Book_format.PARSER) : Plugin_intf.PLUGIN
(** 可重排文本格式插件适配器；描述 i18n 键为 [plugin.format.text.desc]。 *)

module Make_fixed (_ : Book_format.FIXED_PARSER) : Plugin_intf.PLUGIN
(** 固定版式格式插件适配器；描述 i18n 键为 [plugin.format.fixed.desc]。 *)
