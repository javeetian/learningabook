# 内置 CA 证书包

`cacert.pem` 来自 <https://curl.se/ca/cacert.pem>（Mozilla CA 根证书包），用于客户端在系统信任库不可用时的兜底信任锚。

- 下载日期：2026-12-27
- 证书列表随 Mozilla 根证书计划更新，可重新从上述地址下载覆盖
- 如系统信任库可用，默认优先使用系统信任库；企业内网/自签中继可通过设置 `tls_ca_file`、环境变量 `LABB_CA_FILE` 或 `OCAML_EXTRA_CA_CERTS` 追加自定义 CA
