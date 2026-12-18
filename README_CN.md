# ocaml-opencode

[English](README.md) | 简体中文

用 OCaml 4.14.1 复刻 opencode：1:1 语义复刻。所有用户可见面与
opencode 本身一致——命令、参数、默认值、配置路径/格式、
provider/model 命名、session/message 模型、流式协议、工具名/schema、
TUI/mini 布局、快捷键与主题。不发明新界面。对齐目标见
`docs/ALIGNMENT.md`（opencode v2.5.1）。

定位：轻量、快速，主要给低配机器用。内存第一优先级，RSS 禁止
超过 1G，推荐最低内存 512 MiB。系统不需要装 Bun/Node/curl：
请求由独立程序 sqrequest（纯 OCaml）承担，下载 release 时两个
asset 放同一目录。

## 性能对照官方 opencode

![性能柱状图](docs/assets/perf-cn.svg)

两个数据来源，标注口径、诚实呈现：**WSL** = 用户在 Windows WSL
实测（ococ 0.1.16 vs 官方 v2.6.3，同机同目录，2026-12-18）；
**本机** = 同机同法 release 二进制实测（ococ 0.1.18 vs 官方
v2.5.1，可复现 `python3 bench/perf.py`，方法与限制见
`docs/BENCH.md`，柱状图 `python3 bench/charts.py` 生成）。

### WSL 实测（用户，2026-12-18）

| 指标 | ococ | 官方 v2.6.3 | 结果 |
|---|---:|---:|---|
| 程序体积 | 21 MB（21,658,696 字节） | 258 MB（269,670,576 字节） | 小 12.4 倍 |
| 冷启动 `--version` / `--help` | 0.00–0.01 秒 | 0.06–0.07 秒 | 约 6 倍快 |
| 刚启动内存 | 约 73 MB | 前端 199 MB + 后端 330–356 MB | 少约 7 倍 |
| 干活 1 小时 18 分后内存 | 254 MB（PSS 246 MB） | 185 + 348 = 533 MB | 少 2.1 倍 |
| 内存峰值 | 248 MB | 后端峰值 530 MB | 少 2.1 倍 |
| 进程结构 | 1 个主进程（+ sqrequest 9.6 MB） | 2 个常驻进程（前端 + serve 后端）+ pty 守护 | 无常驻后端 |
| 待命 CPU（3 秒采样） | 5.3%（单核） | 0.3% + 1.0% = 1.3% | **官方赢，待命更安静** |
| 安装目录占用 | ~/.local/bin 21 MB | ~/.opencode 316 MB（本体 258 MB + node_modules 59 MB） | 小 15 倍 |
| 共用数据目录 | ~/.local/share/opencode 302 MB | 两边共用同一目录 | 打平，不算谁赢 |

内存会随长会话增长（刚启动 73 MB → 干活 1h18 后 254 MB）；
即便如此仍不到官方前端+后端的一半，且关窗口全释放，官方后端
则一直常驻。

### 本机实测（2026-12-18，ococ 0.1.18 vs 官方 v2.5.1）

| 指标 | ococ 0.1.18 | 官方 v2.5.1 | 倍率 |
|---|---:|---:|---|
| 二进制体积 | 20.73 MiB + sqrequest 1.56 MiB = 22.30 MiB | 261.63 MiB | 小 11.7 倍 |
| 下载包 | 7.59 MiB（.tgz） | 本地无安装包，未测 | — |
| 安装目录占用 | 22.30 MiB（两个文件） | 261.6 MiB（~/.opencode） | 小 11.7 倍 |
| 冷 `models` 后数据目录 | 2.88 MiB | 1.32 MiB | **官方更小** |
| `--version` / `--help` 中位 | 21.5 / 21.8 ms | 127.9 / 123.9 ms | 约 6 倍快 |
| `--help` 峰值 RSS | 24.5 MiB | 84.1 MiB | 少 3.4 倍 |
| `models` 冷 / 热 | 813 ms，75.8 MiB / 94 ms | 4923 ms，84.0 MiB / 160 ms | 快 6.1 / 1.7 倍 |
| TUI 首帧输出 | 18–47 ms | 136–314 ms | 更快 |
| TUI 空闲 / 峰值 RSS | 110–126 / 133–147 MiB | 173–575 / 211–644 MiB | 更少 |
| 长会话峰值 RSS | 最坏 134 MiB（docs/LOWMEM-512M.md） | 未同法测 | — |
| 流式帧成本 | 平均 2.52 ms，60 fps | 未同法测 | — |

## 状态

- CLI 与原版二进制对照 461/461 用例字节一致，46/46 help 一致；
  可观察行为约 97%，深层语义约 91%（差距见 `docs/GAP-AUDIT.md`）。
- 官方免费模型真实推理已通（ember/iceman/subq），经 sqrequest
  纯 OCaml 传输（TLS 1.3 + PSK + TLS 1.2），无 Bun/Node/curl。
- 插件为 OCaml 编译可执行文件，走原版同款 NDJSON RPC；
  JS/TS 插件入口报迁移错误。示例见 `examples/ocaml-plugin/`，
  文档 `docs/PLUGIN-OCAML.md`。
- `--version` 保持 2.5.1，内部版本 0.1.x 显示在 `--help` 与
  release tag（v2.5.1-0.1.x）。不追上游 2.6.x，只吸收 bug 类修复。
- 不捆绑任何依赖；首次启动列出缺失的系统依赖并英文提示是否安装。

## 构建与测试

```sh
export OPAMROOT="$HOME/workspace/lion-relay/opam-root"
export PATH="$HOME/workspace/lion-relay/opam-root/lion-4.14.1/bin:$PATH"
dune build bin/main.exe sqrequest/sqrequest.exe
./_build/default/bin/main.exe --help
```

全量 `dune runtest` 在 GitHub Actions 跑；本地只跑改动相关的测试。

## 系统要求

Linux x64，glibc >= 2.31（Ubuntu 20.04 / Debian 11 起）。
release 二进制 strip、保留 PIE。其他系统依赖首次运行检查并提示安装。
