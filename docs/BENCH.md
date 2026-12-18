# 对照测量：OCaml 版 vs 原版 opencode

按 docs/ALIGNMENT.md 第 8 小节：启动、RSS、冷编译、产物大小，
与原版同机同法对照。脚本：`bench/compare.sh`（可复现，
`sh bench/compare.sh [runs]`）。

## 方法

- 原版：已安装二进制 `~/.opencode/bin/opencode`，opencode v2.5.1；
  只运行 `--version` / `--help` / `debug paths`，不启动 TUI、不登录；
  原版源码未编译、未运行。
- OCaml 版：本仓库 `dune build` 产物 `_build/default/bin/main.exe`；
  第一/二轮为本地 commit `96256b2`（批次 3 后），第三轮为
  `24040cb`（批次 9 后，64 测试）。
- 启动时间：每命令预热 3 次丢弃，再测 21 次，stdout/stderr 丢弃，
  fork/exec/wait4 墙钟计时，报中位/min/max。
- RSS：同一 wait4 的 `ru_maxrss`（子进程峰值），报 21 次中位。
- 冷编译：`dune clean` 后 `dune build` 墙钟；热编译为紧接着的
  无变更 `dune build`。原版无对应冷编译（不编译原版源码），
  只对照产物大小。
- 先核对三条命令两边输出逐字一致（diff 无差异），再测速，
  保证测的是同一语义。

## 环境

- 2026-12-16 19:01 CST（第一轮）/ 19:02 CST（第二轮）
- Linux 7.0.0-57-generic x86_64，可见 4 核，7.8GiB 内存
- OCaml 4.14.1，dune 3.25.0
- 测量时机器有其他并发开发线在编译（load average 约 2.3–4.2），
  第二轮明显受争用影响，见限制一节。

## 数据

### 产物与编译

| 项 | OCaml 版 | 原版 |
|---|---:|---:|
| 产物大小 | 3,039,944 B（2.90 MiB） | 274,344,112 B（261.63 MiB） |
| 冷编译 | 13.08 s（第一轮）/ 32.17 s（第二轮，争用） | 不测（不编译原版源码） |
| 热编译（无变更） | 0.13 s / 1.08 s（争用） | — |

产物大小比：原版约为 OCaml 版的 90.2 倍。

### 启动时间与峰值 RSS（第一轮，争用较轻）

| 命令 | 版本 | 中位 ms | min ms | max ms | 峰值 RSS 中位 MiB |
|---|---|---:|---:|---:|---:|
| opencode --version | 原版 | 146.5 | 121.8 | 250.7 | 83.8 |
| opencode --version | OCaml | 3.7 | 2.8 | 9.9 | 8.4 |
| opencode --help | 原版 | 152.1 | 116.7 | 301.3 | 83.8 |
| opencode --help | OCaml | 3.0 | 2.8 | 3.9 | 8.5 |
| opencode debug paths | 原版 | 158.0 | 122.7 | 315.2 | 83.8 |
| opencode debug paths | OCaml | 3.0 | 2.8 | 24.5 | 8.5 |

### 第二轮（机器争用严重，仅作噪声参考）

| 命令 | 版本 | 中位 ms | min ms | max ms | 峰值 RSS 中位 MiB |
|---|---|---:|---:|---:|---:|
| opencode --version | 原版 | 1367.7 | 524.6 | 3075.1 | 83.6 |
| opencode --version | OCaml | 16.9 | 3.9 | 106.6 | 8.3 |
| opencode --help | 原版 | 1381.4 | 430.0 | 2440.4 | 83.6 |
| opencode --help | OCaml | 19.7 | 3.3 | 80.4 | 8.2 |
| opencode debug paths | 原版 | 1132.4 | 782.1 | 2622.6 | 83.4 |
| opencode debug paths | OCaml | 10.4 | 3.3 | 73.9 | 8.2 |

## 结论

- 启动：OCaml 版中位约 3–4 ms，原版约 147–158 ms，约快 40–50 倍；
  即使在争用轮次，OCaml 版 min 仍约 3–4 ms。
- RSS：OCaml 版峰值约 8.4 MiB，原版约 83.8 MiB，约 1/10；
  两轮 RSS 中位稳定，不受 CPU 争用影响。
- 产物：2.90 MiB vs 261.63 MiB，约 1/90。
- 冷编译：无争用时约 13 s 全量重建；热编译约 0.13 s。

## 限制与差距

- 只测了三条无副作用短命令；未测 TUI 启动、service 拉起、
  一轮真实流式对话（无已确认的 provider/model/凭据，不编造）。
  原版这三条命令不拉起 background service，OCaml 版亦然，
  对照口径一致，但不能外推到完整会话负载。
- 测量时有并发编译争用，墙钟中位偏高且波动大（第二轮原版
  中位涨到 1.1–1.4 s）；min 与第一轮中位更接近真实启动成本。
  机器空闲时应重跑 `bench/compare.sh` 更新本表。
- OCaml 版功能仍在逐段补齐，产物与 RSS 会随小节增长；
  本表是 commit `96256b2` 时的快照，后续小节后需复测。
- 原版产物包含完整运行时与全部功能，OCaml 版尚未 1:1 补齐
  全部语义，大小/RSS 优势有一部分来自功能未完备，不能当作
  最终结论。

## 第三轮（2026-12-16 21:07 CST，commit `24040cb`，机器严重争用）

重跑 `sh bench/compare.sh 21`。测量期间多条并发开发线同时
编译，load average 一度冲到约 21（4 核机器），墙钟数据只能
作噪声参考；产物大小与 RSS 不受争用影响，为本轮有效数据。

### 产物与编译

| 项 | OCaml 版 | 原版 |
|---|---:|---:|
| 产物大小 | 8,561,600 B（8.16 MiB） | 274,344,112 B（261.63 MiB） |
| 冷编译 | 170.05 s（严重争用） | 不测（不编译原版源码） |
| 热编译（无变更） | 3.92 s（争用） | — |

产物大小比：原版约为 OCaml 版的 32.0 倍（批次 3 后为 90.2 倍；
OCaml 版随功能补齐从 2.90 MiB 增至 8.16 MiB）。

### 启动时间与峰值 RSS（严重争用，仅作噪声参考）

| 命令 | 版本 | 中位 ms | min ms | max ms | 峰值 RSS 中位 MiB |
|---|---|---:|---:|---:|---:|
| opencode --version | 原版 | 3601.3 | 1607.8 | 5395.1 | 82.7 |
| opencode --version | OCaml | 101.0 | 25.1 | 384.3 | 8.4 |
| opencode --help | 原版 | 3599.5 | 2511.0 | 4508.4 | 83.0 |
| opencode --help | OCaml | 154.1 | 31.5 | 272.8 | 8.4 |
| opencode debug paths | 原版 | 3502.8 | 2344.5 | 4241.6 | 83.1 |
| opencode debug paths | OCaml | 31.1 | 9.7 | 97.0 | 8.4 |

- RSS 中位与前两轮一致：OCaml 约 8.4 MiB，原版约 83 MiB，
  约 1/10，不受争用影响。
- 墙钟中位被争用放大一到两个数量级（原版 3.5–3.6 s、
  OCaml 31–154 ms），不能与第一轮直接比较；相对量级仍为
  OCaml 快约 20–100 倍。机器空闲时应重跑更新启动/编译数据。

## 第四轮（2026-12-17 00:31 CST，commit `5229d73`，117 测试，机器争用）

重跑 `sh bench/compare.sh 21`（批次 10 + 审计/差距/接线批后）。
测量期间其他并发开发线在编译（load average 约 1.4–6.5），
墙钟中位仍受争用放大；产物大小与 RSS 为本轮有效数据。

### 产物与编译

| 项 | OCaml 版 | 原版 |
|---|---:|---:|
| 产物大小 | 16,286,432 B（15.53 MiB） | 274,344,112 B（261.63 MiB） |
| 冷编译 | 84.65 s（争用） | 不测（不编译原版源码） |
| 热编译（无变更） | 0.98 s | — |

产物大小比：原版约为 OCaml 版的 16.8 倍（批次 9 后 32.0 倍；
OCaml 版随功能补齐从 8.16 MiB 增至 15.53 MiB，含内置
catalog 快照）。

### 启动时间与峰值 RSS（争用，墙钟仅作噪声参考）

| 命令 | 版本 | 中位 ms | min ms | max ms | 峰值 RSS 中位 MiB |
|---|---|---:|---:|---:|---:|
| opencode --version | 原版 | 1688.1 | 796.5 | 2704.8 | 83.5 |
| opencode --version | OCaml | 178.3 | 32.1 | 297.9 | 14.0 |
| opencode --help | 原版 | 3591.2 | 2698.1 | 4791.7 | 83.0 |
| opencode --help | OCaml | 193.5 | 34.3 | 305.5 | 14.1 |
| opencode debug paths | 原版 | 3796.0 | 1543.9 | 5408.1 | 83.2 |
| opencode debug paths | OCaml | 230.2 | 18.1 | 388.7 | 14.1 |

- RSS 中位：OCaml 约 14.0 MiB（批次 9 后 8.4 MiB，内置
  catalog 快照计入），原版约 83 MiB，约 1/6。
- 墙钟中位被争用放大，不能与第一轮直接比较；min 仍显示
  OCaml 版启动约 18–34 ms、原版约 0.8–2.7 s。机器空闲时
  应重跑更新启动/冷编译数据。

## 2026-12-18 轮：ococ 0.1.18 vs 官方 v2.5.1（release 二进制）

脚本 `bench/perf.py`（同机同法）：体积/安装目录、冷 `models`
后 home 数据目录占用、`--version`/`--help`/`models` 冷热时间与
`ru_maxrss` 峰值、pty TUI 首输出与 5s idle 进程树 RSS。
环境 Linux 7.0.0-57 x86_64、4 CPU、8 GiB，测量时机器有并发负载，
墙钟为中位（启动类 11 次、models 热 5 次）。

| 指标 | ococ 0.1.18 | 官方 v2.5.1 |
|---|---:|---:|
| 二进制 | 20.73 MiB + sqrequest 1.56 MiB = 22.30 MiB | 261.63 MiB |
| 下载包 | 7.59 MiB (.tgz) | 本地无安装包，未测 |
| 安装目录 | 22.30 MiB（两个文件） | 261.6 MiB (~/.opencode) |
| 冷 models 后 home 占用 | 2.88 MiB | 1.32 MiB |
| --version 中位 / 峰值 RSS | 21.5 ms / 24.5 MiB | 127.9 ms / 84.0 MiB |
| --help 中位 / 峰值 RSS | 21.8 ms / 24.5 MiB | 123.9 ms / 84.1 MiB |
| models 冷 | 813 ms / 75.8 MiB | 4923 ms / 84.0 MiB |
| models 热中位 | 94 ms / 46.1 MiB | 160 ms / 83.9 MiB |
| TUI 首输出 | 18–47 ms | 136–314 ms |
| TUI idle RSS（进程树，两轮） | 110–126 MiB | 173–575 MiB |
| TUI 5s 峰值 RSS | 133–147 MiB | 211–644 MiB |
| 长会话峰值 RSS | 134 MiB 最坏（LOWMEM-512M.md） | 未同法测 |
| 流式帧成本 | 2.52 ms avg，60fps cadence | 未同法测 |

口径说明：官方 TUI 两轮 idle RSS 差异大（575→173 MiB，疑
service 热身），故报区间；ococ home 占用大于官方（catalog
解码缓存）；长会话与流式帧官方无同法数据，不编造对照。
512 MiB 为推荐内存下限（最坏峰值 134 MiB，约 3.8 倍余量）。
