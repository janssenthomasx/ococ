低内存构建（预发布）· Low-memory build (prerelease) — lowmem2

基于 layola13/ococ 主线（含 0.1.61），分支 `hark-lowmem-20261219`。本版新增 `--mem` 内存档位，面向 32–512 MB 内存的机器。

## 用法

- `opencode --mem <MB>`（或 `--mem=<MB>`、环境变量 `OPENCODE_MEM=<MB>`）：128 / 64 / 32 / 16 档；不给时按 `MemTotal` 自动选档（< 128 MiB → 32，< 256 MiB → 64，< 1 GiB → 128）。
- `OPENCODE_LOW_MEM=1` 仍可用（= 128 档，`2` = 64 档，`0` = 关闭）。

## 改动摘要（相对 lowmem1）

- `--mem` 分档：缓存尺寸、GC 参数、sqlite `cache_size`、发现轮询间隔随档位收紧；64 档及以下不后台下载 models.dev（`OPENCODE_MODELS_FETCH=1` 可开）。
- models 目录流式解码（按 provider 逐个解码并共享），32 档只解码可用 provider。
- sqrequest 常驻进程空闲时压缩堆、`malloc_trim`。
- 32 档最小 UI：无侧边栏、静态 spinner、无标签滚动。
- 64 档及以下：只渲染可见消息（行高单独缓存），长会话不再每帧整段重渲染（修复 32 档空闲 CPU 7–11 %、空闲后首键 100+ ms）。
- 64 档及以下：压缩后释放二进制中从未写过的干净文件页（代码段与数据段）。
- `--help` 列出 `--mem`。

## 测量结果（arm64 沙箱、mock provider、真实 TUI；TUI + 全部子进程 PSS 之和，超预算即杀）

- 128 MB / 64 MB：通过（数字见分支上的测量报告）。
- 32 MB：只计不可回收的匿名内存（`Pss_Anon`）时**通过**（峰值约 30 MB）；把二进制文件页也计入的严格 PSS 口径下**不通过**（不设预算时峰值约 38 MB）。
- 16 MB：不可行。
- 以上为沙箱内 mock provider 测量，不含真实模型网络请求的全部开销；没有 cgroup，真实内核 OOM 行为未验证。

## 产物

- `cli-<target>-<version>.tgz`：安装器格式（`package/bin/opencode` + `package/bin/sqrequest`）。
- `opencode-<target>.tar.gz`：独立归档。
- `*.debug`：分离的调试符号。`SHA256SUMS`：全部文件的 sha256。
- linux-x64：Ubuntu 22.04 构建，glibc ≥ 2.31。
- linux-arm64：Ubuntu 22.04 arm 构建，glibc ≥ 2.35。

## 注意

- 测量在 arm64 上完成；x86_64 除 CI 构建和冒烟测试外**未经测试**。
- 发布包是默认 PIE 构建。非 PIE 构建（`OCC_NO_PIE=1`）在 32 档内存更低，但不在发布包里。
- 暂无原生 Windows 构建（notty 与本项目的 pty/termios 存根不支持 mingw）。Windows 用户可在 WSL 中使用 linux-x64 包。
