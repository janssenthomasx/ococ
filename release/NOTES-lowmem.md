低内存构建（预发布）· Low-memory build (prerelease)

基于 layola13/ococ 主线（含 0.1.61），分支 `hark-lowmem-20261219`，面向 128–512 MB 内存的机器。

## 改动摘要

- **低内存模式** `OPENCODE_LOW_MEM=1`（内存 < 1 GiB 时自动开启，`OPENCODE_LOW_MEM=0` 强制关闭）：更早做空闲压缩、单 malloc arena、更小的渲染缓存、5 分钟发现轮询，models 目录刷新推迟到 TUI 空闲时。
- **GC 策略**：自动压缩只留作紧急刹车，改为用户不可见的空闲时压缩；malloc 调优与 trim。
- **models 目录**：解码结果哈希共享（12.7 → 2.9 MB），流式写缓存，刷新时减少 body 拷贝/摘要开销并用突发 GC 配置，刷新峰值显著下降。
- **TUI**：侧边栏 diff 对未跟踪文件补丁封顶（1 MB，低内存模式 256 KB）；修复 state/draw 锁顺序导致的冻结。
- **诊断**：`OPENCODE_MEMSTAT` / `OPENCODE_MEMPROF` 内存统计与采样。

## 测量结果

- 128 MB 内存预算：本构建**通过**，峰值 **105.9 MB**；上游同场景**失败**（149.5 MB 时超限）。
- 以上为沙箱内使用 mock provider 的测量，不含真实模型网络请求的全部开销。

## 产物

- `cli-<target>-<version>.tgz`：安装器格式（`package/bin/opencode` + `package/bin/sqrequest`）。
- `opencode-<target>.tar.gz`：独立归档。
- `*.debug`：分离的调试符号。`SHA256SUMS`：全部文件的 sha256。
- linux-x64：Ubuntu 22.04 构建，glibc ≥ 2.31（CI 实测最高符号版本 GLIBC_2.29）。
- linux-arm64：Ubuntu 22.04 arm 构建，glibc ≥ 2.35（2.31 兼容垫片只在 x86_64 上）。

## 注意

- 测量在 arm64 上完成；x86_64 除 CI 构建和 `--version` 冒烟测试外**未经测试**。
- 暂无原生 Windows 构建：依赖库 notty 0.2.3 本身在 mingw 下无法编译（`native/winsize.c` 需要 `sys/ioctl.h`），项目自身的 `lib/pty_stubs.c`、`lib/term_stubs.c`、`sqrequest/sq_stubs.c` 也依赖 `pty.h`/termios。Windows 用户可在 WSL 中使用 linux-x64 包。
