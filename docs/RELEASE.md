# 发布打包核对记录

原版证据（只读纯文本，未编译/运行原版源码）：

- 原版 `install` 脚本：选项 `-h/--help`、`-v/--version <version>`、
  `-b/--binary <path>`、`--no-modify-path`；安装目录
  `$HOME/.opencode/bin`；产物名 `opencode`（Windows `opencode.exe`）；
  另建 `opencode2` legacy shim；按 shell（fish/zsh/bash/ash/sh）写
  PATH 配置；`GITHUB_ACTIONS` 时追加 `$GITHUB_PATH`；结尾 banner 与
  `OpenCode includes free models, to start:` 文案。
- 原版下载形状：平台包 `@opencode/cli-<target>`，文件
  `cli-<target>-<version>.tgz`，解包后取 `package/bin/opencode`；
  target 为 `<os>-<arch>`（linux/darwin/windows × x64/arm64），
  x64 无 AVX2 加 `-baseline`，Linux musl 加 `-musl`。
- 原版 `packages/cli/package.json`：name `@opencode/cli`、
  version 与对齐目标一致（2.5.1）、license MIT、bin opencode/opencode2、
  files 只含 bin。
- 原版 `script/release.ts` / `script/pack.ts`：版本号语义
  major/minor/patch 或显式 semver，产物进 dist。

## 本实现

- `release/build.sh`：`dune build --profile release bin/main.exe`
  （public_name 已是 `opencode`），按原版 target 命名打
  `dist/cli-<target>-<version>.tgz`，包内 `package/bin/opencode`
  （755）+ `package/package.json`（name `@opencode/cli-<target>`、
  version、license、bin、files）；版本默认取 `lib/cli.ml` 的
  version，可用 `-v/--version` 或 `VERSION` 覆盖，`--out` 改输出目录。
  同时复制 `install.sh` 到 dist，并生成 `checksums.txt`
  （sha256sum 格式，含 tarball 与 install.sh）。
- glibc 下限 2.31（Ubuntu 20.04 / Debian 11，与原版一致）：构建机
  24.04/glibc 2.39 产物原本最高 GLIBC_2.38。超过 2.31 的符号全部来自
  预编译 OCaml runtime/crt：fmod/hypot（libm 新默认）、__isoc23_strtol、
  pthread_*/dl*/forkpty/__libc_start_main（2.34 libpthread/libdl/libutil
  并入 libc）、pthread_sigmask（2.32）、stat64 家族（2.33）。
  `lib/pty_stubs.c` 本地定义这些符号，经 dlvsym（本对象内 .symver 钉
  GLIBC_2.2.5）转发宿主实现；release 链接加 DT_NEEDED
  libdl/libpthread/libutil 供 ≤2.31 宿主查找。实测产物最高
  GLIBC_2.29；`release/build.sh` 构建后 objdump 校验，超过 2.31 直接
  失败。无需 docker/musl/zig/交叉工具链，不内嵌依赖。
- release 体积：dune release profile 仍带 -g（ocamlopt 4.14 无 flambda
  -O2，C stub 走 gcc -O2，inline 默认 1.25），产物 36.8MB 中 debug_info+
  symtab/strtab 约 12MB、export-dynamic 的 dynsym/dynstr 与 PIE 的
  193k 条 RELATIVE 重定位约 7.7MB。build.sh linux release 改
  -no-pie + --no-export-dynamic（应用不用 Dynlink）并 strip 暂存产物
  （debug 分离为 dist/opencode-<target>.debug）：17.1MB，tgz 6.2MB，
  --help 启动约快 25%。catalog 快照已 gzip+base64 嵌入（589KB）。
- `release/install.sh`：选项、安装目录、shim、PATH 处理、banner
  与原版一致；`--binary` 本地安装与原版一致。下载路径从
  `OPENCODE_RELEASE_BASE_URL` 取 `cli-<target>-<version>.tgz`，
  未指定版本时读同目录 `latest.txt`；若发布目录有
  `checksums.txt` 则校验 sha256 后再解包。
- `lib/release.ml`：channel/version 语义（packages/script：env
  channel、非 preview 版本推 latest、分支 sanitize/detached、
  preview 版本 `0.0.0-<channel>-<build>`、release 输入
  major/minor/patch/显式 semver）、升级通道 URL（updater：
  channel sanitize、encodeURIComponent、brew homebrew 分布、
  brew-core formulae API、install 的 latest metadata 端点）、
  install target 探测（Rosetta、Windows ARM 模拟、baseline
  linux/darwin/windows、musl、SSE4.2/POPCNT 与 AVX CPU 门）、
  npm registry 解析与包名迁移（@opencode / @opencode-ai）、
  pack 形状（wrapper/binary package.json、tarball 名、standalone
  archive 名与选择、binary 版本一致性错误文案）、install 布局
  （目录、opencode2 shim、shell config 候选、PATH 命令）。
- `release/install.sh` 探测补齐 Rosetta / Windows ARM /
  darwin+windows baseline（与原版一致）；`release/build.sh`
  另产 `latest.txt` 与 standalone archive
  （linux `opencode-<target>.tar.gz` 固定时间戳、其余 zip），
  checksums 覆盖之。
- `ocaml_opencode.opam`：补 `notty >= 0.2.3` 依赖（lib/dune 已用
  notty/notty.unix；notty 要求 OCaml < 5.4，与 4.14.1 目标一致），
  dune >= 3.0，补 install 段。

## 差距

- OCaml 版未发布到原版 npm 包（`@opencode/cli-<target>`）与
  opencode.ai 更新接口，install.sh 不发明默认下载源：下载需
  `OPENCODE_RELEASE_BASE_URL`，版本发现用 `latest.txt` 代替原版
  update API；下载进度条已按原版复刻（width 50 ■/･、content-length
  轮询、隐藏光标、windows/非 TTY 回退 curl -#），CPU 能力拦截只在
  `lib/release.ml` 纯层（OCaml 产物不依赖 SSE4.2，install.sh
  不拦截）。
- 只构建当前机器 target：原版 Bun 单机交叉编译 12 target
  （linux/darwin/windows × arm64/x64 + baseline/musl），OCaml 需
  每 triple 一套交叉工具链，未验证；`release/build.sh
  --list-targets/--target` 已按原版矩阵校验命名，跨 target 明确
  报错不假装产物。签名/公证只做形状（codesign argv、entitlements、
  notarytool/stapler、Authenticode 校验判据），真签名需 Developer ID
  / Windows 证书，未执行。渠道渲染形状已备（Homebrew formula、
  AUR PKGBUILD/.SRCINFO、WinGet manifests、Docker skopeo argv、
  publish_update body），未真发布；原版无 scoop 渠道（Windows 为
  winget，提交在原版亦暂停），不发明。
- 产物是动态链接的 OCaml native binary（依赖系统 libc），
  与原版 Bun 单文件自包含产物不同；musl/baseline 命名已对齐，
  但对应构建环境未验证。

- 批11 补齐（lib/release.ml 纯层 + test_release3）：12 target 矩阵/
  选择/triple/native 包名、进度条渲染与门控、macOS 签名三 target/
  entitlements/identity 解析/codesign+verify argv（dry ad-hoc）、
  notarize/staple argv、Windows Authenticode 判据、渠道清单
  （npm/opencode/homebrew/aur）、Homebrew/AUR/WinGet/Docker 渲染与
  publish_update body；install.sh 进度条与原版同形；build.sh
  target 矩阵校验（版本解析随 cli_wire 修正）。

- 0.1.13 sqrequest 打包：`release/build.sh` 同一 release profile
  构建 `sqrequest/sqrequest.exe`，与主二进制同放
  `package/bin/`（`opencode` + `sqrequest`，Windows 加 .exe），
  两者都 strip、debug 分离（`opencode-<target>.debug` +
  `sqrequest-<target>.debug`）、glibc 2.31 objdump 校验；
  standalone archive 同含两者，checksums 覆盖全部产物，
  package.json bin 含 sqrequest。`install.sh` 下载/本地
  `--binary` 两路都把 sqrequest 装到主二进制同目录
  （transport auto 同目录发现优先 sqrequest），`latest.txt`
  仍由 build.sh 写、install.sh 读。系统无需安装 Bun/Node；
  `lib/deps.ml` 不再报告 bun 缺失。CI（.github/workflows/
  test.yml）构建 sqrequest 并跑全量 runtest。
