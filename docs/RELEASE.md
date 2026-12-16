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
- `release/install.sh`：选项、安装目录、shim、PATH 处理、banner
  与原版一致；`--binary` 本地安装与原版一致。下载路径从
  `OPENCODE_RELEASE_BASE_URL` 取 `cli-<target>-<version>.tgz`，
  未指定版本时读同目录 `latest.txt`；若发布目录有
  `checksums.txt` 则校验 sha256 后再解包。
- `ocaml_opencode.opam`：补 `notty >= 0.2.3` 依赖（lib/dune 已用
  notty/notty.unix；notty 要求 OCaml < 5.4，与 4.14.1 目标一致），
  dune >= 3.0，补 install 段。

## 差距

- OCaml 版未发布到原版 npm 包（`@opencode/cli-<target>`）与
  opencode.ai 更新接口，install.sh 不发明默认下载源：下载需
  `OPENCODE_RELEASE_BASE_URL`，版本发现用 `latest.txt` 代替原版
  update API；原版的下载进度条、CPU 能力拦截（SSE4.2/POPCNT）、
  Rosetta/Windows ARM 探测、npm registry 解析未复刻。
- 只构建当前机器 target；交叉编译多平台、签名/公证、Homebrew/
  scoop 等渠道未做。
- 产物是动态链接的 OCaml native binary（依赖系统 libc），
  与原版 Bun 单文件自包含产物不同；musl/baseline 命名已对齐，
  但对应构建环境未验证。
