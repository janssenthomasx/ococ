# SLA 二进制体积：rebase 到上游 + 密度开关 + vgrow（2026-12-22）

目标：opencode-sla 全量二进制 **20–30 MB，保留全部代码**（不用 `--gc-sections`），等价性不变。OCaml 参考二进制 42.3 MB。

## 0. 当前结论（本节随每次推送更新）

| 构建 | 说明 | 文件大小 | `.text` |
|---|---|---|---|
| A | 上游 681808e + 562f2a5，无开关 | 681.2 MB | — |
| B | A + `SLA_DC_HELPER=1`（上游 deepcopy 试点） | 168.6 MB | — |
| C | 我们的前端（deepcopy 外提 + copy→move + release glue 外提 + phase 3 memcpy） | 165.1 MB | 160.2 MB |
| D | C + 后端密度开关（`SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1`） | 83.3 MB | 78.4 MB |
| **V** | D + 前端 phase 3b `__sla_vgrow` | **72.0 MB**（strip 后 67.1 MB） | **67.1 MB** |

- 尚未达到 20–30 MB。V 比 OCaml 参考（42.3 MB）仍大 1.7×。
- `--gc-sections` 下 V 只有 2.87 MB，但 main 只用到 cli 模型（46565 个函数里只有 984 个可达）。这个数和目标不可比，只作参考。

## 1. 已推送

| 仓库 / 分支 | HEAD | 基于 |
|---|---|---|
| janssenthomasx/ocaml-sci `hark-sla-size-20261222`（后端 emit_asm） | f9c05cb | 上游 bear-ocaml-asm 681808e |
| janssenthomasx/ocaml-sci `hark-sla-size-20261222-frontend`（sla_lower） | 00c2ac0（新增 vgrow 提交） | 上游 xiaomao-sla 562f2a5 |
| janssenthomasx/ococ `hark-sla-size-20261222` | 见第 9 节 ls-remote | ococ 1f6e11c |

ococ 分支包含：
- `sla/assembly/size/patches/r22/frontend/0001–0005`：前端 5 个补丁
- `sla/assembly/size/patches/r22/backend/0001–0006`：后端 6 个补丁
- `sla/assembly/size/tools/`：构建、测量、分解脚本
- `sla/assembly/size/evidence/r22/`：日志和分解 JSON

## 2. rebase 与冲突解决

- **后端**：68ba273 系列 rebase 到 681808e。上游 8 个提交中有 7 个改了 `lib/emit_asm.ml`（GNU-stack、SA_HEAP_MB arena、disp8 regalloc、AES-NI、GC barrier inline、inline pin contract、r15 pin）。
  - **冲突 1，`emit_asm` 入口约第 139394 行**：上游新增 `modify_inline` / `flush_elide` 开关，我们新增 COMDAT/no-inline 的 helper 判定。两边都保留：上游的开关读取放在前面，我们对 `__sla_deepcopy_* / __sla_move_* / __sla_vcopy_* / __sla_relelems_*` 的 COMDAT 分组和 no-inline 判定接在后面。
  - **冲突 2，`vec_copy_into` 标记**：上游 b13c4a1 的 pilot 标记带 dst/src 寄存器。我们保留了上游的标记格式，并让外提的 `__sla_vcopy_<elem>` 继续把标记打在调用点，不打在 helper 内部。
- **前端**：d0e96fc / 8da7620 / 60389a7 rebase 到 562f2a5。
  - 上游的 `SLA_DC_HELPER` 试点（e77732d）和我们的 deepcopy 外提功能重叠。我们的路径默认开启。`dc_is_heavy` 采用上游 562f2a5 的按类型名 memo 版本。
  - 之后叠加 phase 2、2b、3、3b，分别得到 9cc3f31、829fe5f、602f668、233a8ba、00c2ac0。

## 3. 各开关的节省

**测法**：单个 unit（`unit5.x.sa`，V 前端），只改一个开关，看 `as` 后的 `.text` 大小。基线已带 `SA_NO_INLINE=1 SA_FUNCTION_SECTIONS=1 SA_NO_ALLOC_INLINE=1`。脚本：`run/sw/sw.sh`。

| 配置 | unit5 `.text` | 相对基线 |
|---|---|---|
| 不带 `SA_NO_ALLOC_INLINE`（alloc 内联） | 3,185,738 | **+28.0%** |
| 基线 | 2,489,735 | — |
| `SA_SLOT_SHARE=1` | 2,279,326 | −8.5% |
| `SA_IMM32_MOV=1` | 2,439,846 | −2.0% |
| `SA_ALLOC_DIE=1` | 2,459,101 | −1.2% |
| `SA_MEMCPY_CALL=1` | 2,487,350 | −0.1% |
| 四个开关全开 | 2,196,405 | −11.8% |

- 全量二进制上，C→D 是 165.1→83.3 MB。其中主要是 `SA_NO_ALLOC_INLINE`（alloc 走调用，不内联 bump 指针 + 越界检查），其余是 SLOT_SHARE 等四个开关。
- 每个开关单独在全量二进制上的数没有测，单 unit 比例可作估计（未证实）。
- D→V（vgrow）：83.3→72.0 MB，−11.3 MB。

## 4. 等价性

**V 构建：全部通过**
- smoke：`--version` / `--help` / `run --help` 与 `full/smoke_ref` 字节相同
- 25 个 crate 差分：DIFF0 25/25
- obj 模式 harness：json / fuzzy / tui_input / tool_edit 4/4 DIFF0
- cli 对 OCaml oracle：11290 行
  - nr 构建在 heap 1.9 GB / 1.3 GB 下与 oracle 相同
  - p3 构建在 heap 448 MB 下与 oracle 相同
  - 1.0 GB（nr）和 384 MB（p3）下都报 `SA heap arena exhausted`。这是 heap 不够导致的预期失败，不是输出差异。

**D 构建**：smoke 同上，cli nr 1.9 GB / 1.3 GB 与 oracle 相同。

## 5. 体积分解（V，`run/bd_r22V.json`）

**按类别（函数 `.text` 合计 64.9 MB）**
- 用户代码：61.96 MB
- glue：2.94 MB
  - deepcopy 2.21 MB
  - move 0.48 MB
  - vcopy 0.15 MB
  - release 0.09 MB
- runtime：0.04 MB

**按 crate**：server_handlers 1.65 MB、tui_app 1.42、runner_routing 1.36、provider_meta 1.24、pty 1.19……分布很平，没有哪一个特别突出。

**SA 指令**：共 4.99 M 条，平均 **约 13 字节机器码 / SA 指令**。要到 25 MB 需要约 5 字节/条。

**C 构建里的 SA 指令构成**
- Vec push 约 30%
- Vec copy 约 15%
- 边界检查约 7%

**后端发射方式**：几乎每条指令都是"从帧槽加载操作数 → 运算 → 写回帧槽"。这是最大的剩余杠杆，见 STEP 2。

**重复**
- 795 组完全相同的函数，共 1.33 MB
- `tui_themes_local.sla` 与 `tui_themes.sla` 内容重复，各 3.58 MB。这是上游源码问题，只记录，不改。

## 6. heap 与 SA_HEAP_MB 的耦合

- 上游 681808e（ef695e0）起，object unit 会把 `SA_HEAP_MB` 烤进 alloc 内联的边界检查。所以 unit 和 runtime 的 heap 大小必须一致。
- `full_build.sh` 用 `HEAP_MB` 同时设置两者。
- 用 `SA_NO_ALLOC_INLINE=1` 时，alloc 走 runtime 调用，unit 里没有烤进去的常量，这层耦合也就没有了。
- cli 最小 heap：nr 构建 1.3 GB 能过、1.0 GB 失败；p3 构建 448 MB 能过、384 MB 失败。

## 7. STEP 2 进展

（待更新）

## 8. 未证实 / 注意

- `SA_NO_ALLOC_INLINE` 对性能的影响：**未证实**（没有做基准）。
- qemu 下的启动计时只是粗略参考：aarch64 沙箱用 qemu-x86_64 运行，数字不代表原生性能。

## 9. 远端校验

（待更新）
