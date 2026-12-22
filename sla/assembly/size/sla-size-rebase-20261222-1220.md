# SLA 二进制体积：rebase 到上游 + 密度开关 + vgrow（2026-12-22）

目标：opencode-sla 全量二进制 **20–30 MB，保留全部代码**（不用 `--gc-sections`），等价性不变。OCaml 参考二进制 42.3 MB。

## 0. 当前结论（本节随每次推送更新）

| 构建 | 说明 | 文件大小 | `.text` | strip 后 |
|---|---|---|---|---|
| A | 上游 681808e + 562f2a5，无开关 | 681.2 MB | — | — |
| B | A + `SLA_DC_HELPER=1`（上游 deepcopy 试点） | 168.6 MB | — | — |
| C | 我们的前端（deepcopy 外提 + copy→move + release glue 外提 + phase 3 memcpy） | 165.1 MB | 160.2 MB | — |
| D | C + 后端密度开关（`SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1`） | 83.3 MB | 78.4 MB | — |
| V | D + 前端 phase 3b `__sla_vgrow` | 72.0 MB | 67.1 MB | 67.1 MB |
| R | V + `SA_REGALLOC=1`（只有 forwarding / DSE / copyprop / retarget / xmm15 置零，还没有 promote） | 54.8 MB | 49.9 MB | — |
| P | R + slot promotion（把 slot 提升到空闲的 caller-saved 寄存器） | 51.5 MB | 46.7 MB | — |
| F | P + 每个块只做一次 xorps + `SLA_COPY_OUTLINE_MIN=8` | 46.9 MB | 41.6 MB | — |
| **G（最终）** | P + xorps 去重 + 前端新默认 `copy_outline_min` 64→4、`move_outline_bytes` 48→16，**`SA_REGALLOC` 默认开启** | **43.5 MB** | **38.1 MB** | **38.1 MB** |
| G + lld | G 的同一批 .o 用 `ld.lld --icf=all -s` 链接（只跑了 smoke） | 36.9 MB | 36.9 MB | — |

- **20–30 MB 没有达到。** 最终构建 G 是 43.5 MB（strip 后 38.1 MB），保留全部代码（不用 `--gc-sections`）。
- 和 OCaml 参考（42.3 MB）比：strip 后已经比参考小，未 strip 时基本持平。参考二进制有没有 strip，本次无法核实。
- 本轮从 V 72.0 MB 降到 G 43.5 MB，−39.6%。从 A 算起是 15.7 倍。
- 剩下怎么到 30 MB 以内，估计见第 7.4 节（**未证实**）。

## 1. 已推送

| 仓库 / 分支 | HEAD | 基于 |
|---|---|---|
| janssenthomasx/ocaml-sci `hark-sla-size-20261222`（后端 emit_asm + sa_regalloc） | f517f9d | 上游 bear-ocaml-asm 681808e |
| janssenthomasx/ocaml-sci `hark-sla-size-20261222-frontend`（sla_lower） | 32e6e1b | 上游 xiaomao-sla 562f2a5 |
| janssenthomasx/ococ `hark-sla-size-20261222` | 见第 9 节 | ococ 1f6e11c |

**本轮新增提交**
- **前端**
  - 00c2ac0：phase 3b `__sla_vgrow`
  - 32e6e1b：phase 4，外提阈值 4/16
- **后端**
  - 6fd86fd：`SA_REGALLOC`
  - ff74a3a：xorps 去重
  - f517f9d：`SA_REGALLOC` 改为默认开启

**ococ 分支内容**
- `sla/assembly/size/patches/r22/frontend/0001–0006`：前端补丁
- `sla/assembly/size/patches/r22/backend/0001–0009`：后端补丁
- `sla/assembly/size/tools/`：构建、测量、等价性脚本（新增 `sw.sh` `ut.sh` `qR.sh` `qfin.sh` `slotfwd.py` `hist.py`）
- `sla/assembly/size/evidence/r22/`：日志和分解 JSON
- 本报告

## 2. rebase 与冲突解决

- **后端**：68ba273 系列 rebase 到 681808e。上游 8 个提交中有 7 个改了 `lib/emit_asm.ml`（GNU-stack、SA_HEAP_MB arena、disp8 regalloc、AES-NI、GC barrier inline、inline pin contract、r15 pin）。
  - **冲突 1，`emit_asm` 函数循环约第 139394 行**：上游给 `emit_function` 调用加了 `~flush_elide ~modify_inline ~pure_callees` 参数，我们在同一处用 `.pushsection .text.<label>,"axG",comdat … .popsection` 把 helper 包起来。解决方式：两边都保留，COMDAT 包裹的是上游的新调用签名（见 `patches/r22/backend/0001` 的第一个 hunk）。no-inline 判定放在 `inline_asm.ml` 的 `check_inlineable` / `is_sla_copy_helper`，没有冲突。
  - **冲突 2，前端 `vec_copy_into`**：上游 b13c4a1 给 pilot 标记加了 dst/src 寄存器。我们的外提把原函数改名为 `vec_copy_into_raw`，`vec_copy_into` 只决定内联还是调用 `__sla_vcopy_<elem>`。上游的标记逻辑保留在 `_raw` 里，helper 体和内联路径用同一个生成器（`patches/r22/frontend/0001`）。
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

### 4.1 最终配置 G：全部通过（`full/qfin_G.log`、`full/qr22G.log`）

配置：前端 32e6e1b（ts_G），后端 f517f9d（sa_G），开关 `SA_NO_INLINE=1 SA_FUNCTION_SECTIONS=1 SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1 SA_REGALLOC=1`。

- **smoke**：全量 G 二进制的 `--version` / `--help` / `run --help` 与 `full/smoke_ref` 字节相同（16 / 2390 / 1999 B）。
- **25 个 crate 差分**（whole 模式，与原始 arm 的 base/xbase 输出比较）：DIFF0 25/25（`run/d_G/summary.txt`）。
- **obj 模式 harness**（`--object` + `--runtime` + `--gc-sections` 链接）：8/8 DIFF0。

| harness | `.o` text（字节） |
|---|---|
| json | 86,911 |
| qr | 47,978 |
| mime | 46,951 |
| fuzzy | 207,916 |
| tui_input | 516,548 |
| tool_edit | 652,428 |
| config_load | 724,418 |
| message_json | 320,723 |

  同一套 harness 在 V 上：json 182,361、fuzzy 322,412、tui_input 809,559、tool_edit 1,021,555。
- **cli 对 OCaml oracle**（11290 行）：

| 构建 | 通过的 heap | 失败的 heap |
|---|---|---|
| nr | 1.9 GB、1.3 GB 与 oracle 相同 | 1.0 GB：rc=235 arena exhausted，10863 行 |
| p3 | 1.9 GB、448 MB 与 oracle 相同 | 384 MB：arena exhausted，10836 行 |

  最小 heap 门槛和 V 完全一样：开 regalloc 没有改变内存行为。
  - cli harness 的 whole 模式 `.o` text 是 4.47 MB。V 那次是 25.6 MB，但那次没有设 `SA_NO_INLINE=1` 等开关，所以这两个数不能直接比。

### 4.2 中间构建

- R、P：smoke SAME；json / fuzzy / tui_input / tool_edit 在 obj 模式下 DIFF0。
- F：smoke SAME；json / tool_edit（阈值 8）DIFF0。

### 4.3 V 构建（上一轮）

全部通过：
- smoke 字节相同；
- 25/25 DIFF0；
- obj harness 4/4；
- cli nr 1.9 / 1.3 GB、p3 448 MB 与 oracle 相同。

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

## 7. STEP 2：让 SA 临时值留在寄存器里，以及其他手段

### 7.1 `SA_REGALLOC`（后端，`lib/sa_regalloc.ml`，ocaml-sci 6fd86fd / ff74a3a，现在默认开启）

**做法**
- 这是 `emit_function` 发射完一个函数之后，对该函数的汇编文本做的整体优化。不是图着色分配器，是"块内 forwarding + 全函数活跃性"的组合。
- 每个函数按以下顺序处理：
  1. **xmm15 置零**：`lea rax,[rbp-N]` 后面连续的 `mov qword ptr [rax+8k],0` 改成 `xorps xmm15,xmm15` + `movups [rax+16k],xmm15`。同一个块内只做一次 xorps，遇到 call、未建模指令或标签就重置。全部 .s 里原本没有用到 xmm15。
  2. **slot→寄存器 forwarding**：在直线代码里，如果 slot 是从 rX 存进去的、之后 rX 没被改，那么 `mov rY,[rbp-N]` 改成 `mov rY,rX`，或者直接删掉。
  3. **死 slot store 删除**：在函数 CFG 上做反向活跃性分析，删掉写入后再也不会被读的 slot store。
  4. **寄存器拷贝传播 + 死定义删除**：目的寄存器已经死了的 mov/lea/movzx/movsx 直接删。
  5. **def retarget**：`op rA,src; mov rB,rA`，如果 rA 之后死了，改成 `op rB,src`。
  6. **slot promotion**：满足以下条件的候选 slot 整个换成函数里没出现过的 caller-saved 寄存器（rdx、rsi、rdi、r8–r11）：
     - 没有跨 call、syscall 或未建模指令存活；
     - 所有访问都是已建模的指令；
     - 没有 32 位写。
     生存期不相交的多个 slot 可以共用一个寄存器。

**安全边界**
- **哪些 slot 参与**：只处理"候选 slot"，即从没被 `lea` 取过地址、并且不落在任何 `stack_alloc` 区域里的 slot。区域的精确范围由 emitter 的 `stack_area_off` 传给 pass。
- **call**：这个后端没有 GC 根扫描（emitter 注释写明是手工 freelist 分配器），候选 slot 的地址也从不外泄，所以把 call 看作不读也不写候选 slot。但 call 会清空所有 forwarding 事实，并按 SysV 规则处理寄存器的读写。
- **未建模的指令**：读全部寄存器、清空 forwarding。跳到未知目标的指令读全部 slot 和寄存器。
- **整函数跳过**：只要出现 `[rbp-N]` 操作数和标准 prologue/epilogue 以外的 rbp 用法，这个函数整体不做。
- **不依赖的东西**：不依赖 SA 层面的语义，只依赖汇编文本本身。
- **开关**：`SA_REGALLOC=0` 关闭整个 pass；`SA_REGALLOC_PROMOTE=0` 只关 promotion；`SA_REGALLOC_XZ=0` 恢复每个区域都做一次 xorps。

**效果**

单 unit（unit5，V 前端，四个密度开关全开，`.text` 字节）：

| 阶段 | unit5 `.text` | 相对基线 |
|---|---|---|
| 基线 | 2,196,405 | — |
| 加 forwarding / DSE / copyprop / retarget / xmm15 | 1,546,592 | −29.6% |
| 再加 promotion | 1,440,062 | −34.4% |
| 再加 xorps 去重 | 1,429,731 | −34.9% |

全量二进制：V 72.0 → R 54.8 → P 51.5 MB。

- 原型是 `run/sw/slotfwd.py`，在 .s 层验证过思路：unit0 −30%；json / fuzzy / tui_input / tool_edit 在 obj 模式下 4/4 DIFF0。
- 代价是 build-asm 变慢：全量 dump+build-asm 阶段从 61.7 s 增加到约 145 s（2 核，PAR_B=1）。

### 7.2 前端 copy/move 外提阈值（sla_lower，frontend 分支）

`copy_outline_min` 默认值从 64 改为 4，`move_outline_bytes` 从 48 改为 16。设回 `SLA_COPY_OUTLINE_MIN=64`、`SLA_MOVE_OUTLINE_BYTES=48` 就恢复旧行为。

- helper 体和内联路径用的是同一个生成器，所以只是"内联 vs 调用"的区别。
- **单 unit 测试**（unit5 重新 dump，配 REGALLOC 后端）：
  - 阈值 8/48：1,265,652
  - 4/48：1,248,281
  - 8/24：1,214,655
  - **4/16：1,167,972**（−7.7%）
  - 4/8：1,167,789（和 4/16 一样，取 16）
- **全量二进制**：F（阈值 8）46.9 MB → G（4/16）43.5 MB。

### 7.3 其他项

- **跨 unit 完全相同函数去重（ICF）**：G 的 .o 用 `ld.lld --icf=all -s` 链接得到 36.9 MB，GNU ld + strip 是 38.1 MB，省 1.2 MB（P 上是 53.72→52.67 MB，−1.05 MB）。
  - 只跑了 smoke（三项 SAME），没有跑完整差分，所以没有设为默认链接方式。
  - `--icf=all` 会让不同函数的地址可能相同。SA 代码是否比较函数指针，**未证实**。
  - 用 hash 做 COMDAT 需要在 group 外定义别名符号，但 gas 不能把别名指向别处的 group，本轮没做。
- **Vec push / 索引尾部外提**：统计（unit5，4/16 前端）：
  - 1502 个 VIDX 点，每点内联约 39 字节（其中越界 panic 序列 14 字节），外提后约 20 字节；
  - 700 个 VPUSH_STORE 点。
  - 估计合计约 3–4%（**未证实**）。
  - 本轮没改：`vec_index_addr` 有 8 个调用点各自生成 miss 块，而且 `addr_canon` 给 copy→move 分析提供别名信息，改成调用会丢掉这些信息，需要单独验证。
- **新分配的栈区被立刻整块覆盖时跳过置零**：在 asm 层要证明"中间没有经别的指针读这块区域"，需要做地址逃逸跟踪，本轮没做。置零目前用 xmm15，已经从每个字 8 字节降到每 16 字节 4–5 字节。
- **主题模块重复**：`tui_app/src/tui_themes_local.sla`（350,961 B）和 `tui_themes/src/tui_themes.sla`（350,814 B）。把模块名归一化后还有 468 行 diff，是近似重复而不是完全相同，所以 ICF 去不掉。按约定没有改上游源码。去重后预计省约 3 MB（V 上两份各 3.58 MB，按 G 的压缩比估算，**未证实**）。

### 7.4 到 30 MB 以内还差什么（估计，**未证实**）

G strip 后 38.1 MB。可能的剩余手段：

| 手段 | 估计节省 | 依据 |
|---|---|---|
| 跨 call 存活的值放进 callee-saved 寄存器 | 3–4 MB | 剩下的 slot 读写约占 unit5 代码 28% |
| 消除 call 前后的 pin flush/reload | 约 2 MB | 占 unit5 约 6% |
| VIDX/VPUSH 外提 | 约 1.3 MB | |
| ICF | 1.2 MB | 已测 |
| 主题模块去重 | 约 2.5 MB | |

- 合计约 10–11 MB，即 strip 后约 27–28 MB。
- 前两项有前提：要么 extern 模板遵守 callee-saved 约定，要么 emitter 标出 preserve_pins 调用。emitter 注释说明，嵌套的 extern 模板可能破坏 callee-saved 寄存器，所以现在对非 pure 的调用会 flush。
- 这些都还没有实现，也没有测量。

## 8. 性能与注意事项

**启动时间**（qemu-x86_64，中位数，5 次，`tools/startup.sh`）

| 构建 | `--version` | `--help` | maxrss |
|---|---|---|---|
| V | 43.4 ms | 43.3 ms | 16.3 MB |
| G | 42.7 ms | 38.3 ms | 15.4 MB |

- **注意**：aarch64 沙箱用 qemu 用户态翻译运行 x86-64 二进制，数字只能看相对趋势，不代表原生性能。
- **cli harness 运行时间**（qemu）：G nr 5.0–5.4 s，p3 4.6–4.9 s；V 是 5.0–5.4 s 和 4.9–5.0 s。基本持平。

**未证实 / 注意**
- `SA_NO_ALLOC_INLINE` 对性能的影响：**未证实**（没有做原生基准）。
- copy 外提阈值从 64 降到 4 会多出函数调用，对热路径性能的影响：**未证实**。
- `SA_REGALLOC` 会让 build-asm 变慢约 2.3 倍（全量从 61.7 s 到约 145 s）。
- upstream 有直接写 .o 的编码器（obj_encode.ml）。如果它只支持 emitter 原有的指令子集，就可能不认识 `xorps` / `movups xmm15`。本轮全部走 gas，直接编码路径**未测**。
- lld `--icf=all` 只跑了 smoke。

## 9. 远端校验（`git ls-remote`，2026-12-22 13:05 CST）

```
janssenthomasx/ocaml-sci  f517f9dbd099a04318452ca622aed8c5023c5e42  refs/heads/hark-sla-size-20261222
janssenthomasx/ocaml-sci  32e6e1ba0509f3222889dbf98f817e200e80b57b  refs/heads/hark-sla-size-20261222-frontend
janssenthomasx/ococ       67f814353f2c2f73de8a1dd2de1a636c3ccad9df  refs/heads/hark-sla-size-20261222   (本报告这一节之前的提交；这一节由下一个提交写入)
```

- 只推送到 janssenthomasx 的 fork。
- 没有动 layola13，没有动 main/master，没有 force push。
