# U68：程序值与期望值的比较（R/U68_compare.R 自动生成）

程序值：`output_safe/U68/`（tag u68-program-r1）。期望值：`manuscript/v4_input/U68_expected/`，由封存文件 `U68_expected_sealed.zip`（MD5 1949fd8544c879c3e8cbd0037e16b305，与指令相同）在 tag 之后解压；解压的文件与压缩包中的清单（8 个文件、大小）一致：是。
不改任何代码与期望值，不重跑程序。每处不符的初步归类：(a) 期望值算错；(b) 程序与文字规则不符；(c) 文字规则没有写到的细节。由 Claude 逐条裁定。

## 1. 各部分的行数

| 部分 | 期望值行数 | 比较行数 | 相同 | 不符 | 未运行 | 待归类 |
|---|---|---|---|---|---|---|
| A 暴露 | 80 | 80 | 80 | 0 | 0 | 0 |
| A 纳入标准 | 17 | 17 | 16 | 1 | 0 | 0 |
| B1 结局 | 11 | 11 | 11 | 0 | 0 | 0 |
| B2 协变量 | 11 | 11 | 11 | 0 | 0 | 0 |
| C 统计 | 130 | 130 | 112 | 6 | 12 | 0 |
| 合计 | 249 | 249 | 230 | 7 | 12 | 0 |

- 容差：暴露 W、H、NH、U 0.01 分钟；类别与 art_line 完全相同；纳入标准 n_readings、monitored_min、case_min 完全相同，coverage 4 位小数，合格完全相同；结局与协变量完全相同（log 时长 <1e-6）；统计的数值相对 ≤1e-6 或绝对 ≤1e-8，判定完全相同。
- 统计部分：期望值 JSON 的每个叶子一行（`label` 是说明文字，不比较）；程序值取自 `U68_program_stats.json` 中的冻结函数输出，来源写在每行的说明中。程序没有单独输出的量（如 Holm 的阈值、单独的 AIC、次要分析的 SE）记为「未运行」，没有另行计算。
- 表示法的统一（不改变数值）：逻辑值 TRUE/FALSE/1/0 视为同一写法；空格、NA、null 视为缺失；字符判定不分大小写。

## 2. 不符

### A-elig|H12（A 纳入标准）

- 不同的项：n_readings
- 期望值：n_readings=0; monitored_min=NA; case_min=30; coverage=NA; eligible=FALSE
- 程序值：n_readings=NA; monitored_min=NA; case_min=30; coverage=NA; adequate=FALSE; bp_source=NA
- 程序的 ENG 时间段：（没有时间段：程序没有给出结果）
- 期望值的推算：`manuscript/v4_input/U68_expected/U68_worked_examples.md` 中「### H12.」一节
- 冻结代码：R/UC0b3_exposure.R 第 59 行；R_exposure_engine.R 第 14 行
- 期望值的 basis：rule
- 初步归类：**c**
- 说明：归类理由：没有有效读数时 bp_metrics 不返回这一例，C0b3 的原式在合并（all.x）后得到 n_readings 为缺失（NA），合格为 FALSE；期望值写 0。文字规则（至少 10 个读数）没有写到没有读数的病例记为 0 还是缺失；合格的判定两者相同

### C|CH3b_exploratory.beta（C 统计）

- 不同的项：beta
- 期望值：0.0107335356195577
- 程序值：0.0107333643363072
- 冻结代码：R/U28_lib_c1.R 第 147 行
- 期望值的 basis：rule
- 初步归类：**c**
- 说明：程序值来源：log(c1_analyze()$est[CH3b]$or)；归类理由：差 1.7e-7（相对 1.6e-5），超出容差。程序用 logistf 1.26.1 自己的收敛标准（方案 §4：logistf's own convergence criteria；默认 xconv 1e-4 等），期望值的脚本（stats_synth.py 第 114–140 行的 logit_fit）迭代到步长 <1e-12。文字规则没有要求更严格的收敛；差异来自收敛精度

### C|CH3b_exploratory.se（C 统计）

- 不同的项：se
- 期望值：0.139791002358159
- 程序值：0.138220825098342
- 冻结代码：R/U28_lib_c1.R 第 147 行
- 期望值的 basis：rule
- 初步归类：**c**
- 说明：程序值来源：$est[CH3b]$se_log；归类理由：程序：logistf 的 sqrt(diag(vcov()))（est_firth；方案 §4：the Wald-type SE from the penalised information matrix）；期望值：在 Firth 估计处的 (X'WX)^-1（stats_synth.py 第 137–140 行）。文字规则没有写明「penalised information matrix」的具体算法；两者相差约 1.1%

### C|CH3b_exploratory.lo（C 统计）

- 不同的项：lo
- 期望值：0.768548356800361
- 程序值：0.707747297029375
- 冻结代码：R/U28_lib_c1.R 第 147 行
- 期望值的 basis：rule
- 初步归类：**a**
- 说明：程序值来源：$est[CH3b]$lo；归类理由：方案 §4 的表中 CH3b 一行规定 penalised likelihood-ratio test and profile-likelihood CI；程序用 logistf 的 profile likelihood CI（pl = TRUE）。期望值是 Wald CI exp(beta ± 1.96 × se)（stats_synth.py 第 142–145 行的 wald()），与文字规则不符

### C|CH3b_exploratory.hi（C 统计）

- 不同的项：hi
- 期望值：1.32938823882225
- 程序值：1.29504415407623
- 冻结代码：R/U28_lib_c1.R 第 147 行
- 期望值的 basis：rule
- 初步归类：**a**
- 说明：程序值来源：$est[CH3b]$hi；归类理由：同上一行：期望值为 Wald CI，文字规则与程序为 profile likelihood CI

### C|CH3b_exploratory.p（C 统计）

- 不同的项：p
- 期望值：null
- 程序值：0.946884030349037
- 冻结代码：R/U28_lib_c1.R 第 147 行
- 期望值的 basis：rule
- 初步归类：**a**
- 说明：程序值来源：$est[CH3b]$p；归类理由：期望值没有算这一 P 值（stats_synth.py 第 183 行：penalised LR test is not reproduced here，写为 null）；文字规则（方案 §4 表中 CH3b 一行）要求惩罚似然比检验，程序给出 logistf 的惩罚似然比 P。这是期望值缺项，不是算错；暂归 (a)

### C|CH3b_exploratory.set（C 统计）

- 不同的项：set
- 期望值：skip
- 程序值：core
- 冻结代码：R/U28_lib_c1.R 第 147 行
- 期望值的 basis：rule
- 初步归类：**a**
- 说明：程序值来源：$est[CH3b]$set；归类理由：两者说的不是同一件事：期望值把按事件数选择的结果（skip）写在这一估计的 set 一栏（stats_synth.py 第 182 行），而这一估计用的是核心集（同一脚本第 180 行；方案 §4：reported as exploratory, from Firth regression with the core set）；程序的 set 是所用模型的集（core），按事件数跳过另记为 skip_by_event_count = TRUE 与 sets[CH3b] = skip（adjustment_sets.O3 一行两者相同）。只是标签不符，暂归 (a)

## 3. 未运行

| 行 | 期望值 | 原因 |
|---|---|---|
| C|AIC.AIC_linear | 1695.72226729031 | 程序只输出 AIC 差值（c1_analyze 的 aic1），没有单独输出 AIC_linear |
| C|AIC.AIC_gt15 | 1700.81580214179 | 程序只输出 AIC 差值（c1_analyze 的 aic1），没有单独输出 AIC_gt15 |
| C|Holm.[1].threshold | 0.025 | c1_procedure 不单独输出 threshold |
| C|Holm.[1].rejected | TRUE | c1_procedure 不单独输出 rejected |
| C|Holm.[2].threshold | 0.05 | c1_procedure 不单独输出 threshold |
| C|Holm.[2].rejected | FALSE | c1_procedure 不单独输出 rejected |
| C|SA5_CH1_spec_minutes.se | 0.0401247597994132 | c1_analyze()$specexp[CH1] 没有单独输出 se |
| C|SA5_CH1_spec_minutes.p | 0.00250146950198705 | c1_analyze()$specexp[CH1] 没有 P 值一列 |
| C|SA7_CH1.se | 0.0466203272136772 | c1_analyze()$excl33[CH1] 没有单独输出 se |
| C|SA7_CH2.se | 0.0767660596711347 | c1_analyze()$excl33[CH2] 没有单独输出 se |
| C|SA7_CH2.LR | 4.33224685109599 | c1_analyze()$excl33[CH2] 没有单独输出 LR |
| C|SA7_CH3a.se | 0.0823297099866979 | c1_analyze()$excl33[CH3a] 没有单独输出 se |

## 4. 期望值为条件值的行（程序值属于其中一种时记为相同）

- A-elig|H03：n_readings 的期望值是条件值「10 (records) or 9 (time points)」；eligible 的期望值是条件值「TRUE if records are counted; FALSE if time points」；程序值 FALSE 对应「time points」；程序值 n_readings=9; monitored_min=20; case_min=30; coverage=0.666666666666667; adequate=FALSE; bp_source=invasive（相同）
- A-elig|H04：n_readings 的期望值是条件值「6 or 7」；程序值 n_readings=6; monitored_min=30; case_min=30; coverage=1; adequate=FALSE; bp_source=cuff（相同）
- A-elig|H06：n_readings 的期望值是条件值「8 or 9」；程序值 n_readings=8; monitored_min=35; case_min=35; coverage=1; adequate=FALSE; bp_source=cuff（相同）

## 5. 全部行

见 `output_safe/U68_comparison_rows.csv`（列：part、row_id、result、fields、expected、program、class、basis、note、where）。
