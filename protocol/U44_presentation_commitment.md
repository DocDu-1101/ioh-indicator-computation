# U44 结果的呈现约定（结果揭晓前写定）

Claude（项目监督），2026-11-01 上午。写定时间以 Claude Code 把本文件提交进 git 的时间为准（`protocol/U44_presentation_commitment.md`，tag `u44-present-r1`）。

**写定时的状态：**
- U44 方案已冻结（`protocol/U44_plan.md`，tag `u44-plan-r1`，10:49:42）；
- 正式运行还没有开始，三个研究队列没有任何遮挡结果；
- 开发集上的指标从未查看。

**依据：**
- 冻结方案第 8 节：正文只写一两句，即主要指标与 M3 的配对差；
- ChatGPT 第十五轮意见（11-01），Claude 的取舍见 `外部审阅_ChatGPT_第十五轮_20261101_处理.md`。

**本约定不改冻结方案的任何分析。**

---

## 1. 收录位置不随结果改变

- U44 通过冻结方案第 8 节的全部停止条件检查，以及本约定第 4 节追加的单调性检查，正文就**一律**报告 S2 的主要指标和 M3。
- 比例大或小、区间宽或窄，都不改变收录位置，也不改变写法。
- 触发停止条件时，先报告未通过的检查和原因，不报告效果数字。
- **作废：** `方法融入评估_首轮交付_20261030.md` 第 7.3 节最后一条「若结果很小、或区间太宽，只放补充材料，正文不动」。它与冻结方案第 8 节不一致，以方案为准。
- 正文不用 S2b、S2c、S4 或任何敏感性分析替换 S2。

## 2. 正文的固定写法：方法一句，结果两句，讨论不新增句子

**方法**（接在现有的事后分析说明之后）：

> In a post hoc stress test using exposure data only, we applied cuff recording times from other MOVER patients to reconstructed arterial reference records and reran the specification algorithm on the arterial source alone with 5- and 15-minute carry-forward (Supplementary Material S[x]).

**结果第一句：主要指标。**
- 固定为 S2、5 分钟上限、Href > 15、未加权、全部合格参考病例；
- 按确认队列、发现队列、VitalDB 的顺序，分别给估计值与患者层面的 95% CI，不合并；
- 括号中给参考标记的患者数。

> With 5-minute carry-forward, [C]% (95% CI, [l]%–[u]%), [D]% ([l]%–[u]%) and [V]% ([l]%–[u]%) of masked replicates of reference-flagged arterial records were classified as not flagged regardless in the confirmation, discovery and VitalDB cohorts ([n_C], [n_D] and [n_V] patients).

**结果第二句：M3。**
- 给 15 − 5 分钟的两个配对差，带符号：
  - 全部合格病例中，不可判定比例之差；
  - 参考标记病例中，「明确未标记」比例之差。
- 配对区间放补充材料的表中。

> Extending carry-forward to 15 minutes, which by construction can only resolve indeterminate classifications, changed the indeterminate proportion by [ΔC], [ΔD] and [ΔV] percentage points among all eligible records and the proportion of reference-flagged records classified as not flagged regardless by [ΔC], [ΔD] and [ΔV] points (paired 95% CIs, Supplementary Table S[x]).

**写法规则：**
1. **不加描述大小的词。** 结果句中不用 small、large、negligible、substantial、only 一类的词，也不设任何参照线（例如 5%）。
   - 理由：数字和区间已经给出；写进文字的参照线会被读成可接受的门槛，而它没有临床依据。
2. **区间宽时照常报告，不另加「信息不足」一类的句子。** 读者从区间本身能看出宽度。
3. **某个队列一例错误也没有观察到时：**
   - 患者百分位重抽样会给出 [0, 0]，这时不报这个区间；
   - 写 *none of the masked replicates* 并给该队列参考标记的患者数；
   - 不写总体错误率为零，也不写已排除某个水平。
4. 某个数字受披露规则（<11）限制时，正文用精确数（按项目规则，精确数版只放 `manuscript/_supp_parts/`）。
5. **讨论不新增句子。**
   - 现有的「两个方向」一句改为对称的写法（见下）。它与 U44 的结果无关，结果出来之前就定稿；
   - 如果要指向 U44，只加「(Results)」，不加任何描述。

## 3. 补充材料固定收录

按方案的场景顺序，不按结果大小排：
- 全部场景总表；转移表；
- 面板 A、面板 B；S4；S2、S2b、S2c 的并列；
- 敏感性分析：≥15、S2 平移、只取供体候选 ≥50 的病例、再加权（含权重范围与有效样本量）；
- 分层；
- 患者数、参考标记患者数与蒙特卡洛标准误；
- 程序检查与阴性结果。

## 4. 按构造必然成立、不能写成发现的性质

在方案第 3 节的前提下，即同一张遮挡表、同一时间窗、同一组保留值、单一来源：
- **1 分钟上限：** 不会有错误的确定判定。
- **上限越长，范围只会向内收缩。** 对同一个抽样，上限越长，沿用只会把原先未知的时间填上，所以：
  - H 不减少；
  - H + U 不增加；
  - 已确定的分类（标记、明确未标记）不会翻转，也不会变回不可判定。
- **因此 M3 的方向是必然的：**
  - 不可判定比例之差 ≤ 0；
  - 参考标记病例中「明确未标记」比例之差 ≥ 0；
  - 参考未标记病例中被判为「标记」的比例之差也 ≥ 0。
- **能算作发现的只有：** 幅度、精度，以及哪些记录受影响。
- **「已判定者中的错误率」**没有这种单调的保证。

这一性质同时作为程序检查（见 `U44b_补充_20261101.md` 第 3 条）。

## 5. 四种「范围」分开写，不统称为「区间」

| 量 | 含义 |
|---|---|
| U43 的四分位间距 | 记录间隔的分布 |
| U44 的患者重抽样 95% CI | 患者层面的不确定性 |
| 蒙特卡洛标准误 | 有限次遮挡带来的模拟误差 |
| H 至 H + U | 规则条件下的可能范围，不是置信区间 |

面板 A 与面板 B 的人群和参照不同，不能拼成一条关系，也不能据此找「最佳沿用上限」。

## 6. 事先写定的解释边界

方案第 9 节之外，再加以下几条：

1. **主要指标的含义：** 参考标记的动脉记录在模拟遮挡后被判为「明确未标记」的平均比例。
   - 不是真实患者的漏判率，也不是全部确定判定中的错误率。
   - 每人重复遮挡 79、114、45 次，提高的是模拟精度，不增加患者数。
2. **S2b 与 S2c：**
   - S2c 控制的是取点数；它与 S2b 在取点的规则性、首末位置上仍有不同。
   - 所以两者之差不能单独识别「随血压调整取点」的净效应。
3. **供体候选少的长病例：**
   - 增加遮挡次数不增加独立的供体模式；
   - 患者重抽样的区间不含供体库选择的不确定性；
   - 「候选 ≥50」的敏感性分析去掉了一部分长病例，目标人群随之改变。
4. **合格率（MOVER 约 56%）与再加权：**
   - 再加权说明的是：按已测变量把合格病例调整到接近该队列全部动脉线病例之后，估计怎样变化；
   - 它依赖重叠、模型设定与可交换性的假设，不能恢复不合格病例的完整 Href，更不能外推到袖带病例。
5. **VitalDB：** 这是「VitalDB 的动脉参考记录，在 MOVER 的记录时序下」的压力测试，不是对韩国实际袖带测量的外部验证。
6. **参考本身含少量延续值：** 合格病例允许相邻动脉读数相隔 2 分钟，所以 R1 的部分分钟本身就是延续值。
7. **记录间隔不等于测量间隔**（方案第 9 节）。
8. **VitalDB 袖带相邻相同值 0.0% 的解读：** 项目记录中写过「连续相同的袖带值在提取时被合并」。所以 0.0% 不能当作原系统不记录重复测量的独立证据。
   - 不用 VitalDB 作供体的决定不变：无论合并发生在哪一步，现有的记录都缺少数值相同的测量。
   - MOVER 的 7.8% 只用来说明这样的合并大约会少掉多少个间隔。
   - 来源由 Claude Code 核对代码（`U44b_补充_20261101.md` 第 4 条）。
9. **S2b 删失的写法**（补充材料用）：

   > Censored intervals were handled by redistribution to the right within the applicable interval set, with prespecified pooling and stopping rules when donor-specific or pooled tail support was insufficient.

   不写成整个算法等价于 Kaplan–Meier。等价只在同一个间隔集合之内成立。

## 7. 引用

- **正文新增一篇：** Li 等，J Med Syst 2026。作为「在较完整的记录上人为遮挡」的先例，并借此界定本文新增的内容：术中的记录时序、沿用上限、病例级三类判定。写之前按全文核对研究细节（CS17 读过全文）。
- **补充材料：**
  - Ross 等，Epidemiology 2026;37:67–72：用于外推的局限，即动脉参考中的不一致比例不能直接套到袖带病例；
  - Poette 等，Sci Rep 2026：结构化遮挡的先例。
