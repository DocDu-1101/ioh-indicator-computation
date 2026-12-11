# U68b：程序值与期望值的比较（R/U68b_compare.R 自动生成）

程序值：`output_safe/U68b/`（tag u68b-program-r1）。期望值：`manuscript/v4_input/U68b_expected/`，由封存文件 `U68b_expected_sealed.zip`（MD5 5e08cc826e82e7f6f7272c4e8c3c58a1，与 `U68b_MD5.txt` 相同）在 tag 之后解压；解压的文件与压缩包中的清单（4 个文件、大小）一致：是。

不改任何代码与期望值，不重跑程序。作者的手算不在这里比较（由 Claude 对照作者、程序与期望值三方）。每处不符的初步归类：(a) 期望值算错；(b) 程序与文字规则不符；(c) 文字规则没有写到的细节。由 Claude 逐条裁定。

## 1. 行数

| 部分 | 期望值行数 | 比较行数 | 相同 | 不符 | 未运行 | 待归类 |
|---|---|---|---|---|---|---|
| A 暴露 | 18 | 18 | 17 | 1 | 0 | 0 |

- 容差（同 U68）：W、H、NH、U 0.01 分钟；class_gt15、class_ge15 完全相同。期望值表没有 art_line 一列，不比较（程序值照样列出）。
- 期望值只有暴露一张表；纳入标准（`U68_program_eligibility.csv`）照指令第 4 节照常输出，不比较。

## 2. 不符

### A|K02|F_hi_5_med0

- 不同的项：NH_min,U_min,class_ge15
- 期望值：W_min=30.00; H_min=5.00; NH_min=15.00; U_min=10.00; class_gt15=not_flagged; class_ge15=indeterminate
- 程序值：art_line=TRUE; W_min=30.00; H_min=5.00; NH_min=19.00; U_min=6.00; class_gt15=not_flagged; class_ge15=not_flagged
- 程序的时间段：10:00:00–10:05:00 NH 72 [NIBP]；10:05:00–10:10:00 NH 66.5 [MED]；10:10:00–10:15:00 U；10:15:00–10:20:00 H 62.5 [MED]；10:20:00–10:24:00 NH 66 [MED]；10:24:00–10:29:00 NH 70 [NIBP]；10:29:00–10:30:00 U
- 期望值的推算：`manuscript/v4_input/U68b_expected/U68b_worked_examples.md` 中病例 K02 一节
- 冻结代码：R/U28_lib_m.R 第 110 行；R/U28_lib_m.R 第 79 行；R/U28_lib_m.R 第 43 行；R/U28_lib_m.R 第 69 行；R/U28_lib_m.R 第 149 行
- 初步归类：**c**
- **Claude 裁定：(a)**（2026-11-08，U68b 待决定的答复）：期望值算错，错在 Claude。沿用规则（方案 §5 第 6 步；U28 第 4 条 Carry-forward）与 U42 计划 2.3「m ≤ c 照旧沿用」都要求把 10:24 实际采用的袖带值 70 沿用到 10:29；Claude 的推导用了 U28 第 4 条末尾两句 Consequences 的概括，这两句在「高于中位数的袖带值位于有效窗口最后一分钟、其后为无效窗口」时与规则不符。程序与写明的规则一致，不改代码，不改期望值文件，不重跑
- 说明：归类理由：差的 4 分钟是 10:25–10:29。10:24 的袖带值 70 落在有效中位数窗口 10:20–10:25 的最后一分钟，高于该窗口的中位数 66，按较高值规则被采用；下一窗口 10:25–10:30 的覆盖只有 2 分钟，无效。程序：照 U42 更正后的 m_segments_d3（R/U28_lib_m.R 第 119–122 行；U42 计划 2.3「m ≤ c（含相等）照旧沿用」）与沿用的定义（方案 §5 第 6 步、U28 第 4 条：从值的时间戳起，到下一个有记录值的分钟、沿用上限或时间窗末端三者中最早者），其后没有被中位数覆盖或记录袖带值的分钟，所以 70 沿用到 10:29（5 分钟上限），10:29–10:30 为 U。期望值：rules_check.py 第 206–215 行只沿用中位数窗口之外记录的袖带值，即 U28 第 4 条末句的推论「袖带值落在中位数窗口中间时，只影响它所在的那一分钟；窗口之后的无效窗口，只有其中记录了袖带值才会被覆盖，否则计入 U」，所以 10:25–10:30 全为 U。这句推论是为窗口中间的袖带值写的；袖带值落在窗口最后一分钟、又被采用时，它与沿用的定义给出不同结果。程序与写明的操作规则（沿用定义与 U42 计划 2.3）一致，不是 (b)；文字规则在这一情形前后不一致，初步归为 (c)。如认为 U42 计划 2.3 已经写明这一情形，也可视为 (a)（期望值一侧的推导）。由 Claude 裁定；Claude 裁定：(a)（2026-11-08）：期望值算错，错在 Claude。沿用规则（方案 §5 第 6 步；U28 第 4 条 Carry-forward）与 U42 计划 2.3「m ≤ c 照旧沿用」都要求把 10:24 实际采用的袖带值 70 沿用到 10:29；Claude 的推导用了 U28 第 4 条末尾两句 Consequences 的概括，这两句在「高于中位数的袖带值位于有效窗口最后一分钟、其后为无效窗口」时与规则不符。程序与写明的规则一致，不改代码，不改期望值文件，不重跑

## 3. 未运行

无。

## 4. 全部行

| 行 | 结果 | 期望值 | 程序值 |
|---|---|---|---|
| A|K01|ENG | 相同 | W_min=50.00; H_min=15.00; NH_min=32.00; U_min=3.00; class_gt15=indeterminate; class_ge15=flagged | art_line=FALSE; W_min=50.00; H_min=15.00; NH_min=32.00; U_min=3.00; class_gt15=indeterminate; class_ge15=flagged |
| A|K01|SPEC | 相同 | W_min=41.00; H_min=13.00; NH_min=15.00; U_min=13.00; class_gt15=indeterminate; class_ge15=indeterminate | art_line=FALSE; W_min=41.00; H_min=13.00; NH_min=15.00; U_min=13.00; class_gt15=indeterminate; class_ge15=indeterminate |
| A|K01|SPEC_ORD2 | 相同 | W_min=41.00; H_min=13.00; NH_min=15.00; U_min=13.00; class_gt15=indeterminate; class_ge15=indeterminate | art_line=FALSE; W_min=41.00; H_min=13.00; NH_min=15.00; U_min=13.00; class_gt15=indeterminate; class_ge15=indeterminate |
| A|K01|SPEC_CF15 | 相同 | W_min=41.00; H_min=15.00; NH_min=26.00; U_min=0.00; class_gt15=not_flagged; class_ge15=flagged | art_line=FALSE; W_min=41.00; H_min=15.00; NH_min=26.00; U_min=0.00; class_gt15=not_flagged; class_ge15=flagged |
| A|K02|ENG | 相同 | W_min=30.00; H_min=16.00; NH_min=12.00; U_min=2.00; class_gt15=flagged; class_ge15=flagged | art_line=TRUE; W_min=30.00; H_min=16.00; NH_min=12.00; U_min=2.00; class_gt15=flagged; class_ge15=flagged |
| A|K02|SPEC | 相同 | W_min=30.00; H_min=13.00; NH_min=17.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged | art_line=TRUE; W_min=30.00; H_min=13.00; NH_min=17.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged |
| A|K02|SPEC_ORD2 | 相同 | W_min=30.00; H_min=8.00; NH_min=22.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged | art_line=TRUE; W_min=30.00; H_min=8.00; NH_min=22.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged |
| A|K02|SPEC_CF15 | 相同 | W_min=30.00; H_min=13.00; NH_min=17.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged | art_line=TRUE; W_min=30.00; H_min=13.00; NH_min=17.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged |
| A|K02|F_inv_5_full | 相同 | W_min=30.00; H_min=16.00; NH_min=12.00; U_min=2.00; class_gt15=flagged; class_ge15=flagged | art_line=TRUE; W_min=30.00; H_min=16.00; NH_min=12.00; U_min=2.00; class_gt15=flagged; class_ge15=flagged |
| A|K02|F_inv_15_full | 相同 | W_min=30.00; H_min=16.00; NH_min=12.00; U_min=2.00; class_gt15=flagged; class_ge15=flagged | art_line=TRUE; W_min=30.00; H_min=16.00; NH_min=12.00; U_min=2.00; class_gt15=flagged; class_ge15=flagged |
| A|K02|F_hi_5_med0 | 不符 | W_min=30.00; H_min=5.00; NH_min=15.00; U_min=10.00; class_gt15=not_flagged; class_ge15=indeterminate | art_line=TRUE; W_min=30.00; H_min=5.00; NH_min=19.00; U_min=6.00; class_gt15=not_flagged; class_ge15=not_flagged |
| A|K03|ENG | 相同 | W_min=30.00; H_min=18.00; NH_min=12.00; U_min=0.00; class_gt15=flagged; class_ge15=flagged | art_line=TRUE; W_min=30.00; H_min=18.00; NH_min=12.00; U_min=0.00; class_gt15=flagged; class_ge15=flagged |
| A|K03|SPEC | 相同 | W_min=30.00; H_min=13.00; NH_min=17.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged | art_line=TRUE; W_min=30.00; H_min=13.00; NH_min=17.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged |
| A|K03|SPEC_ORD2 | 相同 | W_min=30.00; H_min=11.00; NH_min=19.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged | art_line=TRUE; W_min=30.00; H_min=11.00; NH_min=19.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged |
| A|K03|SPEC_CF15 | 相同 | W_min=30.00; H_min=13.00; NH_min=17.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged | art_line=TRUE; W_min=30.00; H_min=13.00; NH_min=17.00; U_min=0.00; class_gt15=not_flagged; class_ge15=not_flagged |
| A|K03|F_inv_5_full | 相同 | W_min=30.00; H_min=18.00; NH_min=12.00; U_min=0.00; class_gt15=flagged; class_ge15=flagged | art_line=TRUE; W_min=30.00; H_min=18.00; NH_min=12.00; U_min=0.00; class_gt15=flagged; class_ge15=flagged |
| A|K03|F_inv_15_full | 相同 | W_min=30.00; H_min=18.00; NH_min=12.00; U_min=0.00; class_gt15=flagged; class_ge15=flagged | art_line=TRUE; W_min=30.00; H_min=18.00; NH_min=12.00; U_min=0.00; class_gt15=flagged; class_ge15=flagged |
| A|K03|F_hi_5_med0 | 相同 | W_min=30.00; H_min=14.00; NH_min=10.00; U_min=6.00; class_gt15=indeterminate; class_ge15=indeterminate | art_line=TRUE; W_min=30.00; H_min=14.00; NH_min=10.00; U_min=6.00; class_gt15=indeterminate; class_ge15=indeterminate |

逐行表：`output_safe/U68b_comparison_rows.csv`（列：part、row_id、result、fields、expected、program、class、note、where、ruling；ruling 为 Claude 的裁定）。
