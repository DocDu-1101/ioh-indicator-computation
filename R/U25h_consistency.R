# ============================================================
# U25h 第 2 项：最终一致性检查（V8g）按 r12 重跑 → output_safe/U25g_consistency.md（99_verify 的 V8g 读这个文件）
#   读入 R/U25g_consistency.R（不改），只做与 r12 改动对应的替换（检查的内容与判断规则不变）：
#   1. 查找句子用的提示语按 r12 的写法更新（句首加了「Post hoc,」或「(post hoc)」的 5 句；r12 第 3、6、8、9、10 处）
#   2. U35 下界一句按 r12 的写法「and 62.6% and 51.8% of all cases」核对；原先的「of which」一条改为核对 r12 是否写明分母（r12 第 4 处）
#   3. U30 一句的出处：「(Supplementary Material S4 and S11)」也算引用了 S11（r12 第 8 处）
#   运行：Rscript R/U25h_consistency.R
# ============================================================
y <- paste(readLines("R/U25g_consistency.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
s1 <- function(y, a, b) { n <- lengths(regmatches(y, gregexpr(a, y, fixed = TRUE))); if (n != 1) stop("定位不唯一（", n, " 处）：", a); sub(a, b, y, fixed = TRUE) }
y <- s1(y, 'sprintf("was %s%% and %s%%, of which %s%% and %s%%"', 'sprintf("was %s%% and %s%%, and %s%% and %s%% of all cases"')
y <- s1(y, 'rec("1", "U35：「of which 62.6% and 51.8% were unflagged regardless」的分母", "有疑问",',
           'rec("1", "U35：下界一句写明分母（r12：「and 62.6% and 51.8% of all cases were unflagged」）", if (has(M, "of all cases were unflagged regardless of uncovered time") && !has(M, "of which 62.6%")) "PASS" else "有疑问",')
y <- s1(y, '"62.6%% 与 51.8%% 是占全部病例（%s 与 %s）的比例（S11.6 的下界），不是占未标记病例的比例；「of which」可能被读成后者（例如 62.6%% × 74.7%%）。数值本身与 S11.6 相同"',
           '"r12 写作「and 62.6%% and 51.8%% of all cases were unflagged regardless of uncovered time」：分母为全部病例（%s 与 %s），与 S11.6 的下界相同"')
y <- s1(y, '"讨论第 2 段「Most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg, consistent with the removal of brief episodes (Supplementary Material S4)」：前半句是 U30 的结果（在 S11.3），引用的是 S4（模块 F，支持后半句「brief episodes」）；V8e 的预设按 S4 核对通过"',
           '"讨论第 2 段（r12）「Post hoc, most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg, consistent with the removal of brief episodes (Supplementary Material S4 and S11)」：前半句的结果在 S11.3（U30），后半句由 S4（模块 F）支持；只看这一句的括号判断"')
y <- s1(y, 'u30s <- grep("Most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg", ms, value = TRUE)', 'u30s <- grep("hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg", ms, value = TRUE)')
y <- s1(y, 'grepl("Supplementary Material S11", u30s)', 'grepl("Supplementary Material S4 and S11|Supplementary Material S11", regmatches(u30s, regexpr("hypotensive minutes lost on aggregation fell[^)]*\\\\)", u30s)))')   # 只看 U30 这一句的括号（U25g 的写法按整段判断，同段另有 S11 的引用，会误判为 PASS）
y <- s1(y, 'c("U34（Results Q1）", "Indeterminate cases fell a median of")', 'c("U34（Results Q1）", "indeterminate cases fell a median of")')
y <- s1(y, 'c("U32（Results Q3）", "Unadjusted ORs were larger")', 'c("U32（Results Q3）", "unadjusted ORs were larger")')
y <- s1(y, 'c("U35（Discussion）", "In the broader case pools these effects were smaller in MOVER")', 'c("U35（Discussion）", "In the broader case pools (post hoc), these effects were smaller in MOVER")')
y <- s1(y, 'c("U35（Discussion）", "database-wide in MOVER these were")', 'c("U35（Discussion）", "database-wide in MOVER (post hoc) these were")')
y <- s1(y, 'c("U30（Discussion）", "Most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg")', 'c("U30（Discussion）", "most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg")')
y <- s1(y, '"# U25g 最终一致性检查（V8g；指令第 4 节）"', '"# U25g 最终一致性检查（V8g；指令第 4 节）——U25h 按 r12 重跑"')
y <- s1(y, '脚本 `R/U25g_consistency.R`。', '脚本 `R/U25h_consistency.R`（包装 `R/U25g_consistency.R`）。')
eval(parse(text = y, encoding = "UTF-8"))
