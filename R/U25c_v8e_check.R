# ============================================================
# U25c 第 4 项：重跑 V8e（正文引用的补充编号都存在，内容与正文所述一致）→ output_safe/U25b_v8e_check.txt（99_verify 的 V8e 读这个文件；U25b 版已在 git 中）
#   读入 R/U25b_v8e_check.R（不改），只替换后原样执行：
#     1. 引用的识别：r3 新增区间与并列引用（「S4–S6」「S4 and S5」「S4; codes and data checks in S12–S14」），
#        每个引用片段按所在句对应后展开为各个节号，每个节号算一处引用
#     2. 编号范围由 S1–S12 改为 S1–S14（r3 引用了 S12–S14）
#     3. 预设增加 r3 新引用的 8 条：S4–S6（三条）、S4 与 S12–S14（四条）、S4（与已有的 S5 同一句：五分钟中位数主要去掉短暂发作）
#     4. 报告第一行注明 U25c 重跑
#   运行：Rscript R/U25c_v8e_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_v8e_check.R", encoding = "UTF-8", warn = FALSE)
i1 <- grep("^CIT <- rbindlist", src); i2 <- grep("hit <- sents", src); stopifnot(length(i1) == 1, length(i2) == 1, i2 == i1 + 4)
src <- c(src[seq_len(i1 - 1)],
  'SPAN <- "Supplementary Material S[0-9]+(?:(?:–| and |, |; codes and data checks in )S[0-9]+)*"',
  'expand <- function(t) { b <- sub("^Supplementary Material ", "", t); k <- as.integer(regmatches(b, gregexpr("[0-9]+", b))[[1]]); sp <- regmatches(b, gregexpr("(–| and |, |; codes and data checks in )", b))[[1]]',
  '  out <- k[1]; for (q in seq_along(sp)) out <- c(out, if (sp[q] == "–") seq(k[q] + 1, k[q + 1]) else k[q + 1]); paste0("S", out) }',
  'CIT <- rbindlist(lapply(seq_along(ms), function(i) { m <- gregexpr(SPAN, ms[i], perl = TRUE)[[1]]; if (m[1] < 0) return(NULL)',
  '  sents <- unlist(strsplit(gsub("[.](<sup>[^<]*</sup>)", ".", ms[i]), "(?<=[.])\\\\s+(?=[A-Z])", perl = TRUE))',
  '  spans <- regmatches(ms[i], list(m))[[1]]; hit <- rep_len(sents[grepl("Supplementary Material S[0-9]+", sents)], length(spans))   # 引用片段按出现顺序与含引用的句子对应',
  '  rbindlist(lapply(seq_along(spans), function(q) data.table(line = i, span = spans[q], s = expand(spans[q]), sentence = hit[q]))) }))',
  src[(i2 + 1):length(src)])
src <- rep1(src, 'ck("E1", "正文中的补充编号都在 S1–S12 之内", all(as.integer(sub("^S", "", CIT$s)) %in% 1:12),', 'ck("E1", "正文中的补充编号都在 S1–S14 之内", all(as.integer(sub("^S", "", CIT$s)) %in% 1:14),')
src <- rep1(src, '  list(s = "S5", cue = "five-minute medians remove mainly brief episodes",', paste0(
  '  list(s = "S4", cue = "several post hoc analyses were known", kw = c("## S4. Discovery cohort and the earlier analyses", "### S4.2 Results (draft v3a)")),\n',
  '  list(s = "S5", cue = "several post hoc analyses were known", kw = c("## S5. Registered supplementary analyses (versions 1.1 and 2.0)", "### S5.2 Version 1.1: additional results", "### S5.5 Version 2.0: additional results")),\n',
  '  list(s = "S6", cue = "several post hoc analyses were known", kw = c("## S6. Post hoc analyses U23–U26", "### S6.1 Post hoc set 1", "### S6.5 Post hoc set 4")),\n',
  '  list(s = "S4", cue = "major gastrointestinal cancer resection", kw = c("### S4.1 Methods (draft v3a)", "### S4.3 Analysed surgeries versus surgeries excluded for inadequate blood-pressure data")),\n',
  '  list(s = "S12", cue = "codes and data checks in", kw = c("## S12. Codes and algorithms")),\n',
  '  list(s = "S13", cue = "codes and data checks in", kw = c("## S13. Data-completeness audit")),\n',
  '  list(s = "S14", cue = "codes and data checks in", kw = c("## S14. Variable sources and handling of missing or unknown values")),\n',
  '  list(s = "S4", cue = "five-minute medians remove mainly brief episodes", kw = c("Under D3, most of the lost minutes came from episodes shorter than 3 minutes")),\n',
  '  list(s = "S5", cue = "five-minute medians remove mainly brief episodes",'))
src <- rep1(src, 'L <- c(sprintf("V8e 补充编号核对（%s）", format(Sys.time(), "%Y-%m-%d %H:%M")), "",',
            'L <- c(sprintf("V8e 补充编号核对（%s；U25c 重跑：r3 的区间引用逐个展开，经 R/U25c_v8e_check.R）", format(Sys.time(), "%Y-%m-%d %H:%M")), "",')
eval(parse(text = src, encoding = "UTF-8"))
