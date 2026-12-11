# ============================================================
# U25d：重跑 V8e（正文引用的补充编号都存在，内容与正文所述一致）→ output_safe/U25b_v8e_check.txt（99_verify 的 V8e 读这个文件）
#   先执行 R/U25c_v8e_check.R 中除最后一行以外的部分（得到经 U25c 替换的 R/U25b_v8e_check.R 源码 src；两个原脚本都不改），再按 r4 只改核对清单（正文不改）：
#     1. r4 在 Declarations 之后加了「Supplementary material」清单（每节一行「Supplementary Material S<n>: <title>」）。清单不是引用，从引用识别中排除；
#        另加 E5：清单与补充材料的节标题（## S<n>. <title>）逐条一致
#     2. r4 把 S3 的引用移到「Code was written and run with assistance from a large language model … (Supplementary Material S3)」一句：提示语改为这一句；
#        关键语句仍为 S3.5 的软件部分。S3 中没有关于大语言模型协助的文字，正文与补充材料在这一点上不对应，记进 U25d 待决定（不在此改正文或补充材料）
#   运行：Rscript R/U25d_v8e_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
u25c <- readLines("R/U25c_v8e_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(u25c[length(u25c)] == 'eval(parse(text = src, encoding = "UTF-8"))')
eval(parse(text = u25c[-length(u25c)], encoding = "UTF-8"))                      # 得到 src（U25c 的替换已做完）
src <- rep1(src, 'CIT <- rbindlist(lapply(seq_along(ms), function(i) { m <- gregexpr(SPAN, ms[i], perl = TRUE)[[1]]; if (m[1] < 0) return(NULL)',
  paste0('LISTSEC <- local({ a <- which(ms == "## Supplementary material"); stopifnot(length(a) == 1); b <- c(which(grepl("^## ", ms) & seq_along(ms) > a), length(ms) + 1)[1]; seq(a, b - 1) })   # U25d：清单不是引用\n',
         'CIT <- rbindlist(lapply(seq_along(ms), function(i) { if (i %in% LISTSEC) return(NULL); m <- gregexpr(SPAN, ms[i], perl = TRUE)[[1]]; if (m[1] < 0) return(NULL)'))
src <- rep1(src, 'list(s = "S3", cue = "Analyses used R", kw = c("### S3.5 Software", "R version 4.6.1")),',
            'list(s = "S3", cue = "Code was written and run with assistance from a large language model", kw = c("### S3.5 Software", "R version 4.6.1")),   # U25d：r4 的句子；S3 只支持软件部分（见待决定）')
src <- rep1(src, "R <- rbindlist(V); ok_all <- all(R$ok)", paste0(
  'LS <- ms[LISTSEC]; LS <- LS[grepl("^Supplementary Material S[0-9]+: ", LS)]; SH <- sp[!fence & grepl("^## S[0-9]+[.] ", sp)]\n',
  'WANT <- sprintf("Supplementary Material %s: %s", sub("^## (S[0-9]+)[.] .*$", "\\\\1", SH), sub("^## S[0-9]+[.] ", "", SH))\n',
  'ck("E5", "正文末尾的补充材料清单与补充材料的节标题逐条一致（顺序与文字）", identical(LS, WANT), sprintf("清单 %d 条；节标题 %d 个；只在一边的 %d 条", length(LS), length(WANT), length(setdiff(LS, WANT)) + length(setdiff(WANT, LS))))\n',
  "R <- rbindlist(V); ok_all <- all(R$ok)"))
src <- rep1(src, "U25c 重跑：r3 的区间引用逐个展开，经 R/U25c_v8e_check.R", "U25d 重跑：r4，区间引用逐个展开，补充材料清单另由 E5 核对，经 R/U25d_v8e_check.R")
eval(parse(text = src, encoding = "UTF-8"))
