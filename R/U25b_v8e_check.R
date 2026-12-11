# ============================================================
# U25b V8e：正文引用的补充编号（S1–S12）都存在，内容与正文所述一致 → output_safe/U25b_v8e_check.txt
#   1. 列出 manuscript/manuscript_v4.md 中全部「Supplementary Material S<k>」引用（行号与所在句）
#   2. 每个编号在 manuscript/supplement_v4.md 中有且只有一个对应的节（## S<k>.，代码块外），编号在 S1–S12 之内
#   3. 内容：每处引用按正文的说法预设「提示语」（须出现在引用所在句）和「关键语句」（须逐字出现在该节中）；
#      每处引用恰好对上一条预设，每条预设恰好对上一处引用，关键语句全部找到
#   4. 只记录：补充材料中没有被正文直接引用的节
#   报告末尾记录正文与补充材料的 MD5，供 99_verify 的 V8e 确认核对的是当前版本
# ============================================================
source("config.R")
MSF <- file.path("manuscript", "manuscript_v4.md"); SPF <- file.path("manuscript", "supplement_v4.md")
ms <- readLines(MSF, encoding = "UTF-8", warn = FALSE); sp <- readLines(SPF, encoding = "UTF-8", warn = FALSE)
# ---------- 1. 正文中的引用 ----------
CIT <- rbindlist(lapply(seq_along(ms), function(i) { m <- gregexpr("Supplementary Material S[0-9]+", ms[i])[[1]]; if (m[1] < 0) return(NULL)
  sents <- unlist(strsplit(gsub("[.](<sup>[^<]*</sup>)", ".", ms[i]), "(?<=[.])\\s+(?=[A-Z])", perl = TRUE))   # 只在「句点（及句末引用上标）+ 空格 + 大写字母」处分句（Fig. 1 与分号处不分）
  rbindlist(lapply(regmatches(ms[i], list(m))[[1]], function(t) data.table(line = i, s = sub("^Supplementary Material ", "", t))))[, sentence := {
    # 引用所在句：按出现顺序与含该编号的句子对应
    hit <- sents[grepl("Supplementary Material S[0-9]+", sents)]; rep_len(hit, .N) }] }))
# ---------- 2. 补充材料的节 ----------
fence <- cumsum(grepl("^```", sp)) %% 2 == 1                                            # 代码块内（含开头那一行）
H2 <- which(!fence & grepl("^## S[0-9]+[.] ", sp)); SEC <- data.table(s = sub("^## (S[0-9]+)[.] .*$", "\\1", sp[H2]), start = H2, title = sp[H2])
SEC[, end := c(start[-1] - 1L, which(sp == "## Numbering map: draft v3a to draft v4") - 1L)]
stopifnot(!anyDuplicated(SEC$s), all(SEC$start <= SEC$end))
body <- function(k) { r <- SEC[SEC$s == k]; paste(sp[r$start:r$end], collapse = "\n") }
# ---------- 3. 预设：提示语（引用所在句）与关键语句（该节） ----------
EXP <- list(
  list(s = "S1", cue = "Deviations are listed in", kw = c("## S1. Protocol deviations and post hoc decisions", "### S1.2 Complete deviation log")),
  list(s = "S2", cue = "reported according to STROBE and RECORD", kw = c("## S2. STROBE and RECORD checklists")),
  list(s = "S3", cue = "The study had three stages", kw = c("### S3.1 Registrations", "osf.io/4dp58", "osf.io/dujma", "osf.io/u49w2", "### S3.2 Key tags and commits of the git repository")),
  list(s = "S3", cue = "Analyses used R", kw = c("### S3.5 Software", "R version 4.6.1")),
  list(s = "S5", cue = "five-minute medians remove mainly brief episodes", kw = c("M5 minutes in episodes < 3 minutes", "Module F", "Table S5.3a. Measurement error in cumulative minutes")),
  list(s = "S7", cue = "specification minutes in place of engine minutes, exclusion of the 33 screened patients, and E-values",
       kw = c("Secondary analysis 3 (≥30-minute indicator vs linear minutes, ΔAIC)", "Secondary analysis 5 (specification minutes in place of engine minutes)", "Secondary analysis 6 (E-values)", "Secondary analysis 7 (excluding the 33 patients")),
  list(s = "S8", cue = "measurement findings were qualitatively similar across databases", kw = c("Item 6: the databases side by side (R0, population C and VitalDB)", "Same direction, R0 and VitalDB", "Same direction, C and VitalDB")),
  list(s = "S8", cue = "Full results:", kw = c("### S8.1 Module M results (v3-real-r1)", "**Item 1: specification combination vs engine combination**", "**Item 2: five-minute medians (D3, arterial-line cases)**",
       "**Item 4: bounds from H and U (flagged regardless, not flagged regardless, indeterminate)**", "**Item 5: by monitoring modality**")),
  list(s = "S9", cue = "Up to 37% of VitalDB resamples could not be fitted", kw = c("### S9.1 Module L results (v3-real-r1)", "| 745 |", "### S9.2 Diagnosis of bootstrap failures")),
  list(s = "S10", cue = "a simulation with simulated outcomes only", kw = c("## S10. Power simulation for the confirmatory hypotheses", "Outcomes were simulated; no real outcome of population C was read.", "Holm")),
  list(s = "S11", cue = "33 patients in an unrelated screening of time of day", kw = c("overall outcome counts", "earlier and overlapping definition of this population", "Thirty-three patients of the final population",
       "### S11.2 A separate exploratory screening of time of day and postoperative outcomes")))
EX <- rbindlist(lapply(seq_along(EXP), function(j) data.table(j = j, s = EXP[[j]]$s, cue = EXP[[j]]$cue)))
CIT[, j := vapply(seq_len(.N), function(i) { k <- EX[s == CIT$s[i] & vapply(cue, function(cc) grepl(cc, CIT$sentence[i], fixed = TRUE), TRUE)]$j; if (length(k) == 1) k else NA_integer_ }, 0L)]
KW <- rbindlist(lapply(seq_along(EXP), function(j) { e <- EXP[[j]]; b <- if (e$s %in% SEC$s) body(e$s) else ""; data.table(j = j, s = e$s, kw = e$kw, found = vapply(e$kw, function(k) grepl(k, b, fixed = TRUE), TRUE)) }))
# ---------- 检查 ----------
V <- list(); ck <- function(id, desc, ok, detail = "") V[[length(V) + 1]] <<- data.table(id = id, desc = desc, ok = isTRUE(ok), detail = detail)
ck("E1", "正文中的补充编号都在 S1–S12 之内", all(as.integer(sub("^S", "", CIT$s)) %in% 1:12), sprintf("引用 %d 处：%s", nrow(CIT), paste(sort(unique(CIT$s)), collapse = "、")))
ck("E2", "每个被引用的编号在补充材料中有且只有一个节", all(CIT$s %in% SEC$s), paste(sprintf("%s → %s", unique(CIT$s), substr(SEC$title[match(unique(CIT$s), SEC$s)], 4, 80)), collapse = "；"))
ck("E3", "每处引用恰好对上一条预设（提示语在引用所在句中），每条预设恰好对上一处引用", !anyNA(CIT$j) && !anyDuplicated(CIT$j) && setequal(CIT$j, EX$j),
   sprintf("引用 %d 处；预设 %d 条；对不上的引用 %d 处", nrow(CIT), nrow(EX), sum(is.na(CIT$j))))
ck("E4", "每条预设的关键语句都在对应节中逐字找到（内容与正文所述一致）", all(KW$found), sprintf("关键语句 %d 句；找不到 %d 句%s", nrow(KW), sum(!KW$found),
   if (any(!KW$found)) paste0("：", paste(sprintf("%s「%s」", KW[!found]$s, KW[!found]$kw), collapse = "；")) else ""))
R <- rbindlist(V); ok_all <- all(R$ok)
nc <- setdiff(SEC$s, CIT$s)
L <- c(sprintf("V8e 补充编号核对（%s）", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
       sprintf("[%s] %s  %s —— %s", ifelse(R$ok, "PASS", "FAIL"), R$id, R$desc, R$detail), "",
       "逐处引用（正文行号｜编号｜所在句｜预设的关键语句）：",
       vapply(seq_len(nrow(CIT)), function(i) { jj <- CIT$j[i]; kk <- KW[KW$j %in% jj]; sprintf("- 第 %d 行｜%s｜%s｜%s", CIT$line[i], CIT$s[i], substr(CIT$sentence[i], 1, 200),
         if (is.na(jj)) "（没有对上的预设）" else paste(sprintf("%s%s", kk$kw, ifelse(kk$found, "（找到）", "（找不到）")), collapse = "；")) }, ""), "",
       sprintf("只记录：没有被正文直接引用的节：%s", paste(sprintf("%s（%s）", nc, substr(SEC$title[match(nc, SEC$s)], 4, 70)), collapse = "；")), "",
       sprintf("合计：%d 项；PASS %d；FAIL %d", nrow(R), sum(R$ok), sum(!R$ok)), "", sprintf("结论：%s", if (ok_all) "PASS" else "FAIL"), "",
       "被核对文件：", sprintf("MD5 %s %s", unname(tools::md5sum(c(MSF, SPF))), c(MSF, SPF)))
writeLines(L, file.path(OUT_DIR, "U25b_v8e_check.txt"), useBytes = TRUE)
message(sprintf("V8e: citations %d; checks %d, FAIL %d", nrow(CIT), nrow(R), sum(!R$ok)))
