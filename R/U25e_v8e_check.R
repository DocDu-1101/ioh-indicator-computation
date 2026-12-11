# ============================================================
# U25e 第 4 项：V8e（稿件 v5 的补充编号）→ output_safe/U25b_v8e_check.txt（99_verify 的 V8e 读这个文件）
#   做法同 R/U25b_v8e_check.R（不改；U25c、U25d 的包装也不改），按 v5 重写：
#   E1 正文引用的编号都在 S1–S12 之内；E2 每个编号在 supplement_v5.md 中有且只有一个节
#   E3 每处引用恰好对上一条预设（提示语在引用所在句中），每条预设恰好对上一处引用；E4 每条预设的关键语句在对应节中逐字找到
#   E5 正文末尾的补充材料清单与 S1–S12 的节标题逐条一致，并列出 Supplementary File 2；E6 S1–S12 按正文首次引用的顺序编号；E7 每一节都被正文引用
#   E8 引用 Supplementary File 2 的句子所说的内容（完整偏离记录）在 online_archive_v5.md 中存在
#   E9（STROBE 补充第 4 节）：manuscript/checklists/checklist_locations.csv 中的每个位置在 v5 正文或补充材料中确实存在
#   区间引用（S3–S5）逐个展开；正文末尾的补充材料清单不是引用。报告末尾记录被核对文件的 MD5。运行：Rscript --vanilla R/U25e_v8e_check.R
# ============================================================
OUT_DIR <- "output_safe"
MSF <- file.path("manuscript", "manuscript_v5.md"); SPF <- file.path("manuscript", "supplement_v5.md"); ARF <- file.path("manuscript", "online_archive_v5.md"); CLF <- file.path("manuscript", "checklists", "checklist_locations.csv")
rl <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); ms <- rl(MSF); sp <- rl(SPF); ar <- rl(ARF)
LISTSEC <- local({ a <- which(ms == "## Supplementary material"); stopifnot(length(a) == 1); b <- c(which(grepl("^## ", ms) & seq_along(ms) > a), length(ms) + 1)[1]; seq(a, b - 1) })
# ---------- 1. 正文中的引用（区间展开） ----------
SPAN <- "Supplementary Material S[0-9]+(?:–S[0-9]+)?"
CIT <- do.call(rbind, lapply(seq_along(ms), function(i) { if (i %in% LISTSEC) return(NULL); m <- gregexpr(SPAN, ms[i], perl = TRUE)[[1]]; if (m[1] < 0) return(NULL)
  bd <- gregexpr("(?<=[.])(<sup>[^<]*</sup>)?\\s+(?=[A-Z])", ms[i], perl = TRUE)[[1]]                       # 句界（句点及句末引用上标之后的空格）；按字符位置找引用所在句
  st0 <- c(1L, if (bd[1] > 0) as.integer(bd) + attr(bd, "match.length") else integer()); en0 <- c(if (bd[1] > 0) as.integer(bd) - 1L else integer(), nchar(ms[i]))
  tk <- regmatches(ms[i], list(m))[[1]]; pos <- as.integer(m)
  do.call(rbind, lapply(seq_along(tk), function(q) { r <- as.integer(regmatches(tk[q], gregexpr("[0-9]+", tk[q]))[[1]]); ss <- if (length(r) == 2) r[1]:r[2] else r
    k <- max(which(st0 <= pos[q])); st <- gsub("<sup>[^<]*</sup>", "", substr(ms[i], st0[k], en0[k]))
    data.frame(line = i, pos = pos[q], s = paste0("S", ss), sentence = st, stringsAsFactors = FALSE) })) }))
CIT <- CIT[order(CIT$line, CIT$pos), ]
# ---------- 2. 补充材料的节 ----------
fence <- cumsum(grepl("^```", sp)) %% 2 == 1
H2 <- which(!fence & grepl("^## S[0-9]+[.] ", sp)); SEC <- data.frame(s = sub("^## (S[0-9]+)[.] .*$", "\\1", sp[H2]), start = H2, title = sp[H2], stringsAsFactors = FALSE)
SEC$end <- c(SEC$start[-1] - 1L, length(sp)); body <- function(k) { r <- SEC[SEC$s == k, ]; paste(sp[r$start:r$end], collapse = "\n") }
# ---------- 3. 预设：提示语与关键语句 ----------
EXP <- list(
  list(s = "S1", cue = "reported according to STROBE and RECORD", kw = c("## S1. STROBE and RECORD checklists", "| STROBE 1(a) |", "| RECORD 22.1 |", "von Elm et al. (reference 15 of the main text)")),
  list(s = "S2", cue = "The study had three stages", kw = c("### S2.1 Registrations", "osf.io/4dp58", "osf.io/dujma", "osf.io/u49w2", "### S2.2 Key tags and commits of the git repository")),
  list(s = "S3", cue = "several post hoc analyses were known", kw = c("## S3. Discovery cohort", "The discovery cohort comprised 730 MOVER patients")),
  list(s = "S4", cue = "several post hoc analyses were known", kw = c("## S4. Earlier registered analyses (plans v1.1 and v2.0)", "Plan v1.1 (osf.io/4dp58) added a VitalDB replication")),
  list(s = "S5", cue = "several post hoc analyses were known", kw = c("## S5. Post hoc analyses after the registered plans", "They generated hypotheses CH2–CH3b of the present protocol")),
  list(s = "S6", cue = "33 patients in an unrelated screening of time of day", kw = c("earlier and overlapping definition of this population", "Thirty-three patients of the final population", "### S6.2 A separate exploratory screening of time of day and postoperative outcomes")),
  list(s = "S2", cue = "Deviations are summarised in", kw = c("### S2.7 Deviations relevant to protocol version 3.0", "D-U29-1", "D-U29-4")),
  list(s = "S7", cue = "Windows, processing, outcome derivation and analysis numbers", kw = c("## S7. Definitions by cohort", "| **2. Engine window** | | | |", "| **3. Specification window** | | | |", "| **6. Outcomes** | | | |", "| **1. Data, population flow and analysis numbers** | | | |")),
  list(s = "S8", cue = "codes and procedure names are in", kw = c("## S8. Codes, procedure names, data checks and detailed procedure groups", "### S8.1 Major gastrointestinal resections", "Appendix A")),
  list(s = "S9", cue = "a procedure chosen before registration by simulation", kw = c("## S9. Power simulation for the confirmatory hypotheses", "Holm")),
  list(s = "S7", cue = "including age, sex, ASA physical status, eight procedure groups", kw = c("| **7. Covariate sets** | | | |", "Full set (19 degrees of freedom)")),
  list(s = "S10", cue = "and E-values", kw = c("Secondary analysis 3 (≥30-minute indicator vs linear minutes, ΔAIC)", "Secondary analysis 5 (specification minutes in place of engine minutes)", "Secondary analysis 6 (E-values)", "Secondary analysis 7 (excluding the 33 patients")),
  list(s = "S2", cue = "Code was written and run with assistance from a large language model", kw = c("### S2.5 Software", "R version 4.6.1", "Code was written and run with Claude (Anthropic) through Claude Code on the author's computer")),
  list(s = "S11", cue = "Findings were qualitatively similar across databases", kw = c("Item 6: the databases side by side (R0, population C and VitalDB)", "Same direction, C and VitalDB", "CIs overlap, C and VitalDB")),
  list(s = "S12", cue = "fractional-random-weight bootstrap", kw = c("### S12.4 Sensitivity of the bootstrap intervals (post hoc)", "### S12.2 Diagnosis of bootstrap failures", "### S12.3 Direct count of ASA physical status 4–5 among VitalDB complete cases")),
  list(s = "S4", cue = "five-minute medians remove mainly brief episodes", kw = c("Table S4.3a. Measurement error in cumulative minutes", "Module F")),
  list(s = "S8", cue = "detailed groups of each cohort's own analysis", kw = c("### S8.9 Detailed procedure groups", "**Table S8.9a.**")),
  list(s = "S11", cue = "Full results:", kw = c("### S11.1 Module M results (v3-real-r1)", "**Item 1: specification combination vs engine combination**", "**Item 2: five-minute medians (D3, arterial-line cases)**", "**Item 5: by monitoring modality**")),
  list(s = "S2", cue = "Repository tags are listed in", kw = c("### S2.2 Key tags and commits of the git repository", "`v3-real-r1`", "`u23-plan-r1`")),
  list(s = "S12", cue = "post hoc fractional-random-weight intervals are shown in", kw = c("### S12.4 Sensitivity of the bootstrap intervals (post hoc)", "Method A: fractional-random-weight bootstrap")),
  list(s = "S10", cue = "Ratios of confirmation to discovery ORs are in", kw = c("### S10.5 Ratios of confirmation to discovery odds ratios", "**Figure S10.5a.**")))
EX <- data.frame(j = seq_along(EXP), s = vapply(EXP, `[[`, "", "s"), cue = vapply(EXP, `[[`, "", "cue"), stringsAsFactors = FALSE)
CIT$j <- vapply(seq_len(nrow(CIT)), function(i) { k <- EX$j[EX$s == CIT$s[i] & vapply(EX$cue, function(cc) isTRUE(grepl(cc, CIT$sentence[i], fixed = TRUE)), TRUE)]; if (length(k) == 1) k else NA_integer_ }, 0L)
KW <- do.call(rbind, lapply(seq_along(EXP), function(j) { e <- EXP[[j]]; b <- if (e$s %in% SEC$s) body(e$s) else ""; data.frame(j = j, s = e$s, kw = e$kw, found = vapply(e$kw, function(k) grepl(k, b, fixed = TRUE), TRUE), stringsAsFactors = FALSE) }))
# ---------- 检查 ----------
V <- list(); ck <- function(id, desc, ok, detail = "") V[[length(V) + 1]] <<- data.frame(id = id, desc = desc, ok = isTRUE(ok), detail = detail, stringsAsFactors = FALSE)
sn <- as.integer(sub("^S", "", CIT$s))
ck("E1", "正文中的补充编号都在 S1–S12 之内", all(sn %in% 1:12), sprintf("引用 %d 处（区间展开后）", nrow(CIT)))
ck("E2", "每个被引用的编号在补充材料中有且只有一个节", all(CIT$s %in% SEC$s) && !anyDuplicated(SEC$s), sprintf("节 %d 个：%s", nrow(SEC), paste(SEC$s, collapse = " ")))
ck("E3", "每处引用恰好对上一条预设（提示语在引用所在句中），每条预设恰好对上一处引用", !anyNA(CIT$j) && !anyDuplicated(CIT$j) && setequal(CIT$j, EX$j),
   sprintf("引用 %d 处；预设 %d 条；对不上的引用 %d 处", nrow(CIT), nrow(EX), sum(is.na(CIT$j))))
ck("E4", "每条预设的关键语句都在对应节中逐字找到", all(KW$found), sprintf("关键语句 %d 句；找不到 %d 句%s", nrow(KW), sum(!KW$found), if (any(!KW$found)) paste0("：", paste(sprintf("%s「%s」", KW$s[!KW$found], KW$kw[!KW$found]), collapse = "；")) else ""))
LS <- ms[LISTSEC]; LS1 <- LS[grepl("^Supplementary Material S[0-9]+: ", LS)]
WANT <- sprintf("Supplementary Material %s: %s", sub("^## (S[0-9]+)[.] .*$", "\\1", sp[H2]), sub("^## S[0-9]+[.] ", "", sp[H2]))
ck("E5", "正文末尾的补充材料清单：S1–S12 与节标题逐条一致（顺序与文字），并列出 Supplementary File 2（在线档案）", identical(LS1, WANT) && any(grepl("^\\*\\*Supplementary File 1\\*\\*", LS)) && any(grepl("^\\*\\*Supplementary File 2\\*\\*", LS)),
   sprintf("清单 %d 条；节标题 %d 个", length(LS1), length(WANT)))
first <- unique(CIT$s)
ck("E6", "S1–S12 按正文首次引用的顺序编号", identical(first, paste0("S", 1:12)) && identical(SEC$s, paste0("S", 1:12)), sprintf("首次引用的顺序：%s", paste(first, collapse = " ")))
ck("E7", "S1–S12 每一节都被正文引用", all(paste0("S", 1:12) %in% CIT$s), sprintf("没有被引用的节：%s", paste(setdiff(paste0("S", 1:12), CIT$s), collapse = " ")))
f2 <- grep("Supplementary File 2", ms[-LISTSEC], value = TRUE)
ck("E8", "正文引用 Supplementary File 2 的句子（偏离的完整记录）：在线档案中有完整的偏离记录与开头说明", length(f2) >= 1 && any(ar == "### S1.2 Complete deviation log") &&
   any(grepl("^For reviewers; full deviation log, verbatim historical text and internal reports.", ar)), sprintf("正文 %d 行；档案 %d 行", length(f2), length(ar)))
# ---------- E9：清单中的位置 ----------
CL <- utils::read.csv(CLF, stringsAsFactors = FALSE, encoding = "UTF-8")
hd_at <- function(re) which(grepl(re, ms) & grepl("^#+ ", ms))
paras <- function(a) { lv <- nchar(sub("^(#+) .*$", "\\1", ms[a])); e <- c(which(seq_along(ms) > a & (grepl("^#+ ", ms) | ms == "---")), length(ms) + 1)[1] - 1
  y <- ms[(a + 1):e]; sum(nzchar(y) & !grepl("^#+ ", y)) }
loc_ok <- function(l) {
  l <- trimws(l); if (startsWith(l, "Not applicable")) { r <- regmatches(l, gregexpr("Supplementary Material S[0-9.]+", l))[[1]]; return(all(vapply(sub("Supplementary Material ", "", r), function(s) any(grepl(sprintf("^#+ %s[. ]", gsub(".", "[.]", s, fixed = TRUE)), sp)), TRUE))) }
  if (l == "Title") return(grepl("^# ", ms[1]))
  if (l == "Abstract") return(length(hd_at("^## Abstract$")) == 1)
  if (l == "Abstract, Methods") return(length(hd_at("^## Abstract$")) == 1 && any(grepl("^\\*\\*Methods[.]\\*\\*", ms)))
  if (l %in% c("Table 1", "Table 2")) return(length(hd_at(sprintf("^## %s$", l))) == 1)
  if (grepl("^Fig[.] [0-9]$", l)) return(any(grepl(sprintf("^\\*\\*Figure %s[.]\\*\\*", sub("^Fig[.] ", "", l)), ms)))
  if (grepl("^Declarations \\(", l)) { k <- sub("^Declarations \\((.*)\\)$", "\\1", l); return(any(grepl(sprintf("^\\*\\*%s:\\*\\*", k), ms))) }
  if (grepl("^Supplementary Material ", l)) { r <- regmatches(l, gregexpr("S[0-9]+(\\.[0-9]+)?", l))[[1]]; return(all(vapply(r, function(s) any(grepl(sprintf("^#+ %s[. ]", gsub(".", "[.]", s, fixed = TRUE)), sp)), TRUE))) }
  m <- regmatches(l, regexec("^(Introduction|Discussion|Results|Methods)(?:, (Ethics and registration|Data and cohorts|Q[1-3]))?, paragraphs? ([0-9]+)(?:–([0-9]+))?$", l, perl = TRUE))[[1]]
  if (length(m) == 5) { top <- hd_at(sprintf("^## %s$", m[2])); if (length(top) != 1) return(FALSE)
    a <- if (nzchar(m[3])) { h <- which(grepl(sprintf("^### %s", m[3]), ms) & seq_along(ms) > top); if (!length(h)) return(FALSE); h[1] } else top
    hi <- if (nzchar(m[5])) as.integer(m[5]) else as.integer(m[4]); return(paras(a) >= hi) }
  FALSE }
E9 <- do.call(rbind, lapply(seq_len(nrow(CL)), function(i) { p <- trimws(strsplit(CL$location[i], "; ", fixed = TRUE)[[1]]); if (startsWith(CL$location[i], "Not applicable")) p <- CL$location[i]
  data.frame(item = CL$item[i], loc = p, ok = vapply(p, loc_ok, TRUE), stringsAsFactors = FALSE) }))
ck("E9", "STROBE 与 RECORD 清单（manuscript/checklists/checklist_locations.csv）中写的每一个位置，在 v5 正文或补充材料中都确实存在（节与段数、表、图注、补充材料的节）",
   all(E9$ok), sprintf("条目 %d 条；位置 %d 处；不存在 %d 处%s", nrow(CL), nrow(E9), sum(!E9$ok), if (any(!E9$ok)) paste0("：", paste(sprintf("%s「%s」", E9$item[!E9$ok], E9$loc[!E9$ok]), collapse = "；")) else ""))
# ---------- 报告 ----------
R <- do.call(rbind, V); ok_all <- all(R$ok)
L <- c(sprintf("V8e 补充编号核对（%s；U25e，稿件 v5：R/U25e_v8e_check.R）", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
       sprintf("[%s] %s  %s —— %s", ifelse(R$ok, "PASS", "FAIL"), R$id, R$desc, R$detail), "",
       "逐处引用（正文行号｜编号｜所在句｜预设的关键语句）：",
       vapply(seq_len(nrow(CIT)), function(i) { jj <- CIT$j[i]; kk <- KW[KW$j %in% jj, ]; sprintf("- 第 %d 行｜%s｜%s｜%s", CIT$line[i], CIT$s[i], substr(CIT$sentence[i], 1, 160),
         if (is.na(jj)) "（没有对上的预设）" else paste(sprintf("%s%s", kk$kw, ifelse(kk$found, "（找到）", "（找不到）")), collapse = "；")) }, ""), "",
       sprintf("合计：%d 项；PASS %d；FAIL %d", nrow(R), sum(R$ok), sum(!R$ok)), "", sprintf("结论：%s", if (ok_all) "PASS" else "FAIL"), "",
       "被核对文件：", sprintf("MD5 %s %s", unname(tools::md5sum(c(MSF, SPF, ARF, CLF))), c(MSF, SPF, ARF, CLF)))
writeLines(L, file.path(OUT_DIR, "U25b_v8e_check.txt"), useBytes = TRUE)
message(sprintf("V8e: citations %d; checks %d, FAIL %d", nrow(CIT), nrow(R), sum(!R$ok)))
