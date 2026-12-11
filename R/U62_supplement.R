# ============================================================
# U62（R23 指令第 4 步）：补充材料 v13 → manuscript/supplement_v14.md；记录 → output_safe/U62_supplement.md（在线档案 v14 由 R/U62_archive.R 写出）
#   底稿：supplement_v13.md（与 tag ms-draft-v13-pre 相同，断言）；正文 manuscript_v14.md 由 R/U62_text.R 写出（MD5 断言）。改动：
#   1. 第 3 行「Supplementary File 1, draft v13 (U60, 4 November 2026).」→ draft v14 (U62, …)；S1 的说明句「Locations refer to sections of draft v13」→ draft v14
#   2. S2.2：本稿一句为 `ms-draft-v14-pre`；表末 v13 一行填入 tag 的提交号与日期（读自仓库：3c309c8），加本稿一行 this draft
#   3. 10 处「[Note added in draft …: …]」（CS19 H4）：去掉方括号和「Note added in draft …: 」，改为以 `*Note.* ` 开头的一段；冒号后的文字照旧，句首字母改大写；
#      S11.8 开头那一处另去掉「new section. 」。不是独占一行、或方括号不配对的，跳过并记入待决定（写在 output_safe/U62_supplement.md）
#   4. 导读页码：同 U60（模板 U37_guide.md 与 U51 起的三处增改；页码取自 Word 的量度）
#   S2 偏离摘要表的 U44 一行（S2.7）没有提到固定句的措辞澄清，按指令第 5 步不改（脚本断言这一行与 v13 相同）
#   运行：Rscript --vanilla R/U62_supplement.R [--pages]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; OB <- file.path(MS, "_v14_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v13-pre", "--", "manuscript/supplement_v13.md")) == 0, md5(file.path(MS, "supplement_v13.md")) == "fe5a4b6a2caad0da61d26f660da9b3e2",
  md5(file.path(MS, "manuscript_v14.md")) == "d1a620756e7c9cb2cd1a76d8aac26297")
C <- rd(file.path(MS, "supplement_v13.md")); C13 <- C
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
rep1 <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("原文不是恰好一次：", a)
  LOG[nrow(LOG) + 1, ] <<- list(item, a, b); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
# ---------- 1–2. 版本名与 S2.2 ----------
C <- rep1(C, "Supplementary File 1, draft v13 (U60, 4 November 2026).", "Supplementary File 1, draft v14 (U62, 4 November 2026).", "第 3 行（版本名）")
C <- rep1(C, "Locations refer to sections of draft v13 and to sections of this file", "Locations refer to sections of draft v14 and to sections of this file", "S1（说明句）")
C <- rep1(C, "this draft is `ms-draft-v13-pre`.", "this draft is `ms-draft-v14-pre`.", "S2.2（本稿）")
git1 <- function(...) system2("git", c(...), stdout = TRUE)
c13 <- git1("rev-parse", "--short", "ms-draft-v13-pre^{commit}"); d13 <- git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", "ms-draft-v13-pre^{commit}"); stopifnot(c13 == "3c309c8")
k13 <- one(startsWith(C, "| `ms-draft-v13-pre` | this draft | ")); old13 <- C[k13]
ROWS <- c(sprintf("| `ms-draft-v13-pre` | %s | %s | Draft v13 |", c13, d13), sprintf("| `ms-draft-v14-pre` | this draft | %s | Draft v14 (this draft) |", format(Sys.Date(), "%Y-%m-%d")))
stopifnot(!startsWith(C[k13 + 1], "|")); C <- c(C[seq_len(k13 - 1)], ROWS, C[(k13 + 1):length(C)]); LOG[nrow(LOG) + 1, ] <- list("S2.2（表末）", old13, paste(ROWS, collapse = " ／ "))
# ---------- 3. 10 处 Note ----------
NOTE_RX <- "^\\[Note added in draft ([^]:]+): (.*)\\]$"
bal <- function(s) { ch <- strsplit(s, "")[[1]]; d <- cumsum((ch == "[") - (ch == "]")); all(d >= 0) && d[length(d)] == 0 && !any(d[-length(d)] == 0) }   # 方括号配对，且第一个 [ 到最后一个字符才闭合
hit <- grep("[Note added in draft", C, fixed = TRUE); stopifnot(length(hit) == 10)
s118 <- one(C == "### S11.8 Record-masking stress test (post hoc)"); e118 <- s118 + which(grepl("^#{2,3} ", C[(s118 + 1):length(C)]))[1]
NOTES <- data.frame(line13 = integer(), sec = character(), old = character(), new = character(), done = logical(), why = character(), stringsAsFactors = FALSE)
sec_of <- function(i) { h <- which(grepl("^#{2,6} ", C[seq_len(i)])); sub("^#+ ", "", C[max(h)]) }
for (i in hit) {
  s <- C[i]; own <- grepl(NOTE_RX, s, perl = TRUE) && startsWith(s, "[Note added in draft ") && endsWith(s, "]"); ok <- own && bal(s)
  if (!ok) { NOTES[nrow(NOTES) + 1, ] <- list(if (i > k13) i - 1L else i, sec_of(i), s, "", FALSE, if (!own) "不是独占一行" else "方括号不配对"); next }
  r <- sub(NOTE_RX, "\\2", s, perl = TRUE)
  if (i > s118 && i < e118) { stopifnot(startsWith(r, "new section. ")); r <- sub("^new section\\. ", "", r) } else stopifnot(!startsWith(r, "new section. "))
  r <- paste0(toupper(substr(r, 1, 1)), substring(r, 2)); n <- paste0("*Note.* ", r)
  stopifnot(grepl("^[A-Z]", r), C[i - 1] == "", C[i + 1] == "")                                                                # 独立成段（前后空行）
  NOTES[nrow(NOTES) + 1, ] <- list(if (i > k13) i - 1L else i, sec_of(i), s, n, TRUE, ""); C[i] <- n
}
stopifnot(identical(C13[NOTES$line13], NOTES$old), sum(NOTES$done) + sum(!NOTES$done) == 10, sum(grepl("^\\*Note\\.\\* ", C)) == sum(NOTES$done), sum(startsWith(C, "*Note.* Tables S11.8a to S11.8h")) == 1)
for (k in which(NOTES$done)) LOG[nrow(LOG) + 1, ] <- list(sprintf("注（%s）", NOTES$sec[k]), NOTES$old[k], NOTES$new[k])
# ---------- S2.7 U44 一行：不改（断言与 v13 相同） ----------
u44 <- "- U44 (post hoc stress test, exposure data only; plan frozen and presentation fixed before any result was produced): masks derived from recorded cuff times were applied to near-complete arterial reference records, and the specification algorithm was rerun on the arterial source alone (Supplementary Material S11.8)."
stopifnot(sum(C == u44) == 1, sum(C13 == u44) == 1, !grepl("wording|clarif", u44))
# ---------- 4. 导读：同 U60（模板 U37_guide.md 与 U51 起的三处增改；页码取自 Word 的量度） ----------
PP <- file.path(MS, "_supp_parts"); GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table E, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table E. Intervals}; {p:Figure S11.6a.} |")
kg <- one(startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- c(GD[seq_len(kg)], "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |", GD[-seq_len(kg)])
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U62_guide_targets.txt"), useBytes = TRUE)
stopifnot(identical(tg, rd(file.path(MS, "_v13_build", "U60_guide_targets.txt"))))                      # 导读的目标与 v13 相同
q0 <- one(C == "## Guide to the Supplementary Material"); q1 <- one(grepl("^## S1[.] ", C))
G0 <- GD; for (t in tg) G0 <- gsub(paste0("{p:", t, "}"), "p. 000", G0, fixed = TRUE)
stopifnot(identical(gsub("p[.] [0-9]+", "p. 000", C[q0:(q1 - 2)]), G0), C[q1 - 1] == "")          # v13 的导读只差页码
PF <- if (PAGES) file.path("output_safe", "U62_docx_pages.txt") else file.path("output_safe", "U60_docx_pages.txt")   # 第 1 遍从 v13 最后量得的页码起
P <- read.delim(PF, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); pg <- setNames(P$p, P$t)
for (t in tg) { stopifnot(grepl("^[0-9]+$", pg[[t]])); GD <- gsub(paste0("{p:", t, "}"), paste0("p. ", pg[[t]]), GD, fixed = TRUE) }
gold <- C[q0:(q1 - 2)]; C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
for (i in which(gold != GD)) LOG[nrow(LOG) + 1, ] <- list("导读页码", gold[i], GD[i])
# ---------- 核对、写出与读回 ----------
stopifnot(length(C) == length(C13) + 1L, !any(grepl(HANX, C)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, !any(grepl("draft v13 \\(U60|draft v13 and to sections|Note added in draft", C)),
  sum(grepl("figures_v10/", C, fixed = TRUE)) == 4)
# 除登记的改动外逐行相同（v13 的第 k13 行之后多出一行）
mp <- c(seq_len(k13), (k13 + 1):length(C13) + 1L); dif <- which(C[mp] != C13)
exp_l <- c(3L, which(C13 == old13), NOTES$line13[NOTES$done], grep("Locations refer to sections of draft v13", C13, fixed = TRUE), grep("this draft is `ms-draft-v13-pre`.", C13, fixed = TRUE), (q0:(q1 - 2))[gold != GD])
stopifnot(all(dif %in% exp_l))
writeLines(C, file.path(MS, "supplement_v14.md"), useBytes = TRUE)
stopifnot(identical(rd(file.path(MS, "supplement_v14.md")), C))
saveRDS(list(LOG = LOG, ROWS = ROWS, GD = GD, NOTES = NOTES), file.path(OB, "U62_supp_record.rds"))                 # 供 R/U62_v8h_check.R（v13 → v14 的逐行核对）
esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U62：补充材料 v13 → v14（R/U62_supplement.R 自动生成）", "", sprintf("生成：%s；导读页码取自 `%s`", format(Sys.time(), "%Y-%m-%d %H:%M"), PF), "",
  sprintf("- supplement_v14.md %d 行（MD5 %s）", length(C), md5(file.path(MS, "supplement_v14.md"))),
  sprintf("- 正文 manuscript_v14.md（MD5 %s）由 R/U62_text.R 写出；在线档案 v14 由 R/U62_archive.R 写出", md5(file.path(MS, "manuscript_v14.md"))),
  "- 写出后读回，与内存中的内容逐行相同；除下表登记的改动与 S2.2 新加的一行外，与 v13 逐行相同",
  "- S2.7 的 U44 一行没有提到固定句的措辞澄清，按指令第 5 步不改", "",
  sprintf("## 注（%d 处；改写 %d 处，跳过 %d 处）", nrow(NOTES), sum(NOTES$done), sum(!NOTES$done)), "",
  "| v13 行 | 所在节 | 原文 | 新文 |", "|---|---|---|---|", sprintf("| %d | %s | %s | %s |", NOTES$line13, esc(NOTES$sec), esc(NOTES$old), ifelse(NOTES$done, esc(NOTES$new), paste0("**跳过：", NOTES$why, "**"))), "",
  if (any(!NOTES$done)) "**有跳过的注，见上表，记入 R23_待决定.md**" else "跳过的注：无（10 处都独占一行、方括号配对）", "",
  "## 其他改动", "", "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, esc(LOG$old), esc(LOG$new))[!startsWith(LOG$item, "注（")], "", "S2.2 表末的行：", "", ROWS),
  file.path("output_safe", "U62_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v14.md %d lines; edits %d; notes %d done, %d skipped; pages from %s\n", length(C), nrow(LOG), sum(NOTES$done), sum(!NOTES$done), PF))
