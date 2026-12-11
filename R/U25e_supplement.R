# ============================================================
# U25e 第 1 项：补充材料 v5（S1–S12，按正文首次引用的顺序）→ manuscript/supplement_v5.md；在线档案（Supplementary File 2）→ manuscript/online_archive_v5.md
#   以已提交的 manuscript/supplement_v4.md（MD5 断言）为来源，按指令第 1 项的对照表拆分、重编号；旧文字只改标题与补充编号，不改其他字
#   新文字只来自：manuscript/_supp_parts/U25e_S1_checklist.md（R/U25e_checklists.R 生成）、U25e_S2_parts.md、U25e_S7_definitions.md（R/U25e_s7_definitions.R）、
#     U25e_S8_groups.md（R/U25e_table1.R）、U29d_results_exact.md（U29d，原样）、指令原文的 S3–S5 说明段与补充决定的 AI 段（本脚本中逐字写入），以及 S2.2 的标签表（由 git 读取）
#   偏离记录全文取自 manuscript/_supp_parts/en/deviations_en.md（当前译文，含 U29d 条目），表头换成英文
#   另写：manuscript/_supp_parts/numbering_map_v5.csv（v4 → v5 编号）；output_safe/U25e_supplement_check.txt（逐行来源、改动的编号、覆盖情况）
#   运行：Rscript --vanilla R/U25e_supplement.R
# ============================================================
MS <- "manuscript"; PP <- file.path(MS, "_supp_parts")
rl <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
V4F <- file.path(MS, "supplement_v4.md"); stopifnot(unname(tools::md5sum(V4F)) == "a5814de3638f29451645494c74ca26f6")
x <- rl(V4F); n4 <- length(x)
fen <- cumsum(grepl("^```", x)) %% 2 == 1 | grepl("^```", x)
isH <- grepl("^#{1,6} ", x) & !fen; lev <- ifelse(isH, nchar(sub("^(#+) .*$", "\\1", x)), NA_integer_)
hd <- function(re) { i <- which(grepl(re, x, perl = TRUE) & isH); if (length(i) != 1) stop("标题不唯一：", re); i }
sec <- function(re) { i <- hd(re); nx <- which(isH & seq_len(n4) > i & lev <= lev[i]); i:(if (length(nx)) nx[1] - 1 else n4) }
body <- function(r) r[-1]
# ---------- 编号对照（v4 → v5；ARCH = 移到在线档案） ----------
SEC <- c(S1 = "ARCH", S2 = "S1", S3 = "S2", S4 = "S3", S5 = "S4", S6 = "S5", S7 = "S10", S8 = "S11", S9 = "S12", S10 = "S9", S11 = "S6", S12 = "S8", S13 = "S8.7", S14 = "S8.8")
SUB <- c(S1.1 = "ARCH", S1.2 = "ARCH", S3.1 = "S2.1", S3.2 = "S2.2", S3.3 = "S2.3", S3.4 = "S2.4", S3.5 = "S2.5", S3.6 = "ARCH", S3.7 = "ARCH",
         S4.1 = "ARCH", S4.2 = "ARCH", S4.3 = "S3.2", S4.4 = "S3.3", S4.5 = "S3.4", S4.6 = "S3.5", S4.7 = "S3.6", S4.8 = "S3.7",
         setNames(paste0("S4.", 1:6), paste0("S5.", 1:6)), setNames(paste0("S5.", 1:5), paste0("S6.", 1:5)), setNames(paste0("S11.", 1:2), paste0("S8.", 1:2)),
         setNames(paste0("S12.", 1:3), paste0("S9.", 1:3)), setNames(paste0("S6.", 1:2), paste0("S11.", 1:2)), setNames(paste0("S8.", 1:6), paste0("S12.", 1:6)))
LAB <- c(S4.2 = "S3.1")                                                           # 带字母的表图编号：S4.2a–c 来自已移出的 S4.2，放在 S3.1
TOK <- "(?<![A-Za-z0-9_./-])S([0-9]{1,2})(?:\\.([0-9]+))?([a-z])?(?![0-9A-Za-z_])"
map_tok <- function(t) { m <- regmatches(t, regexec("^S([0-9]{1,2})(?:\\.([0-9]+))?([a-z])?$", t))[[1]]; s <- paste0("S", m[2]); ss <- if (nzchar(m[3])) paste0(s, ".", m[3]) else ""
  if (nzchar(m[4])) { stopifnot(nzchar(ss)); b <- if (ss %in% names(LAB)) LAB[[ss]] else SUB[[ss]]; stopifnot(b != "ARCH"); return(paste0(b, m[4])) }
  if (nzchar(ss)) { if (!ss %in% names(SUB)) stop("没有对照：", t); return(SUB[[ss]]) }
  if (!s %in% names(SEC)) stop("没有对照：", t); SEC[[s]] }
TLOG <- list()
relab <- function(s, src = NA) {                                                    # 一行文字（代码块外）的补充编号换成 v5；移到档案的写成 Supplementary File 2
  if (!grepl(TOK, s, perl = TRUE)) return(s)
  m <- gregexpr(TOK, s, perl = TRUE)[[1]]; tk <- regmatches(s, list(m))[[1]]; nw <- vapply(tk, map_tok, "")
  TLOG[[length(TLOG) + 1]] <<- data.frame(src = src, old = tk, new = nw, stringsAsFactors = FALSE)
  arch <- nw == "ARCH"; nw[arch] <- paste0("Supplementary File 2 (draft v4, ", tk[arch], ")")
  out <- s; regmatches(out, list(m)) <- list(nw)
  out <- gsub("Supplementary Material Supplementary File 2 \\(draft v4, (S1|S3\\.6|S3\\.7)\\)", "Supplementary File 2", out)   # 整节移出时不再写旧编号
  gsub("Supplementary Material Supplementary File 2", "Supplementary File 2", out, fixed = TRUE) }
# ---------- 输出的行：text 与来源（v4 行号；新文字为 NA） ----------
OUT <- list(); ARC <- list()
emit <- function(env, text, src = NA_integer_, kind = "new") { d <- data.frame(text = text, src = src, kind = kind, stringsAsFactors = FALSE); if (env == "S") OUT[[length(OUT) + 1]] <<- d else ARC[[length(ARC) + 1]] <<- d }
K <- function(r, env = "S", rel = (env == "S")) {                                   # 原样保留 v4 的行（补充材料中只改补充编号）
  tx <- x[r]; if (rel) tx <- vapply(seq_along(r), function(k) if (fen[r[k]]) tx[k] else relab(tx[k], r[k]), "")
  emit(env, tx, r, ifelse(tx == x[r], "kept", "relabelled")) }
N <- function(text, env = "S") emit(env, c(text, ""))
part <- function(f, nm = NULL) { y <- rl(file.path(PP, f)); if (is.null(nm)) return(y); a <- which(y == sprintf("<!-- part: %s -->", nm)); stopifnot(length(a) == 1)
  b <- which(grepl("^<!-- part: ", y) & seq_along(y) > a); y[(a + 1):(if (length(b)) b[1] - 1 else length(y))] }
trim_end <- function(y) { while (length(y) && !nzchar(y[length(y)])) y <- y[-length(y)]; y }
HN <- function(i, new, env = "S") emit(env, c(new, ""), c(i, NA), c("heading", "new"))   # 改写的标题（来源仍记 v4 行号）
HIST <- function(date, env) N(sprintf("*Historical record, written on %s; retained verbatim.*", date), env)
# ---------- 补充材料 v5 ----------
N(c("# Supplementary Material", "",
    "Supplementary File 1, draft v5 (U25e, 24 October 2026). Sections S1–S12 are numbered in the order in which the main text first cites them. Tables and figures carried over from draft v4 are reproduced with their text unchanged; only headings and the numbers of supplementary sections, tables and figures were changed. Supplementary File 2 (online archive) holds the complete deviation log, the verbatim text of the earlier reports, the internal reports and the map from draft v4 to draft v5 numbers."))
# S1
s2 <- sec("^## S2\\. "); N(c("## S1. STROBE and RECORD checklists", "", trim_end(part("U25e_S1_checklist.md"))))
# S2
s3 <- sec("^## S3\\. "); HN(s3[1], "## S2. Study history, registration and integrity")
r <- sec("^### S3\\.1 "); K(r)
r <- sec("^### S3\\.2 "); HN(r[1], "### S2.2 Key tags and commits of the git repository"); N(trim_end(part("U25e_S2_parts.md", "tags_intro")))
tg <- grep("^[|] `", x[r], value = TRUE); tg <- do.call(rbind, lapply(strsplit(tg, "|", fixed = TRUE), function(z) trimws(z[2:5])))
tg <- data.frame(tag = gsub("`", "", tg[, 1]), meaning = tg[, 4], stringsAsFactors = FALSE)
tg <- rbind(tg, data.frame(tag = c("u23-plan-r1", "ms-draft-v4-pre2", "u29d-plan-r1", "u29d-r1"),
  meaning = c("Post hoc set U23: plan committed before running (start of the post hoc analyses in Fig. 1)", "Manuscript draft v4 used for the clean-environment reproduction of Table 1 and Figures 1–4",
              "Sensitivity analysis of the bootstrap intervals: plan before running", "Sensitivity analysis of the bootstrap intervals: results"), stringsAsFactors = FALSE))
gi <- t(vapply(tg$tag, function(t) system2("git", c("log", "-1", "--format=%h|%cs|%ct", t), stdout = TRUE), "")); gi <- do.call(rbind, strsplit(gi, "|", fixed = TRUE))
tg$commit <- gi[, 1]; tg$date <- gi[, 2]; tg$ct <- as.numeric(gi[, 3]); old <- grep("^[|] `", x[r], value = TRUE)
chk_old <- vapply(seq_along(old), function(k) { z <- trimws(strsplit(old[k], "|", fixed = TRUE)[[1]][2:4]); z[2] == tg$commit[k] && z[3] == tg$date[k] }, TRUE); stopifnot(all(chk_old))
tg <- tg[order(tg$ct), ]
N(c("| Tag | Commit | Date | Meaning |", "|---|---|---|---|", sprintf("| `%s` | %s | %s | %s |", tg$tag, tg$commit, tg$date, tg$meaning)))
for (re in c("^### S3\\.3 ", "^### S3\\.4 ")) K(sec(re))
r <- sec("^### S3\\.5 "); K(r); N(trim_end(part("U25e_S2_parts.md", "ai"))); N(trim_end(part("U25e_S2_parts.md", "translation")))   # U32 第 1 项之 7：译文说明句
N(c("### S2.6 Reproduction in a clean environment", "", trim_end(part("U25e_S2_parts.md", "repro"))))
N(c("### S2.7 Deviations relevant to protocol version 3.0", "", trim_end(part("U25e_S2_parts.md", "deviations"))))
# S3
s4 <- sec("^## S4\\. "); HN(s4[1], "## S3. Discovery cohort")
N("The discovery cohort comprised 730 MOVER patients undergoing major gastrointestinal cancer resection. The primary analysis, pre-specified in a locally committed protocol that was not publicly registered, estimated the association of cumulative minutes with MAP below 65 mmHg with prolonged stay or in-hospital death (183 events, 25.1%). The overall spline test gave P = 0.004 and the linear OR per 10 minutes was 1.10 (95% CI 1.04–1.17); without adjustment for case duration it was 1.17. Post hoc, an indicator of 15 minutes or more fitted worse than linear minutes (ΔAIC +10.6). The tables and figures below are those of the earlier full report; its verbatim text is in the online archive.")
N("### S3.1 Tables of the earlier report")
s42 <- sec("^### S4\\.2 "); cap <- s42[grepl("^\\*\\*Table S4\\.2[a-c]\\. ", x[s42]) & !fen[s42]]; stopifnot(length(cap) == 3)
for (i in cap) { e <- i; while (e < n4 && !isH[e + 1]) e <- e + 1; K(i:e) }
for (re in c("^### S4\\.3 ", "^### S4\\.4 ", "^### S4\\.5 ", "^### S4\\.6 ", "^### S4\\.7 ", "^### S4\\.8 ")) K(sec(re))
# S4
s5 <- sec("^## S5\\. "); HN(s5[1], "## S4. Earlier registered analyses (plans v1.1 and v2.0)")
N("Plan v1.1 (osf.io/4dp58) added a VitalDB replication (n = 1,326; OR per 10 minutes 1.06, 0.99–1.13, common minimal model; classified inconclusive) and a within-patient comparison of exposures from full-resolution and processed arterial data (MOVER n = 320; VitalDB n = 745). Five-minute median processing left the per-10-minute OR essentially unchanged (ratios 0.995 and 0.997), removed mainly minutes in brief episodes and moved 7%–8% of patients across a 15-minute cut-off. Plan v2.0 (osf.io/dujma) added clinically scaled contrasts, eight hypotension metrics (none preferred), tumour-type subgroups and a plasmode simulation.")
K(s5[-1])
# S5
s6 <- sec("^## S6\\. "); HN(s6[1], "## S5. Post hoc analyses after the registered plans")
N("After the registered plans, post hoc and exploratory analyses, each frozen before it was run, examined vasopressor use, harder outcomes (reoperation, return to theatre, non-home discharge and a composite), the shape of the dose–response, and continuous minutes against 15-minute indicators. They generated hypotheses CH2–CH3b of the present protocol and supplied its discovery-cohort reference values.")
K(s6[-1])
# S6
s11 <- sec("^## S11\\. "); HN(s11[1], "## S6. Earlier outcome information and patient overlap")
r <- sec("^### S11\\.1 "); K(r[1:2]); HIST("21 October 2026 (draft v3)", "S"); K(r[-(1:2)]); K(sec("^### S11\\.2 "))
# S7
N(c("## S7. Definitions by cohort", "", trim_end(part("U25e_S7_definitions.md"))))
# S8
s12 <- sec("^## S12\\. "); HN(s12[1], "## S8. Codes, procedure names, data checks and detailed procedure groups")
N("The procedure-name rules and matched names, the procedure-group mappings, the definition of non-elective status and the reviewed malignancy names of the confirmation cohort are given in Appendix A, and the exclusion patterns of O3 in Appendix B, of the registered protocol version 3.0 (osf.io/u49w2). The rules below are those of the discovery cohort.")
K(s12[-1])
s13 <- sec("^## S13\\. "); HN(s13[1], "### S8.7 Data-completeness audit"); K(s13[-1])
s14 <- sec("^## S14\\. "); HN(s14[1], "### S8.8 Variable sources and handling of missing or unknown values"); K(s14[-1])
N(c("### S8.9 Detailed procedure groups", "", trim_end(part("U25e_S8_groups.md"))))
# U32 第 1 项之 8：登记方案附录 A、B 原样收入 S8.10、S8.11（标题降两级；注明出处与 MD5）
#   附录 A、B 的代码摘录中有中文的代码标签与注释（共 25 行），表中有 8 个中文代码标签：按 v4 处理 S8.1–S8.6 代码摘录的做法译成英文（逐行译文 manuscript/_supp_parts/en/appendix_AB.tsv，
#   每行核对数字不变；表中的代码标签用 Table 1 的英文组名），其余逐字照录；仓库中的代码与登记文件保持原样
ATR <- read.delim(file.path(PP, "en", "appendix_AB.tsv"), sep = "\t", header = FALSE, quote = "", encoding = "UTF-8", stringsAsFactors = FALSE, col.names = c("at", "en"))
LAB8 <- c(结直肠 = "Colorectal", 上消化道 = "Upper gastrointestinal", 肝胆胰 = "Hepatopancreatobiliary", 膀胱切除 = "Cystectomy", 肾或肾输尿管切除 = "Nephrectomy or nephroureterectomy",
          前列腺切除 = "Prostatectomy", 子宫切除 = "Hysterectomy", `廓清/减灭/HIPEC` = "Exenteration, cytoreduction or HIPEC")
digits <- function(s) sort(unlist(regmatches(s, gregexpr("[0-9]+", s))))
APPX_LOG <- character()
appx <- function(f, h) { y <- rl(f); stopifnot(grepl("^# Appendix [AB]\\. ", y[1]))
  tr <- ATR[startsWith(ATR$at, paste0(basename(f), ":")), ]; ln <- as.integer(sub("^.*:", "", tr$at))
  for (k in seq_along(ln)) { stopifnot(grepl("[一-鿿]", y[ln[k]]), identical(digits(y[ln[k]]), digits(tr$en[k]))); y[ln[k]] <- tr$en[k] }
  nl <- 0L; for (zh in names(LAB8)) { i <- grepl(sprintf("^[|] %s [|]", zh), y, fixed = FALSE); nl <- nl + sum(i); y[i] <- sub(sprintf("| %s |", zh), sprintf("| %s |", LAB8[[zh]]), y[i], fixed = TRUE) }
  stopifnot(!any(grepl("[一-鿿]", y)))
  APPX_LOG <<- c(APPX_LOG, sprintf("%s：代码摘录中译成英文的行 %d 行（每行数字不变）；表中的中文代码标签 %d 个改为 Table 1 的英文组名", basename(f), length(ln), nl))
  y <- y[-1]; while (length(y) && !nzchar(y[1])) y <- y[-1]
  fy <- cumsum(grepl("^```", y)) %% 2 == 1 | grepl("^```", y); hh <- grepl("^#{2,4} ", y) & !fy; y[hh] <- paste0("##", y[hh])
  c(h, "", sprintf("*Reproduced from %s of the registered protocol version 3.0 (osf.io/u49w2; repository file %s, MD5 %s). Section headings are two levels lower here. Chinese code labels and comments in the code excerpts are given in English, as in S8.1–S8.6, and the code labels in the table are given as the group names of Table 1; the code in the repository uses the original labels. Everything else is verbatim.*",
                   sub("^### S8\\.1[01] ", "", sub(" of the registered protocol.*$", "", h)), f, unname(tools::md5sum(f))), "", y) }
N(appx("protocol/appendix/Appendix_A.md", "### S8.10 Appendix A of the registered protocol: population C"))
N(appx("protocol/appendix/Appendix_B.md", "### S8.11 Appendix B of the registered protocol: name rules for O3"))
# S9
s10 <- sec("^## S10\\. "); HN(s10[1], "## S9. Power simulation for the confirmatory hypotheses"); K(s10[-1])
# S10
s7 <- sec("^## S7\\. "); HN(s7[1], "## S10. Confirmatory hypotheses: full results")
H7 <- c("### Event count (protocol §4; tag c1-eventcount-r1)" = "### S10.1 Event count (protocol §4; tag c1-eventcount-r1)",
        "### Module C1: the four confirmatory hypotheses (CH1 gatekeeper, then Holm) and O4" = "### S10.2 Module C1: the four confirmatory hypotheses (CH1 gatekeeper, then Holm) and O4",
        "### Module C1: secondary analyses 1–7 and the AIC comparison" = "### S10.3 Module C1: secondary analyses 1–7 and the AIC comparison",
        "### Outcomes by sex (post hoc, descriptive)" = "### S10.4 Outcomes by sex (post hoc, descriptive)")
hh <- s7[x[s7] %in% names(H7) & isH[s7]]; stopifnot(length(hh) == 4); a <- s7[2]
for (h in hh) { if (h > a) K(a:(h - 1)); HN(h, H7[[x[h]]]); a <- h + 1; if (!nzchar(x[a])) a <- a + 1 }
K(a:max(s7))
N(c("### S10.5 Ratios of confirmation to discovery odds ratios", "",
    "**Figure S10.5a.** Ratios of the confirmation-cohort to the discovery-cohort odds ratios per 10 minutes with MAP below 65 mmHg (95% CI) for CH1, CH2, CH3a, CH3b and the composite outcome O4, with the adjustment set used in the confirmation cohort. A CI including 1 was read as compatible, not equivalent; the discovery references for CH2, O2 and O3 had been selected post hoc. Values: Supplementary Material S10.2. In draft v4 this was the right-hand panel of Fig. 3.", "",
    "![](../manuscript/figures_v5/FigureS10_5a.png){width=6.3in}"))
# S11
s8 <- sec("^## S8\\. "); HN(s8[1], "## S11. Published-specification recomputation: full results"); K(s8[-1])
# S12
s9 <- sec("^## S9\\. "); HN(s9[1], "## S12. Reclassification and outcome: full results"); K(s9[-1])
N(c("### S12.4 Sensitivity of the bootstrap intervals (post hoc)", "", trim_end(rl(file.path(PP, "U29d_results_exact.md")))))
# ---------- 在线档案（Supplementary File 2） ----------
N(c("# Supplementary File 2: online archive", "", trim_end(part("U25e_S2_parts.md", "archive_intro"))), "A")
# A1 编号对照
mp <- rbind(data.frame(v4 = names(SEC), v5 = unname(SEC)), data.frame(v4 = names(SUB), v5 = unname(SUB)))
lab4 <- unique(unlist(regmatches(x[!fen], gregexpr("(?<![A-Za-z0-9_./-])S[0-9]{1,2}\\.[0-9]+[a-z](?![0-9A-Za-z_])", x[!fen], perl = TRUE))))
cap4 <- unique(sub("^\\*\\*(?:Table|Figure|Supplementary Figure) (S[0-9.]+[a-z])\\..*$", "\\1", grep("^\\*\\*(Table|Figure|Supplementary Figure) S[0-9.]+[a-z]\\.", x[!fen], value = TRUE)))
mp <- rbind(mp, data.frame(v4 = cap4, v5 = vapply(cap4, map_tok, "")))
mp$v5[mp$v5 == "ARCH"] <- "Supplementary File 2"
key <- function(s) { p <- regmatches(s, regexec("^S([0-9]+)(?:\\.([0-9]+))?([a-z])?$", s))[[1]]; as.numeric(p[2]) * 1e4 + ifelse(nzchar(p[3]), as.numeric(p[3]), 0) * 100 + ifelse(nzchar(p[4]), match(p[4], letters), 0) }
mp <- mp[order(vapply(mp$v4, key, 0)), ]
write.csv(mp, file.path(PP, "numbering_map_v5.csv"), row.names = FALSE, fileEncoding = "UTF-8")
N(c("## A1. Numbering maps", "", "**Draft v4 to Supplementary File 1 (draft v5).** Sections, subsections, tables and figures; entries moved to this file are marked Supplementary File 2. Table S3.1a–c of draft v5 are Tables S4.2a–c of draft v4, reproduced from S4.2 (whose text is in A3).", "",
    "| Draft v4 | Draft v5 |", "|---|---|", sprintf("| %s | %s |", mp$v4, mp$v5)), "A")
nm4 <- sec("^## Numbering map: draft v3a to draft v4"); emit("A", c("**Draft v3a to draft v4** (the map at the end of draft v4, reproduced unchanged).", ""), NA, "new"); K(body(nm4), "A")
# A2 偏离记录
s1 <- sec("^## S1\\. "); N(c("## A2. Protocol deviations and post hoc decisions"), "A")
r <- sec("^### S1\\.1 "); K(r[1:2], "A"); HIST("21 October 2026 (draft v3a)", "A"); K(r[-(1:2)], "A")
dv <- rl(file.path(PP, "en", "deviations_en.md")); rows <- grep("^[|] 20[0-9]{2}-", dv, value = TRUE)
v4rows <- grep("^[|] 20[0-9]{2}-", x[sec("^### S1\\.2 ")], value = TRUE); stopifnot(all(v4rows %in% rows), identical(rows[seq_along(v4rows)], v4rows))
r <- sec("^### S1\\.2 "); r <- r[seq_len(max(which(nzchar(x[r]))))]; stopifnot(grepl("^[|] 20", x[max(r)]))                 # v4 S1.2 原样（含各段标题与冻结记录），末尾的表后接上 v4 之后新增的条目
newrows <- rows[-seq_along(v4rows)]
K(r[1:2], "A"); HIST("9–24 October 2026 (one dated entry per change)", "A")
emit("A", c(sprintf("*Entries added after draft v4 (%d) are appended at the end of the last table; the log then has %d dated entries.*", length(newrows), length(rows)), ""), NA, "new")
K(r[-(1:2)], "A"); emit("A", c(newrows, ""), NA, "new")
# A3 发现队列报告原文
N(c("## A3. Discovery cohort: text of the earlier report (draft v4 S4.1 and S4.2)"), "A")
K(s4[2:3], "A"); HIST("21 October 2026 (draft v3a, tag ms-draft-v3a)", "A"); K(sec("^### S4\\.1 "), "A"); K(s42, "A")
# A4 研究经过（v4 S3.6、S3.7）
N(c("## A4. Language of internal reports and study history up to draft v3a (draft v4 S3.6 and S3.7)"), "A")
K(sec("^### S3\\.6 "), "A"); r <- sec("^### S3\\.7 "); K(r[1:2], "A"); HIST("21 October 2026 (draft v3a)", "A"); K(r[-(1:2)], "A")
# A5 内部报告（v4 S7–S9，原样；标题降一级）
demote <- function(r) { tx <- x[r]; h <- isH[r]; tx[h] <- paste0("#", tx[h]); emit("A", tx, r, ifelse(h, "heading", "kept")) }
# U32 第 1 项之 6：先核对 v4 S7–S9 的正文各行（标题以外）在补充材料 v5 的 S10–S12 中逐字出现（同一来源行、未改动）；相同就把 A5 改为一句说明，不同就保留 A5 原样
S0 <- do.call(rbind, OUT); body79 <- unlist(lapply(list(s7, s8, s9), function(r) r[!isH[r] & nzchar(x[r])]))
a5_same <- all(body79 %in% S0$src[S0$kind == "kept"]); A5_DIFF <- setdiff(body79, S0$src[S0$kind == "kept"])
if (a5_same) {
  N(c("## A5. Internal reports of the confirmation analyses: U29, U29b and U29c", "", "The U29, U29b and U29c reports are reproduced verbatim in Supplementary Material S10–S12."), "A")
  emit("A", character(), integer(), character())
} else {
  N(c("## A5. Internal reports of the confirmation analyses: U29, U29b and U29c (draft v4 S7, S8 and S9)", "",
      "Reproduced from draft v4 with headings one level lower; the same text is in Supplementary Material S10–S12 of Supplementary File 1."), "A")
  for (r in list(s7, s8, s9)) { demote(r[1]); emit("A", "", NA, "new"); HIST("23 October 2026", "A"); demote(r[-1]) } }
# A6 U29d
N(c("## A6. Sensitivity of the bootstrap intervals (U29d)", "", "*Historical record, written on 24 October 2026; retained verbatim.*", "", trim_end(rl(file.path(PP, "U29d_results_exact.md")))), "A")
# A7 运行记录
N(c("## A7. Run and retry records (summary)", "", trim_end(part("U25e_S2_parts.md", "runlog"))), "A")
# ---------- 写出 ----------
S <- do.call(rbind, OUT); A <- do.call(rbind, ARC)
squash <- function(d) { keep <- !(c(FALSE, !nzchar(d$text[-1]) & !nzchar(d$text[-nrow(d)]))); d[keep, ] }   # 连续空行只留一个
S <- squash(S); A <- squash(A)
# ---------- U32 第 1 项之 4：全角括号改为半角（只改标点：「（」→「 (」、「）」→「)」） ----------
FW <- c(S = sum(grepl("[（）]", S$text)), A = sum(grepl("[（）]", A$text)))
fwfix <- function(d) { h <- grepl("[（）]", d$text); d$text[h] <- gsub("）", ")", gsub("（", " (", d$text[h], fixed = TRUE), fixed = TRUE); d$kind[h] <- "punct"; d }
S <- fwfix(S); A <- fwfix(A)
# ---------- U32 第 1 项之 3：有数字换行的 9 张宽表各拆成两张（只改排版；逐行核对拆分前后单元格相同） ----------
cells <- function(l) strsplit(sub("^[|] ", "", sub(" [|]$", "", l)), " | ", fixed = TRUE)[[1]]
SPLITS <- list(
  list(h = "| Population | Metric | IQR (unit) | OR per IQR (95% CI) | ΔAIC | C statistic (95% CI) | Lowest AIC (% of resamples) | LR test, metric added to H1 (P) | LR test, H1 added to metric (P) | Within 2 AIC units of best |",
       key = c("Population", "Metric"), a = c("IQR (unit)", "OR per IQR (95% CI)", "C statistic (95% CI)"),
       b = c("ΔAIC", "Lowest AIC (% of resamples)", "LR test, metric added to H1 (P)", "LR test, H1 added to metric (P)", "Within 2 AIC units of best"), n = 1, where = "S4.5（模块 H：效应量与区分度 / 拟合比较）"),
  list(h = "| Hypothesis | Status | Adjustment set | Would be skipped by event count | Method | Firth fallback | df | n | events | OR (95% CI) | P | Holm threshold | Compatibility ratio (95% CI) | Compatibility |",
       key = "Hypothesis", a = c("Status", "Adjustment set", "Would be skipped by event count", "Method", "Firth fallback", "df", "n", "events"),
       b = c("OR (95% CI)", "P", "Holm threshold", "Compatibility ratio (95% CI)", "Compatibility"), n = 1, where = "S10.2（C1：分析设定 / 估计与检验）"),
  list(h = "| Item | Comparison | Subset | est_R0 | est_C | est_VDB | Same direction, R0 and VitalDB | Same direction, C and VitalDB | CIs overlap, R0 and VitalDB | CIs overlap, C and VitalDB |",
       key = c("Item", "Comparison", "Subset"), a = c("est_R0", "est_C", "est_VDB"),
       b = c("Same direction, R0 and VitalDB", "Same direction, C and VitalDB", "CIs overlap, R0 and VitalDB", "CIs overlap, C and VitalDB"), n = 1, where = "S11.1 第 6 项（估计值 / 同方向与 CI 重叠）"),
  list(h = "| Group | n | Minutes <65 (reference rule) | Minutes <65 (comparison rule) | Minutes <55 (reference rule) | Lowest one-minute MAP (reference rule) | Episodes (reference rule) | Longest episode, min (reference rule) | Case duration, min | Proportion with arterial line | Uncovered minutes U (comparison rule) | O1 risk (events / n) | O2 events | O3 events | O4 events |",
       key = c("Group", "n"), a = c("Minutes <65 (reference rule)", "Minutes <65 (comparison rule)", "Minutes <55 (reference rule)", "Uncovered minutes U (comparison rule)"),
       b = c("Lowest one-minute MAP (reference rule)", "Episodes (reference rule)", "Longest episode, min (reference rule)", "Case duration, min", "Proportion with arterial line", "O1 risk (events / n)", "O2 events", "O3 events", "O4 events"), n = 6,
       where = "S12.1 模块 L 的六张四组描述表（分钟类 / MAP、发作、时长与结局计数）"))
NUMS <- function(v) unlist(regmatches(v, gregexpr("[0-9]+(?:[.,][0-9]+)*", v, perl = TRUE)))
SPLOG <- list(); SPLIT_SRC <- integer()
for (sp in SPLITS) { hi <- which(S$text == sp$h); stopifnot(length(hi) == sp$n)
  for (i in rev(hi)) { k <- i; while (k < nrow(S) && grepl("^[|]", S$text[k + 1])) k <- k + 1
    hd_ <- cells(S$text[i]); stopifnot(setequal(hd_, c(sp$key, sp$a, sp$b)), !anyDuplicated(c(sp$key, sp$a, sp$b)), grepl("^[|][ -|]+$", S$text[i + 1]))
    body <- lapply(S$text[(i + 2):k], cells); stopifnot(all(lengths(body) == length(hd_)))
    mk <- function(cols) { j <- match(cols, hd_); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("|", strrep(" --- |", length(cols))), vapply(body, function(r) paste0("| ", paste(r[j], collapse = " | "), " |"), "")) }
    ta <- mk(c(sp$key, sp$a)); tb <- mk(c(sp$key, sp$b))
    ca <- lapply(ta[-(1:2)], cells); cb <- lapply(tb[-(1:2)], cells)                                   # 核对：两张表按行合并后，按原列序与原表逐格相同
    rec <- vapply(seq_along(body), function(q) { m <- setNames(c(ca[[q]], cb[[q]][-seq_along(sp$key)]), c(sp$key, sp$a, sp$b)); identical(unname(m[hd_]), body[[q]]) && identical(ca[[q]][seq_along(sp$key)], cb[[q]][seq_along(sp$key)]) }, TRUE)
    nk <- length(sp$key); n_orig <- NUMS(unlist(lapply(body, `[`, -seq_len(nk)))); n_new <- NUMS(c(unlist(lapply(ca, `[`, -seq_len(nk))), unlist(lapply(cb, `[`, -seq_len(nk)))))
    same_ms <- identical(sort(n_orig), sort(n_new)); stopifnot(all(rec), same_ms)
    SPLOG[[length(SPLOG) + 1]] <- data.frame(where = sp$where, line = i, rows = length(body), cols = length(hd_), cols_a = length(ta[1] |> cells()), cols_b = length(tb[1] |> cells()), numbers = length(n_orig))
    SPLIT_SRC <- c(SPLIT_SRC, S$src[i:k][!is.na(S$src[i:k])])
    new <- data.frame(text = c(ta, "", tb), src = NA_integer_, kind = "split", stringsAsFactors = FALSE)
    S <- rbind(S[seq_len(i - 1), ], new, S[(k + 1):nrow(S), ]) } }
SPLOG <- do.call(rbind, SPLOG)
writeLines(S$text, file.path(MS, "supplement_v5.md"), useBytes = TRUE); writeLines(A$text, file.path(MS, "online_archive_v5.md"), useBytes = TRUE)
# ---------- 核对 ----------
TL <- do.call(rbind, TLOG); used <- sort(unique(c(S$src[!is.na(S$src)], A$src[!is.na(A$src)], SPLIT_SRC)))
SUPERSEDED <- c(1:4, hd("^## S1\\. "), s2, sec("^### S1\\.2 "), grep("^[|]", x[sec("^### S3\\.2 ")]) + sec("^### S3\\.2 ")[1] - 1, hd("^## Numbering map: draft v3a to draft v4"))
uncov <- setdiff(seq_len(n4)[nzchar(x)], c(used, SUPERSEDED))
ver <- c(all(S$text[S$kind == "kept"] == x[S$src[S$kind == "kept"]]), all(A$text[A$kind == "kept"] == x[A$src[A$kind == "kept"]]))
hs <- grep("^## S[0-9]+\\. ", S$text, value = TRUE); secs <- sub("^## (S[0-9]+)\\. .*$", "\\1", hs)
tok_v5 <- unique(unlist(regmatches(S$text, gregexpr(TOK, S$text, perl = TRUE)))); fenS <- cumsum(grepl("^```", S$text)) %% 2 == 1
rep_ <- c(sprintf("U25e 补充材料 v5 与在线档案（%s；R/U25e_supplement.R）", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("来源：manuscript/supplement_v4.md（MD5 a5814de3638f29451645494c74ca26f6，%d 行）", n4),
  sprintf("supplement_v5.md：%d 行；其中原样保留 %d 行、只改补充编号 %d 行、改写标题 %d 行、新文字 %d 行", nrow(S), sum(S$kind == "kept"), sum(S$kind == "relabelled"), sum(S$kind == "heading"), sum(S$kind == "new" & nzchar(S$text))),
  sprintf("online_archive_v5.md：%d 行；其中原样保留 %d 行、标题降级或改写 %d 行、新文字 %d 行", nrow(A), sum(A$kind == "kept"), sum(A$kind == "heading"), sum(A$kind == "new" & nzchar(A$text))),
  sprintf("节的顺序：%s（应为 S1–S12）：%s", paste(secs, collapse = " "), if (identical(secs, paste0("S", 1:12))) "是" else "否"),
  sprintf("原样保留的行与 v4 逐字相同：补充材料 %s；档案 %s", ver[1], ver[2]),
  sprintf("v4 的非空行全部有去处（补充材料、档案，或被新版取代：标题、开头说明、旧 S2 清单、旧标签表各行；旧 S1.2 原样收入档案）：未覆盖 %d 行%s", length(uncov), if (length(uncov)) paste0("：", paste(head(uncov, 20), collapse = ", ")) else ""),
  sprintf("偏离记录：%d 条（v4 S1.2 的 %d 条全部在内，且顺序相同；新增 %d 条）", length(rows), length(v4rows), length(rows) - length(v4rows)),
  "", "补充编号的改动（v4 → v5，按出现次数）：", sprintf("- %s → %s：%d 次", unique(TL[, c("old", "new")])$old, unique(TL[, c("old", "new")])$new,
    vapply(seq_len(nrow(unique(TL[, c("old", "new")]))), function(k) sum(TL$old == unique(TL[, c("old", "new")])$old[k]), 0L)),
  "", sprintf("supplement_v5.md 中出现的补充编号（代码块外，去重）：%s", paste(sort(tok_v5), collapse = " ")),
  "", "U32 第 1 项（Claude 对 U25e 待决定的决定）：",
  sprintf("- 之 3 拆表：%d 张，每张拆成两张；每张都核对过「两张表按行合并后与原表逐格相同」与「数字多重集合相同」（不符即停止）：", nrow(SPLOG)),
  sprintf("  - %s：第 %d 行起，%d 行 × %d 列 → %d 列 + %d 列（键列重复），非键列数字 %d 个", SPLOG$where, SPLOG$line, SPLOG$rows, SPLOG$cols, SPLOG$cols_a, SPLOG$cols_b, SPLOG$numbers),
  sprintf("- 之 4 全角括号改半角：补充材料 %d 行，档案 %d 行（只改标点）", FW[["S"]], FW[["A"]]),
  sprintf("- 之 6 档案 A5：v4 S7–S9 的正文行 %d 行在补充材料 S10–S12 中逐字出现（同一来源行、未改动）：%s；%s", length(body79), if (a5_same) "全部" else sprintf("有 %d 行不同", length(A5_DIFF)),
          if (a5_same) "A5 改为一句说明（指向 S10–S12）" else "A5 保留原样"),
  "- 之 7 S2.5 末尾加译文说明句；之 8 方案附录 A、B 收入 S8.10、S8.11；之 9 S4 说明段改为主要比较（1.06, 0.99–1.13, common minimal model）", paste0("  - ", APPX_LOG))
writeLines(rep_, file.path("output_safe", "U25e_supplement_check.txt"), useBytes = TRUE)
message(paste(rep_[c(4:9)], collapse = "\n"))
