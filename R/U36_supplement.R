# ============================================================
# U36 第 3 项：补充材料 v8 与在线档案 v8 → manuscript/supplement_v8.md、manuscript/online_archive_v8.md；U34 报告的新措辞版 → output_safe/U34_results_v8wording.md（原报告不改）
#   以 v7（MD5 断言）为底。先按美式拼写的词表替换（R/U36_spelling.R：不改代码、路径、字段名、引号中的原文、参考文献著录、逐字原文的节），再只按指令修改与增加：
#   补充材料：
#     第 3 行的版本、日期与拼写说明；S1 改用 R/U36_checklists.R 的输出；S2.2 的 ms-draft-v7-pre 写上提交号，加 ms-draft-v7b-pre 与本次的 ms-draft-v8-pre；
#     S7 的表后加 Table 1 的原脚注（R/U36_table1.R 的输出；原文逐字，拼写同全文）；S10.5a 的图改用 figures_v8；
#     S11.1 末尾加 Figure S11.1a（原正文图 2，图注照 v7 正文的图 2）；S11.5 的表头「Minutes needed, D = 15 − H」与 BP-02 的两种写法（指令第 3 节第 1、2 条），表 B 的注加一句；
#     S11.6 末尾加 Figure S11.6a（U35 六种实现方式）；S12.1 末尾加 Figure S12.1a（原正文图 3 的 6 个分面，图注照 v7 正文的图 3）
#   在线档案：开头清单加一条「draft v8 的改动」；A8.6 中与 BP-02 的比较改用同样的写法并加同一句；A10（许可原文）不改拼写
#   运行：Rscript --vanilla R/U36_supplement.R（先运行 R/U36_table1.R、R/U36_checklists.R、R/U36_figures.R）
# ============================================================
source("R/U36_spelling.R")
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
MS <- "manuscript"; PP <- file.path(MS, "_supp_parts")
md5 <- function(f) unname(tools::md5sum(f))
stopifnot(md5(file.path(MS, "supplement_v7.md")) == "34f9f99e2ff4deab3e14ad4f049fad8e", md5(file.path(MS, "online_archive_v7.md")) == "6a18fd7f1334e3b5df91411db0a2257b",
          md5(file.path(MS, "manuscript_v7.md")) == "909f4b77401474f6e521aad52a6279d4")
S7 <- rd(file.path(MS, "supplement_v7.md")); A7 <- rd(file.path(MS, "online_archive_v7.md")); M7 <- rd(file.path(MS, "manuscript_v7.md"))
HAN <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
one <- function(x, pred) { i <- which(pred); stopifnot(length(i) == 1); i }
ins_after <- function(x, i, new) c(x[seq_len(i)], new, x[-seq_len(i)])
git <- function(...) system2("git", c(...), stdout = TRUE)
# ---------- 0. 拼写 ----------
SPs <- us_apply(S7); S <- SPs$x; S0 <- S                                              # S0：拼写统一后的 v7（核对时用）
AH <- "## A10. Licence texts as read on 24 October 2026"; SPa <- us_apply(A7, AH); A <- SPa$x; A0 <- A
MOD <- character(); chg <- function(old, new) { i <- grep(old, S, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", old); MOD <<- c(MOD, S[i]); S[i] <<- sub(old, new, S[i], fixed = TRUE) }
chgall <- function(old, new, n) { i <- grep(old, S, fixed = TRUE); if (length(i) != n) stop("处数不符：", old, " ", length(i)); MOD <<- c(MOD, S[i]); S[i] <<- gsub(old, new, S[i], fixed = TRUE) }
usx <- function(v) us_apply(v)$x                                                     # 新加入的文字也按同一词表
# ---------- 1. 第 3 行 ----------
chg("Supplementary File 1, draft v7 (U25g, 25 October 2026).", "Supplementary File 1, draft v8 (U36, 26 October 2026).")
chg("only headings and the numbers of supplementary sections, tables and figures were changed.",
    "only headings and the numbers of supplementary sections, tables and figures were changed. In draft v8 the spelling of this file, including those tables, was changed to American English, except in code, file paths, field names, quotations, text reproduced verbatim from registered or earlier documents, and reference entries.")
# ---------- 2. S1 ----------
P1 <- rd(file.path(PP, "U36_S1_checklist.md")); P1o <- usx(rd(file.path(PP, "U25g_S1_checklist.md"))); stopifnot(length(P1) == length(P1o))
i1 <- one(S, startsWith(S, "This section gives the locations of the completed STROBE checklist")); stopifnot(identical(S[i1:(i1 + length(P1o) - 1)], P1o))
MOD <- c(MOD, setdiff(P1o, P1)); S[i1:(i1 + length(P1) - 1)] <- P1
# ---------- 3. S2.2 ----------
tg <- function(t) { z <- strsplit(git("log", "-1", "--format=%h|%cs", paste0(t, "^{commit}")), "|", fixed = TRUE)[[1]]; z }
v7 <- tg("ms-draft-v7-pre"); v7b <- tg("ms-draft-v7b-pre")
chg("| `ms-draft-v7-pre` | this draft | 2026-10-25 | Manuscript draft v7 (content to be completed by the authors not yet filled in) |",
    sprintf("| `ms-draft-v7-pre` | %s | %s | Manuscript draft v7 (content to be completed by the authors not yet filled in) |", v7[1], v7[2]))
S <- ins_after(S, one(S, startsWith(S, "| `ms-draft-v7-pre` | ")), c(
  sprintf("| `ms-draft-v7b-pre` | %s | %s | Manuscript draft v7 rebuilt from the revised text (r12) |", v7b[1], v7b[2]),
  "| `ms-draft-v8-pre` | this draft | 2026-10-26 | Manuscript draft v8 (figures and journal format revised; content to be completed by the authors not yet filled in) |"))
# ---------- 4. S7：Table 1 的原脚注 ----------
FN <- usx(rd(file.path(PP, "U36_S7_table1_footnote.md")))
i8 <- one(S, S == "## S8. Codes, procedure names, data checks and detailed procedure groups"); j <- i8 - 1; while (!nzchar(S[j])) j <- j - 1; stopifnot(startsWith(S[j], "| "))
S <- ins_after(S, j, c("", FN))
# ---------- 5. S10.5a ----------
chg("![](../manuscript/figures_v5/FigureS10_5a.png){width=6.3in}", "![](../manuscript/figures_v8/FigureS10_5a.png){width=6.3in}")
# ---------- 6. 新图 ----------
leg <- function(n) { l <- M7[startsWith(M7, sprintf("**Figure %d.** ", n))]; stopifnot(length(l) == 1); usx(sub(sprintf("^[*][*]Figure %d[.][*][*] ", n), "", l)) }
for (f in c("FigureS11_1a", "FigureS11_6a", "FigureS12_1a")) stopifnot(file.exists(file.path(MS, "figures_v8", paste0(f, ".png"))))
F111 <- c(sprintf("**Figure S11.1a.** Figure 2 of draft v7, moved here in draft v8 (legend as in draft v7). %s", leg(2)), "", "![](../manuscript/figures_v8/FigureS11_1a.png){width=6.3in}", "")
F116 <- c("**Figure S11.6a.** Classification under the six implementations of Table B (post hoc): flagged regardless of uncovered time (H > 15 minutes), indeterminate (H ≤ 15 < H + U) and not flagged regardless (H + U ≤ 15), in the 49,956 adult anesthetics in MOVER and the 3,544 VitalDB cases with an arterial channel. The two databases are shown in separate panels; their difference is not a quality comparison. Percentages below 4% are not printed (the counts are in Table B).",
          "", "![](../manuscript/figures_v8/FigureS11_6a.png){width=6.3in}", "")
F121 <- c(sprintf("**Figure S12.1a.** All six panels of Figure 3 of draft v7, moved here in draft v8; Figure 3 of draft v8 shows four of them (legend as in draft v7). %s", leg(3)), "", "![](../manuscript/figures_v8/FigureS12_1a.png){width=6.3in}", "")
S <- ins_after(S, one(S, S == "### S11.2 Post-registration checks (U29b; tag u29b-checks-r1)") - 1, F111)
i117 <- one(S, S == "### S11.7 Checklist before comparing the indicator across sites or record systems"); stopifnot(startsWith(S[i117 - 2], "*VitalDB sample restricted to cases with an arterial channel")); S <- ins_after(S, i117 - 1, F116)
S <- ins_after(S, one(S, S == "### S12.2 Diagnosis of bootstrap failures (U29c, post hoc; tags u29c-plan-r1 and u29c-diag-r1)") - 1, F121)
# ---------- 7. S11.5：U34 的表 ----------
chgall("| Minutes needed, D = 15 − H: median (IQR) |", "| Distance from the 15-minute limit, D = 15 − H: median (IQR) |", 5)
chgall("(not detected by BP-02)", "(below the >10-minute interval criterion used to approximate BP-02)", 3)
chgall("(detected by BP-02)", "(meeting the >10-minute interval criterion used to approximate BP-02)", 3)
chg("The time after the last reading is not a gap under BP-02 but counts towards U under BP-03.*", "The time after the last reading is not a gap under BP-02 but counts towards U under BP-03. BP-02 was not reconstructed in full; only its gap criterion was applied.*")
stopifnot(any(grepl("an indeterminate case would be flagged if more than D of its uncovered minutes were below 65 mmHg", S, fixed = TRUE)), !any(grepl("detected by BP-02|Minutes needed, D", S)))
# ---------- 核对（补充材料） ----------
k0 <- S0[!S0 %in% MOD]; j <- 0L; for (l in k0) { k <- which(S == l); k <- k[k > j]; stopifnot(length(k) >= 1); j <- k[1] }   # 未被指定修改的行（拼写统一后）按原顺序保留
stopifnot(!any(grepl(HAN, S)), sum(grepl("^## S[0-9]+[.] ", S)) == 12, sum(grepl("^!\\[\\]\\(../manuscript/figures_v8/", S)) == 4, !any(grepl("figures_v5", S)))
writeLines(S, file.path(MS, "supplement_v8.md"), useBytes = TRUE)
# ---------- 在线档案 ----------
MODa <- character(); chga <- function(old, new) { i <- grep(old, A, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", old); MODa <<- c(MODa, A[i]); A[i] <<- sub(old, new, A[i], fixed = TRUE) }
A <- ins_after(A, one(A, startsWith(A, "- added for draft v7: the deviation-log entries written after draft v6")),
  "- changed for draft v8: spelling changed to American English, except in code, file paths, field names, quotations, sections retained verbatim (marked \"Historical record\"), the licence texts (A10) and reference entries; and the wording of the comparison with BP-02 in A8.6 aligned with Supplementary Material S11.5.")
chga("so that BP-02 would not detect it, in 71 of 134 (53.0%) in the discovery cohort, 165 of 322 (51.2%) in the confirmation cohort and 107 of 302 (35.4%) in VitalDB.",
     "below the >10-minute interval criterion used to approximate BP-02, in 71 of 134 (53.0%) in the discovery cohort, 165 of 322 (51.2%) in the confirmation cohort and 107 of 302 (35.4%) in VitalDB. BP-02 was not reconstructed in full; only its gap criterion was applied.")
k0 <- A0[!A0 %in% MODa]; j <- 0L; for (l in k0) { k <- which(A == l); k <- k[k > j]; stopifnot(length(k) >= 1); j <- k[1] }
stopifnot(!any(grepl(HAN, A)), !any(grepl("would not detect it", A, fixed = TRUE)))
writeLines(A, file.path(MS, "online_archive_v8.md"), useBytes = TRUE)
# ---------- output_safe 的 U34 报告：新措辞版（原报告不改） ----------
R34 <- rd(file.path("output_safe", "U34_results.md"))
n1 <- sum(grepl("Minutes needed, D = 15 − H", R34, fixed = TRUE)); n2 <- sum(grepl("(not detected by BP-02)", R34, fixed = TRUE)); n3 <- sum(grepl("(detected by BP-02)", R34, fixed = TRUE))
R34 <- gsub("Minutes needed, D = 15 − H", "Distance from the 15-minute limit, D = 15 − H", R34, fixed = TRUE)
R34 <- gsub("(not detected by BP-02)", "(below the >10-minute interval criterion used to approximate BP-02)", R34, fixed = TRUE)
R34 <- gsub("(detected by BP-02)", "(meeting the >10-minute interval criterion used to approximate BP-02)", R34, fixed = TRUE)
i34 <- grep("The time after the last reading is not a gap under BP-02 but counts towards U under BP-03.", R34, fixed = TRUE); n4 <- length(i34)
if (n4 == 1) R34[i34] <- sub("counts towards U under BP-03.", "counts towards U under BP-03. BP-02 was not reconstructed in full; only its gap criterion was applied.", R34[i34], fixed = TRUE)
R34 <- c("<!-- U36（2026-10-26）：output_safe/U34_results.md 的措辞修订版（指令第 3 节第 1、2 条）；数字与原报告相同，原报告不改（tag u34-r1） -->", "", R34)
writeLines(R34, file.path("output_safe", "U34_results_v8wording.md"), useBytes = TRUE)
# ---------- 报告 ----------
rep_tab <- function(r) sprintf("%s %d（逐字或引号等处未改 %d）", names(r$done), r$done, r$kept)
writeLines(c("# U36：美式拼写替换的计数（R/U36_supplement.R 自动生成）", "",
  "词表：指令第 0 节第 6 条（同正文）。同一词的其他词形按同一规则改，计入该词。不改：代码块、反引号中的代码与路径、图片行、引号中的原文、含 doi 的著录括号、网址，",
  "以及标明「Historical record … retained verbatim」的节、「Reproduced from Appendix … of the registered protocol」的节、在线档案 A10（许可原文）。", "",
  sprintf("## 补充材料（supplement_v7.md → v8；逐字原文的节共 %d 行）", SPs$zone_lines), "", paste0("- ", rep_tab(SPs)), "",
  sprintf("## 在线档案（online_archive_v7.md → v8；逐字原文的节共 %d 行）", SPa$zone_lines), "", paste0("- ", rep_tab(SPa)), "",
  "## 词表之外的英式拼写（未改，供作者决定）", "",
  sprintf("- 补充材料：%s", paste(sprintf("%s %d", names(table(sub("^[0-9]+: ", "", SPs$other))), table(sub("^[0-9]+: ", "", SPs$other))), collapse = "；")),
  sprintf("- 在线档案（逐字原文的节之外）：%s", paste(sprintf("%s %d", names(table(sub("^[0-9]+: ", "", SPa$other))), table(sub("^[0-9]+: ", "", SPa$other))), collapse = "；")), "",
  sprintf("## U34 报告的措辞版：output_safe/U34_results_v8wording.md（表头 %d 处；「not detected by BP-02」%d 处；「detected by BP-02」%d 处；表注一句 %d 处）", n1, n2, n3, n4)),
  file.path("output_safe", "U36_spelling_counts.md"), useBytes = TRUE)
cat(sprintf("supplement_v8.md %d lines (v7 %d; lines modified after spelling %d; spelling changes %d); online_archive_v8.md %d lines (v7 %d; spelling changes %d)\n",
            length(S), length(S7), length(unique(MOD)), sum(SPs$done), length(A), length(A7), sum(SPa$done)))
