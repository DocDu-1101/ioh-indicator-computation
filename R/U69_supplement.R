# ============================================================
# U69（R26 指令第 4 步，与补充 01 第 3、4、5、7 节）：补充材料 v16 → manuscript/supplement_v17.md；记录 → output_safe/U69_supplement.md、manuscript/_v17_build/U69_supp_record.rds
#   由 R/U66_supplement.R 改写（U66 不改）。底稿 supplement_v16.md（与 tag ms-draft-v16-pre 相同，断言）。改动的原文、新文都从两份指令文件的代码块中照抄（按节与位置取出，去掉代码块本身的缩进），每处原文断言恰好一次：
#   R26 S1 版本行与 S1 说明句；S2 导读加 S11.10 一行（页码目标 "S11.10 Cases excluded"）；S3 S2.2：v16 一行填 8944f79、说明 "Draft v16"，按时间加 u67-plan-r1、u67-r1、
#     （补充 01 第 5 节）u68-plan-r1、u68-program-r1、u68-r1 三行、ms-draft-v17-pre（this draft），提交号与日期读自仓库，不符即停；本稿一句改为 ms-draft-v17-pre
#   R26 S4 与补充 01 第 5 节：S2.7 中 U65 一条之后加 U67、U68 两条
#   R26 S5：S7 中 O4 的定义（先核对 R/U28_lib_c1.R 第 47–49 行，在本脚本中断言代码原文）；补充 01 第 3 节：S7「Adequate blood-pressure data」一行（R_exposure_engine.R 的行号填 35，先断言代码原文）
#   R26 S6：S11.10 = _supp_parts/U67_results_exact.md（MD5 断言）做 E1–E4 之后，插在 S11.9 之后、"## S12." 之前；E1 断言 R/U67_run.R 先判时间窗无定义；
#     E2 的人数读自 U67 的汇总输出（derived_local/U67/run1/U67_<队列>_A.csv 的 describe 行，只读计数），与 Claude 预计的人数不符即停；E3、E4 的数按表中的计数核对
#   补充 01 第 4 节：S2.8 的标题、首句与末尾的新段；第 7 节：S11.7 Box S1 四处（17.0%、16.8%、21.0% 与表 S11.9d 核对；172、57、1.5、0.6 与 S11.10、E3 核对）
#   核对：R26 第 S7 节的 24 个字符串都在；按记录的改动逆向还原，与 v16 逐行相同
#   运行：Rscript --vanilla R/U69_supplement.R [--pages]
# ============================================================
suppressPackageStartupMessages(library(data.table))
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; V4 <- file.path(MS, "v4_input"); OB <- file.path(MS, "_v17_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
FU <- file.path(MS, "_supp_parts", "U67_results_exact.md"); FR <- file.path(V4, "R26_补充材料与图的改动_20261107.md"); FS1 <- file.path(V4, "R26_补充_01_20261107.md")
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v16-pre", "--", "manuscript/supplement_v16.md")) == 0, md5(file.path(MS, "supplement_v16.md")) == "9e874de8e3842a0e1f576dc5ea65a1af",
  file.exists(file.path(MS, "manuscript_v17.md")), md5(FU) == "33d3cff5f6730711376f4b94eec07b66", md5(FR) == "948dbeefa53a895e760f3a3a54113b3b", md5(FS1) == "28aa010e2d2cc043b854006183d51558")
C <- rd(file.path(MS, "supplement_v16.md")); C16 <- C; R26 <- rd(FR); S01 <- rd(FS1)
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
trimb <- function(x) { while (length(x) && !nzchar(x[1])) x <- x[-1]; while (length(x) && !nzchar(x[length(x)])) x <- x[-length(x)]; x }
OPS <- list()
rep1 <- function(x, a, b, item) { if (nocc(x, a) != 1) stop("原文不是恰好一次：", item, "：", substr(a, 1, 120)); i <- grep(a, x, fixed = TRUE)
  LOG[nrow(LOG) + 1, ] <<- list(item, a, b); OPS[[length(OPS) + 1]] <<- list(op = "rep", old = a, new = b); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
ins <- function(x, after, lines, item, old = "—") { LOG[nrow(LOG) + 1, ] <<- list(item, old, paste(lines, collapse = " ／ ")); OPS[[length(OPS) + 1]] <<- list(op = "ins", at = after + 1L, n = length(lines)); append(x, lines, after = after) }
# 代码块：在 [a, b] 行之间按出现的顺序取出，去掉开头的代码块围栏所在的缩进
blocks <- function(L, a, b) { f <- which(grepl("^ *```", L) & seq_along(L) >= a & seq_along(L) <= b); stopifnot(length(f) %% 2 == 0)
  lapply(seq(1, length(f), 2), function(j) { ind <- nchar(sub("```.*$", "", L[f[j]])); z <- L[(f[j] + 1):(f[j + 1] - 1)]
    stopifnot(all(!nzchar(z) | startsWith(z, strrep(" ", ind)))); ifelse(nzchar(z), substring(z, ind + 1), z) }) }
sec <- function(L, h) { a <- one(startsWith(L, h)); nx <- which(grepl("^##+ ", L) & seq_along(L) > a & nchar(sub(" .*$", "", L)) <= nchar(sub(" .*$", "", L[a])))[1]; c(a, if (is.na(nx)) length(L) else nx - 1) }
git1 <- function(...) system2("git", c(...), stdout = TRUE)
cd <- function(tag) c(git1("rev-parse", "--short", paste0(tag, "^{commit}")), git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", paste0(tag, "^{commit}")))
TODAY <- Sys.Date(); DLONG <- sprintf("%d %s %s", as.integer(format(TODAY, "%d")), month.name[as.integer(format(TODAY, "%m"))], format(TODAY, "%Y"))
# ---------- R26 S1：版本行与 S1 说明句 ----------
C <- rep1(C, "Supplementary File 1, draft v16 (U66, 7 November 2026).", sprintf("Supplementary File 1, draft v17 (U69, %s).", DLONG), "第 3 行（版本名；生成日期）")
C <- rep1(C, "Locations refer to sections of draft v16 and to sections of this file", "Locations refer to sections of draft v17 and to sections of this file", "S1（说明句）")
# ---------- R26 S3 与补充 01 第 5 节：S2.2 ----------
C <- rep1(C, "this draft is `ms-draft-v16-pre`.", "this draft is `ms-draft-v17-pre`.", "S2.2（本稿一句）")
TG <- c("ms-draft-v16-pre", "u67-plan-r1", "u67-r1", "u68-plan-r1", "u68-program-r1", "u68-r1"); CD <- lapply(setNames(TG, TG), cd)
EXPC <- c(`ms-draft-v16-pre` = "8944f79", `u67-plan-r1` = "642569e", `u67-r1` = "625a6b5", `u68-plan-r1` = "96d3b65", `u68-program-r1` = "e4ee5b8", `u68-r1` = "ca1ed1b")
stopifnot(identical(vapply(CD, `[`, "", 1), EXPC), all(vapply(CD, `[`, "", 2) == "2026-11-07"), !is.unsorted(vapply(CD, `[`, "", 2)), format(TODAY, "%Y-%m-%d") >= "2026-11-07")
s5 <- sec(S01, "## 5. "); B5 <- blocks(S01, s5[1], s5[2]); stopifnot(length(B5) == 2, length(B5[[1]]) == 3)
U68ROWS <- B5[[1]]; U68S27 <- B5[[2]]; stopifnot(length(U68S27) == 1)
for (t in c("u68-plan-r1", "u68-program-r1", "u68-r1")) { r <- U68ROWS[startsWith(U68ROWS, sprintf("| `%s` | ", t))]; stopifnot(length(r) == 1, startsWith(r, sprintf("| `%s` | %s | %s | ", t, CD[[t]][1], CD[[t]][2]))) }   # 补充 01 的提交号与日期与仓库相同
k16 <- one(C == "| `ms-draft-v16-pre` | this draft | 2026-11-07 | Draft v16 (this draft) |"); old16 <- C[k16]; stopifnot(!startsWith(C[k16 + 1], "|"))
ROWS <- c(sprintf("| `ms-draft-v16-pre` | %s | %s | Draft v16 |", CD[["ms-draft-v16-pre"]][1], CD[["ms-draft-v16-pre"]][2]),
          sprintf("| `u67-plan-r1` | %s | %s | Cases excluded for inadequate blood-pressure data (post hoc, descriptive): plan committed before running (protocol/U67_plan.md) |", CD[["u67-plan-r1"]][1], CD[["u67-plan-r1"]][2]),
          sprintf("| `u67-r1` | %s | %s | Cases excluded for inadequate blood-pressure data (post hoc, descriptive): two independent runs, byte-identical |", CD[["u67-r1"]][1], CD[["u67-r1"]][2]),
          U68ROWS, sprintf("| `ms-draft-v17-pre` | this draft | %s | Draft v17 (this draft) |", format(TODAY, "%Y-%m-%d")))
C <- c(C[seq_len(k16 - 1)], ROWS, C[(k16 + 1):length(C)])
LOG[nrow(LOG) + 1, ] <- list("S2.2（表末）", old16, paste(ROWS, collapse = " ／ ")); OPS[[length(OPS) + 1]] <- list(op = "rows", at = k16, n = length(ROWS), old = old16)
# ---------- R26 S4 与补充 01 第 5 节：S2.7 ----------
s4 <- sec(R26, "## S4. "); B4 <- blocks(R26, s4[1], s4[2]); stopifnot(length(B4) == 1, length(B4[[1]]) == 1); U67S27 <- B4[[1]]
a27 <- one(startsWith(C, "### S2.7 ")); b27 <- one(startsWith(C, "### S2.8 ")); ku <- one(startsWith(C, "- U65 (post hoc and descriptive, plan committed before running;"))
stopifnot(ku > a27, ku < b27, C[ku + 1] == "", ku + 2 == b27)
C <- ins(C, ku, c(U67S27, U68S27), "S2.7（U65 一条之后加 U67、U68 两条）")
# ---------- 补充 01 第 4 节：S2.8 ----------
s4b <- sec(S01, "## 4. "); B48 <- blocks(S01, s4b[1], s4b[2]); stopifnot(length(B48) == 5, length(B48[[1]]) == 1, length(B48[[3]]) == 1)
C <- rep1(C, B48[[1]], B48[[2]], "S2.8（标题）"); C <- rep1(C, B48[[3]], B48[[4]], "S2.8（首句）")
P28 <- trimb(B48[[5]]); stopifnot(startsWith(P28[1], "**Test cases with expected values derived from the written rules (7 November 2026; method check, synthetic data only).**"), sum(nzchar(P28)) == 3)
k28 <- one(grepl("Methods and results are in Supplementary Material S11.8.", C, fixed = TRUE)); stopifnot(endsWith(C[k28], "Methods and results are in Supplementary Material S11.8."), C[k28 + 1] == "", startsWith(C[k28 + 2], "## S3. "),
  k28 > one(startsWith(C, "### S2.8 ")))
C <- ins(C, k28, c("", P28), "S2.8（末尾加一段：测例）")
# ---------- R26 S5：S7 中 O4（先核对代码） ----------
LC <- rd("R/U28_lib_c1.R")
stopifnot(identical(trimws(LC[47:49]), c("O2 <- fifelse(Q$death == 1 | is.na(Q$dispo), NA_integer_, as.integer(Q$dispo == \"nonhome\"))",
                                           "O3 <- fifelse(is.na(Q$stay_h), NA_integer_, as.integer(Q$reop))",
                                           "O4 <- fifelse(Q$death == 1 | O3 %in% 1L | O2 %in% 1L, 1L, fifelse(Q$death == 0 & O3 %in% 0L & O2 %in% 0L, 0L, NA_integer_))")),
  system2("git", c("diff", "--quiet", "v3-prereal-freeze-r2", "--", "R/U28_lib_c1.R")) == 0)
s5r <- sec(R26, "## S5. "); B5r <- blocks(R26, s5r[1], s5r[2]); stopifnot(length(B5r) == 2)
C <- rep1(C, B5r[[1]], B5r[[2]], "S7（O4 的定义）")
# ---------- 补充 01 第 3 节：S7「Adequate blood-pressure data」（先核对代码） ----------
LE <- rd("R_exposure_engine.R"); LX <- rd("R/UC0b3_exposure.R")
stopifnot(trimws(LE[17]) == "b <- bp[!is.na(map) & !is.na(t) & map >= rng[1] & map <= rng[2]]", trimws(LE[19]) == "b <- b[t >= win_start & t <= win_end]",
  trimws(LE[21]) == "b[, n_art := sum(source == \"有创动脉\"), by = LOG_ID]", trimws(LE[22]) == "b <- b[(n_art >= art_min & source == \"有创动脉\") | (n_art < art_min & source == \"无创袖带\")]",
  trimws(LE[27]) == "b[, keep := is_map == max(is_map), by = .(LOG_ID, t)]", trimws(LE[28]) == "b <- b[keep == TRUE, .(map = median(map), source = source[1]), by = .(LOG_ID, t, win_start, win_end)]",
  trimws(LE[35]) == "b[, .(n_readings = .N,", trimws(LX[58]) == "d <- merge(d, e, by = \"LOG_ID\", all.x = TRUE)",
  startsWith(LX[59], "d[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]"),
  system2("git", c("diff", "--quiet", "c0b-exposure-r3", "--", "R_exposure_engine.R", "R/UC0b3_exposure.R")) == 0)
s3 <- sec(S01, "## 3. "); B3 <- blocks(S01, s3[1], s3[2]); stopifnot(length(B3) == 2, nocc(B3[[2]], "`R_exposure_engine.R:<行号>`") == 1)
NEW7 <- sub("`R_exposure_engine.R:<行号>`", "`R_exposure_engine.R:35`", B3[[2]], fixed = TRUE)
C <- rep1(C, B3[[1]], NEW7, "S7（Adequate blood-pressure data 一行；R_exposure_engine.R:35）")
# ---------- 补充 01 第 7 节：S11.7 Box S1（先核对数字） ----------
s7 <- sec(S01, "## 7. "); B7 <- blocks(S01, s7[1], s7[2]); stopifnot(length(B7) == 5, length(B7[[5]]) == 2)
k9d <- one(startsWith(C, "**Table S11.9d.** ")); r90 <- which(startsWith(C, "|  | [0.90, 1.00] | ") & seq_along(C) > k9d)[1:3]
ind90 <- vapply(r90, function(i) trimws(strsplit(C[i], "|", fixed = TRUE)[[1]][6]), "")
stopifnot(identical(ind90, c("254/1,491 (17.0%)", "108/644 (16.8%)", "179/853 (21.0%)")), sprintf("%.1f", 100 * c(254 / 1491, 108 / 644, 179 / 853)) == c("17.0", "16.8", "21.0"))
stopifnot(grepl("17.0%, 16.8% and 21.0% of cases with ≥90% coverage", B7[[5]][1], fixed = TRUE), sprintf("%.1f", 100 * 48 / 65) == "73.8", grepl("48 (73.8%)", B7[[2]], fixed = TRUE))
C <- rep1(C, B7[[1]], B7[[2]], "S11.7 Box S1（补上百分比）"); C <- rep1(C, B7[[3]], B7[[4]], "S11.7 Box S1（与 S11.6 的表一致）")
kb1 <- one(startsWith(C, "| In an indeterminate case, all uncovered time follows the last reading |")); stopifnot(startsWith(C[kb1 + 1], "| Flagged proportions differ between databases or sites |"))
C <- ins(C, kb1, B7[[5]], "S11.7 Box S1（新加两行）")
# ---------- R26 S6：S11.10（U67 精确数版 + E1–E4） ----------
s6 <- sec(R26, "## S6. "); B6 <- blocks(R26, s6[1], s6[2]); stopifnot(length(B6) == 4, length(B6[[1]]) == 4, length(B6[[2]]) == 4, length(B6[[3]]) == 1, length(B6[[4]]) == 1)
U <- rd(FU); EL <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
# E1：先核对程序的归类顺序（R/U67_run.R 先判时间窗无定义）
L67 <- rd("R/U67_run.R"); k115 <- one(grepl("X[, reason := fcase(is.na(case_min), \"window_undefined\", is.na(n_readings) | n_readings == 0, \"no_valid_reading\", n_readings < 10, \"readings_1_9\", coverage < 0.5, \"coverage_lt_0.50\"", L67, fixed = TRUE))
stopifnot(system2("git", c("diff", "--quiet", "u67-r1", "--", "R/U67_run.R")) == 0)
e1 <- which(U == B6[[1]][1]); stopifnot(length(e1) == 1, identical(U[e1:(e1 + 3)], B6[[1]]), identical(B6[[2]][2:4], B6[[1]][1:3]),
  identical(sub("Engine window undefined (no usable operating-room or anesthesia times), n (%)", "Engine window undefined, n (%)", B6[[2]][1], fixed = TRUE), B6[[1]][4]))   # 新行序：时间窗无定义一行移到最前，标签加注，计数不变
U[e1:(e1 + 3)] <- B6[[2]]; EL[nrow(EL) + 1, ] <- list("E1（表 S11.10b 的行序；R/U67_run.R 第 115 行先判时间窗无定义）", paste(B6[[1]], collapse = " ／ "), paste(B6[[2]], collapse = " ／ "))
# E2：三行补写非缺失人数（读自 U67 的汇总输出，只读计数）
R67 <- file.path("derived_local", "U67", "run1"); POP <- c("C", "R0", "VDB")
NNM <- sapply(POP, function(p) { a <- fread(file.path(R67, sprintf("U67_%s_A.csv", p)), encoding = "UTF-8"); vapply(c("window_min", "valid_readings", "coverage"), function(it) { v <- a[kind == "describe" & item == it]$n; stopifnot(length(v) == 1); as.integer(v) }, 0L) })
EXP2 <- matrix(c(188L, 188L, 63L, 43L, 43L, 8L, 9L, 9L, 9L), 3, 3, dimnames = list(c("window_min", "valid_readings", "coverage"), POP))
ok_e2 <- identical(unname(NNM), unname(EXP2))
if (!ok_e2) stop("E2 的人数与 Claude 的预计不符：", paste(NNM, collapse = ","))
E2R <- c(window_min = "| Window length, min, median (IQR) |", valid_readings = "| Valid readings in the window, n, median (IQR) |", coverage = "| Coverage, %, median (IQR) |")
for (it in names(E2R)) { k <- one(startsWith(U, E2R[[it]])); cc <- strsplit(U[k], " | ", fixed = TRUE)[[1]]; stopifnot(length(cc) == 4, endsWith(cc[4], " |"))
  cc[4] <- sub(" \\|$", "", cc[4]); old <- U[k]; cc[2:4] <- sprintf("%s; n = %s", cc[2:4], format(NNM[it, ], big.mark = ","))
  U[k] <- paste0(paste(cc, collapse = " | "), " |"); EL[nrow(EL) + 1, ] <- list(sprintf("E2（%s；非缺失人数）", it), old, U[k]) }
# E3：表 S11.10c–h 的分母说明（核对计数）
k10c <- one(startsWith(U, "**Table S11.10c.** ")); stopifnot(startsWith(U[k10c + 2], "| Cohort | Cases | n | "), startsWith(U[k10c + 3], "|---"), U[k10c + 13] == "")
rows10c <- U[(k10c + 4):(k10c + 12)]; cell <- function(r, j) trimws(strsplit(r, "|", fixed = TRUE)[[1]][j + 1])
num0 <- function(s) as.numeric(gsub(",", "", sub(" .*$", "", s)))
tot <- rows10c[c(3, 6, 9)]; adq <- rows10c[c(1, 4, 7)]; exc <- rows10c[c(2, 5, 8)]
stopifnot(cell(tot[1], 2) == "Total", cell(adq[1], 2) == "Adequate data", cell(exc[1], 2) == "Excluded")
ind_t <- num0(vapply(tot, cell, "", 5)); nc_t <- num0(vapply(tot, cell, "", 7)); n_t <- num0(vapply(tot, cell, "", 3)); ind_a <- num0(vapply(adq, cell, "", 5)); n_a <- num0(vapply(adq, cell, "", 3)); ind_e <- num0(vapply(exc, cell, "", 5))
stopifnot(ind_t == c(376, 143, 305), ind_a + ind_e == ind_t, n_t - nc_t == c(1838, 766, 1372), n_t == c(2010, 823, 1372), nc_t == c(172, 57, 0), n_a == c(1776, 758, 1363))
pc <- 100 * ind_t / (n_t - nc_t); pa <- 100 * ind_a / n_a
stopifnot(sprintf("%.1f", pc) == c("20.5", "18.7", "22.2"), sprintf("%.1f", pa[1:2]) == c("18.9", "18.1"), sprintf("%.1f", pc[1:2] - pa[1:2]) == c("1.5", "0.6"))
P3 <- B6[[3]]; stopifnot(grepl("376 of 1,838 (20.5%)", P3, fixed = TRUE), grepl("143 of 766 (18.7%)", P3, fixed = TRUE), grepl("1.5 and 0.6 percentage points", P3, fixed = TRUE), grepl("305 of 1,372 (22.2%)", P3, fixed = TRUE))
kn <- one(startsWith(U, "*Not computable is not a classification result.")); stopifnot(U[kn - 1] == "")
U <- append(U, c(P3, ""), after = kn - 1L); EL[nrow(EL) + 1, ] <- list("E3（S11.10c–h 的分母说明，加在 *Not computable… 一段之前）", "—", P3)
# E4：表 S11.10a 的表注（核对计数）
ka <- one(startsWith(U, "*Cases are operations (MOVER) or recordings (VitalDB);")); stopifnot(nocc(U[ka], "had been excluded before this step.*") == 1, endsWith(U[ka], "had been excluded before this step.*"))
v10a <- function(lbl) { k <- one(startsWith(U, lbl)); trimws(strsplit(U[k], "|", fixed = TRUE)[[1]][3:5]) }
pb <- v10a("| Cases before this step, n (patients) |"); pa2 <- v10a("| Adequate blood-pressure data, n (patients) |"); pe <- num0(v10a("| Patients with an excluded case, n |")); po <- num0(v10a("|   of whom with another case with adequate data, n |"))
patn <- function(s) as.numeric(gsub(",", "", sub("^.*\\(([0-9,]+)\\)$", "\\1", s)))
exc_p <- pe - po; stopifnot(exc_p == c(191, 45, 9), exc_p == patn(pb) - patn(pa2), sprintf("%.1f", 100 * exc_p / patn(pb)) == c("9.9", "5.8", "0.7"))
E4 <- B6[[4]]; stopifnot(startsWith(E4, " A patient counts as excluded"), grepl("191 of 1,923 patients (9.9%)", E4, fixed = TRUE), grepl("45 of 780 (5.8%)", E4, fixed = TRUE), grepl("9 of 1,372 (0.7%)", E4, fixed = TRUE))
oldA <- U[ka]; U[ka] <- sub("had been excluded before this step.*", paste0("had been excluded before this step.", E4, "*"), U[ka], fixed = TRUE); EL[nrow(EL) + 1, ] <- list("E4（表 S11.10a 的表注末尾加一句）", oldA, U[ka])
U <- trimb(U); stopifnot(U[1] == "### S11.10 Cases excluded for inadequate blood-pressure data (post hoc)")
k12 <- one(C == "## S12. Reclassification and outcome: full results"); stopifnot(C[k12 - 1] == "", startsWith(C[max(which(startsWith(C[seq_len(k12)], "### ")))], "### S11.9 "))
C <- c(C[seq_len(k12 - 1)], U, "", C[k12:length(C)]); OPS[[length(OPS) + 1]] <- list(op = "ins", at = k12, n = length(U) + 1L)
LOG[nrow(LOG) + 1, ] <- list("S11.10（插在 S11.9 之后、## S12. 之前）", "—", sprintf("U67_results_exact.md 做 E1–E4 之后全文（%d 行）", length(U)))
# ---------- R26 S2：导读（同 U66 的模板与增改，再加 S11.10 一行） ----------
PP <- file.path(MS, "_supp_parts"); GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table E, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table E. Intervals}; {p:Figure S11.6a.} |")
kg <- one(startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- c(GD[seq_len(kg)], "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |", GD[-seq_len(kg)])
k5 <- one(startsWith(GD, "| Distance from the 15-minute limit, and intervals between readings | "))
GD <- append(GD, "| Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc) | S11.9 (Tables S11.9a–S11.9j) | {p:S11.9 Indeterminate classifications} |", after = k5)
g1("| Reclassification and outcome risk | S12.1 (Figure S12.1a) | {p:S12.1 Module L results}; {p:Figure S12.1a.} |",
   "| Reclassification and outcome risk | S12.0 (Tables S12.0a–S12.0c, summary across cohorts); S12.1; main text Fig. 3 | {p:S12.0 Summary across the three cohorts}; {p:S12.1 Module L results} |")
tg16 <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); stopifnot(identical(tg16, rd(file.path(MS, "_v16_build", "U66_guide_targets.txt"))))   # 到这里与 v16 的导读模板相同
q0 <- one(C == "## Guide to the Supplementary Material"); q1 <- one(grepl("^## S1[.] ", C))
G0 <- GD; for (t in tg16) G0 <- gsub(paste0("{p:", t, "}"), "p. 000", G0, fixed = TRUE)
stopifnot(identical(gsub("p[.] [0-9]+", "p. 000", C[q0:(q1 - 2)]), G0), C[q1 - 1] == "")          # v16 的导读只差页码
s2 <- sec(R26, "## S2. "); B2 <- blocks(R26, s2[1], s2[2]); stopifnot(length(B2) == 1, length(B2[[1]]) == 1, endsWith(B2[[1]], "| p. … |"))
NEWG <- sub("| p. … |", "| {p:S11.10 Cases excluded} |", B2[[1]], fixed = TRUE)
k9 <- one(startsWith(GD, "| Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc) | S11.9 "))
GD <- append(GD, NEWG, after = k9)
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U69_guide_targets.txt"), useBytes = TRUE)
stopifnot(identical(tg, append(tg16, "S11.10 Cases excluded", after = which(tg16 == "S11.9 Indeterminate classifications"))))
PF <- if (PAGES) file.path("output_safe", "U69_docx_pages.txt") else file.path("output_safe", "U66_docx_pages.txt")   # 第 1 遍从 v16 最后量得的页码起
P <- read.delim(PF, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); pg <- setNames(P$p, P$t)
if (!PAGES) for (t in setdiff(tg, names(pg))) pg[[t]] <- pg[["S12.0 Summary across the three cohorts"]]   # 新目标第 1 遍先用 S12.0 的页码（之后按 Word 量得的重填）
for (t in tg) { stopifnot(grepl("^[0-9]+$", pg[[t]])); GD <- gsub(paste0("{p:", t, "}"), paste0("p. ", pg[[t]]), GD, fixed = TRUE) }
writeLines(sprintf("%s\t%s", tg, unname(pg[tg])), file.path(OB, "U69_docx_pages_used.txt"), useBytes = TRUE)
gold <- C[q0:(q1 - 2)]; C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
gk <- which(startsWith(GD, "| Cases excluded for inadequate blood-pressure data (post hoc) | S11.10 "))
LOG[nrow(LOG) + 1, ] <- list("导读（S11.9 一行之后加 S11.10 一行）", "—", GD[gk])
G16 <- GD[-gk]; for (i in which(G16 != gold)) LOG[nrow(LOG) + 1, ] <- list("导读页码", gold[i], G16[i])
# ---------- 核对：R26 第 S7 节的 24 个字符串；逆向还原与 v16 逐行相同 ----------
s7r <- sec(R26, "## S7. "); B7r <- blocks(R26, s7r[1], s7r[2]); S7S <- B7r[[1]]; stopifnot(length(S7S) == 24)
n7_16 <- vapply(S7S, function(s) nocc(C16, s) > 0, TRUE); n7_17 <- vapply(S7S, function(s) nocc(C, s) > 0, TRUE)
if (!all(n7_17)) stop("R26 第 S7 节的字符串不在 v17 中：", paste(S7S[!n7_17], collapse = "；"))
stopifnot(length(gold) + 1L == length(GD), !any(grepl(HANX, C)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, !any(grepl("draft v16 \\(U66|draft v16 and to sections", C)),
  sum(C == "### S11.10 Cases excluded for inadequate blood-pressure data (post hoc)") == 1, !any(grepl("3.1 to 8.7", C, fixed = TRUE)), !any(grepl("<行号>", C, fixed = TRUE)))
Z <- C; q0z <- one(Z == "## Guide to the Supplementary Material"); Z <- c(Z[seq_len(q0z - 1)], gold, Z[(q0z + length(GD)):length(Z)])
for (o in rev(OPS)) { if (o$op == "ins") Z <- Z[-(o$at:(o$at + o$n - 1L))]; if (o$op == "rows") Z <- c(Z[seq_len(o$at - 1)], o$old, Z[(o$at + o$n):length(Z)])
  if (o$op == "rep") { stopifnot(nocc(Z, o$new) == 1); i <- grep(o$new, Z, fixed = TRUE); Z[i] <- sub(o$new, o$old, Z[i], fixed = TRUE) } }
stopifnot(identical(Z, C16))
writeLines(C, file.path(MS, "supplement_v17.md"), useBytes = TRUE)
stopifnot(identical(rd(file.path(MS, "supplement_v17.md")), C))
saveRDS(list(LOG = LOG, EL = EL, ROWS = ROWS, GD = GD, U = U, tg = tg, NNM = NNM, S7S = S7S, U67S27 = U67S27, U68S27 = U68S27, P28 = P28, NEW7 = NEW7, B7 = B7, B6 = B6, B5r = B5r, B48 = B48, DLONG = DLONG,
  code = list(c1 = LC[47:49], eng = LE[c(17, 19, 21, 22, 27, 28, 35)], c0b3 = LX[58:59], u67 = L67[k115], u67_line = k115)), file.path(OB, "U69_supp_record.rds"))   # 供 R/U69_v8h_check.R 与 99_verify
esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U69：补充材料 v16 → v17（R/U69_supplement.R 自动生成）", "", sprintf("生成：%s；导读页码取自 `%s`%s", format(Sys.time(), "%Y-%m-%d %H:%M"), PF, if (PAGES) "" else "（新目标 S11.10 先用 S12.0 的页码）"), "",
  sprintf("- supplement_v17.md %d 行（MD5 %s）；v16 %d 行", length(C), md5(file.path(MS, "supplement_v17.md")), length(C16)),
  sprintf("- S11.10 来源：U67_results_exact.md（MD5 %s），做 E1–E4 之后插入（%d 行）", md5(FU), length(U)),
  sprintf("- E2 的非缺失人数（读自 derived_local/U67/run1/U67_<队列>_A.csv 的 describe 行）：时间窗长度 %s；有效读数个数 %s；覆盖率 %s（与 Claude 预计的相同）", paste(NNM["window_min", ], collapse = " / "), paste(NNM["valid_readings", ], collapse = " / "), paste(NNM["coverage", ], collapse = " / ")),
  sprintf("- E3 的核对：总计行中可计算者的无法判定比例 %s；与合格行之差 %s 个百分点", paste(sprintf("%.2f", pc), collapse = " / "), paste(sprintf("%.2f", pc[1:2] - pa[1:2]), collapse = " / ")),
  sprintf("- E4 的核对：被排除的患者 %s（= 有被排除手术的患者 − 另有合格手术者 = 之前 − 合格）", paste(exc_p, collapse = " / ")),
  sprintf("- 代码核对：R/U28_lib_c1.R 第 47–49 行（O2、O3、O4）与 S7 新文一致；R_exposure_engine.R 第 17、19、21–22、27–28、35 行与 R/UC0b3_exposure.R 第 58–59 行与 S7「Adequate blood-pressure data」新文一致；R/U67_run.R 第 %d 行先判时间窗无定义", k115),
  sprintf("- R26 第 S7 节的 24 个字符串：v16 中都在：%s；v17 中都在：%s", if (all(n7_16)) "是" else "**否**", if (all(n7_17)) "是" else "**否**"),
  "- 写出后读回，与内存中的内容逐行相同；按记录的改动逆向还原，与 v16 逐行相同", "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, esc(LOG$old), esc(LOG$new)), "", "## S11.10 的 E1–E4", "", "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", EL$item, esc(EL$old), esc(EL$new)), "",
  "S2.2 表末的行：", "", ROWS), file.path("output_safe", "U69_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v17.md %d lines; edits %d; S11.10 %d lines; pages from %s\n", length(C), nrow(LOG), length(U), PF))
