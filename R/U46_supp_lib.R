# ============================================================
# U46（R18 组装，指令第 4 节）：R/U46_supplement.R 的共用部分——读入与 MD5 断言、辅助函数、英文文本 T1–T5 与方括号的填写值
#   只读精确数版与 output_safe 的汇总报告，不读任何数据
# ============================================================
suppressMessages(library(data.table))
source("R/U46_u44_en.R")
trimws <- function(x) gsub("^[ \t\r\n]+|[ \t\r\n]+$", "", x)    # 本机 R 在大量调用 base::trimws 时两次在 match.arg 中报「locked binding 'choices'」；这里只用两端去空白，结果相同
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
md5 <- function(f) unname(tools::md5sum(f))
rhu <- function(v, d) sign(v) * floor(abs(v) * 10^d + 0.5 + 1e-9) / 10^d
f1 <- function(v) sprintf("%.1f", rhu(v, 1))
MS <- "manuscript"; PP <- file.path(MS, "_supp_parts"); V4 <- file.path(MS, "v4_input"); OB <- file.path(MS, "_v9_build"); dir.create(OB, showWarnings = FALSE)
U41B <- "output_safe/U42/J10/output_safe/U41_runs/B_run1/U41b_U35_cluster_bootstrap_d3fix.md"
IN <- c("manuscript/supplement_v8c.md" = "d85e3c55ab5433a339fb4d1eebda7bb7", "manuscript/online_archive_v8c.md" = "9cb70d6c5785c50e1658df0cd6ffdbee",
  "manuscript/v4_input/R18_英文文本_20261101.md" = "c9eee95bfbbab33ed9b3dd164fdca6a3", "manuscript/v4_input/BoxS1_v3_待并入最终组装.md" = "d6593a484c27e2d2fafc240c99ef4134",
  "manuscript/_supp_parts/U44_results_exact.md" = "ab9e925ba0c6c7d1214b92af1ec3b917", "output_safe/U42_old_vs_new.md" = "601f366cdb05da0662bfbe66b3a1acd2",
  "manuscript/_supp_parts/U29_results_exact.md" = "bcbdbc400ad8cc50c3a0d9722399a178", "manuscript/_supp_parts/en/U29_results_exact_en.md" = "a591c766f1582c7cc9b29ff9cec888d0",
  "output_safe/U46_u44_values.tsv" = "1b3328246bd37ab22c08e419078ad571", "output_safe/U43_feasibility.md" = "dd1beea05ec6965d8203f300a601fcc7",
  "output_safe/U3b_vitaldb_cohort_r2.txt" = "a5b419de3d4339d23d0da0e84fc53655", "manuscript/_supp_parts/U41b_twin_run_section_draft.md" = "dbc74f1f232b7adb38f6725c91d41ed2",
  "output_safe/U42/J10/output_safe/U41_runs/B_run1/U41b_U35_cluster_bootstrap_d3fix.md" = "601a42592960422e47fe881a2202b86c",
  "manuscript/_supp_parts/U30_results_exact.md" = "9595e8fb493ac2b511ec6f4005e2dc98", "manuscript/_supp_parts/U31F_results_exact.md" = "6897fca9588c245cac477fa78394276d",
  "manuscript/_supp_parts/U33_results_exact.md" = "6b78c7a1c2792c2341024ae34edd712b", "manuscript/_supp_parts/U34_results_exact.md" = "af5ba42fcb29ffb43c1cae4c55aaff54",
  "manuscript/_supp_parts/U35_results_exact.md" = "db517da5aea2b7d9ae786ce7c2399497",
  "manuscript/_supp_parts/U42_rerun/J5/U30_results_exact_d3fix.md" = "47f0bc9125d46013f4fa561febbc8133", "manuscript/_supp_parts/U42_rerun/J7/U31F_results_exact_d3fix.md" = "6f63e3947535e00800a6a9b7e49b29f1",
  "manuscript/_supp_parts/U42_rerun/J8/U33_results_exact_d3fix.md" = "d45b02b399be1ae881449dbca25fa192", "manuscript/_supp_parts/U42_rerun/J9/U34_results_exact_d3fix.md" = "f0032df22d5fc7bde79c5580bf2ae105",
  "manuscript/_supp_parts/U42_rerun/J10/U35_results_exact_d3fix.md" = "ddfbe29ef8f80568487e5fe9a955ed5f")
for (f in names(IN)) if (md5(f) != IN[[f]]) stop("MD5 不符：", f)
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v8c-pre", "--", "manuscript/supplement_v8c.md", "manuscript/online_archive_v8c.md")) == 0)
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
one <- function(x, pred) { i <- which(pred); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
ins <- function(x, after, new) c(x[seq_len(after)], new, x[-seq_len(after)])
trimb <- function(z) { while (length(z) && !nzchar(z[1])) z <- z[-1]; while (length(z) && !nzchar(z[length(z)])) z <- z[-length(z)]; z }
cells <- function(s) trimws(strsplit(s, "|", fixed = TRUE)[[1]])[-1]
rowstr <- function(cc) paste0("| ", paste(cc, collapse = " | "), " |")
esc <- function(s) gsub("_", "\\_", s, fixed = TRUE)
fenced <- function(x) { f <- cumsum(startsWith(x, "```")); (f %% 2 == 1) | startsWith(x, "```") }
sec_end <- function(x, a, lev) { fm <- fenced(x); nx <- which(seq_along(x) > a & !fm & grepl(sprintf("^#{1,%d} ", lev), x)); if (length(nx)) nx[1] - 1 else length(x) }
encl <- function(x, i, lev = 3) { fm <- fenced(x); h <- which(seq_len(i) <= i & !fm[seq_len(i)] & grepl(sprintf("^#{1,%d} ", lev), x[seq_len(i)])); x[max(h)] }
EDITS <- data.frame(part = character(), doc = character(), where = character(), old = character(), new = character(), stringsAsFactors = FALSE)
logx <- function(part, doc, where, old, new) EDITS[nrow(EDITS) + 1, ] <<- list(part, doc, where, old, new)
edit1 <- function(x, old, new, part, doc) { i <- grep(old, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", old); logx(part, doc, encl(x, i), old, new); x[i] <- sub(old, new, x[i], fixed = TRUE); x }
# ---------- 新写的英文（U46_additions.md 的 @@ 块） ----------
AD <- rd(file.path(PP, "U46_additions.md"))
blk <- function(id) { a <- which(AD == paste0("@@", id)); stopifnot(length(a) == 1); e <- which(AD == "@@END"); b <- e[e > a][1]; trimb(AD[(a + 1):(b - 1)]) }
# ---------- 英文文本 T1–T5 ----------
TX <- rd(file.path(V4, "R18_英文文本_20261101.md"))
tsec <- function(k) { a <- one(TX, startsWith(TX, sprintf("## T%d. ", k))); nx <- which(seq_along(TX) > a & (TX == "---" | startsWith(TX, "## T"))); trimb(TX[(a + 1):(nx[1] - 1)]) }
T1 <- tsec(1); stopifnot(T1[1] == "### S2.x Checks, correction and post hoc stress test after the confirmatory analysis (28 October to 1 November 2026)"); T1[1] <- sub("^### S2[.]x ", "### S2.8 ", T1[1])
T2 <- tsec(2); stopifnot(T2[1] == "### S11.8 Record-masking stress test (post hoc)")
T3 <- tsec(3); T4 <- tsec(4); T5 <- tsec(5); stopifnot(length(T3) == 1, length(T4) == 1, length(T5) == 1, startsWith(T5, "; in masked arterial records (post hoc)"))
# ---------- 填写值：U44 精确数版（与 U46_u44_values 的未取整值核对）、U43、U3b ----------
UX <- rd(file.path(PP, "U44_results_exact.md"))
VV <- fread("output_safe/U46_u44_values.tsv", encoding = "UTF-8", sep = "\t")
vv <- function(p, it) { x <- VV[pop == p & item == it, value]; stopifnot(length(x) == 1); x }
POP <- c(C = "C", D = "R0", V = "VDB"); ZHC <- c(C = "确认队列", D = "发现队列", V = "VitalDB")
t1 <- UX[10:26]; r1 <- function(lab) { r <- t1[startsWith(t1, paste0("| ", lab, " |"))]; stopifnot(length(r) == 1); as.integer(gsub(",", "", cells(r)[2:4])) }
stopifnot(identical(cells(t1[1])[2:4], unname(ZHC)))
chk1 <- list(R = r1("R（每例的遮挡次数）"), n_flag_pat = r1(paste0(intToUtf8(0x3000), "参考标记的患者")), n_elig = r1("**合格参考病例**（完全覆盖、监测期 ≥60 分钟）"), n_art = r1("动脉线病例"))
for (it in names(chk1)) stopifnot(all(sapply(1:3, function(j) vv(POP[[j]], it) == chk1[[it]][j])))
U43 <- rd("output_safe/U43_feasibility.md")
dl <- U43[one(U43, grepl("^- 符合条件的病例 [0-9,]+ 台，患者 [0-9,]+ 人；", U43))]
vl <- U43[one(U43, startsWith(U43, "**VitalDB 的非动脉线病例**"))]
mt <- UX[one(UX, startsWith(UX, "| 全部 | 1,687,444 | "))]; stopifnot(cells(mt)[3] == paste0(f1(vv("MOVER donors", "adjacent_identical_pct")), "%"))
FILL <- c(N_donor_cases = sub("^- 符合条件的病例 ([0-9,]+) 台.*$", "\\1", dl), N_donor_patients = sub("^.*，患者 ([0-9,]+) 人；.*$", "\\1", dl),
  VDB_ties = sub("^.*连续两个读数数值相同的比例 ([0-9.]+)%.*$", "\\1", vl), MOVER_ties = f1(vv("MOVER donors", "adjacent_identical_pct")))
for (k in names(POP)) FILL[c(paste0("R_", k), paste0("n_", k), paste0("pct_", k))] <- c(as.character(vv(POP[[k]], "R")), as.character(vv(POP[[k]], "n_flag_pat")), f1(100 * vv(POP[[k]], "n_elig") / vv(POP[[k]], "n_art")))
dI <- sapply(POP, vv, it = "dI"); dN <- sapply(POP, vv, it = "dN"); stopifnot(all(dI < 0), all(dN > 0))
FILL5 <- c(M3_indet_min = f1(min(abs(dI))), M3_indet_max = f1(max(abs(dI))), M3_nf_min = f1(min(dN)), M3_nf_max = f1(max(dN)))
U3B <- rd("output_safe/U3b_vitaldb_cohort_r2.txt"); el <- U3B[one(U3B, startsWith(U3B, "估计的丢失比例：方法一"))]
m1 <- sub("^估计的丢失比例：方法一（[^）]*）([0-9.]+)%；.*$", "\\1", el); m2 <- sub("^.*平坦，推算差值为 0 的比例约 [0-9.]+%）([0-9.]+)%$", "\\1", el)
stopifnot(grepl("^[0-9.]+$", m1), grepl("^[0-9.]+$", m2), any(grepl("方法一是上限", U3B, fixed = TRUE)))
FILL4 <- sprintf("an upper-bound estimate of %s%% of measurements, counting intervals of about two or three times a case's usual cycle as one or two merged measurements, and %s%% under a model that assumes a flat distribution of differences near zero", m1, m2)
fillph <- function(z, v) { for (k in names(v)) z <- gsub(paste0("[", k, "]"), v[[k]], z, fixed = TRUE); stopifnot(!any(grepl("\\[[A-Za-z]+_[A-Za-z_]+\\]", z))); z }
