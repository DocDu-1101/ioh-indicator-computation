# ============================================================
# U46（R18 组装，指令第 2、3 节）：正文 r17 → r18（manuscript/v4_input/manuscript_v4_draft_r18.md），再去掉开头的中文说明 → manuscript/manuscript_v9.md
#   底稿：manuscript/v4_input/manuscript_v4_draft_r17.md（Claude 参考全文 r17 的原样副本，MD5 断言）。不读任何数据
#   1. M1–M19：「原文」与「改为」逐字取自指令（R/U46_r18_edits.R）；每处在改之前都必须恰好出现一次，否则停止
#   2. 填数：M11 的 U44 数字取自 output_safe/U46_u44_values.tsv（由精确数版核对过的未取整值，rhu() 一位小数）；
#      M12 的区间取自 U41b 更正后（J10）VitalDB 第 5 种的患者整群区间（达标率之差的区间，换号对调即标记比例之差）
#   3. M20：在 [LI2026] 处插入 Li 2026（英文文本 T6），全部引用按首次出现的顺序重新编号；核对每个上标都指向原来的那篇文献
#   4. M21：用 U25b 的字数算法与 v8c 的计数范围；超出时按指令的顺序做可选删减，每做一项重新计数，达到要求即停；四项都做了仍超出则停止（退出码 4）
#   输出：上面两个 md；output_safe/U46_r18_text.md（每一处改动、填入的数与未取整的值、字数、编号对照）
#   运行：Rscript R/U46_r18_text.R
# ============================================================
suppressPackageStartupMessages(library(data.table)); source(file.path("R", "U46_r18_edits.R"))
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
rhu <- function(v, d) sign(v) * floor(abs(v) * 10^d + 0.5 + 1e-9) / 10^d                      # 项目的取整函数（R/U25b_number_check.R 第 40 行）
f1 <- function(v) sprintf("%.1f", rhu(v, 1)); mn <- function(s) sub("^-", "−", s)        # 负号用 U+2212（同正文）
SRC <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r17.md"); stopifnot(unname(tools::md5sum(SRC)) == "6152a0c3e56d6779bc78888d7ac0168a")
x <- paste(rd(SRC), collapse = "\n"); LOG <- list(); lg <- function(...) LOG[[length(LOG) + 1L]] <<- paste0(...)
cnt <- function(a) { m <- gregexpr(a, x, fixed = TRUE)[[1]]; if (m[1] == -1) 0L else length(m) }
rep1 <- function(id, a, b) { k <- cnt(a); if (k != 1L) stop(sprintf("%s：原文出现 %d 次（应为 1）", id, k)); x <<- sub(a, b, x, fixed = TRUE); lg(sprintf("- %s：改了 1 处。", id)) }

# ---------- 填数 ----------
V <- fread(file.path("output_safe", "U46_u44_values.tsv")); g <- function(p, it) { v <- V[pop == p & item == it]$value; stopifnot(length(v) == 1); v }
FILL <- list()
for (p in c("C", "R0", "VDB")) { k <- c(C = "C", R0 = "D", VDB = "V")[[p]]
  FILL[[paste0("P_", k)]] <- g(p, "primary"); FILL[[paste0("L_", k)]] <- g(p, "primary_lo"); FILL[[paste0("U_", k)]] <- g(p, "primary_hi")
  FILL[[paste0("dI_", k)]] <- g(p, "dI"); FILL[[paste0("dN_", k)]] <- g(p, "dN"); FILL[[paste0("n_", k)]] <- g(p, "n_flag_pat") }
stopifnot(all(unlist(FILL[grepl("^dI_", names(FILL))]) < 0), all(unlist(FILL[grepl("^dN_", names(FILL))]) > 0), FILL$n_C == 127, FILL$n_D == 88, FILL$n_V == 225)
txt <- function(nm) { v <- FILL[[nm]]; if (startsWith(nm, "n_")) format(v, big.mark = ",") else if (startsWith(nm, "dI_")) mn(f1(v)) else f1(v) }
# M12：U41b 更正后，VitalDB 第 5 种与第 1 种的标记比例之差 = −（达标率之差）；整群区间换号对调
U41 <- rd(file.path("output_safe", "U42", "J10", "output_safe", "U41_runs", "B_run1", "U41b_U35_cluster_bootstrap_d3fix.md"))
row5 <- grep("^\\| VitalDB \\| 5\\. .*\\| Pass rate: difference from 1 \\|", U41, value = TRUE); stopifnot(length(row5) == 1)
cl <- trimws(strsplit(row5, "|", fixed = TRUE)[[1]])[-1]; ci <- as.numeric(regmatches(cl[6], gregexpr("[-+]?[0-9]+[.][0-9]+", cl[6]))[[1]]); stopifnot(length(ci) == 3)
fl1 <- as.numeric(trimws(strsplit(grep("^\\| VitalDB \\| 1\\. .*\\| Flagged regardless \\|", U41, value = TRUE), "|", fixed = TRUE)[[1]])[5])
fl5 <- as.numeric(trimws(strsplit(grep("^\\| VitalDB \\| 5\\. .*\\| Flagged regardless \\|", U41, value = TRUE), "|", fixed = TRUE)[[1]])[5])
m12_est <- fl5 - fl1; m12_lo <- -ci[3]; m12_hi <- -ci[2]
if (mn(f1(m12_est)) != "−5.8") stop(sprintf("M12：点估计 %.2f，取一位小数不是 −5.8", m12_est))

# ---------- 1. M1–M19 ----------
E <- r18_edits()
# R18 补充 01（MD5 断言）第 1 节：M10 的新写法取代原「改为」；N2–N4 备用（见第 4 步）
S01f <- file.path("manuscript", "v4_input", "R18_补充_01_20261101.md"); stopifnot(unname(tools::md5sum(S01f)) == "e4623c601aac6a252e324b2e4f444cd3"); S01 <- rd(S01f)
s01 <- function(pat) { l <- grep(pat, S01, value = TRUE); stopifnot(length(l) == 1); s <- regmatches(l, gregexpr("`[^`]*`", l))[[1]]; s <- substr(s, 2, nchar(s) - 1); stopifnot(length(s) == 2); s }
m10 <- s01("^\\| \\*\\*M10（取代原「改为」）\\*\\* \\|"); stopifnot(m10[1] == E$old[E$id == "M10"]); E$new[E$id == "M10"] <- m10[2]
NS <- lapply(c("N2", "N3", "N4"), function(k) { s <- s01(sprintf("^\\| %s(（仍超出才做）)? \\|", k)); list(id = k, old = s[1], new = s[2]) })
E$new[E$id == "M12"] <- sub("[u]", mn(f1(m12_hi)), sub("[l]", mn(f1(m12_lo)), E$new[E$id == "M12"], fixed = TRUE), fixed = TRUE)
m11 <- E$new[E$id == "M11"]; for (nm in names(FILL)) m11 <- gsub(sprintf("[%s]", nm), txt(nm), m11, fixed = TRUE); stopifnot(!grepl("\\[[A-Za-z]+_[CDV]\\]", m11)); E$new[E$id == "M11"] <- m11
for (i in seq_len(nrow(E))) rep1(E$id[i], E$old[i], E$new[i])
stopifnot(cnt("[LI2026]") == 1L)

# ---------- 3. M20：参考文献 ----------
L <- strsplit(x, "\n", fixed = TRUE)[[1]]
r0 <- which(L == "## References"); stopifnot(length(r0) == 1); r1 <- r0 + which(L[(r0 + 1):length(L)] == "---")[1]
ri <- which(grepl("^[0-9]+\\. ", L) & seq_along(L) > r0 & seq_along(L) < r1); refs <- sub("^[0-9]+\\. ", "", L[ri]); stopifnot(identical(as.integer(sub("\\..*$", "", L[ri])), seq_along(ri)))
LI <- "Li G, Freundlich RE, French B, McIlroy DR. Leveraging high-frequency postoperative ICU arterial blood pressure data from electronic health records for research: a brief report. *J Med Syst*. 2026;50:147. doi:10.1007/s10916-026-02472-4"
REFS <- c(setNames(refs, as.character(seq_along(refs))), LI2026 = LI)
pre <- paste(L[seq_len(r0 - 1)], collapse = "\n"); post <- paste(L[r1:length(L)], collapse = "\n")
sm <- gregexpr("<sup>[^<]*</sup>", pre)[[1]]; groups <- regmatches(pre, list(sm))[[1]]
keys_of <- function(gp) { s <- gsub("</?sup>", "", gp); parts <- strsplit(s, ",", fixed = TRUE)[[1]]
  unlist(lapply(trimws(parts), function(p) if (p == "[LI2026]") "LI2026" else if (grepl("^[0-9]+[-–][0-9]+$", p)) { ab <- as.integer(strsplit(p, "[-–]")[[1]]); as.character(ab[1]:ab[2]) } else { stopifnot(grepl("^[0-9]+$", p)); p })) }
KS <- lapply(groups, keys_of); ord <- unique(unlist(KS)); stopifnot(setequal(ord, names(REFS)))
newno <- setNames(seq_along(ord), ord)
fmt_grp <- function(n) { n <- sort(n); out <- character(); i <- 1
  while (i <= length(n)) { j <- i; while (j < length(n) && n[j + 1] == n[j] + 1) j <- j + 1
    out <- c(out, if (j - i >= 2) sprintf("%d-%d", n[i], n[j]) else as.character(n[i:j])); i <- j + 1 }
  paste0("<sup>", paste(out, collapse = ","), "</sup>") }
newg <- vapply(KS, function(k) fmt_grp(newno[k]), ""); regmatches(pre, list(sm)) <- list(newg)
REFL <- sprintf("%d. %s", seq_along(ord), REFS[ord])
x <- paste(c(pre, "## References", "", REFL, "", post), collapse = "\n")
# 核对：每个新上标都指向原来的那篇文献
NKS <- lapply(newg, keys_of)                                                                   # 改号之后的上标，按新文献表取回文献，与改号之前的文献（作为集合）相同
chk <- vapply(seq_along(KS), function(i) setequal(unname(REFS[KS[[i]]]), unname(REFS[ord][as.integer(NKS[[i]])])), TRUE)
moved <- ord[as.character(seq_along(ord)) != ord]
lg(sprintf("- M20：插入 Li 2026；全部引用按首次出现的顺序重新编号（%d 篇，%d 组上标）。Li 2026 为第 %d 篇；原第 1–%d 篇编号不变，原第 %s 篇依次后移一位。每组上标的文献与改号之前相同：%s。",
   length(ord), length(groups), newno[["LI2026"]], newno[["LI2026"]] - 1L, if (length(moved)) paste0(min(as.integer(moved[moved != "LI2026"])), "–", max(as.integer(moved[moved != "LI2026"]))) else "（无）", all(chk)))
stopifnot(all(chk), identical(unname(newno[as.character(seq_len(newno[["LI2026"]] - 1L))]), seq_len(newno[["LI2026"]] - 1L)))

# ---------- 4. M21：字数 ----------
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { i <- grep(fn, ub); stopifnot(length(i) == 1); eval(parse(text = ub[i])) }
drop_ph <- function(s) gsub("\\[待[^]]*\\]", "", s)
count <- function() { y <- strsplit(x, "\n", fixed = TRUE)[[1]]; one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }
  para <- function(h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a <- one(y == "## Introduction"); b <- one(y == "## Declarations"); body <- y[a:(b - 1)]; body <- body[nzchar(body) & !grepl("^#+ |^---$", body)]
  ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]; stopifnot(length(ab) == 4)
  c(abstract = words(ab), introduction = words(drop_ph(para("## Introduction"))), discussion = words(drop_ph(para("## Discussion"))), body = words(drop_ph(body))) }
LIM <- c(abstract = 400, introduction = 400, discussion = 1000, body = 3950)
IN <- rd(file.path("manuscript", "v4_input", "R18_组装_给ClaudeCode的指令_20261101.md"))
sp <- function(pat) { l <- grep(pat, IN, value = TRUE); stopifnot(length(l) == 1); s <- regmatches(l, gregexpr("`[^`]*`", l))[[1]]; substr(s, 2, nchar(s) - 1) }
c1 <- sp("^  1\\. 结果 Q1 第 3 段末句"); c2 <- sp("^  2\\. 结果 Q3："); c3 <- sp("^  3\\. M6 新加的一句改为"); c4 <- sp("^  4\\. 讨论：")
m6_added <- sub(E$old[E$id == "M6"], "", E$new[E$id == "M6"], fixed = TRUE); m6_added <- sub("^ ", "", m6_added)
CUTS <- list(list(id = "可选删减 1", old = paste0(" ", c1[1]), new = ""), list(id = "可选删减 2", old = c2[2], new = c2[3]), list(id = "可选删减 3", old = m6_added, new = c3[1]), list(id = "可选删减 4", old = c4[1], new = c4[2]))
WC <- list(count()); done_cuts <- character()
# R18 补充 01：先做已做过的四项可选删减（不论是否已达标），再按顺序做 N2–N4，每做一项就重新计数，正文主体 ≤3,950 即停
for (cu in CUTS) { if (cnt(cu$old) != 1L && cu$id == "可选删减 1") { cu$old <- c1[1] }   # 句首没有空格时
  rep1(cu$id, cu$old, cu$new); done_cuts <- c(done_cuts, cu$id); WC[[length(WC) + 1L]] <- count() }
for (cu in NS) { if (all(WC[[length(WC)]] <= LIM)) break
  rep1(cu$id, cu$old, cu$new); done_cuts <- c(done_cuts, cu$id); WC[[length(WC) + 1L]] <- count() }
wc <- WC[[length(WC)]]; over <- names(wc)[wc > LIM[names(wc)]]
wl <- grep("^\\*\\*Word counts:\\*\\* abstract [0-9,]+, introduction [0-9,]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+ \\(limits", strsplit(x, "\n", fixed = TRUE)[[1]], value = TRUE); stopifnot(length(wl) == 1)
nl <- sub("abstract [0-9,]+, introduction [0-9,]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+ ",
          sprintf("abstract %s, introduction %s, discussion %s, body of text excluding abstract and references %s ", format(wc[["abstract"]], big.mark = ","), format(wc[["introduction"]], big.mark = ","),
                  format(wc[["discussion"]], big.mark = ","), format(wc[["body"]], big.mark = ",")), wl); x <- sub(wl, nl, x, fixed = TRUE)

# ---------- 输出 ----------
OUT18 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r18.md"); stopifnot(!file.exists(OUT18) || isTRUE(as.logical(Sys.getenv("U46_OVERWRITE"))))
y <- strsplit(x, "\n", fixed = TRUE)[[1]]; con <- file(OUT18, "wb"); writeLines(enc2utf8(y), con, sep = "\n", useBytes = TRUE); close(con)
t0 <- which(startsWith(y, "# Measurement robustness")); stopifnot(length(t0) == 1, all(grepl("^> \\*\\*【Claude 参考全文 r18", y[1])), all(!nzchar(y[2:(t0 - 1)]) | t0 == 2))
v9 <- y[t0:length(y)]; con <- file(file.path("manuscript", "manuscript_v9.md"), "wb"); writeLines(enc2utf8(v9), con, sep = "\n", useBytes = TRUE); close(con)
REP <- c("# U46：正文 r17 → r18（manuscript_v9.md）", "", sprintf("脚本 `R/U46_r18_text.R`；底稿 `manuscript/v4_input/manuscript_v4_draft_r17.md`（MD5 6152a0c3…）；生成时间 %s。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  "## 1. 改动", "", unlist(LOG), "",
  "## 2. 填入的数（未取整的值 → 一位小数，rhu()）", "", "| 占位 | 未取整的值 | 填入 |", "|---|---|---|",
  sprintf("| [%s] | %s | %s |", names(FILL), vapply(FILL, function(v) sprintf("%.6f", v), ""), vapply(names(FILL), txt, "")),
  sprintf("| M12 [l] | %.2f（U41b 达标率之差的整群区间上限 %+.2f 换号） | %s |", m12_lo, ci[3], mn(f1(m12_lo))), sprintf("| M12 [u] | %.2f（下限 %+.2f 换号） | %s |", m12_hi, ci[2], mn(f1(m12_hi))),
  sprintf("| M12 点估计（核对） | %.2f − %.2f = %.2f | %s |", fl5, fl1, m12_est, mn(f1(m12_est))), "",
  "## 3. 参考文献的编号对照（原 → 新）", "", paste(sprintf("%s → %d", ifelse(ord == "LI2026", "Li 2026（新）", ord), seq_along(ord)), collapse = "；"), "",
  "## 4. 字数（U25b 的算法；范围同 v8c）", "", "| 步 | 摘要 | 引言 | 讨论 | 正文主体 |", "|---|---|---|---|---|",
  sprintf("| %s | %d | %d | %d | %d |", c("M1–M20 之后", done_cuts), vapply(WC, `[[`, 0, "abstract"), vapply(WC, `[[`, 0, "introduction"), vapply(WC, `[[`, 0, "discussion"), vapply(WC, `[[`, 0, "body")), "",
  sprintf("要求：摘要 ≤400，引言 ≤400，讨论 ≤1,000，正文主体 ≤3,950。做了的可选删减：%s。%s", if (length(done_cuts)) paste(done_cuts, collapse = "、") else "无", if (length(over)) sprintf("**仍超出：%s。按指令停下。**", paste(over, collapse = "、")) else "全部达到要求。"))
writeLines(REP, file.path("output_safe", "U46_r18_text.md"), useBytes = TRUE)
if (length(over)) { cat("U46 r18 text: word limits still exceeded:", over, "\n"); quit(save = "no", status = 4L) }
cat(sprintf("U46 r18 text: done; cuts %s; words %s\n", paste(done_cuts, collapse = ","), paste(names(wc), wc, collapse = " ")))
