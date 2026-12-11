# ============================================================
# U25c 第 3 项：译文核对 → output_safe/U25c_translation_check.txt
#   对 R/U25c_translation_apply.R 生成的每个英文文档（manuscript/_supp_parts/en/<文档>_en.md）与其中文原文逐行、逐节比较：
#   1. 数字 token（连续的阿拉伯数字；全角数字先换成半角）的多重集合：每一行、每一节（按原文的 # 标题分节）翻译前后完全相同
#   2. 译文中没有残留的汉字（CJK 统一汉字）；交给 R/U25b_supplement.R 的 TR / TRH 翻译的行（标题、表头、只有加粗标签的行）除外，最终由第 3 条检查
#   3. 加参数 final 时：组装后的 manuscript/supplement_v4.md 全文没有汉字（另报告全角标点的个数，只记录）
#   数字不一致的节：记进 U25c_待决定，该节保留中文版（由组装脚本据本报告的「不一致的节」决定）
#   运行：Rscript --vanilla R/U25c_translation_check.R [final]
# ============================================================
FINAL <- identical(commandArgs(TRUE)[1], "final")
PP <- file.path("manuscript", "_supp_parts"); EN <- file.path(PP, "en")
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
HAN <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x4DBF), intToUtf8(0x4E00), "-", intToUtf8(0x9FFF), intToUtf8(0xF900), "-", intToUtf8(0xFAFF), "]")
han <- function(s) grepl(HAN, s, perl = TRUE)
fw <- function(s) chartr(paste(intToUtf8(0xFF10 + 0:9, multiple = TRUE), collapse = ""), "0123456789", s)
dig <- function(s) { m <- regmatches(fw(s), gregexpr("[0-9]+", fw(s))); lapply(m, sort) }
DOCS <- c(deviations = "deviations.md", U29 = file.path(PP, "U29_results_exact.md"), U29b = file.path(PP, "U29b_checks_exact.md"),
          U29c = file.path(PP, "U29c_lboot_diag_exact.md"), S12codes = file.path("manuscript", "supplement_S7_codes.md"))
L <- c(sprintf("U25c 译文核对（%s）", format(Sys.time(), "%Y-%m-%d %H:%M")), ""); BADSEC <- character(); ALLOK <- TRUE
for (nm in names(DOCS)) { src <- DOCS[[nm]]; enf <- file.path(EN, sprintf("%s_en.md", tools::file_path_sans_ext(basename(src))))
  if (!file.exists(src) || !file.exists(enf)) { L <- c(L, sprintf("[FAIL] %s：缺少原文或译文", nm)); ALLOK <- FALSE; next }
  x <- rd(src); y <- rd(enf); if (length(x) != length(y)) { L <- c(L, sprintf("[FAIL] %s：行数不同（%d vs %d）", nm, length(x), length(y))); ALLOK <- FALSE; next }
  dx <- dig(x); dy <- dig(y); same <- mapply(identical, dx, dy)
  fence <- cumsum(grepl("^```", x)) %% 2 == 1; sep <- grepl("^[|] *:?-", x) & !fence; hdr <- which(sep) - 1L
  keep <- !fence & (grepl("^#", x) | seq_along(x) %in% hdr | grepl("^\\*\\*[^*]+\\*\\*$", x))
  resid <- which(han(y) & !keep)
  sec <- cumsum(grepl("^#", x) & !fence); secs <- split(seq_along(x), sec)
  sec_ok <- vapply(secs, function(ii) identical(sort(unlist(dx[ii])), sort(unlist(dy[ii]))), TRUE)
  bad_sec <- vapply(secs[!sec_ok], function(ii) substr(x[ii[1]], 1, 60), "")
  ok <- all(same) && all(sec_ok) && !length(resid); ALLOK <- ALLOK && ok
  L <- c(L, sprintf("[%s] %s：%d 行（其中原文含汉字 %d 行）；数字多重集合不同的行 %d 行；不同的节 %d / %d；译文中残留汉字的行 %d 行（不含交给 TR/TRH 的 %d 行）", if (ok) "PASS" else "FAIL", nm,
                    length(x), sum(han(x)), sum(!same), sum(!sec_ok), length(sec_ok), length(resid), sum(keep & han(y))))
  if (any(!same)) L <- c(L, sprintf("    第 %d 行：原文 {%s}；译文 {%s}", which(!same), vapply(dx[!same], paste, "", collapse = " "), vapply(dy[!same], paste, "", collapse = " ")))
  if (length(resid)) L <- c(L, sprintf("    残留汉字：第 %d 行 %s", resid, substr(y[resid], 1, 100)))
  if (length(bad_sec)) BADSEC <- c(BADSEC, sprintf("%s｜%s", nm, bad_sec)) }
if (FINAL) { s <- rd(file.path("manuscript", "supplement_v4.md")); nh <- sum(lengths(regmatches(s, gregexpr(HAN, s, perl = TRUE))))
  fwp <- sum(lengths(regmatches(s, gregexpr("[！-～、。「」]", s, perl = TRUE))))
  ALLOK <- ALLOK && nh == 0
  L <- c(L, "", sprintf("[%s] 组装后的 manuscript/supplement_v4.md：汉字 %d 个%s；全角标点 %d 个（只记录）", if (nh == 0) "PASS" else "FAIL", nh,
                        if (nh) paste0("（第 ", paste(head(which(han(s)), 20), collapse = "、"), " 行）") else "", fwp)) }
L <- c(L, "", sprintf("数字不一致的节：%d 个%s", length(BADSEC), if (length(BADSEC)) paste0("：", paste(BADSEC, collapse = "；")) else ""), sprintf("结论：%s", if (ALLOK) "PASS" else "FAIL"))
writeLines(L, file.path("output_safe", "U25c_translation_check.txt"), useBytes = TRUE)
cat(L[grepl("^\\[|^结论|^数字不一致", L)], sep = "\n")
