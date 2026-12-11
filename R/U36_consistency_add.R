# ========== 8. U36：r13 的两项（指令第 4 节「V8g 加两项」；R/U36_consistency.R 插入到报告之前） ==========
source("R/U36_spelling.R", local = TRUE)
rb0 <- which(ms == "## References"); rb1 <- which(ms == "## Supplementary material"); stopifnot(length(rb0) == 1, length(rb1) == 1, rb1 > rb0)
msb <- ms[-(rb0:(rb1 - 1))]                                                            # 正文：参考文献表除外（表、图注与补充材料清单都算）
nms <- sum(lengths(regmatches(msb, gregexpr("most sensitive", msb, ignore.case = TRUE))))
rec("8", "正文不再出现「most sensitive」", if (nms == 0) "PASS" else "FAIL", sprintf("出现 %d 处", nms))
bh <- us_hits(msb)
rec("8", "正文中的英式拼写为 0（参考文献除外；词表同指令第 0 节第 6 条：anaesthesia、anaesthetic(s)、artefact(s)、standardised、randomised、centre、programme(s)、summarised、analysed、labelled 及其词形，return to theatre）",
    if (!length(bh)) "PASS" else "FAIL", if (length(bh)) paste(sprintf("%s %d", names(table(bh)), table(bh)), collapse = "；") else "0 处")
oh <- unlist(regmatches(msb, gregexpr(US_OTHER, msb, perl = TRUE)))
rec("8", "词表之外的英式拼写（只报告，供作者决定；不算 FAIL）", if (!length(oh)) "PASS" else "有疑问", if (length(oh)) paste(sprintf("%s %d", names(table(oh)), table(oh)), collapse = "；") else "0 处")
