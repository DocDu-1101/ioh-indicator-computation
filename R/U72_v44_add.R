# ============================================================
# U72（v18 试组装第 8 步）：V44 对 v18-pre 的两处另加。由 R/U72_reuse.R v44 在 R/U69_reuse.R 的 eval 之前 source（此时 w 是 U51_reuse.R 的代码，q60 已由 U69 定义）；原有判断规则与预期文字不变
#   原因：v18-pre 在 S11.8 中表 S11.8h 之后加了表 S11.8i（v18 补充材料改动稿 S-5、S-5b、S-21）。它的 12 行分三组（三个队列各 4 行），分别取自精确数版第 4 节三个队列各自的转移表，
#   不在同一张表中，原规则（整张表在精确数版同一张表中逐行相同或按顺序出现）对它不适用。第 1 次运行（不加本文件）：21/23 FAIL，报告另存为 manuscript/_v18_build/U72_v44_firstrun_without_s118i.md
#   (1) 原有的逐表核对只取 S11.8 中表 S11.8i 题注之前的部分（表 S11.8a–h；预期仍为「21 16 1」）；
#   (2) 另加一项：表 S11.8i 每个队列的行在精确数版同一张表中按顺序逐行相同（用原规则的 subseq 与 same），预期「3 组、12 行、3 组找到」。
#   V44 是已提交的检查：本改法写进 R30_v18pre_待决定.md，等监督确认（先例：R25 补充 04 第 2 节对 S11.8 范围的批准）
# ============================================================
S9OLD <- 'for (doc in list(list(n = "补充材料 S11.8", x = s8),'
S9NEW <- 'for (doc in list(list(n = "补充材料 S11.8", x = if (any(startsWith(s8, "**Table S11.8i. "))) s8[seq_len(one(s8, startsWith(s8, "**Table S11.8i. ")) - 1L)] else s8),'
T9OLD <- 'paste(NT[["补充材料 S11.8"]], NT[["在线档案 A13"]], nsub))'
T9NEW <- paste0(T9OLD, '; if (any(startsWith(s8, "**Table S11.8i. "))) { i9 <- one(s8, startsWith(s8, "**Table S11.8i. ")); a9 <- i9 + which(startsWith(s8[-seq_len(i9)], "|"))[1]; b9 <- a9; ',
  'while (b9 < length(s8) && startsWith(s8[b9 + 1L], "|")) b9 <- b9 + 1L; r9 <- s8[(a9 + 2L):b9]; g9 <- split(r9, vapply(r9, function(r) cells(r)[1], "", USE.NAMES = FALSE)); ',
  'k9 <- vapply(g9, function(g) { rs <- lapply(g, nseq); any(vapply(TBS, function(t) length(t) >= length(rs) && subseq(t, rs), TRUE)) }, TRUE); ',
  'chk("表 S11.8i（v18-pre 新增；三个队列各 4 行，分别取自精确数版第 4 节各队列的转移表）：每组的行在精确数版同一张表中按顺序逐行相同（组数、行数、找到的组数）", "3 12 3", paste(length(g9), length(r9), sum(k9))); ',
  'if (all(k9)) { used <- used + 1L; nrow_ok <- nrow_ok + length(r9) } else bad <- c(bad, "补充材料 S11.8：表 S11.8i") }')
kv3 <- which(startsWith(w, 'if (a == "v44") SW <- c(SW, setNames(')); stopifnot(length(kv3) == 2)
w <- append(w, sprintf("if (a == \"v44\") SW <- c(SW, setNames(%s, %s))", q60(c(S9NEW, T9NEW)), q60(c(S9OLD, T9OLD))), after = max(kv3))
kf3 <- which(startsWith(w, "for (s in names(SW)) {")); stopifnot(length(kf3) == 1)
w <- append(w, sprintf("if (a == \"v44\") stopifnot(N[[%s]] == 1)", q60(c(S9OLD, T9OLD))), after = kf3)
