# U72（v18 试组装第 7 步）：列出补充材料 v18-pre 的 S2 中引用的 tag（干净版本的 TAGS.md 用）→ manuscript/_v18_build/U72_s2_tags.txt
#   做法：取 supplement_v18pre.md 中「## S2.」至「## S3.」之间的文字，找出与开发仓库 git tag 同名的词；另加指令写明的 u71-plan-add1 至 u71-plan-add3
#   运行：Rscript --vanilla R/U72_repo_tags.R
S <- readLines(file.path("manuscript", "supplement_v18pre.md"), encoding = "UTF-8", warn = FALSE); a <- which(startsWith(S, "## S2. ")); b <- which(startsWith(S, "## S3. ")); stopifnot(length(a) == 1, length(b) == 1)
T2 <- paste(S[a:(b - 1)], collapse = "\n"); TG <- system2("git", c("tag", "-l"), stdout = TRUE)
hit <- TG[vapply(TG, function(t) grepl(paste0("(^|[^A-Za-z0-9_-])", gsub("([.])", "\\\\\\1", t), "($|[^A-Za-z0-9_-])"), T2, perl = TRUE), TRUE)]
ALL <- unique(c(hit, "u71-plan-add1", "u71-plan-add2", "u71-plan-add3")); stopifnot(all(ALL %in% TG))
writeLines(ALL, file.path("manuscript", "_v18_build", "U72_s2_tags.txt"), useBytes = TRUE); cat(length(ALL), "tags:", paste(ALL, collapse = " "), "\n")
