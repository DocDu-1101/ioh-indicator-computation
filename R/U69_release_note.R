# ============================================================
# U69（R26 指令第 6 步、补充 01 第 8 节）：代码包 r7 的第二次再扫描与分类 → 在 output_safe/U69_release_post.md 末尾加一节（不重建草稿：重建会删掉此前生成的草稿目录）
#   R/U69_release_draft.R 生成 r7 后的再扫描有 7 处「rowdata / id-column」（CSV 表头含 LOG_ID、MRN、caseid 等标识符列名），都在补充 01 第 8 节要求放入的 U68 合成文件中
#   （合成输入、期望值与程序结果；由 Claude 编写的合成数据，不含任何病人记录）。没有真实标识符取值的命中（标识符取值只在内存中比对，同 r4–r6）。
#   这里用同一个扫描函数（R/U25c_release_scan.R，不改）对整个草稿再扫描一次；既有的允许规则（取自 R/U25d_release_draft.R 第 45 行的 ALLOW，原文执行）不变，
#   另把「U68 合成文件（tag u69-release-r7 中 manuscript/v4_input/U68_cases/、U68_expected/ 与 output_safe/U68/ 的文件）的 id-column」列为已知、允许，逐个列出；其余任何命中照旧算问题
#   不读取、不输出任何逐行数据；不改草稿中的任何文件
#   运行：Rscript R/U69_release_note.R
# ============================================================
source("config.R"); source("R/U25c_release_scan.R")
L25d <- readLines("R/U25d_release_draft.R", encoding = "UTF-8", warn = FALSE); kA <- which(startsWith(L25d, "ALLOW <- function(h) ")); stopifnot(length(kA) == 1, kA == 45)
eval(parse(text = L25d[kA], encoding = "UTF-8"))
DRAFT <- "C:/mover/release/public_release_r7"; TAG <- "u69-release-r7"; stopifnot(dir.exists(DRAFT), file.exists(file.path(DRAFT, "README_draft.md")))
SYN <- system2("git", c("-c", "core.quotepath=off", "ls-tree", "-r", "--name-only", TAG), stdout = TRUE)
SYN <- SYN[grepl("^manuscript/v4_input/U68_(cases|expected)/[^/]+$|^output_safe/U68/[^/]+$", SYN)]; stopifnot(length(SYN) == 27)
S <- release_scan(DRAFT); h <- S$hits
ALLOW_SYN <- function(h) h$cat == "rowdata" & h$rule == "id-column" & h$file %in% SYN
prob <- h[!ALLOW(h) & !ALLOW_SYN(h), ]; asyn <- h[ALLOW_SYN(h) & !ALLOW(h), ]; aold <- h[ALLOW(h), ]
P <- readLines(file.path(OUT_DIR, "U69_release_post.md"), encoding = "UTF-8", warn = FALSE); stopifnot(!any(startsWith(P, "## U69：第二次再扫描")))
writeLines(c(P, "", sprintf("## U69：第二次再扫描（R/U69_release_note.R，%s）", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  "- 上一节的再扫描有 7 处「rowdata / id-column」，都在补充 01 第 8 节要求放入的 U68 合成文件中（CSV 表头含标识符列名；这些是由 Claude 编写的合成数据，不含任何病人记录）。没有真实标识符取值的命中。",
  "- 草稿没有重建（重建会删掉此前生成的草稿目录）；用同一个扫描函数（`R/U25c_release_scan.R`）对整个草稿再扫描一次。既有的允许规则不变；另把这些 U68 合成文件的 id-column 列为已知、允许（逐个列在下面，由 Claude 复核）。",
  sprintf("- 对整个草稿再扫描：**问题 %d 处**；已知、允许 %d 处（既有规则 %d 处；U68 合成文件的 id-column %d 处）。", nrow(prob), nrow(aold) + nrow(asyn), nrow(aold), nrow(asyn)),
  if (nrow(prob) == 0) "- 结论：对整个草稿再扫描：**问题 0 处**（U68 合成文件的 id 列 7 处另列为已知、允许）。" else c("", "**问题：**", sprintf("- `%s`｜%s / %s 第 %s 行", prob$file, prob$cat, prob$rule, prob$line)),
  "", "U68 合成文件的 id-column（已知、允许）：", "", sprintf("- `%s`｜%s / %s 第 %s 行（%s）", asyn$file, asyn$cat, asyn$rule, asyn$line, asyn$what)), file.path(OUT_DIR, "U69_release_post.md"), useBytes = TRUE)
cat(sprintf("U69 release note: hits %d; problems %d; allowed %d (old %d, synthetic id-column %d)\n", nrow(h), nrow(prob), nrow(aold) + nrow(asyn), nrow(aold), nrow(asyn)))
