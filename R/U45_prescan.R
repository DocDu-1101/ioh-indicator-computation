# ============================================================
# U45（长时任务队列第 3 节 C1）：公开代码包 r4 打 tag 之前的预扫描（同 R/U38c_prescan.R 的做法）
#   公开代码包按 tag 导出文件（git archive），所以先在打 tag 之前，对 r4 相对 r3（tag u38-release-r3）新增或改动、且按 r3 的选取规则会进入代码包的文件
#   （代码、测例、合成示例、方案；即 U42 更正后的 R/U28_lib_m.R、U42、U43、U44 与 U45 的脚本、测例与方案）用同一个扫描函数
#   （R/U25c_release_scan.R::release_scan，标识符取值只在内存中比对）扫描一遍；判断同 U25d（真实结局口令的变量说明、盘符与 Git Bash 路径允许；其余命中都算问题）。
#   只输出计数，不输出任何命中的内容。问题 0 处才打 tag u45-release-r4；打 tag 后由 R/U45_release_draft.R 对整个草稿再扫描一次
#   运行：Rscript R/U45_prescan.R（在全部改动提交之后）→ output_safe/U45_prescan.md
# ============================================================
source("config.R"); source(file.path("R", "U25c_release_scan.R"))
git <- function(...) system2("git", c("-c", "core.quotepath=off", ...), stdout = TRUE)
stopifnot(length(git("status", "--porcelain", "--untracked-files=no", "--", "R", "tests", "examples", "protocol", "manuscript/figures_v8c")) == 0)   # 预扫描的文件都已提交
KEEP <- "^[^/]+[.](R|ps1|sh)$|^R/[^/]+[.](R|ps1|sh)$|^tests/[^/]+[.]R$|^reproduce/[^/]+$|^examples/synthetic_bp/[^/]+$|^manuscript/figures_v8c/figure_sources[.]md$|^protocol/"
DROP <- "^protocol/U10_protocol_v2_draft|^protocol/U28_instruction[.]md$"
f <- git("diff", "--name-only", "--diff-filter=AM", "u38-release-r3", "HEAD"); f <- sort(f[grepl(KEEP, f) & !grepl(DROP, f)])
ST <- tempfile("u45_prescan_"); dir.create(ST)
for (x in f) { dir.create(dirname(file.path(ST, x)), showWarnings = FALSE, recursive = TRUE); stopifnot(file.copy(x, file.path(ST, x))) }
S <- release_scan(ST, f); h <- S$hits
ALLOW <- function(h) (h$cat == "secret" & h$rule == "passphrase") | (h$cat == "abspath" & h$rule %in% c("drive", "gitbash"))
prob <- h[!ALLOW(h), ]; allow <- h[ALLOW(h), ]
cnt <- function(d) if (nrow(d)) { a <- aggregate(line ~ file + cat + rule, data = d, FUN = length); sprintf("| `%s` | %s | %s | %d |", a$file, a$cat, a$rule, a$line) } else "| — | — | — | 0 |"
unlink(ST, recursive = TRUE)
L <- c("# U45：公开代码包 r4 打 tag 之前的预扫描", "",
  sprintf("生成时间：%s。脚本 `R/U45_prescan.R`；扫描函数 `R/U25c_release_scan.R`（标识符取值 %s 个，只在内存中比对，不输出）。", format(Sys.time(), "%Y-%m-%d %H:%M"), format(S$n_ids, big.mark = ",")),
  sprintf("范围：相对 `u38-release-r3`（公开代码包 r3）新增或改动、且按 r3 的选取规则（另加 `protocol/`）会进入代码包的文件，共 %d 个（HEAD %s）。", length(f), git("rev-parse", "--short", "HEAD")), "",
  "## 文件", "", paste0("- `", f, "`"), "",
  "## 问题（允许项以外的全部命中）", "", "| 文件 | 类别 | 规则 | 命中数 |", "|---|---|---|---|", cnt(prob), "",
  "## 允许项（同 U25d：真实结局口令的变量说明；盘符与 Git Bash 路径）", "", "| 文件 | 类别 | 规则 | 命中数 |", "|---|---|---|---|", cnt(allow), "",
  sprintf("**结论：问题 %d 处。**%s", nrow(prob), if (nrow(prob)) "不打 tag。" else "可以打 tag `u45-release-r4`；打 tag 后由 `R/U45_release_draft.R` 对整个草稿再扫描一次。"))
writeLines(L, file.path(OUT_DIR, "U45_prescan.md"), useBytes = TRUE)
cat(sprintf("prescan: %d files, %d problems, %d allowed hits\n", length(f), nrow(prob), nrow(allow)))
