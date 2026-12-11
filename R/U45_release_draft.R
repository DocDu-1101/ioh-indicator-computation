# ============================================================
# U45（长时任务队列第 3 节 C1）：公开代码包 r4（只在本机生成，不上传、不建远程仓库、不推送）→ C:/mover/release/public_release_r4/；扫描报告 → output_safe/U45_release_scan.md
#   读入 R/U38c_release_draft.R 拼出的代码（不改；它包装 U37 → U36 → U25h → U25g → U25f → U32 → U29d → U25d 的草稿脚本），只做：
#   1. tag 改为 u45-release-r4（含 U42 更正后的 R/U28_lib_m.R、U42–U45 的脚本、测例与方案；选取规则同 r3，代码、测例、合成示例与 protocol/ 按规则自动进入）；报告的文件名与标题
#   2. 草稿目录改为 C:/mover/release/public_release_r4。r3 的草稿目录 C:/mover/public_release_draft 不动：原脚本在目录已存在时会先删除再写，这里换成新目录，不删除任何文件
#   3. 生成之后：README 在「## Registrations」之前加一节（U42–U44：做法、脚本、运行方式与 tag；不写任何结果数字），重算 MANIFEST.md5，对整个草稿再扫描一次，
#      核对新增各阶段的文件都在草稿中、R/U28_lib_m.R 等三个计时文件与 tag u42-d3fix-code-r1 逐字节相同 → output_safe/U45_release_post.md
#   扫描规则同 U25d（标识符取值只在内存中比对；真实结局口令的变量说明、盘符与 Git Bash 路径为允许项）。不读取、不输出任何逐行数据
#   运行：Rscript R/U45_release_draft.R u45-release-r4（在打 tag 之后）
# ============================================================
dir.create("C:/mover/release", showWarnings = FALSE); stopifnot(!dir.exists("C:/mover/release/public_release_r4"))   # 不覆盖已有的草稿
u <- readLines("R/U38c_release_draft.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = h", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U38c 替换之后的 h（不运行）
h <- s1(h, 'commandArgs(TRUE)[1] == "u38-release-r3")', 'commandArgs(TRUE)[1] == "u45-release-r4")')
h <- s1(h, "U38c_release_scan.md", "U45_release_scan.md")
h <- s1(h, "U38c 第 3 步：公开代码包 r3 的扫描", "U45：公开代码包 r4 的扫描")
h <- s1(h, "脚本 `R/U38c_release_draft.R`（包装 `R/U37_release_draft.R`、", "脚本 `R/U45_release_draft.R`（包装 `R/U38c_release_draft.R`、`R/U37_release_draft.R`、")
U45X <- c("src <- rep1(src, 'DRAFT <- \"C:/mover/public_release_draft\"', 'DRAFT <- \"C:/mover/release/public_release_r4\"')")
k <- grep("^v <- append\\(v, U38C, ", h); stopifnot(length(k) == 1)
h <- append(h, "v <- append(v, U45X, after = grep('^eval[(]parse[(]text = src', v)[1] - 1)   # U45：草稿目录改为 C:/mover/release/public_release_r4（r3 的目录不动）", after = k)
eval(parse(text = h, encoding = "UTF-8"))
stopifnot(DRAFT == "C:/mover/release/public_release_r4", TAG == "u45-release-r4")

# ---------- 3. 生成之后：README 一节、MANIFEST、再扫描、核对 ----------
RD <- file.path(DRAFT, "README_draft.md"); rd <- readLines(RD, encoding = "UTF-8", warn = FALSE); kr <- which(rd == "## Registrations"); stopifnot(length(kr) == 1)
U4X <- c("## Post-registration correction and post hoc analyses after draft v8c (U42–U44)", "",
  "Exposure data only; no outcome data are read by U43 or U44. Results are reported in the Supplementary Material; this README gives methods and run instructions only.", "",
  "| Stage | What it does | Scripts | Tags |", "|---|---|---|---|",
  "| Correction of `m_segments_d3` (U42; plan `protocol/U42_plan.md`) | Corrects the carry-forward of cuff values in the last minute of a valid five-minute median window: a cuff value is not carried forward when that whole minute is covered by a valid median that is higher than it. Only the five-minute-median combinations of Module M and the post hoc analyses built on them are affected; the frozen version remains at tag `v3-prereal-freeze-r2`. | `R/U28_lib_m.R` (corrected function), `R/U42_*`; check V42 in `99_verify.R` | `u42-d3fix-code-r1` (corrected code), `u42-d3fix-r1` (reruns) |",
  "| Data feasibility inventory (U43; plan `protocol/U43_plan.md`) | Counts from exposure data: arterial-line records with full reference coverage, window lengths, and recording intervals of cuff readings in MOVER patients outside the study cohorts. | `R/U43_feasibility.R`, `R/U43_run.sh` | `u43-r1` |",
  "| Masking stress test (U44, post hoc; plan frozen as `protocol/U44_plan.md`; presentation commitment `protocol/U44_presentation_commitment.md`, both committed before any result) | Applies masks, including cuff recording times taken from other MOVER patients, to reconstructed arterial reference records; reruns the specification algorithm on the arterial source alone with carry-forward limits of 1–15 minutes; compares the masked three-state classification with the reference. Masks are generated in batches of 50 cases with checkpoints and stored as tables; all carry-forward limits read the same masks. | Library `R/U44_lib.R`; driver `R/U44_run.R` with `R/U44_report.R` and `R/U44_finalize.R`; background driver `R/U44_run.sh`; synthetic tests `tests/test_U44.R`, `tests/smoke_U44_report.R` | `u44-code-dev-r1`, `u44-devrun-r1`, `u44-plan-r1`, `u44-present-r1`, `u44-prereal-r1`, `u44-r1` |", "",
  "**Running U44.**", "",
  "- Synthetic tests (no data needed): `Rscript --vanilla tests/test_U44.R out.md`. In the development repository the frozen timing functions are exported from tag `u42-d3fix-code-r1` with `git show`; in this package (no git history) set `U44_FROZEN_LOCAL=1`, so that the copies of `R_exposure_engine.R`, `U_moduleA_engine.R` and `R/U28_lib_m.R` in the package (identical to that tag) are used: `U44_FROZEN_LOCAL=1 Rscript --vanilla tests/test_U44.R out.md`. Two independent runs give byte-identical output.",
  "- With data access: `bash R/U44_run.sh precheck` (development-set checks: batched and unbatched runs must be byte-identical), then `bash R/U44_run.sh formal` (two independent runs, then `R/U44_finalize.R` compares them and writes the report). Adapt the project and R paths at the top of `R/U44_run.sh`.",
  "- The runs stop without reporting results if, under a 1-minute carry-forward limit, any masked replicate does not contain the reference value; if the unmasked records do not reproduce the reference under limits of 2–15 minutes; if any replicate violates monotonicity across carry-forward limits; if the registered Module M results are not reproduced; or if the two runs differ.", "")
rd <- append(rd, U4X, after = kr - 1); con <- file(RD, "wb"); writeLines(enc2utf8(rd), con, sep = "\n", useBytes = TRUE); close(con)
fin <- list.files(DRAFT, recursive = TRUE, all.files = TRUE, no.. = TRUE); fin <- setdiff(fin, "MANIFEST.md5")
writeLines(sprintf("%s  %s", unname(tools::md5sum(file.path(DRAFT, fin))), fin), file.path(DRAFT, "MANIFEST.md5"), useBytes = TRUE)
S3 <- release_scan(DRAFT); S3$prob <- S3$hits[!ALLOW(S3$hits), ]; S3$allow <- S3$hits[ALLOW(S3$hits), ]
NEED <- c("R/U28_lib_m.R", "R/U42_lib.R", "R/U42_rerun.sh", "R/U42_old_vs_new.R", "R/U43_feasibility.R", "R/U43_run.sh", "R/U44_lib.R", "R/U44_run.R", "R/U44_report.R", "R/U44_finalize.R", "R/U44_run.sh",
          "R/U45_prescan.R", "R/U45_release_draft.R", "tests/test_U44.R", "tests/smoke_U44_report.R", "protocol/U42_plan.md", "protocol/U43_plan.md", "protocol/U44_plan.md", "protocol/U44_presentation_commitment.md")
NEED <- NEED[NEED %in% git("ls-tree", "-r", "--name-only", TAG)]
fz <- c("R_exposure_engine.R", "U_moduleA_engine.R", "R/U28_lib_m.R")
fz_same <- vapply(fz, function(f) { tf <- tempfile(); on.exit(unlink(tf)); stopifnot(system2("git", c("show", paste0("u42-d3fix-code-r1:", f)), stdout = tf) == 0)
  unname(tools::md5sum(tf)) == unname(tools::md5sum(file.path(DRAFT, f))) }, TRUE)
fin2 <- list.files(DRAFT, recursive = TRUE, all.files = TRUE, no.. = TRUE)
bad_dirs <- fin2[grepl("^(derived_local|vitaldb_local|data)/", fin2)]; osafe <- fin2[grepl("^output_safe/", fin2)]
yn <- function(b) if (isTRUE(b)) "是" else "**否**"
P <- c("# U45：公开代码包 r4 生成之后的核对", "",
  sprintf("生成时间：%s。脚本 `R/U45_release_draft.R`（tag `%s`）。草稿目录 `%s`，只在本机，没有上传。整个草稿的扫描报告见 `output_safe/U45_release_scan.md`（README 加节之前）；本文件是加节之后的再扫描与核对。", format(Sys.time(), "%Y-%m-%d %H:%M"), TAG, DRAFT), "",
  sprintf("- README 在「## Registrations」之前加了一节「Post-registration correction and post hoc analyses after draft v8c (U42–U44)」（%d 行；只写做法、脚本、运行方式与 tag，不写结果数字）。MANIFEST.md5 已重算（%d 个文件）。", length(U4X), length(fin)),
  sprintf("- 加节之后对整个草稿再扫描：**问题 %d 处**；已知、允许 %d 处（口令的变量说明 %d 处，盘符与 Git Bash 路径 %d 处）；标识符取值 %s 个只在内存中比对。", nrow(S3$prob), nrow(S3$allow), sum(S3$allow$rule == "passphrase"), sum(S3$allow$rule != "passphrase"), format(S3$n_ids, big.mark = ",")),
  sprintf("- 新增各阶段的文件都在草稿中：%s（%d 个：%s）。", yn(all(NEED %in% fin2)), length(NEED), paste(sprintf("`%s`", NEED), collapse = "、")),
  sprintf("- 三个计时文件与 tag `u42-d3fix-code-r1` 逐字节相同：%s（%s）。", yn(all(fz_same)), paste(sprintf("`%s` %s", fz, ifelse(fz_same, "相同", "**不同**")), collapse = "、")),
  sprintf("- 草稿中没有 `derived_local/`、`vitaldb_local/` 或数据文件夹：%s。`output_safe/` 中只有 r3 已有的汇总输入：%s。", yn(!length(bad_dirs)), if (length(osafe)) paste(sprintf("`%s`", osafe), collapse = "、") else "（无）"),
  if (nrow(S3$prob)) c("", "**再扫描的问题：**", sprintf("- `%s`｜%s / %s 第 %s 行", S3$prob$file, S3$prob$cat, S3$prob$rule, S3$prob$line)) else NULL)
writeLines(P, file.path(OUT_DIR, "U45_release_post.md"), useBytes = TRUE)
cat(sprintf("U45 release r4: %d files; second-pass problems %d; needed files present %s; frozen timing files identical %s\n", length(fin2), nrow(S3$prob), all(NEED %in% fin2), all(fz_same)))
