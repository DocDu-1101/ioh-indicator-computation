# ============================================================
# U72（v18 试组装第 7 步；v18 待改清单第 10 条）：代码仓库的干净版本 → 项目文件夹旁的 ioh-indicator-computation（新文件夹，git init；不推送、不登录、不碰作者的 GitHub 账号）
#   路径由项目根目录拼出（补充 02 第六节 2）：项目文件夹的上一级 UP 下的 ioh-indicator-computation 与 release/public_release_r7；不写死绝对路径与用户名
#   底子：v17 的公开代码包 r7（UP/release/public_release_r7，先按其 MANIFEST.md5 核对每个文件）；不复制开发仓库的历史
#     r7 中不放入：LICENSE_待作者选择.md（许可证等作者定）、README_draft.md（换为英文 README.md）、MANIFEST.md5（重算）、reproduce/README_作者复跑.md（给作者的中文复跑说明）
#   补进 r7（tag u69-release-r7）之后加的：计划（protocol/U68b_plan.md、U71_plan.md 与三份补充说明）、脚本（R/U68b_*、R/U69_* 三个、R/U71_*、R/U72_*、manuscript/_u68b_build/U68b_run.sh）、
#     合成测例（manuscript/v4_input/U68b_cases/、U68b_expected/）、更新后的 99_verify.R 与 deviations.md；补充 02 第一节 1 (c)：output_safe/U42_impact_counts.md（汇总报告，计数 1–10 已遮蔽，没有逐例信息）。
#     不放入：作者手算表、U71 的任何输出与逐例值、derived_local、其余 output_safe 的报告、稿件文件。这些文件取自开发仓库当前提交（HEAD），断言工作区与 HEAD 相同
#   写 README.md（英文：内容、数据获取、各目录的用途、与论文各节的对应；补充 02 第六节 2 的绝对路径一段）、TAGS.md（S2 引用的 tag 与 U71 的 tag：提交号、日期取自 git、说明）
#   核对（只列出，不补造）：补充材料 v18-pre 的 S2 中写到的文件路径在干净版本中是否都在；只在本机有意义的绝对路径（路径前缀的类别与其中的 Windows 用户名，运行时检出）；文件名中的汉字。标识符扫描另由 R/U72_id_rescan.R repo 做
#   git：build = init、add -f（r7 的 .gitignore 排除 *.csv、*.txt，合成测例与图的数据也要放入）、一次本地提交；update = 在已有的干净版本上覆盖更新的文件、重写 README 与 TAGS、再一次本地提交（不删文件）；不设远程
#   清单：manuscript/submission/10_records_internal/代码仓库清单_v18试组装.md（每个文件的路径、大小、MD5；扫描结果在扫描之后由本脚本 inventory 补写）
#   运行：Rscript --vanilla R/U72_repo.R build | update；扫描之后 Rscript --vanilla R/U72_repo.R inventory
# ============================================================
MODE <- commandArgs(TRUE)[1]; stopifnot(MODE %in% c("build", "update", "inventory"))
md5 <- function(f) unname(tools::md5sum(f)); rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
ROOT <- normalizePath(".", winslash = "/"); UP <- dirname(ROOT); stopifnot(file.exists(file.path(ROOT, "99_verify.R")))
RD <- file.path(UP, "ioh-indicator-computation"); R7 <- file.path(UP, "release", "public_release_r7"); HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
INV <- file.path("manuscript", "submission", "10_records_internal", if (length(commandArgs(TRUE)) >= 2) commandArgs(TRUE)[2] else "代码仓库清单_v18试组装.md");   # 补充 04、05：清单另存新一版时给出新文件名（旧清单不覆盖）
 REC <- file.path("manuscript", "_v18_build", "U72_repo_record.rds")
git1 <- function(...) system2("git", c("-c", "core.quotepath=off", ...), stdout = TRUE)
EXTRA_OUT <- "output_safe/U42_impact_counts.md"                                                            # 补充 02 第一节 1 (c)
if (MODE %in% c("build", "update")) {
  if (MODE == "build") {
    # 第 1 次运行（19:12，提交 429959c 的本脚本）在复制完文件之后、写 README 时停下（README 的日期用了 %B，中文系统下月份名为汉字，汉字断言不通过）；880 个文件已复制，还没有 git init。
    #   不删文件：目录非空时接着做——已有的文件都必须属于本次应复制的范围；只来自 r7 的文件 MD5 必须与 r7 相同；开发仓库的文件一律用当前提交的版本覆盖；README.md、TAGS.md 重写；已有 .git 时停下
    RESUME <- dir.exists(RD) && length(list.files(RD, all.files = TRUE, no.. = TRUE)) > 0
    if (RESUME && dir.exists(file.path(RD, ".git"))) stopifnot(system2("git", c("-C", RD, "rev-parse", "--verify", "-q", "HEAD"), stdout = FALSE) != 0)   # 已 git init 而还没有提交时可接着做；README.md、TAGS.md 若已写过，下面重写（覆盖）
  } else {
    RESUME <- TRUE                                                                                       # update：干净版本必须已有提交，且工作区干净
    stopifnot(dir.exists(file.path(RD, ".git")), system2("git", c("-C", RD, "rev-parse", "--verify", "-q", "HEAD"), stdout = FALSE) == 0, length(system2("git", c("-C", RD, "status", "--porcelain"), stdout = TRUE)) == 0)
  }
  # ---------- r7：先核对 MANIFEST ----------
  MF <- rd(file.path(R7, "MANIFEST.md5")); mh <- substr(MF, 1, 32); mp <- substring(MF, 35)
  F7 <- list.files(R7, recursive = TRUE, all.files = TRUE); stopifnot(setequal(F7, c(mp, "MANIFEST.md5")), identical(unname(md5(file.path(R7, mp))), mh))
  DROP7 <- c("LICENSE_待作者选择.md", "README_draft.md", "MANIFEST.md5", "reproduce/README_作者复跑.md"); stopifnot(all(DROP7 %in% F7))
  K7 <- setdiff(F7, DROP7)
  # ---------- r7 之后加的 ----------
  CH <- git1("diff", "--name-status", "u69-release-r7", "HEAD"); CH <- do.call(rbind, strsplit(CH, "\t")); colnames(CH) <- c("s", "p")
  pick <- CH[CH[, "s"] %in% c("A", "M") & (grepl("^protocol/(U68b_plan|U71_plan|U71_plan_addendum_0[1-3])[.]md$", CH[, "p"]) | grepl("^R/(U68b_|U71_|U69_release_note|U69_semantic_title|U69_submission_check_ar4)", CH[, "p"]) |
    grepl("^manuscript/v4_input/U68b_(cases|expected)/", CH[, "p"]) | CH[, "p"] %in% c("99_verify.R", "deviations.md", "manuscript/_u68b_build/U68b_run.sh")), "p"]
  U72F <- git1("ls-files", "R/U72_*"); stopifnot(length(U72F) >= 10)
  XO <- if (MODE == "update") EXTRA_OUT else character()                                                   # build（第 1 次）时没有这个文件
  if (length(XO)) stopifnot(identical(git1("ls-files", XO), XO))
  ADD <- sort(unique(c(pick, U72F, XO))); stopifnot(!any(grepl("作者手算|derived_local", ADD)), all(!startsWith(ADD, "output_safe/") | ADD %in% XO), system2("git", c("diff", "--quiet", "HEAD", "--", ADD)) == 0)
  # ---------- 复制 ----------
  dir.create(RD, showWarnings = FALSE)
  if (RESUME) { F0 <- setdiff(list.files(RD, recursive = TRUE, all.files = TRUE), c("README.md", "TAGS.md")); F0 <- F0[!startsWith(F0, ".git/")]; stopifnot(all(F0 %in% union(K7, ADD)))
    o7 <- setdiff(intersect(F0, K7), ADD); stopifnot(identical(unname(md5(file.path(RD, o7))), unname(md5(file.path(R7, o7)))))
    cat(sprintf("%s: %d files present (%d from r7 only, MD5 same as r7; %d from the development repository, replaced by the current commit)\n", if (MODE == "update") "update" else "resume", length(F0), length(o7), length(intersect(F0, ADD)))) }
  cp <- function(src, dst) { dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE); stopifnot(file.copy(src, dst, overwrite = FALSE, copy.date = TRUE)) }
  for (f in K7) if (!(RESUME && file.exists(file.path(RD, f)))) cp(file.path(R7, f), file.path(RD, f))
  REPL <- intersect(ADD, K7); CHG <- character()
  for (f in ADD) { d <- file.path(RD, f); if (file.exists(d)) { if (md5(d) != md5(f)) CHG <- c(CHG, f); stopifnot(file.copy(f, d, overwrite = TRUE)) } else { CHG <- c(CHG, f); cp(f, d) } }   # r7 中已有、之后改过的（99_verify.R、deviations.md）换为当前版本
  stopifnot(all(md5(file.path(RD, ADD)) == md5(ADD)))
  # ---------- README.md ----------
  RM <- rd(file.path(R7, "README_draft.md")); HEADC <- git1("rev-parse", "--short", "HEAD")
  r1 <- function(a, b) { k <- grep(a, RM, fixed = TRUE); stopifnot(length(k) == 1); RM[k] <<- sub(a, b, RM[k], fixed = TRUE) }
  r1("# Analysis code: measurement robustness and outcome validity of the 15-minute intraoperative hypotension quality indicator",
     "# ioh-indicator-computation: analysis code for \"How computation rules and record coverage affect a 15-minute quality indicator for intraoperative hypotension\"")
  r1("> **Draft, not yet released.** Prepared on 7 November 2026 from tag `u69-release-r7` (commit 200c72e) of the authors' development repository. Items marked **[AUTHOR]** must be completed by the authors before release.",
     sprintf("> **Prepared for submission; not yet public.** This clean copy was prepared on %s from the authors' development repository (commit %s, draft v18 of the paper): the code package of draft v17 (tag `u69-release-r7`, commit 200c72e) with the plans, scripts and synthetic test cases added since. The development history is not included; the tags cited in the paper are listed with their commits and dates in `TAGS.md`. Items marked **[AUTHOR]** must be completed by the authors before release.",
       sprintf("%d %s %s", as.integer(format(Sys.Date(), "%d")), month.name[as.integer(format(Sys.Date(), "%m"))], format(Sys.Date(), "%Y")), HEADC))   # 英文月份（%B 在中文系统下是汉字）
  r1("| `reproduce/` | One-command re-run of the registered analyses and the later post hoc analyses from a fresh clone, with a PASS/FAIL hash comparison (instructions for the authors in Chinese: `README_作者复跑.md`) |",
     "| `reproduce/` | One-command re-run of the registered analyses and the later post hoc analyses from a fresh clone, with a PASS/FAIL hash comparison |")
  r1("No licence has been chosen yet: see `LICENSE_待作者选择.md` (placeholder; **[AUTHOR]** to choose). Until a licence is added, no licence is granted.", "No licence has been chosen yet (**[AUTHOR]** to choose; MIT is suggested). Until a licence is added, no licence is granted.")
  if (MODE == "update") {                                                                                  # 补充 02 第六节 2：绝对路径一段（英文取自补充 02 的代码块，原样），放在 Setting up 一节末尾
    B2 <- rd(file.path("manuscript", "v18_input", "给ClaudeCode的指令_v18试组装_补充02_20261115.md")); stopifnot(md5(file.path("manuscript", "v18_input", "给ClaudeCode的指令_v18试组装_补充02_20261115.md")) == "3bd1048519fafc3f8788cca4215bf02f")
    a6 <- which(B2 == "## 六、干净代码仓库"); b6 <- which(startsWith(B2, "## 七、")); fz <- which(grepl("^ *```", B2) & seq_along(B2) > a6 & seq_along(B2) < b6); stopifnot(length(a6) == 1, length(b6) == 1, length(fz) == 2, fz[2] == fz[1] + 2)
    ABSP <- trimws(B2[fz[1] + 1]); stopifnot(startsWith(ABSP, "Some files frozen with the registered analysis contain absolute paths"), endsWith(ABSP, "set the paths in config.R before running the code."))
    kst <- which(RM == "## Structure"); stopifnot(length(kst) == 1, RM[kst - 1] == ""); RM <- append(RM, c(ABSP, ""), after = kst - 1L)
  }
  kreg <- which(RM == "## Registrations"); stopifnot(length(kreg) == 1)
  NEWSEC <- c("## Hand calculation by the first author, targeted check of study records, and draft v18 assembly (U68b, U71, R30)", "",
    "U68b uses synthetic data only. U71 compares the first author's recomputation of six study cases from the raw database records with sealed program values; its case keys, times and per-case values are not included in this repository. Results are reported in the paper's Supplement S2.8; this README gives methods and run instructions only.", "",
    "| Stage | What it does | Scripts | Tags |", "|---|---|---|---|",
    "| Hand calculation by the first author (U68b, method check, synthetic data only; plan `protocol/U68b_plan.md`, committed before the code was written) | The first author calculated three new synthetic exposure cases by hand; the record was committed before the frozen functions were run twice; the program values, committed before the sealed expected values were opened, were compared with the expected values and with the first author's record | `R/U68b_run_A.R`, `R/U68b_finalize.R`, `R/U68b_compare.R`, `manuscript/_u68b_build/U68b_run.sh` | `u68b-plan-r1`, `u68b-author-r1`, `u68b-program-r1`, `u68b-r1` |",
    "| Targeted check of study records (U71; plan `protocol/U71_plan.md` with three addenda, committed before the first author's record was fixed) | Selects six study cases within strata, seals the program values for them, and checks the plan and the frozen code before the comparison | `R/U71_select.R`, `R/U71_program_values.R`, `R/U71_r27b_precheck.R`, `R/U71_r27e_precheck.R`, `R/U71_r27f_precheck.R`, `R/U71_s14_counts.R` | `u71-plan-r1`, `u71-select-r1`, `u71-sealed-r1`, `u71-plan-add1` to `u71-plan-add3` |",
    "| Draft v18 assembly (R30) | Assembles and checks the main text, figures, Supplementary Digital Content, online archive and reporting checklists of draft v18, and prepares this clean copy | `R/U72_*.R`, `R/U72_*.ps1` | see `TAGS.md` |", "",
    "- **Running U68b** (no data access needed): `Rscript R/U68b_run_A.R derived_local/U68b/run1` and again with `run2`, then `Rscript --vanilla R/U68b_finalize.R` and `Rscript --vanilla R/U68b_compare.R`. The synthetic inputs are in `manuscript/v4_input/U68b_cases/`; the expected values and their derivation are in `manuscript/v4_input/U68b_expected/`. The first author's hand-calculation record is not included.",
    "", "## Correspondence to the paper", "",
    "| Paper | Code |", "|---|---|",
    "| Q1: computation rules and determinability (Methods and Results; Table 2; Fig. 2) | Module M of the frozen version 3.0 code (`R/U28_lib_m.R`, `R/U28_m.R`); case pools (U35), masking stress test (U42–U44), indeterminate and excluded cases (U65, U67) |",
    "| Q2: reclassification and outcome (Fig. 3) | Module L of the frozen version 3.0 code (`R/U28_lib_l.R`, `R/U28_l.R`); bootstrap diagnosis and sensitivity (U29c, U29d) |",
    "| Q3: confirmatory hypotheses (Supplement S10) | Module C1 of the frozen version 3.0 code (`R/U28_lib_c1.R`, `R/U28_c1.R`); event count and power simulation (U27) |",
    "| Table 1, Figure 1 | `R/U29d_figures.R` and the scripts of the manuscript assembly of each draft (`R/U46_figures.R`, `R/U69_figure1.R`) |",
    "| Supplement S1–S12 | Section S2 lists the tags and checks; sections S7 and S8 cite the code lines of each definition |", "")
  RM <- append(RM, NEWSEC, after = kreg - 1L)
  kno <- which(RM == "## Licence"); stopifnot(length(kno) == 1)
  NOTIN <- if (MODE == "update") "Also not included in this clean copy: the first author's hand-calculation records (U68b, U71), all outputs of U71, the internal reports in `output_safe/` apart from those of the code package r7 and `output_safe/U42_impact_counts.md` (cited in Supplement S2.8; counts below 11 suppressed), the manuscript files, and the instructions for the authors in Chinese (`reproduce/`)." else
    "Also not included in this clean copy: the first author's hand-calculation records (U68b, U71), all outputs of U71, the internal reports in `output_safe/` apart from those of the code package r7, the manuscript files, and the instructions for the authors in Chinese (`reproduce/`)."
  RM <- append(RM, c(NOTIN, ""), after = kno - 2L)
  stopifnot(!any(grepl(HANX, RM)), !any(grepl("README_draft|LICENSE_", RM)))
  writeLines(RM, file.path(RD, "README.md"), useBytes = TRUE)
  # ---------- TAGS.md ----------
  TG <- rd(file.path("manuscript", "_v18_build", "U72_s2_tags.txt")); TG <- unique(c(TG, "u69-release-r7", "u71-plan-r1", "u71-select-r1", "u71-sealed-r1"))
  S <- rd(file.path("manuscript", "supplement_v18pre.md")); s22 <- S[grepl("^\\| `[^`]+` \\| [0-9a-f]{7}|^\\| `[^`]+` \\| this draft", S)]
  if (MODE == "update") stopifnot("u70-r1" %in% TG, any(startsWith(s22, "| `u70-r1` |")))                   # 补充 02 第四节 4
  MEAN <- setNames(trimws(vapply(strsplit(s22, " | ", fixed = TRUE), `[`, "", 4)), sub("^\\| `([^`]+)`.*$", "\\1", s22)); MEAN <- sub(" \\|$", "", MEAN)
  EXTRA <- c(`ms-draft-v4-pre2` = "Draft v4 (its tables and figures were regenerated in the clean-environment reproduction; Supplement S2.6)", `ms-draft-v8-pre` = "Draft v8",
    `ms-draft-v8b-pre` = "Draft v8b (supplementary material split into a core file and the online archive)", `ms-draft-v8c-pre` = "Draft v8c",
    `u29b-checks-r1` = "Post-registration checks U29b (code and exposure data only; Supplement S11.2)", `u36-release-r1` = "Draft public code package r1 (prepared locally, not released)",
    `u36-release-r2` = "Draft public code package r2 (prepared locally, not released)", `u37-release-r1` = "Draft public code package of draft v8b (prepared locally, not released)",
    `v3-prereal-freeze` = "Version 3.0 code freeze (first freeze; differs from v3-prereal-freeze-r2 only in the protocol text)",
    `u69-release-r7` = "Draft public code package r7 of draft v17 (prepared locally, not released); base of this clean copy",
    `u71-plan-r1` = "Targeted check of study records (U71): plan committed (protocol/U71_plan.md)", `u71-select-r1` = "U71: selection of the six study cases committed (case keys not included here)",
    `u71-sealed-r1` = "U71: program values for the six cases sealed (not included here)",
    `u71-plan-add1` = "U71: addendum 01 to the plan (window start; carry-forward of cuff values in five-minute median windows), committed before the first author's record was fixed",
    `u71-plan-add2` = "U71: addendum 02 (equal cuff and median values follow an implementation convention not stated in the protocol), committed before the first author's record was fixed",
    `u71-plan-add3` = "U71: addendum 03 (agreement defined before the program values were opened; comparison on a copy of the first author's record), committed before the first author's record was fixed")
  DESC <- vapply(TG, function(t) if (!is.na(MEAN[t])) MEAN[[t]] else if (!is.na(EXTRA[t])) EXTRA[[t]] else NA_character_, ""); if (anyNA(DESC)) stop("没有说明的 tag：", paste(TG[is.na(DESC)], collapse = " "))
  CI <- t(vapply(TG, function(t) c(git1("log", "-1", "--format=%h", t, "--"), git1("log", "-1", "--format=%cd", shQuote("--date=format:%Y-%m-%d %H:%M"), t, "--")), c("", "")))   # 用 git log 取提交号与时间（log 自动解引用 tag）
  o <- order(CI[, 2], TG); DESC <- gsub("Supplementary Material S", "Supplement S", DESC, fixed = TRUE)
  TAGS <- c("# Tags of the development repository cited in the paper", "",
    "The analyses were developed in a private repository whose history is not published here. The paper (Supplement S2) cites the tags below; each row gives the commit and the commit time (Taipei time, UTC+8) read from that repository with git, and the meaning of the tag. Commits made after a tag are not listed.", "",
    "| Tag | Commit | Date (UTC+8) | Meaning |", "|---|---|---|---|", sprintf("| `%s` | %s | %s | %s |", TG[o], CI[o, 1], CI[o, 2], DESC[o]))
  stopifnot(!any(grepl(HANX, TAGS))); writeLines(TAGS, file.path(RD, "TAGS.md"), useBytes = TRUE)
  # ---------- 核对：S2 的路径、绝对路径（前缀类别与用户名，运行时检出）、文件名中的汉字 ----------
  a <- which(startsWith(S, "## S2. ")); b <- which(startsWith(S, "## S3. ")); T2 <- S[a:(b - 1)]
  P <- unique(unlist(regmatches(T2, gregexpr("(?<![A-Za-z0-9_./-])(?:protocol|R|output_safe|manuscript|tests|reproduce)/[A-Za-z0-9_./-]*[A-Za-z0-9_]|(?<![A-Za-z0-9_./-])[A-Za-z0-9_]+\\.(?:R|md|ps1|sh|zip|csv)\\b", T2, perl = TRUE))))
  P <- sub("[.]$", "", P); FR <- list.files(RD, recursive = TRUE, all.files = TRUE); FR <- FR[!startsWith(FR, ".git/")]
  exists_in <- function(p) if (grepl("/", p)) p %in% FR || any(startsWith(FR, paste0(p, "/"))) else any(basename(FR) == p)
  PE <- vapply(P, exists_in, TRUE)
  TXT <- FR[tolower(tools::file_ext(FR)) %in% c("r", "md", "ps1", "sh", "txt", "csv", "json", "lock", "py", "rprofile", "gitignore", "renvignore", "") & file.size(file.path(RD, FR)) < 2e7]
  UN <- Sys.getenv("USERNAME"); stopifnot(nzchar(UN))                                                       # 本机的 Windows 用户名（运行时读取，不写进脚本）
  DRV <- "(?<![A-Za-z])[A-Za-z]:[/\\\\][A-Za-z]"; GB <- "(?<![A-Za-z0-9_.~-])/[a-z]/[A-Za-z][A-Za-z0-9_.-]*/"     # Windows 盘符路径；Git Bash 的 /c/… 写法
  PFX <- "(?<![A-Za-z])[A-Za-z]:[/\\\\][^/\\\\\\s\"'`)|;,*]+(?:[/\\\\][^/\\\\\\s\"'`)|;,*]+)?|(?<![A-Za-z0-9_.~-])/[a-z]/[A-Za-z][A-Za-z0-9_.-]*(?:/[A-Za-z0-9_.-]+)?"
  cat1 <- function(p) { p <- gsub("\\\\", "/", p); z <- strsplit(p, "/", fixed = TRUE)[[1]]; z <- z[nzchar(z)]
    if (grepl("^[A-Za-z]:$", z[1])) { d <- toupper(z[1]); if (length(z) >= 2 && tolower(z[2]) == "users") paste0(d, "/Users/", if (length(z) >= 3) z[3] else "") else paste0(d, "/", z[2]) }
    else { d <- paste0("/", z[1]); if (length(z) >= 2 && tolower(z[2]) == "users") paste0(d, "/Users/", if (length(z) >= 3) z[3] else "") else paste0(d, "/", z[2]) } }
  AB <- lapply(TXT, function(f) { x <- tryCatch(rd(file.path(RD, f)), error = function(e) character()); k <- grepl(DRV, x, perl = TRUE) | grepl(GB, x, perl = TRUE) | grepl(UN, x, fixed = TRUE)
    if (!any(k)) return(NULL); pf <- unique(vapply(unlist(regmatches(x[k], gregexpr(PFX, x[k], perl = TRUE))), cat1, "")); list(file = f, lines = sum(k), pf = pf, un = any(grepl(UN, x, fixed = TRUE))) })
  AB <- AB[!vapply(AB, is.null, TRUE)]
  ABS <- if (length(AB)) data.frame(file = vapply(AB, `[[`, "", "file"), lines = vapply(AB, `[[`, 0L, "lines"), stringsAsFactors = FALSE) else NULL
  PREF <- if (length(AB)) { v <- unlist(lapply(AB, `[[`, "pf")); tb <- table(v); setNames(as.integer(tb), names(tb)) } else integer()
  UNAMES <- unique(c(sub("^.*/Users/", "", names(PREF)[grepl("/Users/.+", names(PREF))]), if (any(vapply(AB, `[[`, TRUE, "un"))) UN))
  HANF <- FR[grepl(HANX, FR)]
  R0 <- if (file.exists(REC)) readRDS(REC) else list()
  saveRDS(c(list(K7 = K7, DROP7 = DROP7, ADD = ADD, REPL = REPL, P = P, PE = PE, ABS = ABS, PREF = PREF, UNAMES = UNAMES, HANF = HANF, HEADC = HEADC, TG = TG, CHG = CHG, MODE = MODE), R0[c("RC", "NR", "RC1")[c("RC", "NR", "RC1") %in% names(R0)]]), REC)
  # ---------- git ----------
  owd <- setwd(RD); on.exit(setwd(owd), add = TRUE)
  if (MODE == "build") stopifnot(system2("git", c("init", "-q")) == 0)
  stopifnot(system2("git", c("add", "-f", ".")) == 0)                                                      # -f：r7 的 .gitignore 排除的合成测例与图的数据也放入
  msg <- tempfile(fileext = ".txt")
  writeLines(c(if (MODE == "build") sprintf("Clean copy for submission (draft v18): code package r7 with the plans, scripts and synthetic test cases added since; development commit %s", HEADC) else
      sprintf("Update for draft v18 (addendum 02): current scripts, output_safe/U42_impact_counts.md and a README note on absolute paths in frozen files; development commit %s", HEADC), "", "Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>"), msg, useBytes = TRUE)
  ID <- c(system2("git", c("-C", owd, "config", "user.name"), stdout = TRUE), system2("git", c("-C", owd, "config", "user.email"), stdout = TRUE)); stopifnot(length(ID) == 2, all(nzchar(ID)))   # 提交者：与开发仓库相同（运行时读取，只用于这一次提交，不写配置）
  stopifnot(system2("git", c("-c", shQuote(paste0("user.name=", ID[1])), "-c", shQuote(paste0("user.email=", ID[2])), "commit", "-q", "-F", msg)) == 0); RC <- system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE); NR <- system2("git", c("remote"), stdout = TRUE); setwd(owd)
  x <- readRDS(REC); if (MODE == "update") x$RC1 <- if (!is.null(R0$RC1)) R0$RC1 else R0$RC; x$RC <- RC; x$NR <- NR; saveRDS(x, REC)
  cat(sprintf("repo %s: %d files (r7 %d kept, %d dropped; added/updated %d, changed now %d); commit %s; remotes %d; S2 paths %d (missing %d); absolute-path files %d; prefixes %d; Han file names %d\n",
    MODE, length(FR), length(K7), length(DROP7), length(ADD), length(CHG), RC, length(NR), length(P), sum(!PE), if (is.null(ABS)) 0 else nrow(ABS), length(PREF), length(HANF)))
} else {
  x <- readRDS(REC); SC <- rd(file.path("output_safe", "U72_repo_scan.md")); FR <- list.files(RD, recursive = TRUE, all.files = TRUE); FR <- FR[!startsWith(FR, ".git/")]
  ok_scan <- any(SC == "结论：所有对象都没有命中。")
  st <- system2("git", c("-C", RD, "status", "--porcelain"), stdout = TRUE); LOGR <- system2("git", c("-C", RD, "log", shQuote("--format=%h %cd"), shQuote("--date=format:%Y-%m-%d %H:%M:%S")), stdout = TRUE); stopifnot(length(LOGR) >= 1)   # 含空格的参数都要加引号
  L <- c("# 代码仓库清单（v18 试组装；R/U72_repo.R 自动生成）", "",
    sprintf("生成：%s。位置：`%s`（git init；本地提交 %s；没有远程，没有推送）。来源：公开代码包 r7（`%s`，按其 MANIFEST.md5 逐个核对）与开发仓库提交 %s 中 r7 之后加的计划、脚本与合成测例%s。", format(Sys.time(), "%Y-%m-%d %H:%M"), RD,
      paste(LOGR, collapse = "；"), R7, x$HEADC, if (EXTRA_OUT %in% x$ADD) sprintf("，以及 `%s`（补充 02 第一节 1 (c)：汇总报告，计数 1–10 已遮蔽，没有逐例信息）", EXTRA_OUT) else ""),
    sprintf("工作区与本地提交相同：%s；远程：%s", if (length(st) == 0) "是" else "**否**", if (length(x$NR)) paste(x$NR, collapse = "、") else "无"),
    { ids <- unique(system2("git", c("-C", RD, "log", "--all", shQuote("--format=%an %ae / %cn %ce")), stdout = TRUE)); sprintf("提交者身份（git log --all 中作者与提交者的姓名与邮箱，补充 05）：%d 种：%s", length(ids), paste(sprintf("`%s`", ids), collapse = "；")) }, "",
    "## 核对", "", sprintf("- 标识符扫描（R/U72_id_rescan.R repo，方法照 U58 A 节）：%s", if (ok_scan) "所有文件都没有命中" else "**有命中**（见 output_safe/U72_repo_scan.md）"),
    sprintf("- 补充材料 v18-pre 的 S2 中写到的文件路径 %d 个，在干净版本中都在：%s", length(x$P), if (all(x$PE)) "是" else sprintf("否，缺 %d 个（只列出，不补造）：%s", sum(!x$PE), paste(sprintf("`%s`", x$P[!x$PE]), collapse = "、"))),
    sprintf("- 只在本机有意义的绝对路径（Windows 盘符路径、Git Bash 的 /c/… 写法、本机用户名）：%s", if (is.null(x$ABS)) "没有" else sprintf("%d 个文件中有：%s", nrow(x$ABS), paste(sprintf("`%s`（%d 行）", x$ABS$file, x$ABS$lines), collapse = "、"))),
    sprintf("- 这些文件中出现的路径前缀（类别：文件数）：%s", if (length(x$PREF)) paste(sprintf("`%s`：%d", names(x$PREF), x$PREF), collapse = "、") else "没有"),
    sprintf("- 其中出现的 Windows 用户名：%s", if (length(x$UNAMES)) paste(sprintf("`%s`", x$UNAMES), collapse = "、") else "没有"),
    sprintf("- 文件名中有汉字的文件：%s", if (length(x$HANF)) paste(sprintf("`%s`", x$HANF), collapse = "、") else "没有"),
    sprintf("- 不放入的 r7 文件：%s", paste(sprintf("`%s`", x$DROP7), collapse = "、")), sprintf("- r7 中有、之后改过、换为当前版本的：%s", paste(sprintf("`%s`", x$REPL), collapse = "、")),
    if (!is.null(x$MODE) && x$MODE == "update") sprintf("- 本次更新（补充 02）改动或新加的文件 %d 个：%s", length(x$CHG), paste(sprintf("`%s`", x$CHG), collapse = "、")) else character(),
    "- 不含任何数据、derived_local、逐例输出；不含作者手算表与 U71 的任何输出；LICENSE 未放（等作者定，建议 MIT）", "",
    "## 文件（路径、大小、MD5）", "", "| 路径 | 字节 | MD5 |", "|---|---|---|", sprintf("| `%s` | %s | %s |", FR, format(file.size(file.path(RD, FR)), big.mark = ","), md5(file.path(RD, FR))))
  writeLines(L, INV, useBytes = TRUE); cat(sprintf("inventory: %d files; scan %s\n", length(FR), if (ok_scan) "0 hits" else "HITS"))
}
