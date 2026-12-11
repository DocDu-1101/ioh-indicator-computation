# ============================================================
# U68 B：结局与协变量的推导——冻结函数对合成测例的程序结果（计划 protocol/U68_plan.md 第 1.2、3 节，tag u68-plan-r1）
#   B1 结局：R/U28_data.R 的 mover_quantities() 中不读文件的推导语句（读文件与回手术室配对的三条不执行）→ 回手术室 = o3_given → 冻结的 c_outcomes()
#   B2 协变量：R/UC0_lib.R 的 uc0_read_dx()、uc0_covariates() 与 R/UC0b3_lib.R 的 uc0b3_any_malignancy() 中不读文件的语句；uc0b3_category()、uc0b3_group8()；
#      病例时长 = m_tm_mover() 的引擎时间窗长度，log 时长 = log(病例时长)（R/UC0b3_exposure.R 第 67 行）
#   冻结函数本身不改、不调用其读文件的语句；只读 manuscript/v4_input/U68_cases/ 中的合成文件（全部经由 rin() 读入）；不读任何真实数据，不设置真实模式口令
#   用法：Rscript R/U68_run_B.R derived_local/U68/<run1|run2>（调试：manuscript/_u68_build/dev<k>）
#   输出：U68_program_outcomes.csv、U68_program_covariates.csv、U68_run_B_log.md
# ============================================================
OUT <- gsub("\\\\", "/", commandArgs(TRUE)[1]); stopifnot(!is.na(OUT), grepl("^(derived_local/U68/run[12]|manuscript/_u68_build/dev[0-9]+)$", OUT))
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
CHK <- character()
if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("停止：U_REAL_OUTCOME 不为空") else CHK <- c(CHK, "- U_REAL_OUTCOME 为空")
IN <- "manuscript/v4_input/U68_cases"; INB <- normalizePath(IN, winslash = "/", mustWork = TRUE)
IN_FILES <- c("outcome_patients.csv", "covariate_cases.csv", "covariate_visit_dx.csv", "covariate_history_dx.csv")
rin <- function(f) { p <- normalizePath(file.path(IN, f), winslash = "/", mustWork = TRUE)
  if (!startsWith(p, paste0(INB, "/"))) stop("停止：输入路径不在 ", IN, "/ 之下：", f); p }
invisible(lapply(IN_FILES, rin))
CHK <- c(CHK, sprintf("- 输入路径检查通过：%d 个输入文件（%s）都在 `%s/` 之下；全部经由 rin() 读入", length(IN_FILES), paste(IN_FILES, collapse = "、"), IN))

FROZEN <- data.frame(path = c("config.R", "R/U28_lib_m.R", "R/U28_lib_c1.R", "R/U28_data.R", "R/UC0_lib.R", "R/UC0b_lib.R", "R/UC0b2_lib.R", "R/UC0b3_lib.R", "R/UC0b3_exposure.R"),
  tag = c("v3-prereal-freeze-r2", "u42-d3fix-r1", "v3-prereal-freeze-r2", "v3-prereal-freeze-r2", "c0b-exposure-r3", "c0b-exposure-r3", "c0b-exposure-r3", "c0b-exposure-r3", "c0b-exposure-r3"),
  use = c("source（parse_dt、NA_STRINGS）", "source（m_tm_mover）", "source（c_outcomes、G8、LOS_P）", "source；只执行 mover_quantities 函数体中不读文件的语句",
          "source；只执行 uc0_read_dx、uc0_covariates 中不读文件的语句", "source（UC0B_W、UC0B_ANY_*）", "source（uc0b2_prostatectomy）",
          "source（uc0b3_category、uc0b3_group8）；只执行 uc0b3_any_malignancy 中不读文件的语句", "只取第 67 行（log 时长）与第 76 行（g8）的原文"),
  md5 = c("3f3062ed9fdcf64b75d80a29684b69c3", "1afd9ab155700547bf5fc313752710ca", "0d3049c7553d297bb2eebdac72e2962d", "28ed836319211036edb621d3029b10ef",
          "5b295314d10793a054bea2b25df95e0b", "f0d4727de31bb0f186252627e5b3cbcf", "1705116a3e59327e7ce3672001142849", "506e4c4a2cc0903a9083d8f9fd09cf7b", "77b9b0a19a88dabe280069b4ba96e005"))
FROZEN$head <- unname(tools::md5sum(FROZEN$path)); stopifnot(identical(FROZEN$head, FROZEN$md5))
FROZEN$same_tag <- vapply(seq_len(nrow(FROZEN)), function(i) system2("git", c("diff", "--quiet", FROZEN$tag[i], "--", FROZEN$path[i])) == 0L, TRUE); stopifnot(all(FROZEN$same_tag))
source("config.R"); source("R/U28_lib_m.R"); source("R/U28_lib_c1.R"); source("R/U28_data.R")
source("R/UC0_lib.R"); source("R/UC0b_lib.R"); source("R/UC0b2_lib.R"); source("R/UC0b3_lib.R")
C0B3L <- readLines("R/UC0b3_exposure.R", encoding = "UTF-8")
stopifnot(endsWith(C0B3L[67], "log_dur = log(case_min))]"), identical(C0B3L[76], "d[, pnU := toupper(PRIMARY_PROCEDURE_NM)][, g8 := uc0b3_group8(pnU, proc_group, big)]"))
WARN <- character()
wcap <- function(label, expr) withCallingHandlers(expr, warning = function(w) { WARN <<- c(WARN, sprintf("%s：%s", label, conditionMessage(w))); invokeRestart("muffleWarning") })
dp <- function(s) paste(deparse(s, width.cutoff = 500L), collapse = " ")
# 冻结函数体中的语句：跳过的语句由断言确定（位置与内容），其余按原顺序在一个新环境中执行
stmts <- function(f, skip_pat, n_expect, skip_expect) { b <- as.list(body(f))[-1]; d <- vapply(b, dp, "")
  sk <- grepl(skip_pat, d); stopifnot(length(b) == n_expect, identical(which(sk), as.integer(skip_expect))); list(run = b[!sk], skipped = d[sk], kept = d[!sk]) }
run_in <- function(S, env, label) { v <- NULL; for (s in S$run) v <- wcap(label, eval(s, env)); v }

# ---------- B1 结局 ----------
op <- fread(rin("outcome_patients.csv"), select = c("pid", "procedure_group", "OUT_OR_DTTM", "HOSP_DISCH_TIME", "DISCH_DISP", "o3_given"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
stopifnot(!anyDuplicated(op$pid), all(op$procedure_group %in% c("colorectal", "hysterectomy")), all(op$o3_given %in% c("0", "1", NA)))
SMQ <- stmts(mover_quantities, "fread|reop_pairs|h2c_keep", 9L, c(1L, 4L, 5L))
E1 <- new.env(parent = globalenv()); E1$ids <- op$pid
E1$x <- unique(op[, .(LOG_ID = pid, OUT_OR_DTTM, HOSP_DISCH_TIME, DISCH_DISP)], by = "LOG_ID")[LOG_ID %in% E1$ids]   # 代替第 1 条：同样的四列，字符型，NA_STRINGS
E1$rp <- data.table(LOG_ID = character(), keep2 = logical())                         # 代替第 4–5 条：没有回手术室配对（回手术室随后用 o3_given）
Q <- run_in(SMQ, E1, "mover_quantities 的推导语句")
stopifnot(identical(Q$LOG_ID, op$pid))
Q[, reop := as.integer(op$o3_given)]                                                 # 指令：O3 用输入中的 o3_given
G8_OF <- c(colorectal = "结直肠", hysterectomy = "子宫切除"); g8 <- unname(G8_OF[op$procedure_group]); stopifnot(all(g8 %in% G8))
oc <- wcap("c_outcomes", c_outcomes(Q, g8))
OUTO <- data.table(pid = op$pid, procedure_group = op$procedure_group, stay_h = Q$stay_h, death = Q$death, dispo = Q$dispo, o3_given = Q$reop,
                   p75_group_h = unname(oc$p75[g8]), oc$Y)
fwrite(OUTO, file.path(OUT, "U68_program_outcomes.csv"), na = "NA")

# ---------- B2 协变量 ----------
cc <- fread(rin("covariate_cases.csv"), select = c("LOG_ID", "MRN", "ASA_RATING_C", "PRIMARY_PROCEDURE_NM", "IN_OR_DTTM", "OUT_OR_DTTM"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
stopifnot(!anyDuplicated(cc$LOG_ID))
SRD <- stmts(uc0_read_dx, "find_file|fread", 10L, c(1L, 2L, 4L))
SRD$run <- SRD$run[-1]; SRD$skipped <- c(SRD$skipped, SRD$kept[1]); SRD$kept <- SRD$kept[-1]   # 第 3 条（keep：按表头选列）也由下面的读入代替
stopifnot(grepl("^keep <- hdr", SRD$skipped[4]))
read_dx <- function(f) { hdr <- names(fread(rin(f), nrows = 0)); keep <- hdr[tolower(hdr) %in% c("log_id", "mrn", "diagnosis_code", "dx_name")]
  e <- new.env(parent = globalenv()); e$x <- fread(rin(f), select = keep, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
  run_in(SRD, e, paste("uc0_read_dx 的推导语句：", f)) }
VIS <- read_dx("covariate_visit_dx.csv"); HIS <- read_dx("covariate_history_dx.csv")
d <- copy(cc)
P <- toupper(d$PRIMARY_PROCEDURE_NM); pn <- tolower(d$PRIMARY_PROCEDURE_NM); cg <- uc0b3_category(P, pn); d[, `:=`(big = cg$big, proc_group = cg$sub)]   # 同 uc0b3_candidates
SCV <- stmts(uc0_covariates, "uc0_read_dx|SEX", 14L, c(1L, 2L, 9L))
SAM <- stmts(uc0b3_any_malignancy, "uc0_read_dx", 7L, c(1L, 2L))
sub_v <- function(x, d) x[log_id %in% d$LOG_ID | (if ("mrn" %in% names(x)) mrn %in% d$MRN else FALSE)]   # 第 1 条的子集；合成的本次就诊诊断表没有 mrn 列
E2 <- new.env(parent = globalenv()); E2$d <- d; E2$dx_v <- sub_v(VIS, d); E2$dx_h <- HIS[mrn %in% d$MRN]
invisible(run_in(SCV, E2, "uc0_covariates 的推导语句"))
E2$dx_v <- sub_v(VIS, E2$d); E2$dx_h <- HIS[mrn %in% E2$d$MRN]
invisible(run_in(SAM, E2, "uc0b3_any_malignancy 的推导语句"))
d <- E2$d
eval(parse(text = C0B3L[76], encoding = "UTF-8"))                                     # g8（R/UC0b3_exposure.R 第 76 行原文）
tmB <- m_tm_mover(d$LOG_ID, parse_dt(d$IN_OR_DTTM, "IN_OR_DTTM"), parse_dt(d$OUT_OR_DTTM, "OUT_OR_DTTM"), rep(NA_real_, nrow(d)), rep(NA_real_, nrow(d)))
stopifnot(identical(tmB$LOG_ID, d$LOG_ID))
d[, case_min := (tmB$eng_we - tmB$eng_ws) / 60][, log_dur := log(case_min)]
OUTC <- d[, .(LOG_ID, MRN, proc_big = big, proc_group, g8, asa, asa3 = as.character(asa3), mis, dx_htn, dx_dm, dx_ckd, dx_anemia, dx_esrd, dx_hf, neo_any3_visit, neo_any3, case_min, log_dur)]
fwrite(OUTC, file.path(OUT, "U68_program_covariates.csv"), na = "NA")

# ---------- 运行日志与报告 ----------
q <- function(x) paste0("`", gsub("`", "'", x), "`")
L <- c("# U68 B：结局与协变量的推导——冻结函数对合成测例的程序结果（运行日志与报告）", "",
  "计划 `protocol/U68_plan.md` 第 1.2、3 节（tag u68-plan-r1）。输入为合成数据 `manuscript/v4_input/U68_cases/`。程序给出什么就报告什么。", "",
  "## 0. 运行前的检查", "", CHK, "",
  "## 1. 冻结文件（运行时核对 MD5，并与 tag 比较）", "", "| 文件 | tag | 用法 | MD5（HEAD） | 与 tag 逐字节相同 |", "|---|---|---|---|---|",
  sprintf("| `%s` | %s | %s | %s | %s |", FROZEN$path, FROZEN$tag, FROZEN$use, FROZEN$head, ifelse(FROZEN$same_tag, "是", "否")), "",
  "## 2. B1 结局", "",
  "- 格式转换：pid → `LOG_ID`；procedure_group `colorectal` → `结直肠`、`hysterectomy` → `子宫切除`（G8 的写法）；读入时 `colClasses = \"character\"`、`na.strings = NA_STRINGS`（同原函数），空格为缺失。",
  "- `mover_quantities()`（`R/U28_data.R` 第 42–50 行）函数体共 9 条语句。没有执行的 3 条（读真实文件、回手术室配对）：", "", paste0("  - ", q(SMQ$skipped)), "",
  "  代替：第 1 条由合成表的同样四列代替（`unique(…, by = \"LOG_ID\")[LOG_ID %in% ids]`）；第 4–5 条的配对表为空表（`LOG_ID`、`keep2`），所以这里的 `reop` 只是中间值。按原顺序执行的 6 条：", "",
  paste0("  - ", q(SMQ$kept)), "",
  "- 然后 `reop` = `o3_given`（指令：O3 用输入中的 o3_given），调用冻结的 `c_outcomes(Q, g8)`（`R/U28_lib_c1.R` 第 44–52 行；75 百分位 `LOS_P = 0.75`、`type = 7`，第 9 行）。`c_outcomes` 中 O3 = 住院小时缺失时为 NA，否则为 `reop`；输出的 `o3_given` 列是转换后的输入，`O3` 列是 `c_outcomes` 的结果。",
  sprintf("- 各组 75 百分位（小时）：%s。", paste(sprintf("%s %s", names(oc$p75), trimws(format(oc$p75, digits = 15))), collapse = "；")),
  sprintf("- `c_outcomes` 的计数：%s。", paste(sprintf("%s = %s", names(oc$cnt), unlist(oc$cnt)), collapse = "；")),
  sprintf("- 事件数：%s。", paste(vapply(c("O1", "O2", "O3", "O4"), function(o) sprintf("%s %d / %d（NA %d）", o, sum(oc$Y[[o]] == 1L, na.rm = TRUE), sum(!is.na(oc$Y[[o]])), sum(is.na(oc$Y[[o]]))), ""), collapse = "；")),
  "- 没有经过 `u28_mode()` 的入口（真实或遮蔽模式），没有打乱。", "",
  "## 3. B2 协变量", "",
  "- `uc0_read_dx()`（`R/UC0_lib.R` 第 43–47 行）共 10 条语句。没有执行的 4 条：", "", paste0("  - ", q(SRD$skipped)), "",
  "  代替：用 `rin()` 读合成诊断表的表头，按同样的写法选列（log_id 或 mrn、diagnosis_code、dx_name，不分大小写），`colClasses = \"character\"`、`na.strings = NA_STRINGS`、`showProgress = FALSE`。按原顺序执行的 6 条：", "",
  paste0("  - ", q(SRD$kept)), "",
  "- `uc0_covariates()`（第 66–81 行）共 14 条语句。没有执行的 3 条（读两张诊断表；女性一条要用 SEX，合成输入没有，指令也不要求）：", "", paste0("  - ", q(SCV$skipped)), "",
  "  代替：`dx_v` = 合成的本次就诊诊断表中 `log_id %in% d$LOG_ID` 的行（原写法另有 `| mrn %in% d$MRN`；合成表没有 mrn 列，按 README 只有 log_id，这一部分不适用）；`dx_h` = 合成的既往诊断表中 `mrn %in% d$MRN` 的行。按原顺序执行的 11 条：", "",
  paste0("  - ", q(SCV$kept)), "",
  "- `uc0b3_any_malignancy()`（`R/UC0b3_lib.R` 第 48–54 行）共 7 条语句。没有执行的 2 条（读两张诊断表，代替同上）：", "", paste0("  - ", q(SAM$skipped)), "", "  按原顺序执行的 5 条：", "", paste0("  - ", q(SAM$kept)), "",
  "- 术式：`uc0b3_category(toupper(名称), tolower(名称))` 给出 `proc_big`（big）与 `proc_group`（同 `uc0b3_candidates`）；`g8` 为 `R/UC0b3_exposure.R` 第 76 行原文：", "", "```r", C0B3L[76], "```", "",
  "- 病例时长：`m_tm_mover(LOG_ID, IN_OR_DTTM, OUT_OR_DTTM, NA, NA)` 的引擎时间窗长度（分钟；合成输入没有麻醉起止，`uc0_windows` 在进出手术室都有时用的是同一个时间窗）；`log_dur = log(case_min)`（`R/UC0b3_exposure.R` 第 67 行）。时间用 `parse_dt` 解析。",
  "- 「手术方式」按入路给出（`mis`：名称含 LAPAROSCOP 或 ROBOT 且不含 LAPAROTOMY），另列术式 8 组（`g8`）。另外列出同一循环算出的透析/终末期肾病（`dx_esrd`）、心衰（`dx_hf`）与本次就诊的任何恶性肿瘤（`neo_any3_visit`），不在指令要求之内。",
  "- 没有用会读结局的脚本（如 `04_outcomes_covariates.R`）。", "",
  sprintf("U68_program_outcomes.csv %d 行；U68_program_covariates.csv %d 行；本次就诊诊断 %d 行、既往诊断 %d 行。", nrow(OUTO), nrow(OUTC), nrow(VIS), nrow(HIS)), "",
  "## 4. 冻结函数运行中的警告（只记录，没有处理）", "",
  if (length(WARN)) { tw <- table(WARN); c("| 来源：内容 | 次数 |", "|---|---|", sprintf("| %s | %d |", names(tw), as.integer(tw))) } else "无。", "",
  sprintf("R %s；data.table %s。", paste(R.version$major, R.version$minor, sep = "."), as.character(packageVersion("data.table"))))
writeLines(L, file.path(OUT, "U68_run_B_log.md"), useBytes = TRUE)
cat(sprintf("U68 B: outcomes %d rows, covariates %d rows, warnings %d\n", nrow(OUTO), nrow(OUTC), length(WARN)))
