# ============================================================
# U68 C：统计函数——冻结的 C1、L 函数对合成分析数据的程序结果（计划 protocol/U68_plan.md 第 1.2、4 节，tag u68-plan-r1）
#   synthetic_stats_input.csv（1,500 名合成患者）→ 只做格式转换，映射到 C1、L 所用的结构 → c_design(check_counts = FALSE)、c_outcomes、c1_analyze、fit_ch2、l_group、l_adjusted、l_flag_or
#   不经过 u28_mode() 的入口（真实或遮蔽），不打乱；r0_ref_load() 读真实结果文件，不调用：相容性比值用方案常量表 R0_REF（log OR = log(or)，SE 为表中值）
#   只读 manuscript/v4_input/U68_cases/ 中的合成文件（经由 rin() 读入）；不读任何真实数据，不设置真实模式口令
#   用法：Rscript R/U68_run_C.R derived_local/U68/<run1|run2>（调试：manuscript/_u68_build/dev<k>）
#   输出：U68_program_stats.json、U68_run_C_log.md
# ============================================================
OUT <- gsub("\\\\", "/", commandArgs(TRUE)[1]); stopifnot(!is.na(OUT), grepl("^(derived_local/U68/run[12]|manuscript/_u68_build/dev[0-9]+)$", OUT))
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
CHK <- character()
if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("停止：U_REAL_OUTCOME 不为空") else CHK <- c(CHK, "- U_REAL_OUTCOME 为空")
IN <- "manuscript/v4_input/U68_cases"; INB <- normalizePath(IN, winslash = "/", mustWork = TRUE)
IN_FILES <- "synthetic_stats_input.csv"
rin <- function(f) { p <- normalizePath(file.path(IN, f), winslash = "/", mustWork = TRUE)
  if (!startsWith(p, paste0(INB, "/"))) stop("停止：输入路径不在 ", IN, "/ 之下：", f); p }
invisible(lapply(IN_FILES, rin))
CHK <- c(CHK, sprintf("- 输入路径检查通过：%d 个输入文件（%s）在 `%s/` 之下；经由 rin() 读入", length(IN_FILES), paste(IN_FILES, collapse = "、"), IN))

FROZEN <- data.frame(path = c("config.R", "R/U28_lib_c1.R", "R/U28_lib_l.R", "R/U28_data.R"),
  tag = c("v3-prereal-freeze-r2", "v3-prereal-freeze-r2", "v3-prereal-freeze-r2", "v3-prereal-freeze-r2"),
  use = c("source（NA_STRINGS）", "source（C1：c_design、c_outcomes、c1_analyze、fit_ch2、fit_logit、est_logit、est_firth、R0_REF、G8、BIG4_OF、NBOOT、SEED_BOOT）",
          "source（L：l_group、l_fit、gstd、l_adjusted、l_flag_or）", "source；只执行 mover_quantities 函数体中形成院内死亡与去向的语句"),
  md5 = c("3f3062ed9fdcf64b75d80a29684b69c3", "0d3049c7553d297bb2eebdac72e2962d", "3289401280aacdfe24c465d21c253784", "28ed836319211036edb621d3029b10ef"))
FROZEN$head <- unname(tools::md5sum(FROZEN$path)); stopifnot(identical(FROZEN$head, FROZEN$md5))
FROZEN$same_tag <- vapply(seq_len(nrow(FROZEN)), function(i) system2("git", c("diff", "--quiet", FROZEN$tag[i], "--", FROZEN$path[i])) == 0L, TRUE); stopifnot(all(FROZEN$same_tag))
source("config.R"); source("R/U28_lib_c1.R"); source("R/U28_lib_l.R"); source("R/U28_data.R")
stopifnot(requireNamespace("jsonlite", quietly = TRUE))
WARN <- character()
wcap <- function(label, expr) withCallingHandlers(expr, warning = function(w) { WARN <<- c(WARN, sprintf("%s：%s", label, conditionMessage(w))); invokeRestart("muffleWarning") })
dp <- function(s) paste(deparse(s, width.cutoff = 500L), collapse = " ")
stmts <- function(f, skip_pat, n_expect, skip_expect) { b <- as.list(body(f))[-1]; d <- vapply(b, dp, "")
  sk <- grepl(skip_pat, d); stopifnot(length(b) == n_expect, identical(which(sk), as.integer(skip_expect))); list(run = b[!sk], skipped = d[sk], kept = d[!sk]) }
run_in <- function(S, env, label) { v <- NULL; for (s in S$run) v <- wcap(label, eval(s, env)); v }

# ---------- 输入与格式转换 ----------
COLS <- c("id", "age", "female", "asa", "g8", "mis", "case_min", "htn", "dm", "ckd", "anemia", "malig", "nonelective", "minutes", "spec_minutes", "stay_h", "disch_disp", "o3", "in_n4")
s <- fread(rin("synthetic_stats_input.csv"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
G8EN <- setNames(G8, c("colorectal", "upper_gi", "hpb", "cystectomy", "nephrectomy", "prostatectomy", "hysterectomy", "exenteration"))
stopifnot(identical(names(s), COLS), nrow(s) == 1500, !anyDuplicated(s$id), all(s$g8 %in% names(G8EN)), all(s$asa %in% c("1-2", "3", "4-5")),
          all(s$disch_disp %in% c("Home Routine", "Skilled Nursing Facility", "Expired", NA)))
num <- function(x) { v <- suppressWarnings(as.numeric(x)); stopifnot(identical(is.na(v), is.na(x))); v }                      # 只换类型；不产生新的缺失
i01 <- function(x) { v <- suppressWarnings(as.integer(x)); stopifnot(identical(is.na(v), is.na(x)), all(v %in% c(0L, 1L, NA))); v }
d <- data.table(LOG_ID = s$id, g8 = unname(G8EN[s$g8]), H1 = num(s$minutes), age = num(s$age), female = i01(s$female), asa3 = s$asa, mis = i01(s$mis),
                log_dur = log(num(s$case_min)), dx_htn = i01(s$htn), dx_dm = i01(s$dm), dx_ckd = i01(s$ckd), dx_anemia = i01(s$anemia), neo_any3 = i01(s$malig),
                nonelective = i01(s$nonelective), art = NA_integer_, in_n4 = i01(s$in_n4), spec = num(s$spec_minutes), stay_h = num(s$stay_h), DISCH_DISP = s$disch_disp, o3 = i01(s$o3))
setorder(d, LOG_ID)                                                                   # 行序同 load_C（按 LOG_ID 字符排序）与 l_population 的 merge
NA_COV <- vapply(d[, .(age, female, mis, log_dur, dx_htn, dx_dm, dx_ckd, dx_anemia, neo_any3, nonelective, H1, in_n4, spec)], function(v) sum(is.na(v)), 0L)

# ---------- 结局量 ----------
SMQ <- stmts(mover_quantities, "fread|reop_pairs|h2c_keep|parse_dt|difftime", 9L, 1:5)  # 读文件、配对与由时间算住院小时的 5 条不执行（住院小时由输入给出）
E1 <- new.env(parent = globalenv()); E1$ids <- d$LOG_ID; E1$x <- d[, .(LOG_ID, stay_h, DISCH_DISP)]; E1$rp <- data.table(LOG_ID = character(), keep2 = logical())
Q <- run_in(SMQ, E1, "mover_quantities 的推导语句"); stopifnot(identical(Q$LOG_ID, d$LOG_ID))
Q[, reop := d$o3]                                                                     # 回手术室 = 输入的 o3
oc <- wcap("c_outcomes", c_outcomes(Q, d$g8)); Y <- oc$Y

# ---------- C1 ----------
DS <- wcap("c_design", c_design(d, check_counts = FALSE))
R0U <- R0_REF[, .(hyp, set, firth, b = log(or), se)]
r <- tryCatch(wcap("c1_analyze（直接调用）", c1_analyze(DS, Y, specH = d$spec, firth_fun = est_firth, boot = TRUE, r0ref = R0U)), error = function(e) e)
C1_ERR <- if (inherits(r, "error")) conditionMessage(r) else ""; SUB_ERR <- ""; C1_ROUTE <- "c1_analyze 直接调用"
# 直接调用报错时：c1_analyze 函数体的语句按原顺序在一个新环境中执行（参数同上）；只有次要分析 4（亚组，要用动脉线一列，合成输入没有）一条单独捕获报错，记为未运行
if (nzchar(C1_ERR)) {
  CA <- as.list(body(c1_analyze))[-1]; dca <- vapply(CA, dp, ""); k_sub <- which(startsWith(dca, "out$subgroup <- ")); stopifnot(length(k_sub) == 1, startsWith(dca[length(dca)], "out"))
  E4 <- new.env(parent = globalenv()); E4$DS <- DS; E4$Y <- Y; E4$specH <- d$spec; E4$firth_fun <- est_firth; E4$boot <- TRUE; E4$r0ref <- R0U
  r <- tryCatch({ for (k in seq_along(CA)) { if (k == k_sub) SUB_ERR <- tryCatch({ wcap("c1_analyze 的语句：次要分析 4（亚组）", eval(CA[[k]], E4)); "" }, error = function(e) conditionMessage(e)) else
    wcap("c1_analyze 的语句", eval(CA[[k]], E4)) }; E4$out }, error = function(e) e)
  C1_ROUTE <- sprintf("c1_analyze 函数体的 %d 条语句按原顺序执行（第 %d 条，次要分析 4，单独捕获报错）", length(CA), k_sub)
  if (inherits(r, "error")) { C1_ERR <- paste0(C1_ERR, "；按语句执行也报错：", conditionMessage(r)); C1_FAIL <- TRUE } else C1_FAIL <- FALSE
} else C1_FAIL <- FALSE
i1 <- which(!is.na(Y$O1)); y1 <- Y$O1[i1]; Xf1 <- DS$Xf[i1, , drop = FALSE]
ch2 <- wcap("fit_ch2", fit_ch2(Xf1, DS$i15[i1], DS$x10[i1], y1, est_firth))
Xa <- cbind(`(Intercept)` = 1, Xf1, i15 = DS$i15[i1]); fa <- wcap("fit_logit（模型 a）", fit_logit(Xa, y1, ncol(Xa)))          # 同 fit_ch2 第 1 行的两个调用
gb <- wcap("est_logit（模型 b）", est_logit(Xf1, cbind(i15 = DS$i15[i1], x10 = DS$x10[i1]), y1, "x10"))
cf <- function(f, nm) { j <- match(nm, names(f$coef)); list(b = unname(f$coef[j]), se = sqrt(f$V[j, j])) }
CH2M <- list(source = "R/U28_lib_c1.R：fit_ch2() 第 1 行的两个调用（fit_logit 模型 a、est_logit 模型 b），同样输入另行调用", n = length(i1), events = sum(y1),
  model_a = c(list(ok = fa$ok, deviance = fa$dev, aic = fa$aic, df = ncol(Xa)), if (isTRUE(fa$ok)) list(i15 = cf(fa, "i15")) else list()),
  model_b = c(list(ok = gb$ok, deviance = gb$dev, aic = gb$aic, df = length(gb$cols)), if (isTRUE(gb$ok)) list(i15 = cf(gb, "i15"), x10 = cf(gb, "x10")) else list()),
  lr_dev_a_minus_b = if (isTRUE(fa$ok) && isTRUE(gb$ok)) max(fa$dev - gb$dev, 0) else NA_real_)

# ---------- L ----------
ref <- d$H1 > 15; comp <- d$spec > 15
grp <- l_group(ref, comp)
G_ALL <- data.table(组 = levels(grp), n_all = as.integer(table(grp)), n_O1 = as.integer(tapply(!is.na(Y$O1), grp, sum)), events_O1 = as.integer(tapply(Y$O1 %in% 1L, grp, sum)))
la <- wcap("l_adjusted", l_adjusted(grp, DS$Xc, Y$O1, NBOOT, SEED_BOOT)); lf <- wcap("l_flag_or", l_flag_or(ref, comp, DS$Xc, Y$O1, NBOOT, SEED_BOOT + 1L))
# 四组的标准化风险点估计（不论是否达到报告规则）：l_adjusted 函数体中「est <- gstd(...)」及其之前的语句（不含失败时返回的一条），原样执行
LA <- as.list(body(l_adjusted))[-1]; dla <- vapply(LA, dp, ""); k_est <- which(startsWith(dla, "est <- gstd(")); k_ret <- which(startsWith(dla, "if (!f$ok) return("))
stopifnot(length(k_est) == 1, length(k_ret) == 1, k_ret == k_est - 1)
E3 <- new.env(parent = globalenv()); E3$grp <- grp; E3$Xc <- DS$Xc; E3$y <- Y$O1; E3$B <- NBOOT; E3$seed <- SEED_BOOT
for (s0 in LA[setdiff(seq_len(k_est - 1), k_ret)]) wcap("l_adjusted 的前几条语句", eval(s0, E3))
GSTD <- if (isTRUE(E3$f$ok)) data.table(组 = E3$lv, n = E3$n_g, 事件 = E3$e_g, 方法 = E3$f$method, 标准化风险_点估计 = wcap("gstd", gstd(E3$f$beta, E3$G, E3$Xc))) else
  data.table(组 = E3$lv, n = E3$n_g, 事件 = E3$e_g, 方法 = E3$f$method, 标准化风险_点估计 = NA_real_)

# ---------- JSON ----------
nl <- function(x) as.list(x)
J <- list(
  meta = list(source_files = lapply(seq_len(nrow(FROZEN)), function(i) list(path = FROZEN$path[i], tag = FROZEN$tag[i], md5 = FROZEN$head[i], identical_to_tag = FROZEN$same_tag[i])),
              input = "manuscript/v4_input/U68_cases/synthetic_stats_input.csv", n = nrow(d), row_order = "LOG_ID（字符排序，同 load_C）",
              mapping = "见 U68_run_C_log.md 第 2 节", design_cols = list(Xf = colnames(DS$Xf), Xc = colnames(DS$Xc)), c1_direct_call_error = C1_ERR, c1_route = C1_ROUTE, subgroup_error = SUB_ERR),
  outcomes = list(source = "R/U28_lib_c1.R：c_outcomes(Q, g8)（Q 的院内死亡与去向来自 mover_quantities 的推导语句，住院小时与回手术室来自输入）",
                  p75_by_g8_hours = nl(oc$p75), counts = nl(unlist(oc$cnt)),
                  events = lapply(c(O1 = "O1", O2 = "O2", O3 = "O3", O4 = "O4"), function(o) list(events = sum(Y[[o]] == 1L, na.rm = TRUE), n = sum(!is.na(Y[[o]])), missing = sum(is.na(Y[[o]]))))),
  c1 = if (C1_FAIL) list(not_run = C1_ERR) else list(route = C1_ROUTE,
    events = list(source = "c1_analyze()$events", value = nl(r$events)),
    sets = list(source = "c1_analyze()$sets（pick_set：≥200 完整集，45–199 核心集，<45 跳过）", value = nl(r$sets)),
    est = list(source = "c1_analyze()$est（CH1、CH2、CH3a、CH3b 的状态、调整集、方法、n、事件、df、OR、Wald CI 或 Firth profile CI、log OR 的 SE、P、相容性比值；O4 为次要分析）", rows = r$est),
    ch2_lr = list(source = "fit_ch2(Xf, i15, x10, O1, est_firth)（O1 非缺失者；c1_analyze 内同一调用，结果表不含似然比统计量）", value = ch2[c("ok", "method", "b", "se", "lo", "hi", "p", "lr", "fallback", "why_logit")]),
    ch2_models = CH2M,
    r0ref_used = list(source = "R0_REF（R/U28_lib_c1.R 第 22–25 行）：b = log(or)，se = 表中值；r0_ref_load() 读真实结果文件，没有调用", rows = R0U),
    aic = list(source = "c1_analyze()$aic（O1；AIC(指示) − AIC(线性)；自助法 2,000 次，种子 SEED_BOOT）", rows = r$aic),
    spline = list(source = "c1_analyze()$spline", rows = r$spline), i30 = list(source = "c1_analyze()$i30", rows = r$i30),
    subgroup = if (nzchar(SUB_ERR)) list(not_run = paste0("次要分析 4（亚组）报错：", SUB_ERR, "（合成输入没有动脉线一列，art = NA，动脉线亚组为 0 行）")) else list(source = "c1_analyze()$subgroup（合成输入没有动脉线一列，art = NA）", rows = r$subgroup),
    secondary5_specexp = list(source = "c1_analyze()$specexp（specH = spec_minutes）", rows = r$specexp),
    evalue = list(source = "c1_analyze()$evalue", rows = r$evalue),
    secondary7_excl33 = list(source = "c1_analyze()$excl33（去掉 in_n4 = 1）", rows = r$excl33)),
  L = list(
    contrast = "参照 minutes > 15，比较 spec_minutes > 15；l_group(ref, comp)",
    groups_all = list(source = "l_group() 的四组：全部病例与 O1 非缺失者的人数、O1 事件数", rows = G_ALL),
    adjusted = list(source = "l_adjusted(grp, DS$Xc, O1, NBOOT, SEED_BOOT)：n、事件、方法、标准化风险（只在达到报告规则时给出）与自助法 CI、报告判定", rows = la),
    gstd_point_all = list(source = "l_adjusted 函数体中 est <- gstd(f$beta, G, Xc) 及其之前的语句（四组的点估计，不论是否报告）", rows = GSTD),
    flag_or = list(source = "l_flag_or(ref, comp, DS$Xc, O1, NBOOT, SEED_BOOT + 1L)（同 l_population）", rows = lf)))
writeLines(jsonlite::toJSON(J, digits = NA, auto_unbox = TRUE, pretty = TRUE, na = "null", null = "null"), file.path(OUT, "U68_program_stats.json"), useBytes = TRUE)

# ---------- 运行日志与报告 ----------
q <- function(x) paste0("`", gsub("`", "'", x), "`")
L <- c("# U68 C：统计函数——冻结的 C1、L 函数对合成分析数据的程序结果（运行日志与报告）", "",
  "计划 `protocol/U68_plan.md` 第 1.2、4 节（tag u68-plan-r1）。输入为合成数据 `manuscript/v4_input/U68_cases/synthetic_stats_input.csv`。程序给出什么就报告什么；全部数值见 `U68_program_stats.json`。", "",
  "## 0. 运行前的检查", "", CHK, "",
  "## 1. 冻结文件（运行时核对 MD5，并与 tag 比较）", "", "| 文件 | tag | 用法 | MD5（HEAD） | 与 tag 逐字节相同 |", "|---|---|---|---|---|",
  sprintf("| `%s` | %s | %s | %s | %s |", FROZEN$path, FROZEN$tag, FROZEN$use, FROZEN$head, ifelse(FROZEN$same_tag, "是", "否")), "",
  "## 2. 格式转换（不改变任何数值）", "",
  "- `LOG_ID` = id；`g8`：colorectal 结直肠、upper_gi 上消化道、hpb 肝胆胰、cystectomy 膀胱切除、nephrectomy 肾或肾输尿管切除、prostatectomy 前列腺切除、hysterectomy 子宫切除、exenteration 廓清/减灭/HIPEC；四大组由冻结的 `BIG4_OF` 映射（`c_design` 内）。",
  "- `asa3` = asa；`age`、`female`、`mis`、`nonelective`、`in_n4` 原样（换为数值或整数，不产生新的缺失）；`log_dur` = log(case_min)；`dx_htn`、`dx_dm`、`dx_ckd`、`dx_anemia` = htn、dm、ckd、anemia；`neo_any3` = malig；`H1` = minutes；规格分钟 = spec_minutes。",
  "- `art` = NA（合成输入没有动脉线一列；只用于 `c1_analyze` 的次要分析 4 中的动脉线亚组）。",
  sprintf("- 行序：按 LOG_ID 字符排序（同 `load_C` 与 `l_population` 中的 merge）；点估计不受行序影响，自助法受影响。协变量与暴露的缺失数：%s。", paste(sprintf("%s %d", names(NA_COV), NA_COV), collapse = "、")),
  "- 结局量：住院小时 = stay_h（空为缺失）；回手术室 = o3（空为缺失）；院内死亡与去向由 `mover_quantities()`（`R/U28_data.R` 第 42–50 行）函数体中的语句从 disch_disp 得出。没有执行的 5 条（读真实文件、回手术室配对、由时间算住院小时）：", "",
  paste0("  - ", q(SMQ$skipped)), "", "  按原顺序执行的 4 条（`x` = LOG_ID、stay_h、DISCH_DISP；配对表为空）：", "", paste0("  - ", q(SMQ$kept)), "",
  "- 然后调用冻结的 `c_outcomes(Q, g8)`。", "",
  "## 3. 调用", "",
  "- `DS <- c_design(d, check_counts = FALSE)`：合成数据的八组与四大组人数不等于登记的人数，所以不核对人数（`check_counts = TRUE` 时也核对 19 df 与 8 df）。",
  sprintf("  完整集 %d 列、核心集 %d 列。", ncol(DS$Xf), ncol(DS$Xc)),
  "- `r <- c1_analyze(DS, Y, specH = spec_minutes, firth_fun = est_firth, boot = TRUE, r0ref = R0U)`；`R0U` = `R0_REF` 的 hyp、set、firth、`b = log(or)`、`se`。`r0_ref_load()`（读真实结果文件）没有调用；相容性比值所用的发现队列 log OR 与 SE 因此是方案常量表的值（OR 两位小数、SE 四位小数），不是管线所用的全精度值。",
  if (!nzchar(C1_ERR)) "- `c1_analyze` 直接调用运行完成。" else if (C1_FAIL) sprintf("- **`c1_analyze` 报错，C1 未运行：** %s", C1_ERR) else
    c(sprintf("- **`c1_analyze` 直接调用报错：** %s。冻结函数没有捕获这一错误，整个函数停下。", C1_ERR),
      sprintf("- 改为：%s，参数同上；冻结文件不改。%s", C1_ROUTE,
              if (nzchar(SUB_ERR)) sprintf("次要分析 4（亚组：胃肠手术、恶性适应证、动脉线病例）一条报错「%s」：合成输入没有动脉线一列（`art` = NA），动脉线亚组为 0 行，0 行的模型矩阵在 `glm.fit` 中报错（前面的警告「number of rows of result is not a multiple of vector length」也来自这一步）。这一条（三个亚组）记为未运行；其余语句全部执行完成。", SUB_ERR) else
                "次要分析 4 这一条没有报错，全部语句执行完成；直接调用的报错来自别处，见 JSON 的 c1_direct_call_error。")),
  "- CH2 的似然比统计量：`fit_ch2(Xf[i1, ], i15[i1], x10[i1], O1[i1], est_firth)`（i1 = O1 非缺失者，同 `c1_analyze`）；模型 a、b 的偏差与系数：`fit_ch2` 第 1 行的两个调用（`fit_logit`、`est_logit`）以同样输入另行调用。",
  "- L：`grp <- l_group(minutes > 15, spec_minutes > 15)`；`l_adjusted(grp, DS$Xc, O1, NBOOT, SEED_BOOT)`；`l_flag_or(ref, comp, DS$Xc, O1, NBOOT, SEED_BOOT + 1L)`（同 `l_population`；核心集 8 列）。",
  "  `l_adjusted` 只在达到报告规则时给出标准化风险；四组的点估计另由 `l_adjusted` 函数体中 `est <- gstd(...)` 及其之前的语句（不含失败时返回的一条）原样执行得到（JSON 的 `gstd_point_all`）。",
  "",
  "## 4. 结果摘要（全部数值见 JSON）", "",
  sprintf("- 事件数：%s。", paste(vapply(c("O1", "O2", "O3", "O4"), function(o) sprintf("%s %d / %d", o, sum(Y[[o]] == 1L, na.rm = TRUE), sum(!is.na(Y[[o]]))), ""), collapse = "；")),
  if (!C1_FAIL) c(sprintf("- 协变量集：%s。", paste(sprintf("%s %s", names(r$sets), r$sets), collapse = "；")),
    sprintf("- %s：状态 %s；%s，%s；n %d，事件 %d；OR %s（%s–%s），P %s；相容性比值 %s（%s）。", r$est$hyp, r$est$state, r$est$set, r$est$method, r$est$n, r$est$events,
            format(r$est$or, digits = 6), format(r$est$lo, digits = 6), format(r$est$hi, digits = 6), format(r$est$p, digits = 6), format(r$est$compat_ratio, digits = 6), r$est$compat_reading)) else character(),
  sprintf("- CH2 似然比统计量 %s，P %s。", format(ch2$lr, digits = 10), format(ch2$p, digits = 6)),
  sprintf("- L 四组：%s。", paste(sprintf("%s n %d（O1 非缺失 %d，事件 %d）", G_ALL$组, G_ALL$n_all, G_ALL$n_O1, G_ALL$events_O1), collapse = "；")),
  sprintf("- L 报告判定：%s。", paste(sprintf("%s %s", la$组, la$报告), collapse = "；")),
  sprintf("- 标记的 OR：参照 %s，比较 %s，比 %s。", format(lf$OR_参照, digits = 6), format(lf$OR_比较, digits = 6), format(lf$OR_比, digits = 6)), "",
  "## 5. 冻结函数运行中的警告（只记录，没有处理）", "",
  if (length(WARN)) { tw <- table(WARN); c("| 来源：内容 | 次数 |", "|---|---|", sprintf("| %s | %d |", names(tw), as.integer(tw))) } else "无。", "",
  sprintf("R %s；data.table %s；logistf %s；Hmisc %s；jsonlite %s。", paste(R.version$major, R.version$minor, sep = "."), as.character(packageVersion("data.table")),
          as.character(packageVersion("logistf")), as.character(packageVersion("Hmisc")), as.character(packageVersion("jsonlite"))))
writeLines(L, file.path(OUT, "U68_run_C_log.md"), useBytes = TRUE)
cat(sprintf("U68 C: c1 %s, warnings %d\n", if (C1_FAIL) paste("ERROR", C1_ERR) else paste0("ok (", C1_ROUTE, "; subgroup error: ", SUB_ERR, ")"), length(WARN)))
