# ============================================================
# Minimal reproducible example with synthetic blood-pressure data (no real readings; every value below is made up by this script)
#   Runs, in turn, the research exposure engine (R_exposure_engine.R::bp_metrics), the approximation of the published specification
#   (R/U28_lib_m.R::m_run) and the three-way classification by H and U, and compares every result with the value worked out by hand.
#   H = minutes with MAP below 65 mmHg under the rules in use; U = minutes of the window not covered by any value after carry-forward.
#   Classification at the >15-minute limit: flagged regardless if H > 15; not flagged regardless if H + U <= 15; otherwise indeterminate.
#   Run from the repository root:  Rscript examples/synthetic_bp/U38c_run_example.R
#   Needs only R with data.table; no data files, no config.R. Writes examples/synthetic_bp/out/example_results.md and stops with an error if any check fails.
# ============================================================
suppressPackageStartupMessages(library(data.table))
source("R_exposure_engine.R"); source("U_moduleA_engine.R"); source("R/U28_lib_m.R")
M <- 60                                                                        # seconds per minute (module M works in seconds)
T0 <- as.POSIXct("2000-01-01 00:00:00", tz = "UTC")                            # arbitrary synthetic origin; not a real time
ART <- "有创动脉"; CUFF <- "无创袖带"                                             # source labels used by the engine (arterial, cuff)
# one synthetic case: readings at minutes `tmin` with MAP `map` from source `src` ("art" or "cuff"); window from minute a to minute b
case <- function(id, tmin, map, src, a, b) list(id = id, rd = data.table(LOG_ID = id, tmin = tmin, map = map, src = src), a = a, b = b)
CASES <- list(
  # U30-type axis: a 2-minute dip below 65 in a per-minute arterial series; five-minute medians remove it
  case("short_episode", 0:29, c(rep(75, 11), 55, 55, rep(75, 17)), "art", 0, 30),
  # source order (protocol step 5): arterial 80 at minute 0, cuff 60 at minute 2
  case("source_order", c(0, 2), c(80, 60), c("art", "cuff"), 0, 10),
  # three classes at the >15-minute limit (cuff readings)
  case("flagged", seq(0, 57, 3), c(rep(60, 7), rep(80, 13)), "cuff", 0, 60),
  case("indeterminate", c(0, 3, 6, 30, 35), c(60, 60, 60, 80, 80), "cuff", 0, 40),
  case("not_flagged", c(0, 3, 20, 25, 30, 35), c(60, 80, 80, 80, 80, 80), "cuff", 0, 40),
  # carry-forward limit 5 -> 15 minutes changes the class: readings every 10 minutes at 60 mmHg
  case("carry_limit", c(0, 10, 20), c(60, 60, 60), "cuff", 0, 30))
RD <- rbindlist(lapply(CASES, `[[`, "rd")); WN <- rbindlist(lapply(CASES, function(k) data.table(LOG_ID = k$id, a = k$a, b = k$b)))
# ---------- 1. research engine (15-minute carry-forward; arterial source for the whole case when it has at least 10 arterial readings) ----------
bp <- RD[, .(LOG_ID, t = T0 + tmin * M, map, is_map = TRUE, source = fifelse(src == "art", ART, CUFF))]
eng <- bp_metrics(bp, WN[, .(LOG_ID, win_start = T0 + a * M, win_end = T0 + b * M)], carry = 15)
eng <- merge(eng, WN[, .(LOG_ID, dur = b - a)], by = "LOG_ID")[, .(LOG_ID, H = min_below, U = pmax(dur - monitored_min, 0))]
# ---------- 2. specification approximation (module M: higher of two sources in each minute, combined before a 5-minute carry-forward) ----------
rd <- RD[, .(LOG_ID, t = tmin * M, map, is_map = TRUE, src)]
W <- m_windows(rd, WN[, .(LOG_ID, eng_ws = a * M, eng_we = b * M, spec_lo = a * M, spec_we = b * M)])   # the given window (carried in the engine columns, as in the unit tests)
spec <- function(carry = 5, res = "full", sep = FALSE) m_run(rd, W, "eng", "spec", carry, res, sep)[, .(LOG_ID, H, U, cls = gt_bound)]
s_full <- spec(); s_d3 <- spec(res = 0); s_sep <- spec(sep = TRUE); s_c15 <- spec(carry = 15)
cls <- function(H, U) fifelse(H > 15, "flag", fifelse(H + U <= 15, "noflag", "indet"))
# ---------- 3. expected values worked out by hand ----------
EXP <- rbind(
  data.table(case = "short_episode", rule = "engine",                      H = 2,  U = 0,  why = "two 1-minute readings of 55"),
  data.table(case = "short_episode", rule = "specification",               H = 2,  U = 0,  why = "same readings, 1 minute each"),
  data.table(case = "short_episode", rule = "specification, 5-min medians", H = 0,  U = 0,  why = "median of 75, 55, 55, 75, 75 is 75"),
  data.table(case = "source_order",  rule = "specification",               H = 5,  U = 3,  why = "combined first: 80 covers 0-2, then 60 covers 2-7"),
  data.table(case = "source_order",  rule = "specification, sources carried separately", H = 2, U = 3, why = "80 carried to 5 outranks 60, which is left with 5-7"),
  data.table(case = "flagged",       rule = "engine",                      H = 21, U = 0,  why = "seven readings of 60, 3 minutes each"),
  data.table(case = "flagged",       rule = "specification",               H = 21, U = 0,  why = "as above"),
  data.table(case = "indeterminate", rule = "engine",                      H = 21, U = 9,  why = "60 at minute 6 is carried 15 minutes to minute 21; 21-30 uncovered"),
  data.table(case = "indeterminate", rule = "specification",               H = 11, U = 19, why = "60 at 0, 3, 6 covers 0-11; 11-30 uncovered"),
  data.table(case = "not_flagged",   rule = "specification",               H = 3,  U = 12, why = "60 covers 0-3; 80 covers 3-8; 8-20 uncovered"),
  data.table(case = "carry_limit",   rule = "specification",               H = 15, U = 15, why = "each reading covers 5 of its 10 minutes"),
  data.table(case = "carry_limit",   rule = "specification, 15-minute carry-forward", H = 30, U = 0, why = "each reading covers its 10 minutes"))
EXP[, cls_exp := cls(H, U)]
GOT <- rbind(eng[, .(case = LOG_ID, rule = "engine", H, U)], s_full[, .(case = LOG_ID, rule = "specification", H, U)],
             s_d3[, .(case = LOG_ID, rule = "specification, 5-min medians", H, U)], s_sep[, .(case = LOG_ID, rule = "specification, sources carried separately", H, U)],
             s_c15[, .(case = LOG_ID, rule = "specification, 15-minute carry-forward", H, U)])
CMP <- merge(EXP, GOT, by = c("case", "rule"), suffixes = c("_exp", "_got"))
stopifnot(nrow(CMP) == nrow(EXP))
CMP[, cls_got := cls(H_got, U_got)][, ok := abs(H_exp - H_got) < 1e-9 & abs(U_exp - U_got) < 1e-9 & cls_exp == cls_got]
# the class from module M itself (gt_bound) must agree with the classification above
stopifnot(identical(s_full[order(LOG_ID)]$cls, cls(s_full[order(LOG_ID)]$H, s_full[order(LOG_ID)]$U)))
dir.create(file.path("examples", "synthetic_bp", "out"), showWarnings = FALSE)
L <- c("# Synthetic example: results against hand-worked values", "", "| Case | Rule | H expected / obtained | U expected / obtained | Class expected / obtained | Check | Hand calculation |", "|---|---|---|---|---|---|---|",
       sprintf("| %s | %s | %g / %g | %g / %g | %s / %s | %s | %s |", CMP$case, CMP$rule, CMP$H_exp, CMP$H_got, CMP$U_exp, CMP$U_got, CMP$cls_exp, CMP$cls_got, ifelse(CMP$ok, "PASS", "FAIL"), CMP$why), "",
       "Classes at the >15-minute limit: flag = flagged regardless of uncovered time (H > 15); noflag = not flagged regardless (H + U <= 15); indet = indeterminate.",
       "The indeterminate case is flagged by the engine (15-minute carry-forward) but indeterminate under the specification (5-minute carry-forward);",
       "the carry-forward case changes from indeterminate to flagged when the limit is raised from 5 to 15 minutes.", "",
       sprintf("Result: %d of %d checks PASS.", sum(CMP$ok), nrow(CMP)))
writeLines(L, file.path("examples", "synthetic_bp", "out", "example_results.md"), useBytes = TRUE)
cat(L, sep = "\n")
if (!all(CMP$ok)) stop("synthetic example: some results differ from the hand-worked values")
