# ============================================================
# U19（2026-10-16）：supplement.md 的新增内容（指令第 2、3、4、6 步）
#   S1 追加行（日期与时间按 deviations.md）；S11（草稿 [SUPP] 方法两段，逐字）；S12 登记与冻结；S13（草稿「Modules C and D」段，逐字，
#   加 v1.1 补充表）；S14 全库测量；S15 共线性；S16 v2.0 补充表；补充图 S6–S8 图注。
#   表本身由 R/U19_figures.R insert 填入占位行 [[U19:名称]]。只运行一次（已并入则停止）。只处理文本
# ============================================================
MS <- "manuscript"
rd <- function(f) readLines(file.path(MS, f), encoding = "UTF-8", warn = FALSE)
wr <- function(x, f) { con <- file(file.path(MS, f), open = "wb"); writeLines(enc2utf8(x), con, useBytes = TRUE); close(con) }
dr <- rd("manuscript_supp_draft.md"); sp <- rd("supplement.md")
if (any(grepl("^## S11\\.", sp))) stop("已并入，不再运行")
L <- function(i, prefix) { if (!startsWith(dr[i], prefix)) stop("草稿第 ", i, " 行与预期不符"); dr[i] }
sub1 <- function(x, old, new) { n <- lengths(regmatches(x, gregexpr(old, x, fixed = TRUE))); if (sum(n) != 1) stop("替换次数不是 1：", old); sub(old, new, x, fixed = TRUE) }
one <- function(x, prefix) { i <- which(startsWith(x, prefix)); if (length(i) != 1) stop("定位不唯一：", prefix); i }

# ---------- S1 追加行 ----------
s1_rows <- c(
  "| Supplementary analysis plan version 1.1 (Modules A–D) registered on the Open Science Framework (https://osf.io/4dp58; 2026-10-11, about 15:10 Taipei time); real-outcome runs began only after registration | After the primary results; before any real-outcome result of the supplementary analyses |",
  "| Version 1.1 code freeze r2 (tag u-prereal-freeze-r2, commit 5fcf9e0): automatic retries for a transient software error, local saving of internal results, and reporting of the spline non-linearity P (Module B) and event counts (Module C); no change to estimands, models, covariates, populations, seeds, resample counts or failure rules | 2026-10-11, after registration of version 1.1 and before any real-outcome result |",
  "| MOVER 384-specification subset (Module B): the frozen check of its null distribution against the archived replicates had a scoping error and compared no replicates; a separate check in a new process, without changing the frozen code or rerunning the analysis, found all 2,000 replicates identical | 2026-10-11, after the version 1.1 results (correction of the report) |",
  "| Exposure-only measurement analyses in the full arterial-line populations of both databases (Supplementary Material S11 and S14); no outcome examined (length of stay used only to define a descriptive subset) | Post hoc, after the version 1.1 results (2026-10-11 to 2026-10-12) |",
  "| Version 2.0 code freeze changed from r1 (tag u2-prereal-freeze-r1, commit 945e7e7) to r2 (tag u2-prereal-freeze-r2, commit 18e2013): write verification, process time limit, per-scenario reproducibility check, a fix to the reproducibility tool, and final protocol wording; no change to any analysis code | 2026-10-14, before registration of version 2.0 |",
  "| Simulation run-time projection corrected from 54.6 to 26.9 hours (the frozen projection counted failed attempts and one 5-hour hang as replicate run time); all 64 scenarios kept at 1,000 replicates, so the registered 500-replicate fallback was not used | 2026-10-14, after the timing pilot and before the formal simulation runs (author decision) |",
  "| Supplementary analysis plan version 2.0 (Modules E, F, H, I and two sensitivity models) registered on the Open Science Framework (https://osf.io/dujma; 2026-10-14 16:58) | After all version 1.1 results; before any real-outcome analysis of version 2.0 |",
  "| Process runner corrected so that the real-outcome authorisation is passed only to the Module E script: the frozen runner cleared it in every child process, so the guard blocked the first Module E run before any real outcome was read (tag u2-postreg-fix-r1, commit 49afa90); a permuted-outcome run with the corrected runner reproduced the earlier permuted-outcome results bit for bit; no change to any estimand, model, population, seed or decision rule | 2026-10-14, after the Module H, Module I and sensitivity-model results and before any Module E result |",
  "| A file telling the package manager (renv) to skip the result and data folders (.renvignore) added during the simulation to stop start-up errors; no change to packages, code or computation; per-scenario reproducibility checks continued to pass | 2026-10-15 11:20, during the simulation runs, before any simulation result was aggregated |",
  "| Module F aggregation run in chunks (one R process per scenario) in two independent passes and accepted only when all 65 aggregated objects were identical, because single-process aggregation hit an internal R error; only the frozen aggregation functions were used | 2026-10-16, after the simulation runs |",
  "| False reassurance on the attenuation scale reported excluding the 3 M0 rows (0.057), because κ is undefined under M0 (protocol v2.0 §3.3); the frozen-code value including them (0.165) is kept in the reports and in Supplementary Table S6e | 2026-10-16, after the Module F results (author decision) |",
  "| Manuscript tables report exact counts; MOVER event counts for oesophageal and hepatobiliary resections in Supplementary Table S8 (suppressed in internal reports) recounted with the same cohort and outcome definitions as Module I, without fitting any model | 2026-10-16, after all results (author decision) |",
  "| Supplementary analyses incorporated into the manuscript (title, Abstract, Methods, Results, Discussion and Conclusions revised; Tables 3 and 4, Figure 5, Supplementary Material S11–S16); all new text written after all results were known | 2026-10-16, after all results |")
i <- one(sp, "| All post hoc analyses (entropy balancing"); stopifnot(sp[i + 1] == "")
sp <- append(sp, s1_rows, after = i)

# ---------- 补充图注 S6–S8（接在 S5 图注之后） ----------
cap <- c(
  "**Supplementary Figure S6.** Module E, E3: difference between the log-OR curve of each processed version and that of the reference series, with each curve taken relative to its value at 15 minutes, from 0 to 60 minutes with MAP below 65 mmHg; pointwise 95% bands from 2,000 paired bootstrap resamples. Left, MOVER arterial-line population (n = 320); right, VitalDB arterial-line population (n = 738). D1, one value every 3 minutes; D2, one value every 5 minutes; D3, median of each 5-minute window; D4, D3 followed by percentile binning; R1 (VitalDB only), per-minute series compared with the native signal. Restricted cubic splines with knots at 1.00, 15.00 and 73.90 minutes in every version. The maximum absolute differences are given in Supplementary Table S7c. Figure as produced by the registered analysis code.",
  "",
  "**Supplementary Figure S7.** Module I: OR per 10 minutes with MAP below 65 mmHg (95% CI; logarithmic axis) within tumour types, from an exposure × tumour-type interaction added to the full model of the main MOVER cohort (left; n = 730) and the VitalDB primary cohort (right; n = 1,326). Labels give the number of patients and of events in each group. The dashed line marks an OR of 1. The likelihood-ratio test of the interaction is shown below each panel. Hepatobiliary resections in MOVER (n = 14) kept a main effect without an interaction term and are not shown; oesophageal resections were present only in MOVER and are descriptive. Result of the pre-specified rule: no consistent heterogeneity (Supplementary Table S8c).",
  "",
  "**Supplementary Figure S8.** Module F: proportion of replicates in which the version 1.1 rule declared the processed estimate changed (CI excludes 1), negligible (CI includes 1 and lies within 0.95–1.05) or inconclusive, for each population (P1–P4s) and processed version (D1, one value every 3 minutes; D2, every 5 minutes; D3, 5-minute medians; D4, D3 followed by percentile binning), with outcomes simulated under harm from cumulative minutes below 65 mmHg (M1, top) or from minutes in episodes shorter than 3 minutes (M5, bottom); main scenarios (target OR 1.10 per 10 minutes), 1,000 replicates each. True ratios and attenuation for every scenario and version are in Supplementary Table S6.",
  "")
i <- one(sp, "**Supplementary Figure S5.**"); stopifnot(sp[i + 1] == "")
sp <- append(sp, c("", cap), after = i)

# ---------- S11–S16（文末，接在 S10 之后） ----------
s11 <- c("## S11. Supplementary analyses: additional methods", "",
  "### Exposure-only measurement analyses in the full databases", "", sub1(L(65, "After version 1.1, we repeated"), "(Supplementary Material [S-T8a])", "(Supplementary Material S14)"), "",
  "### Computational safeguards", "", L(69, "Analyses used R 4.6.1 with a locked package environment"), "")
s12 <- c("## S12. Registration, code freezes and repeated runs", "",
  "| Stage | Registration | Code freeze (tag, commit) | Real-outcome runs (tag, commit) |", "| --- | --- | --- | --- |",
  "| Primary analysis (MOVER) | Not registered; protocol and code committed to a local git repository before the exposure-outcome association was examined (commit 1d6ebee, 2026-10-09) | — | Final reviewed state: tag v2-post-review-r1 (bf49b04) |",
  "| Version 1.1: Modules A–D | Open Science Framework, https://osf.io/4dp58 (2026-10-11) | u-prereal-freeze (code 8c3a057; tag on 7d661b2); u-prereal-freeze-r2 (5fcf9e0) | u-real-r1 (3c5f9fc), 2026-10-11 |",
  "| Version 2.0: Modules E, F, H, I and two sensitivity models | Open Science Framework, https://osf.io/dujma (2026-10-14 16:58) | u2-prereal-freeze-r1 (945e7e7); u2-prereal-freeze-r2 (18e2013); after registration, u2-postreg-fix-r1 (49afa90) | u2-real-r1 (eef5baf): Modules E, H, I and the sensitivity models, 2026-10-14; u2-sim-r1 (d3e33c7): Module F, completed 2026-10-16 |",
  "",
  "Both registrations are embargoed until publication. Before each registration, association code was run only with outcomes randomly permuted across patients (numerical output masked) or with simulated outcomes, and a software guard blocked real outcomes unless a stage-specific authorisation was set in the running process. In version 1.1, all point estimates were recomputed in a new process and agreed with the main run (differences of at most 1e-10). Every real-outcome analysis of version 2.0 was run twice in independent R processes, and results were accepted only if the saved full-precision results of the two runs were identical. In Module F, every saved file was read back and compared after writing, and one chunk per scenario was re-run in a new process; all 64 scenarios reproduced exactly. Changes after each freeze and all other deviations are listed, with dates and timing relative to the results, in Supplementary Material S1.", "")
s13 <- c("## S13. Supplementary analyses (version 1.1): additional results", "",
  L(127, "For a day-14 outcome"), "", "[[U19:S13tables]]", "")
s14 <- c("## S14. Measurement error in the full arterial-line populations", "",
  "Methods are described in Supplementary Material S11. The populations comprised one adult arterial-line surgery per patient in each database (MOVER, earliest surgery; VitalDB, smallest case identifier, because VitalDB has no absolute dates): MOVER 8,303 patients, of whom 8,292 had exposure computable under all versions and phases; VitalDB 3,325 patients. In the full databases, episodes shorter than 3 minutes accounted for 65.4% (MOVER) and 83.1% (VitalDB) of the minutes lost under D3, and 55.6% and 81.0% under D1.", "",
  "[[U19:TableS10]]", "")
s15 <- c("## S15. Collinearity diagnostics", "", "[[U19:TableS11]]", "")
s16 <- c("## S16. Supplementary analyses (version 2.0): additional results", "",
  "Module H in all four populations is given in Supplementary Table S5, Module F in Supplementary Table S6 and Supplementary Figure S8, Module E in Supplementary Table S7 and Supplementary Figure S6, Module I in Supplementary Table S8 and Supplementary Figure S7, and the sensitivity models without case duration or ASA class in Supplementary Table S9.", "",
  "[[U19:TableS5]]", "", "[[U19:TableS6]]", "", "[[U19:TableS7]]", "", "[[U19:TableS8]]", "", "[[U19:TableS9]]", "")
while (tail(sp, 1) == "") sp <- head(sp, -1)
sp <- c(sp, "", s11, s12, s13, s14, s15, s16)
wr(sp, "supplement.md")
message("supplement.md：", length(sp), " 行（表待 R/U19_figures.R insert 填入）")
