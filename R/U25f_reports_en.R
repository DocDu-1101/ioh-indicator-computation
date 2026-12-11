# ============================================================
# U25f 第 3 项：在线档案 v6 所需两份内部报告的逐行英译（中文原文不改）→ manuscript/_supp_parts/en/
#   1. output_safe/U31_ai_use_audit.md（U31 第二部分：AI 使用的事实核查）→ U31_ai_use_audit_en.md
#   2. output_safe/U33_vitaldb_caseid_scan_review.md（U33 第 4 节的复核）→ U33_vitaldb_caseid_scan_review_en.md
#   做法同 U25c 的翻译核对：逐行对应；每行的数字多重集合与原文相同，译文中没有汉字，否则停止
#   唯一的改动：会话记录路径中的本机用户名换成 <user>（档案随投稿提交，不放本机用户名；不涉及数字）
#   运行：Rscript --vanilla R/U25f_reports_en.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
digits <- function(s) sort(unlist(regmatches(s, gregexpr("[0-9]+", s))))
HAN <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x4DBF), intToUtf8(0x4E00), "-", intToUtf8(0x9FFF), "]")
tr_check <- function(src, en, out, user_mask = FALSE) {
  x <- rd(src); stopifnot(length(x) == length(en))
  ok <- mapply(function(a, b) identical(digits(a), digits(b)), x, en); stopifnot(all(!nzchar(x) == !nzchar(en)))
  if (!all(ok)) stop("数字不同的行：", paste(which(!ok), collapse = ", "))
  if (any(grepl(HAN, en, perl = TRUE))) stop("译文中有汉字：", paste(which(grepl(HAN, en, perl = TRUE)), collapse = ", "))
  writeLines(en, out, useBytes = TRUE); cat(sprintf("%s: %d lines, digits identical in every line\n", basename(out), length(en))) }
U <- Sys.getenv("USERNAME"); user <- function(s) gsub(paste0("C--Users-", U), "C--Users-<user>", s, fixed = TRUE)
A <- rd(file.path("output_safe", "U31_ai_use_audit.md"))
EN_A <- c(
"# Part two of U31: fact check of AI use (read only)", "",
"Generated: 2026-10-24 20:42. Script `R/U31_ai_audit.R`. Only counts and code locations are output; no identifier value and no text near a hit is output.", "",
"## 1. Identifier scan", "",
"- **Identifiers:** all values of LOG_ID and MRN in MOVER `patient_information` (the same set as in the check of the U25c public code package; EPIC_MRN_PAT_ID.csv not used), of which the 104,039 values with at least 6 characters were used.",
"- **Matching:** whole-word match, that is, an alphanumeric fragment identical to a value (case-insensitive). Text files were read as bytes (identifiers contain only ASCII letters and digits, independent of file encoding; reading by line stops early at a byte that is not UTF-8). Session records are JSON text, so backslash escapes (such as `\\n`) were replaced by spaces before splitting, so that an escape letter would not merge with the digits after it. In docx files the XML text was scanned, in PDF files the extracted text.",
"- **Session records:** 4 jsonl files in total; earliest modification time 2026-10-09 22:20, latest 2026-10-24 20:40 (including the session in progress).",
"  - 2 in this project's folder under `.claude/projects/` in the user folder (including subfolders);",
"  - 2 more in other folders (for example sessions started from the user folder) whose content mentions the project path `mover_gi_project`, also counted as session records of this project; the remaining 0 jsonl files under `.claude/projects/` do not mention this project and were not scanned.",
"  - The project folder also holds 11 other text files (such as saved tool outputs and memory files), scanned as well and listed separately.",
"- **Also scanned:** output_safe/ (15103 scannable files; 29 images and 2 other files not scanned) and manuscript/ (220 scannable files; 24 images and 1 other file not scanned). Files in these two folders had been given to cloud tools (claude.ai and external review tools).", "",
"| Scope | Files | Total lines | Total hits | Files with hits |", "|---|---|---|---|---|",
"| Session records (jsonl) | 4 | 55,691 | 0 | 0 |", "| Other text files in the session folder | 11 | 5,438 | 0 | 0 |", "| output_safe | 15,103 | 910,694 | 0 | 0 |", "| manuscript | 220 | 88,167 | 0 | 0 |", "",
"**No file had any hit.**", "",
"Hits in each session record file (jsonl):", "",
"| File | Lines | Hits |", "|---|---|---|",
user(A[28]), user(A[29]), user(A[30]), user(A[31]), "",
"**Limitations:**",
"- The scan can only show whether these files contain fragments identical to LOG_ID or MRN values; it cannot show that no other row-level values (for example blood-pressure values, dates or ages) appeared.",
"- Text in images (for example screenshots) was not scanned.",
"- .rds files (R objects) in output_safe/ were decompressed and scanned as bytes: identifiers stored as strings can be found, identifiers stored as numbers cannot.",
"- The scan does not cover deleted sessions, records on other computers, or copies kept on the cloud side (claude.ai, external review tools).", "",
"## 2. Source of the VitalDB data (code only)", "",
"Addresses actually used in the code to obtain VitalDB data (comment lines excluded):", "",
"| File:line | Address | Method |", "|---|---|---|",
"| `U1_vitaldb.R:10` | `https://physionet.org/files/vitaldb/1.0.0/` | address variable (used by download.file) |",
A[46], "| `U2_vitaldb.R:128` | `https://api.vitaldb.net/` | curlGetHeaders (response headers only) |", A[48], A[49], A[50], "",
"- R or Python package for VitalDB: not used in the code (data downloaded directly with download.file or curl).",
"- First line of the licence file `LICENSE.txt` downloaded with the clinical tables: Creative Commons Attribution 4.0 International Public License.",
"- **Assessment:** each set of terms covers one part.",
"  - The clinical and laboratory tables (`clinical_data.csv` and others) come from PhysioNet version 1.0.0, under CC BY 4.0 (consistent with the downloaded licence file).",
"  - The blood-pressure tracks (ART_MBP, NIBP_MBP and other channels) were downloaded one by one from the VitalDB open API (`api.vitaldb.net`), not as PhysioNet files, and fall under the data use terms of vitaldb.net.",
"  - The data availability statement of the manuscript then said only \"VitalDB is available from PhysioNet\", which does not fully match the actual sources (recorded as a pending item).", "",
"## 3. Technical access restrictions", "",
"- **Claude Code permission settings** (deny rules in the project's `.claude/settings.json`): `Read(**/*.csv)`, `Read(**/*.parquet)`, `Read(**/*.tar.gz)`, `Read(**/derived_local/**)`, `Read(**/MOVER/**)`, `Read(**/extracted/**)`. These rules apply only to the Read tool of Claude Code; no rule was written for shell commands (Bash, PowerShell).",
"- `.claude/settings.local.json`: 3 one-off allow rules, all commands deleting smoke-test folders; none loosens data reading. The user folder's `.claude/settings.json`: no permission rules.",
"- **Working rules within the sessions** (the \"data-security rules\" of CLAUDE.md; not a technical restriction):",
"  - no reading commands on raw csv files or files under derived_local/, and no display of data rows;",
"  - only summary reports, scripts, column names, row counts and similar metadata were viewed.",
"  - Per-command permission prompts also applied at run time: in this session, head, cat and ls on derived_local, and grep on CSV files in output_safe, were all refused at some point.",
"  - The analysis scripts themselves were run by Claude Code on the local computer and process row-level data in local memory; only summaries were written to output_safe/.",
"- **Data-related entries in `.gitignore`:** `derived_local/`, `vitaldb_local/`, `output_safe/`, `*.csv`, `*.parquet`, `*.tsv`, `*.txt`, `*.gz`, `*.zip`, `*.rds`, `*.RData`, `u28_masked/`.",
"- **Entries in `.renvignore`:** `output_safe/`, `derived_local/`, `vitaldb_local/`, `manuscript/`.",
"- **Guard for real outcomes** (how it works only):",
"  - `u28_mode()` in `R/U28_data.R` (lines 4, 5, 8, 10 and 11). Analysis scripts that read outcomes (modules C1 and L, and the later post hoc analyses that use outcomes) check the run mode before reading any data and continue only in two cases, otherwise they stop:",
"    - real mode: real mode and the passphrase were set in the process running the command (passphrase value masked: `***`);",
"    - masked mode: outcomes permuted across patients as a whole, output folder restricted to u28_masked/.",
"  - The passphrase is set in the process running the command (for example `R/U29_real.sh` sets it in the process it starts) and is not written into configuration files (`.Renviron`, `.Rprofile`, `config.R`).",
"  - The passphrase value itself is written in the guard code (`u28_mode()` compares with it) and also appears in run scripts, tests, implementation notes and the registered protocols: the last scan of the public code package (`output_safe/U29d_release_scan.md`, `R/U25c_release_scan.R`) found it in 49 candidate files. Following the U25d decision it is listed as \"known, allowed\", because it is a procedural switch, not a secret.",
"  - The earlier `U10_outcome_guard.R` (module E of protocol v2) follows the same idea: only permuted or simulated outcomes, or real mode with the passphrase set, are allowed.", "",
"## 4. Statement of facts (English, for the AI declaration of the manuscript)", "",
A[80])
tr_check(file.path("output_safe", "U31_ai_use_audit.md"), EN_A, file.path("manuscript", "_supp_parts", "en", "U31_ai_use_audit_en.md"))
EN_B <- c(
"# Section 4 of U33: review of the scan for VitalDB case-level information (Claude Code, 2026-10-24)", "",
"The scan report is `output_safe/U33_vitaldb_caseid_scan.md` (script `R/U33_vdb_scan.R`), with counts for each file in `output_safe/U33_vitaldb_caseid_scan_files.csv`. This file records the review of the hits. Only the \"shape\" of the hit lines was viewed, with every digit replaced by 9; no caseid or value was output.", "",
"## 1. Results of the scan", "",
"| Material | Files scanned | Meeting the instruction's rule | A: caseid as a table header | B: lines like a caseid list | C: other hits |", "|---|---|---|---|---|---|",
"| OSF frozen code package (local copy, SHA-256 `c2e036a6…`, identical to the registration attachment) | 39 | 37 | 0 | 1 | 36 |",
"| Draft public code package (zip contents counted) | 442 | 405 | 0 | 17 | 388 |",
"| Supplementary Material v5 and online archive v5 (md, docx and for_review copies) | 6 | 6 | 0 | 6 | 0 |", "",
"The instruction's rule is \"3 or more caseids on one line\" or \"a caseid column name\". caseids are small integers from 1–6388, so the rule hits almost every file that contains numbers, as expected.", "",
"## 2. Review", "",
"- **Class A (tables with caseid as a header):** 0 in all three groups. No csv, tsv, txt or md table has a caseid column.",
"- **Class B:** 24 files have lines with \"at least 10 fragments, more than 80% of them caseids\". The shapes of these lines were viewed one by one; all are of the following kinds, and none is a caseid list:",
"  - rows of summary tables, for example `| Age, yr | 9 (9 9) | …` and `| H9 Minutes < 9 | 9.9 (9.9 9.9) | …`, from Table 1, the module tables of the Supplementary Material, the tables of protocol v1.1 and `C0b_exposure_r3.md`;",
"  - numeric constants or strings in code, for example `99_verify.R`, `R/U25a_merge.R`, `R/U25b_supplement.R`, `R/U25e_checklists.R`, `U3b_vitaldb_cohort_r2.R` and `U18_moduleF_driver.ps1`;",
"  - Chinese comments in unit tests that describe synthetic blood-pressure series, for example `tests/test_U28_m.R` (also in the OSF frozen code package) and `tests/test_exposure_engine.R`. On reading, the Chinese characters became spaces, leaving only minute counts and MAP values such as 60 and 80; the file header states that the series are constructed by hand.",
"  - enumerating sentences in protocols and implementation notes, for example `protocol/U24_implementation_notes.md` and `protocol_frozen_v1.md`.",
"- **Class C:** mentions of caseid as a column name in code and notes, or small integers in numeric tables; not case-level information.", "",
"## 3. Conclusion and action", "",
"- **No VitalDB case-level information was found**: neither a caseid list nor a table listing caseids next to values or categories.",
"- **Draft public code package:** no file needs to be removed.",
"- **Frozen code package already uploaded to OSF:** nothing requires action by the authors.", "",
"## 4. Limitations", "",
"- Only caseids that appear as alphanumeric fragments can be found. Text in images and renumbered sequence numbers cannot be found.",
"- Class B was judged by viewing the shapes; the rules are given in the scan report.",
"- The Supplementary Material and the online archive contain **aggregate** VitalDB numbers, such as group sizes and distributions. These are not case-level information and are outside the scope of this check.")
tr_check(file.path("output_safe", "U33_vitaldb_caseid_scan_review.md"), EN_B, file.path("manuscript", "_supp_parts", "en", "U33_vitaldb_caseid_scan_review_en.md"))
