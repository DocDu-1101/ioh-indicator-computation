#!/usr/bin/env bash
# ============================================================
# U39：补跑复现（接 U38 第 2 步；做法同 R/U38b_repro_more.sh：新克隆、路径检查、只读输入、主项目不 checkout、一次一个 R 进程、只比哈希）
#   用法：bash R/U39_repro.sh <任务名> [<任务名> …]；任务名见下方 job()；在原项目文件夹中运行。真实结局的口令只在调用本脚本的那一条命令中设置
#   与 U38b 的不同：
#     1 不链接的项用 R/U39_link_inputs.ps1 -OutList（逗号分隔；可以是 derived_local 下的文件，例如 C0b r3 写在顶层的输出文件——
#       在克隆中它们若是硬链接，写入就会改到原项目的文件，所以必须排除，由复跑重新生成）
#     2 每个任务给出要比较的路径（文件或文件夹，相对项目根目录），运行前检查：derived_local 下的路径在克隆中都不存在（没有被链接）
#     3 运行前后各算一次主项目中这些路径的 MD5 清单，必须相同；比较用 R/U39_compare.R
#     4 双次运行驱动（U14_double_run.ps1）自带每次 3 次重试，且目录已存在时停止，所以这类任务只运行一次（不在外层重试，也不在克隆中删除任何文件）
#   不运行的：R14_clean_rerun.ps1（工作目录写死为原项目，且会删除 derived_local 的中间结果）——R0 主分析改为在克隆中直接运行 05_main_analysis.R real
# ============================================================
set -u
SRC="$(cd "$(dirname "$0")/.." && pwd)"; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"; ROOT=/c/mover/repro_20261027
BUNDLE="$(ls -t /c/mover/backup/mover_gi_project_*.bundle | head -1)"
REPORT="$ROOT/U39_jobs.tsv"; [ -f "$REPORT" ] || printf "job\ttag\tpaths\tfiles\tsame\tmeta_only\tdifferent\tmissing\tminutes\tstatus\n" > "$REPORT"
step() { echo "[$(date '+%H:%M:%S')] $*"; }
fail() { printf "%s\t%s\t%s\t\t\t\t\t\t\t%s\n" "$1" "$2" "$3" "$4" >> "$REPORT"; step "$1：$4"; }
manifest() { (cd "$SRC" && for p in $1; do [ -e "$p" ] && find "$p" -type f -exec md5sum {} \; ; done 2>/dev/null | sort) | md5sum; }
run_job() {   # run_job <名> <tag> <不链接的项（逗号分隔或 NONE）> <要比较的路径（空格分隔）> <最多尝试次数> <命令…>
  local name="$1" tag="$2" excl="$3" paths="$4" maxtry="$5"; shift 5
  local dest="$ROOT/$tag${DSUF:-}"; local t0=$(date +%s) p   # DSUF：同一 tag 的第二个任务用另一个克隆目录（例如 v2-post-review-r1__05bcd）
  # U39 第三轮（会话中断后接着做；克隆已准备好：已链接、已恢复程序包、已 checkout、已复制输入，_logs/run_start 不重写，比较仍只认那之后写出的文件）：
  #   PHASE=compare：运行已完成（见 _logs/run_try*.txt），只补做比较（第二轮比较脚本有语法错误）；MINS = 原运行的用时（分钟，按控制台记录）
  #   PHASE=resume：在同一克隆中重新运行（脚本没有断点，从头算），尝试次数接着已有的 run_try 编号；MINS = 之前已用的分钟数
  if [ -n "${PHASE:-}" ]; then
    [ -f "$dest/_logs/run_start" ] || { step "$name：$dest 没有准备好，跳过"; return 1; }
    local ok=0 k n0; n0=$(ls "$dest/_logs" | grep -c '^run_try')
    if [ "$PHASE" = resume ]; then
      local before; before="$(manifest "$paths")"; step "$name：在已有的克隆中重新运行（第 $((n0 + 1)) 次起）"
      for k in $(seq $((n0 + 1)) $((n0 + maxtry))); do ( cd "$dest" && export RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE && eval "$@" ) > "$dest/_logs/run_try$k.txt" 2>&1 && { ok=1; break; }; step "$name：第 $k 次失败（$(tail -1 "$dest/_logs/run_try$k.txt" | cut -c1-120)）"; done
      local after; after="$(manifest "$paths")"; [ "$before" = "$after" ] || { echo "原项目的 $paths 在运行前后不同：停止"; exit 3; }
    else ok=1; fi
    local mins=$(( ${MINS:-0} + ($(date +%s) - t0) / 60 ))
    if [ $ok -eq 1 ]; then RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE "$RS" --vanilla "$SRC/R/U39_compare.R" "$SRC" "$dest" "$name" "$tag" "$mins" "$REPORT" $paths > "$dest/_logs/compare_$PHASE.txt" 2>&1 || echo "比较失败：见 $dest/_logs/compare_$PHASE.txt"; step "$name：$(tail -1 "$dest/_logs/compare_$PHASE.txt")"
    else fail "$name" "$tag" "$paths" "未能完成（环境）：第 $((n0 + 1))–$((n0 + maxtry)) 次都失败，见 $dest/_logs"; fi
    return 0
  fi
  [ -e "$dest" ] && { step "$name：$dest 已存在，跳过"; return 1; }
  for p in $paths ${INPUTS:-}; do case "$p" in /*|*:*|*..*) fail "$name" "$tag" "$paths" "未运行：路径不是相对路径"; return 1;; derived_local/*|vitaldb_local/*|output_safe|output_safe/*) ;; *) fail "$name" "$tag" "$paths" "未运行：路径不在 derived_local、vitaldb_local 或 output_safe 下"; return 1;; esac; done
  step "$name：克隆 $(basename "$BUNDLE") → $dest"
  git clone -q "$BUNDLE" "$dest" || { fail "$name" "$tag" "$paths" "克隆失败"; return 1; }
  export GIT_CEILING_DIRECTORIES="$(cygpath -m "$ROOT")"
  [ "$(git -C "$dest" rev-parse --show-toplevel)" = "$(cygpath -m "$dest")" ] || { echo "安全检查失败"; exit 2; }
  mkdir -p "$dest/_logs" "$dest/output_safe"
  # U39 第二轮起：R/U39_link_inputs2.ps1（不链接的项在 derived_local 与 vitaldb_local 两处都适用；第一轮的 R/U39_link_inputs.ps1 只管 derived_local）
  powershell -NoProfile -ExecutionPolicy Bypass -File "$(cygpath -w "$SRC/R/U39_link_inputs2.ps1")" -Src "$(cygpath -w "$SRC")" -Dest "$(cygpath -w "$dest")" -OutList "$excl" > "$dest/_logs/link.txt" 2>&1 || { fail "$name" "$tag" "$paths" "链接失败"; return 1; }
  for p in $paths; do case "$p" in derived_local/*|vitaldb_local/*) local part="${p%%/*}"; local top="$part/$(echo "${p#*/}" | cut -d/ -f1)"
    [ -e "$dest/$top" ] && { fail "$name" "$tag" "$paths" "未运行：$top 在克隆中已存在（被链接到原项目）"; return 1; };; esac; done
  local rlib; rlib="$(find "$SRC/renv/library" -mindepth 3 -maxdepth 3 -type d | head -1)"; mkdir -p "$dest/${rlib#"$SRC"/}" && cp -r "$rlib/renv" "$dest/${rlib#"$SRC"/}/"
  # 程序包在 bundle 的最新提交上按 renv_v4.lock 恢复（较早的 tag 中还没有这个文件），恢复后再 checkout 该 tag（同 U32 复跑包与 U38b）
  ( cd "$dest" && RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE "$RS" -e "renv::restore(lockfile = 'renv_v4.lock', prompt = FALSE)" > _logs/renv.txt 2>&1 ) || ( cd "$dest" && RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE "$RS" -e "renv::restore(lockfile = 'renv_v4.lock', prompt = FALSE)" > _logs/renv2.txt 2>&1 )
  git -C "$dest" checkout -q "$tag" || { fail "$name" "$tag" "$paths" "checkout 失败"; return 1; }
  grep -q '^OUT_DIR <- "output_safe"' "$dest/config.R" && grep -q '^LOCAL_DIR <- "derived_local"' "$dest/config.R" || { fail "$name" "$tag" "$paths" "未运行：config.R 的输出路径不是相对路径"; return 1; }
  # INPUTS：原项目 output_safe 中、该 tag 的 git 里没有的汇总结果文件（例如 R0 的 tables/R8_estimates.csv），复制（不链接）到克隆中作为只读输入；
  #   该 tag 中已提交的不复制；每个复制的文件记 MD5 → U39_inputs.tsv（报告中再与 R0_output_manifest.md 等出处核对）
  for p in ${INPUTS:-}; do [ -e "$dest/$p" ] && continue; [ -f "$SRC/$p" ] || { fail "$name" "$tag" "$paths" "未运行：输入 $p 在原项目中也没有"; return 1; }
    mkdir -p "$(dirname "$dest/$p")" && cp "$SRC/$p" "$dest/$p" || { fail "$name" "$tag" "$paths" "复制输入失败：$p"; return 1; }
    printf "%s\t%s\t%s\n" "$name" "$p" "$(md5sum < "$SRC/$p" | cut -d' ' -f1)" >> "$ROOT/U39_inputs.tsv"; done
  local before; before="$(manifest "$paths")"
  step "$name：运行（checkout $tag）"
  touch "$dest/_logs/run_start"   # 比较时只认这之后写出的文件（有些结果文件在该 tag 中已提交，checkout 后就存在）
  local ok=0 k
  for k in $(seq 1 "$maxtry"); do ( cd "$dest" && export RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE && eval "$@" ) > "$dest/_logs/run_try$k.txt" 2>&1 && { ok=1; break; }; step "$name：第 $k 次失败（$(tail -1 "$dest/_logs/run_try$k.txt" | cut -c1-120)）"; done
  local after; after="$(manifest "$paths")"
  [ "$before" = "$after" ] || { echo "原项目的 $paths 在运行前后不同：停止"; exit 3; }
  local mins=$(( ($(date +%s) - t0) / 60 ))
  if [ $ok -eq 1 ]; then RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE "$RS" --vanilla "$SRC/R/U39_compare.R" "$SRC" "$dest" "$name" "$tag" "$mins" "$REPORT" $paths > "$dest/_logs/compare.txt" 2>&1 || echo "比较失败：见 $dest/_logs/compare.txt"; step "$name：$(tail -1 "$dest/_logs/compare.txt")"
  else fail "$name" "$tag" "$paths" "未能完成（环境）：$maxtry 次都失败，见 $dest/_logs"; fi
}
C0B="derived_local/uc0b3_candidate_ids.csv derived_local/C0b3_confirm_exposure.parquet derived_local/C0b3_confirm_ids.csv derived_local/C0b3_confirm_episodes.parquet output_safe/C0b_exposure_r3.md"
job() {
  case "$1" in
    c0b)  run_job c0b c0b-exposure-r3 uc0b3_candidate_ids.csv,C0b3_confirm_exposure.parquet,C0b3_confirm_ids.csv,C0b3_confirm_episodes.parquet,U6_internal "$C0B" 3 '"$RS" R/UC0b3_exposure.R' ;;
    u26)  run_job u26 u26-real-r1 U14_double,U6_internal "derived_local/U14_double/U26_real2/run1 output_safe/U26_results.md" 1 \
            'U26_MODE=real powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Plan "R\U26_plan.ps1" -Name U26_real2' ;;
    u24c) run_job u24c u24c-real-r1 U14_double,U6_internal "derived_local/U14_double/U24c_real/run1 output_safe/U24c_results.md" 1 \
            'U24c_MODE=real powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Plan "R\U24c_plan.ps1" -Name U24c_real -Outputs "output_safe\U24c_results.md"' ;;
    r0)   run_job r0 v2-post-review-r1 U6_internal "output_safe/05_results.txt output_safe/tables/05_table1.csv output_safe/tables/05_dose_response.csv output_safe/tables/05_estimates.csv" 3 '"$RS" 05_main_analysis.R real' ;;
    modA) run_job modA u-real-r1 U6_internal "derived_local/U6_internal/real_moduleA.rds output_safe/U6_moduleA_assoc.md" 3 '"$RS" U6_moduleA_assoc.R' ;;
    # 第二层（U39 第 2 步，时间够再做的各项；路径检查见 output_safe/U39_repro_report.md 第 1 节）。文件夹只比较这次运行写出的文件
    r0post) DSUF=__05bcd run_job r0post v2-post-review-r1 U6_internal "output_safe" 3 '"$RS" 05b_posthoc.R && "$RS" 05c_posthoc2.R && "$RS" 05d_posthoc3.R' ;;
    modCD) DSUF=__CD run_job modCD u-real-r1 U6_internal "derived_local/U6_internal output_safe" 3 '"$RS" U6_moduleC.R && "$RS" U6_moduleD_evalue.R' ;;
    modBV) DSUF=__BV run_job modBV u-real-r1 U6_internal "derived_local/U6_internal output_safe" 3 '"$RS" U6_moduleB_vitaldb.R' ;;
    u23)  run_job u23 u23-real-r1 U14_double,U6_internal "derived_local/U14_double/U23_real/run1 output_safe/U23_results.md" 1 \
            'U23_MODE=real powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Plan "R\U23_plan.ps1" -Name U23_real -Outputs "output_safe\U23_results.md"' ;;
    u24)  run_job u24 u24-real-r1 U14_double,U6_internal "derived_local/U14_double/U24_real/run1 output_safe/U24_results.md" 1 \
            'U24_MODE=real powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Plan "R\U24_plan.ps1" -Name U24_real -Outputs "output_safe\U24_results.md"' ;;
    u24b) run_job u24b u24b-real-r1 U14_double,U6_internal "derived_local/U14_double/U24b_real/run1 output_safe/U24b_results.md" 1 \
            'U24b_MODE=real powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Plan "R\U24b_plan.ps1" -Name U24b_real -Outputs "output_safe\U24b_results.md"' ;;
    # 第二层第二轮（需要原项目 output_safe 中的汇总结果作为只读输入的，用 INPUTS 复制；路径检查见报告第 1 节）
    modBM) INPUTS="output_safe/tables/R9_null_replicates.csv" DSUF=__BM run_job modBM u-real-r1 U6_internal "derived_local/U6_internal output_safe" 3 '"$RS" U6_moduleB_mover_spec384.R' ;;
    u23in) INPUTS="output_safe/tables/R8_estimates.csv" DSUF=__in run_job u23in u23-real-r1 U14_double,U6_internal "derived_local/U14_double/U23_real/run1 output_safe/U23_results.md" 1 \
            'U23_MODE=real powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Plan "R\U23_plan.ps1" -Name U23_real -Outputs "output_safe\U23_results.md"' ;;
    u24in) INPUTS="output_safe/tables/R8_estimates.csv output_safe/U6_moduleD_evalue.md" DSUF=__in run_job u24in u24-real-r1 U14_double,U6_internal "derived_local/U14_double/U24_real/run1 output_safe/U24_results.md" 1 \
            'U24_MODE=real powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Plan "R\U24_plan.ps1" -Name U24_real -Outputs "output_safe\U24_results.md"' ;;
    v2HIS) DSUF=__HIS run_job v2HIS u2-real-r1 U14_double,U6_internal "derived_local/U14_double/H_real/run1 derived_local/U14_double/I_real/run1 derived_local/U14_double/S_real/run1 output_safe/V2_moduleH_results.md output_safe/V2_moduleI_results.md output_safe/V2_sensitivity_results.md" 1 \
            'U12_MODE=real U12H_OUT=V2_moduleH powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script U12_moduleH.R -Name H_real -Outputs "output_safe\V2_moduleH_results.md" && U12_MODE=real U13I_OUT=V2_moduleI powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script U12_moduleI.R -Name I_real -Outputs "output_safe\V2_moduleI_results.md" && U13S_MODE=real U13S_OUT=V2_sensitivity powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script U13_sensitivity.R -Name S_real -Outputs "output_safe\V2_sensitivity_results.md"' ;;
    v2E)  DSUF=__E run_job v2E u2-real-r1 U14_double,U6_internal "derived_local/U14_double/E_real_U17b/run1 output_safe/U15_moduleE_results.md output_safe/U15_moduleE_results_E3.csv output_safe/U15_moduleE_results_E3.png" 1 \
            'U10E_MODE=real powershell -NoProfile -ExecutionPolicy Bypass -Command "& .\U14_double_run.ps1 -Plan U15_moduleE_plan.ps1 -Name E_real_U17b -Outputs output_safe\U15_moduleE_results.md,output_safe\U15_moduleE_results_E3.csv,output_safe\U15_moduleE_results_E3.png"' ;;
    t8a)  INPUTS="output_safe/U9_tables/U9_T1_transport.csv output_safe/U9_tables/U9_T2_shift_scale_rank.csv output_safe/U9_tables/U9_T2_lambda_c.csv" DSUF=__T8a run_job t8a 1938a87 \
            U9b_flow,U9b_mover_bucket,U9b_mover_art,U9b_mover_cohort.csv,U9b_mover_moduleA,U9b_moduleA_mover_full.rds,U9b_bp_readings_full.parquet,U9b_vitaldb_cohort.csv,U9b_vitaldb_moduleA,U9b_moduleA_vitaldb_full.rds,U6_internal \
            "derived_local/U9b_mover_cohort.csv derived_local/U9b_moduleA_mover_full.rds vitaldb_local/U9b_vitaldb_cohort.csv vitaldb_local/U9b_moduleA_vitaldb_full.rds output_safe/U9b_T8a_cohort.md output_safe/U9b_T8a_measurement.md output_safe/U9b_T8a_T1.md output_safe/U9b_T8a_T2.md" 1 \
            'bash U9b_run.sh U9b_T8a_mover_extract.R U9b_T8a_mover_cohort.R U9b_T8a_mover_moduleA.R U9b_T8a_vitaldb.R U9b_T8a_report_cohort.R U9b_T8a_report_measurement.R U9b_T8a_report_T1.R U9b_T8a_report_T2.R' ;;
    modF) DSUF=__F run_job modF u2-sim-r1 U14F_truth,U6_internal "output_safe/U9_tables/U13F_parts derived_local/U14F_truth vitaldb_local/U14F_truth" 1 \
            'powershell -NoProfile -ExecutionPolicy Bypass -File U16_pilot_plan.ps1 -Scen 6 -SetupSize 61 -RepSize 20 -Reps 1000 -Dir U13F_parts -LocalDir U14F_truth && powershell -NoProfile -ExecutionPolicy Bypass -File U16_pilot_plan.ps1 -Scen 34 -SetupSize 20 -RepSize 20 -Reps 1000 -Dir U13F_parts -LocalDir U14F_truth' ;;
    u27)  run_job u27 u27-power-r2 u27r2_full,u27r2_full2,U6_internal "derived_local/u27r2_full derived_local/u27r2_full2 output_safe/U27_power_v2_r2.md" 3 \
            '"$RS" R/U27r2_run.R full 100 1 && "$RS" R/U27r2_run.R full2 100 1 S01 && "$RS" R/U27r2_report.R' ;;
    *) echo "未知任务：$1"; return 1 ;;
  esac
}
export RS
for j in "$@"; do job "$j"; done
step "完成：$REPORT"
