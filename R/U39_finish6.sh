#!/usr/bin/env bash
# ============================================================
# U39 第三轮收尾之六：
#   1 T8a：续跑时模块 A 一步报「ReadItem: unknown type 0」——某次 R 崩溃时正在写的分块文件损坏，之后每次续跑都在读到它时失败
#     （任务层面第 2、3 次）。R/U39_t8a_bucket_check.R 逐个试读分块，读不出的改名为 .rds.corrupt（不删除），再在同一克隆中续跑一次
#     （PHASE=resume；重新计算被改名的分块）
#   2 补做逐元素比较（R/U39_check_rds.R；收尾之四中的 3 次因该脚本少一个括号没有执行）：modF 的 S06_0381-0400.rds、
#     u27 结果所用的克隆（u27-power-r2_fail_lib）的两个结果文件夹、v2E 的第 1 次运行、T8a 的全库模块 A 结果
#   用法：bash R/U39_finish6.sh <R/U39_finish5.sh 的 Windows 进程号>（不需要口令）
# ============================================================
set -u
SRC="$(cd "$(dirname "$0")/.." && pwd)"; ROOT=/c/mover/repro_20261027; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"
C="$ROOT/U39_console11.txt"; T="$ROOT/U39_jobs.tsv"; D="$ROOT/1938a87__T8a"
say() { echo "[$(date '+%H:%M:%S')] $*" >> "$C"; }
done_ok() { awk -F'\t' -v j="$1" '$1 == j { s = $4 } END { exit (s == "" ? 1 : 0) }' "$T"; }
cd "$SRC"; unset U_REAL_OUTCOME
say "收尾之六开始；等待进程 $1 结束"
while tasklist //FI "PID eq $1" 2>/dev/null | grep -q " $1 "; do sleep 30; done
say "收尾之五已结束"
if ! done_ok t8a; then
  "$RS" --vanilla R/U39_t8a_bucket_check.R "$D" >> "$C" 2>&1
  m=$(( 52 + 16 + ($(date +%s) - $(date -d "2026-10-28 19:30:31" +%s)) / 60 ))   # 前 3 次已用的分钟数（17:58–18:50、19:14–19:30、19:30 至收尾之五结束）
  say "t8a：在同一克隆中接着运行（任务层面第 4 次；之前已用约 $m 分钟）"
  PHASE=resume MINS=$m bash R/U39_repro.sh t8a >> "$C" 2>&1
fi
"$RS" --vanilla R/U39_check_rds.R "$SRC" "$ROOT/u2-sim-r1__F" modF output_safe/U9_tables/U13F_parts/S06_0381-0400.rds >> "$C" 2>&1
"$RS" --vanilla R/U39_check_rds.R "$SRC" "$ROOT/u27-power-r2_fail_lib" u27 derived_local/u27r2_full derived_local/u27r2_full2 >> "$C" 2>&1
"$RS" --vanilla R/U39_check_rds.R "$SRC" "$ROOT/u2-real-r1__E" v2E derived_local/U14_double/E_real_U17b/run1 >> "$C" 2>&1
done_ok t8a && "$RS" --vanilla R/U39_check_rds.R "$SRC" "$D" t8a derived_local/U9b_moduleA_mover_full.rds vitaldb_local/U9b_moduleA_vitaldb_full.rds >> "$C" 2>&1
say "CHAIN6_DONE"
