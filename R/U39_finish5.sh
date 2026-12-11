#!/usr/bin/env bash
# ============================================================
# U39 第三轮收尾之五：T8a（新克隆 1938a87__T8a，已复制 U1_map_percentiles.csv）的第 3 个脚本 U9b_T8a_mover_moduleA.R 三次都失败，
#   原因是本机 R 的随机错误（「cannot change value of locked binding for 'FUN'」「'names' must be a character vector」），每次失败处不同；
#   该脚本按分块存盘、已完成的分块跳过（三次分别从 00、0a、59 号分块开始），所以在同一克隆中接着运行（R/U39_repro.sh 的 PHASE=resume，
#   不改代码；U9b_run.sh 会重跑前两个脚本——抽取与 MOVER 队列，结果确定——模块 A 从已完成的分块之后接着算）。
#   按「环境错误最多重试 3 次」：任务层面最多再运行 2 次（第 1 次为 18:01 那次）
#   步骤：1 等 R/U39_finish4.sh（Windows 进程号作参数）结束；2 PHASE=resume 最多 2 次；3 T8a 的全库模块 A 结果逐元素比较（R/U39_check_rds.R）
#   用法：bash R/U39_finish5.sh <R/U39_finish4.sh 的 Windows 进程号>（不需要口令）
# ============================================================
set -u
SRC="$(cd "$(dirname "$0")/.." && pwd)"; ROOT=/c/mover/repro_20261027; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"
C="$ROOT/U39_console10.txt"; T="$ROOT/U39_jobs.tsv"; D="$ROOT/1938a87__T8a"
say() { echo "[$(date '+%H:%M:%S')] $*" >> "$C"; }
done_ok() { awk -F'\t' -v j="$1" '$1 == j { s = $4 } END { exit (s == "" ? 1 : 0) }' "$T"; }
cd "$SRC"; unset U_REAL_OUTCOME
say "收尾之五开始；等待进程 $1 结束"
while tasklist //FI "PID eq $1" 2>/dev/null | grep -q " $1 "; do sleep 30; done
say "收尾之四已结束"
m=52   # 18:01 那次运行（从克隆开始 17:58 到 18:50）已用的分钟数
for k in 1 2; do
  done_ok t8a && break
  t0=$(date +%s); say "t8a：在同一克隆中接着运行（任务层面第 $((k + 1)) 次）"
  PHASE=resume MINS=$m bash R/U39_repro.sh t8a >> "$C" 2>&1
  m=$(( m + ($(date +%s) - t0) / 60 ))
done
done_ok t8a && "$RS" --vanilla R/U39_check_rds.R "$SRC" "$D" t8a derived_local/U9b_moduleA_mover_full.rds vitaldb_local/U9b_moduleA_vitaldb_full.rds >> "$C" 2>&1
say "CHAIN5_DONE"
