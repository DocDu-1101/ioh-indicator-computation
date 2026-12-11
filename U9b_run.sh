#!/usr/bin/env bash
# T8a（v2.1）运行包装：按通宵任务的「自主处理规则」，每个 R 脚本最多运行 3 次（失败后等 30 秒），一次只运行一个 R 进程
# 用法：bash U9b_run.sh <脚本1.R> [脚本2.R ...]；日志 output_safe/U9_tables/U9b_run_<脚本名>.log；尝试记录追加到 output_safe/U9_tables/U9b_run_attempts.tsv
cd "$(dirname "$0")"
R="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"; LOGD=output_safe/U9_tables; mkdir -p "$LOGD"
for s in "$@"; do
  base=$(basename "$s" .R); ok=0
  for k in 1 2 3; do
    t0=$(date +%s)
    env -u U_REAL_OUTCOME "$R" "$s" > "$LOGD/U9b_run_${base}.log" 2>&1; ec=$?
    printf "%s\t%s\t第 %d 次\t退出码 %d\t%d 秒\n" "$(date '+%F %T')" "$s" "$k" "$ec" "$(( $(date +%s) - t0 ))" >> "$LOGD/U9b_run_attempts.tsv"
    if [ "$ec" = 0 ]; then ok=1; break; fi
    cp "$LOGD/U9b_run_${base}.log" "$LOGD/U9b_run_${base}_fail${k}.log"
    sleep 30
  done
  if [ "$ok" != 1 ]; then echo "STOP：$s 三次都失败"; exit 1; fi
done
echo "ALL_OK"
