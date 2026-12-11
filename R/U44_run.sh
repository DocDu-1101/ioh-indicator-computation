#!/usr/bin/env bash
# ============================================================
# U44b 的后台驱动（由 WMI 在会话以外启动；不用口令：运行 R 时去掉口令变量）
#   用法：bash R/U44_run.sh precheck   开发集核对（Rscript R/U44_run.R precheck）
#         bash R/U44_run.sh formal     正式运行：run1 先开始；run1 读完病例池（output_safe/U44_runs/run1/.pool_done）之后再启动 run2（U44b 指令第 3 节第 1 条）；
#                                      两个都完成后运行 R/U44_finalize.R
#   每次启动 R 之前可用内存 ≥3 GB，否则等待；同时最多 2 个 R 进程（run1、run2 各一个，单进程）
#   重试：没有新断点的失败连续 3 次就停止，最多 8 次（同 R/U43_run.sh、R/U44a2_run.sh）；断点在 derived_local/U44/<运行>/
#   退出码 3、4（停止条件、与方案不符）不重试，另一个运行也不再开始新的尝试
#   其他非零退出码按本机 R 随机错误记进 logs/rand_errors.txt；一小时内 ≥2 次时退回串行：另一个运行的尝试结束之后才开始，并写进进度表；
#     条件在等待中每分钟重新检查，不再成立就恢复并行（u44-prereal-r1 之后的改动，只影响调度）
#   进度写进 manuscript/v4_input/U44b_progress.md；每次尝试的起止写进 output_safe/U44_runs/logs/attempts.csv（供 R/U44_finalize.R 的运行记录）
# ============================================================
set -u
SRC=/c/mover/mover_gi_project; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"; PG="$SRC/manuscript/v4_input/U44b_progress.md"
export RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE
cd "$SRC" || exit 2
LG=output_safe/U44_runs/logs; mkdir -p "$LG"; S=$(date +%m%d%H%M); ERR="$LG/rand_errors.txt"; LOCK="$LG/serial.lock"; STOPF="$LG/STOP"
[ -f "$LG/attempts.csv" ] || echo "run,attempt,time,event,exit,new_checkpoints" > "$LG/attempts.csv"
prog() { printf "| %s | %s | %s | — |\n" "$(date '+%m-%d %H:%M')" "$1" "$2" >> "$PG"; }
avail() { powershell -NoProfile -Command "[math]::Floor((Get-Counter '\Memory\Available MBytes').CounterSamples[0].CookedValue/1024)" | tr -d '\r'; }
nck() { find "derived_local/U44/$1" -name '*.rds' 2>/dev/null | wc -l; }
recent_err() { [ -f "$ERR" ] || { echo 0; return; }; awk -v n="$(date +%s)" '$1 > n - 3600' "$ERR" | wc -l; }
other() { if [ "$1" = run1 ]; then echo run2; else echo run1; fi; }
run_one() { local R=$1 OD="output_safe/U44_runs/$1"; mkdir -p "$OD"; [ -f "$OD/.done" ] && return 0
  local t0 np=0 a st c0 c1 locked; t0=$(date +%s)
  for a in 1 2 3 4 5 6 7 8; do
    [ -f "$STOPF" ] && { prog "U44 $R" "不再尝试：另一个运行触发了停止条件"; return 3; }
    locked=0                                                                     # 串行只在「一小时内 ≥2 次」成立期间：每分钟重新检查，条件不再成立就不等
    while [ "$(recent_err)" -ge 2 ]; do if [ ! -f "$LG/$(other "$R").running" ] && mkdir "$LOCK" 2>/dev/null; then locked=1; break; fi; sleep 60; done
    until [ "$(avail)" -ge 3 ]; do sleep 60; done
    c0=$(nck "$R"); touch "$LG/$R.running"; echo "$R,$a,$(date '+%F %T'),start,," >> "$LG/attempts.csv"
    env -u U_REAL_OUTCOME "$RS" R/U44_run.R "$R" > "$LG/${R}_${S}_try$a.txt" 2>&1; st=$?
    c1=$(nck "$R"); rm -f "$LG/$R.running"; echo "$R,$a,$(date '+%F %T'),end,$st,$((c1 - c0))" >> "$LG/attempts.csv"
    [ $locked -eq 1 ] && rmdir "$LOCK"
    if [ $st -eq 0 ]; then date '+%F %T' > "$OD/.done"; prog "U44 $R" "完成（第 $a 次尝试；自开始 $(( ($(date +%s) - t0) / 60 )) 分钟）"; return 0; fi
    if [ $st -eq 3 ] || [ $st -eq 4 ]; then touch "$STOPF"; prog "U44 $R" "**停止**（退出码 $st），见 \`$OD/U44_stop.md\`（或 precheck 的报告）"; return $st; fi
    date +%s >> "$ERR"; prog "U44 $R" "第 $a 次尝试失败（退出码 $st；新增断点 $((c1 - c0))；日志 \`$LG/${R}_${S}_try$a.txt\`）"
    [ "$(recent_err)" -ge 2 ] && prog "U44 $R" "一小时内本机 R 随机错误 ≥2 次：此后退回串行"
    if [ "$c1" -gt "$c0" ]; then np=0; else np=$((np + 1)); fi
    [ $np -ge 3 ] && break; sleep 20; done
  prog "U44 $R" "失败（日志 \`$LG/${R}_${S}_try*.txt\`）"; return 1; }
case "${1:-}" in
  precheck) prog "U44 precheck" "开始（后台，WMI）"; run_one precheck; exit $? ;;
  formal) prog "U44 正式运行" "run1 开始（后台，WMI）"; run_one run1 & P1=$!
    until [ -f output_safe/U44_runs/run1/.pool_done ] || ! kill -0 $P1 2>/dev/null; do sleep 30; done
    prog "U44 正式运行" "run1 已读完病例池：run2 开始"; run_one run2 & P2=$!
    wait $P1; s1=$?; wait $P2; s2=$?
    if [ $s1 -ne 0 ] || [ $s2 -ne 0 ]; then prog "U44 正式运行" "未完成（run1 $s1，run2 $s2）；不运行汇总"; exit 1; fi
    for a in 1 2 3; do "$RS" --vanilla R/U44_finalize.R > "$LG/finalize_${S}_try$a.txt" 2>&1; st=$?
      if [ $st -eq 0 ]; then prog "U44 汇总" "完成：$(tail -n 1 "$LG/finalize_${S}_try$a.txt" | cut -c1-150)"; exit 0; fi
      if [ $st -eq 3 ]; then prog "U44 汇总" "**停止：两次运行不一致**，见 \`output_safe/U44_runs/U44_runs_compare.md\`"; exit 3; fi
      sleep 20; done
    prog "U44 汇总" "失败（日志 \`$LG/finalize_${S}_try*.txt\`）"; exit 1 ;;
  *) echo "usage: bash R/U44_run.sh precheck|formal"; exit 2 ;;
esac
