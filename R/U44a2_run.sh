#!/usr/bin/env bash
# ============================================================
# U44a2 开发集试运行的驱动：两个独立 R 进程先后各跑一遍 R/U44a2_devrun.R（今晚一小时内已有 2 次本机 R 随机错误，按规则串行），再运行 R/U44a2_finalize.R
#   重试：脚本有断点（derived_local/U44a2/<运行>/cache），没有新完成断点的失败连续 3 次就停止，最多 8 次（同 R/U43_run.sh）；可用内存 <3 GB 时等待
#   退出码 3（1 分钟上限下有不覆盖，按方案第 3 节停下）不重试
#   进度写进 manuscript/v4_input/夜间任务_20261031_进度.md；不用口令（运行 R 时去掉口令变量）
#   用法（在项目文件夹中，由 WMI 在会话以外启动）：bash R/U44a2_run.sh
# ============================================================
set -u
SRC=/c/mover/mover_gi_project; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"; PG="$SRC/manuscript/v4_input/夜间任务_20261031_进度.md"
export RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE
cd "$SRC" || exit 2
LG=output_safe/U44a2_runs/logs; mkdir -p "$LG"; S=$(date +%m%d%H%M)
prog() { printf "| %s | J4 U44a2 %s | %s | %s |\n" "$(date '+%m-%d %H:%M')" "$1" "$2" "—" >> "$PG"; }
avail() { powershell -NoProfile -Command "[math]::Floor((Get-Counter '\Memory\Available MBytes').CounterSamples[0].CookedValue/1024)" | tr -d '\r'; }
for k in 1 2; do R=run$k; OD="output_safe/U44a2_runs/$R"; [ -f "$OD/.done" ] && continue
  t0=$(date +%s); ok=1; np=0
  for a in 1 2 3 4 5 6 7 8; do until [ "$(avail)" -ge 3 ]; do sleep 60; done
    c0=$(ls "derived_local/U44a2/$R/cache" 2>/dev/null | wc -l)
    env -u U_REAL_OUTCOME "$RS" R/U44a2_devrun.R "$R" > "$LG/${R}_${S}_try$a.txt" 2>&1; st=$?
    [ $st -eq 0 ] && { ok=0; break; }
    [ $st -eq 3 ] && { prog "$R" "停止：1 分钟上限下有不覆盖（方案第 3 节），见 $OD/U44a2_devrun.md"; exit 3; }
    c1=$(ls "derived_local/U44a2/$R/cache" 2>/dev/null | wc -l); if [ "$c1" -gt "$c0" ]; then np=0; else np=$((np + 1)); fi
    [ $np -ge 3 ] && break; sleep 20; done
  m=$(( ($(date +%s) - t0) / 60 ))
  if [ $ok -ne 0 ]; then prog "$R" "失败（日志 $LG/${R}_${S}_try*.txt）"; exit 1; fi
  date '+%m-%d %H:%M:%S' > "$OD/.done"; prog "$R" "完成（第 $a 次尝试，用时 $m 分钟）"
done
for a in 1 2 3; do "$RS" --vanilla R/U44a2_finalize.R > "$LG/finalize_${S}_try$a.txt" 2>&1 && { prog "汇总" "完成：$(tail -n 1 "$LG/finalize_${S}_try$a.txt" | cut -c1-150)"; exit 0; }; sleep 20; done
prog "汇总" "失败（日志 $LG/finalize_${S}_try*.txt）"; exit 1
