#!/usr/bin/env bash
# ============================================================
# U43 收尾与 U42 用真实结局的重跑（J1 真实模式续跑、J3、J4）的后台任务队列（2026-10-31；作者调整的运行规则，其余规则不变）
#   第 0 项 U43（R/U43_run.sh；不用口令，脚本运行 R 时去掉口令变量）。U43 往主项目写文件：16:35 的版本让 J1、J3、J4 都在 U43 结束之后才开始；16:4x 起（作者：开启双任务）可以并行，清单按 R/U42_manifest_U43_paths.txt 逐个排除 U43 的文件：
#     重跑驱动前后核对主项目原输出的清单（R/U42_manifest.R，只排除 U42 自己写的文件，不为 U43 排除任何文件）
#   J1、J3、J4 互不依赖：J3（U29c）、J4（U29d）读的是 J1m 克隆中的模块 M 结果（R/U42_rerun.sh 中的 J1D），不读 J1 的输出
#   J1 从断点续跑（U42_RESUME=1：续用克隆 u42-J1，已完成的任务不重做；同登记的 R/U29_real.sh 原地重试）
#   同时运行的任务数：读 C:/mover/repro_20261027/U42_queue_maxp.txt（1 或 2，缺省 1；作者说可以时由 Claude Code 改成 2）；
#     任何时刻最多 2 个；每个任务内部一次只有一个 R 进程，所以 R 进程也不超过 2 个。正在运行的重跑驱动按进程列表识别
#   可用内存（Windows 的 Available MBytes）低于 3 GB 时不启动任何新任务；已有一个任务在运行时，启动第二个需要至少 4 GB
#   一小时内出现 2 次本机 R 随机环境错误（各项重试日志中的 locked binding 等），就退回一次只跑一个，并写进度
#   失败：一项失败不影响其他项（记录后接着做下一项）；两次运行逐字节相同的要求不变（由各项的比较脚本核对）
#   全部结束后依次运行（一次一个 R 进程）：R/U42_regress.R、R/U42_j1_vs_j1m.R、R/U42_old_vs_new.R；第 6 步由 Claude Code 看过结果后做
#   口令：只从启动本队列的进程的环境来（同 U39），本脚本中不写
#   用法：由 PowerShell 经 WMI（Win32_Process.Create）在会话以外启动，在项目文件夹中：bash R/U42_queue.sh U43 J1 J3 J4
# ============================================================
set -u
SRC=/c/mover/mover_gi_project; ROOT=/c/mover/repro_20261027; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"
PG="$SRC/manuscript/v4_input/夜间任务_20261030_进度.md"; QL=$ROOT/U42_queue_console.txt; CF=$ROOT/U42_queue_maxp.txt
cd "$SRC" || exit 2
q() { echo "[$(date '+%m-%d %H:%M:%S')] $*" >> "$QL"; }
prog() { printf "| %s | %s | %s | %s |\n" "$(date '+%m-%d %H:%M')" "$1" "$2" "$3" >> "$PG"; }
[ -n "${U_REAL_OUTCOME:-}" ] || { q "没有设置口令：停止"; exit 4; }
ps1() { powershell -NoProfile -Command "$1" | tr -d '\r'; }
u43_on() { [ "$(ps1 "@(Get-CimInstance Win32_Process | Where-Object { \$_.Name -ne 'powershell.exe' -and \$_.CommandLine -match 'U43_run[.]sh|U43_feasibility' }).Count")" -gt 0 ]; }
drivers() { ps1 "Get-CimInstance Win32_Process | Where-Object { \$_.Name -eq 'bash.exe' -and \$_.CommandLine -match 'U42_rerun[.]sh\s+(J\S+)' } | ForEach-Object { [regex]::Match(\$_.CommandLine, 'U42_rerun[.]sh\s+(J\S+)').Groups[1].Value } | Sort-Object -Unique"; }
avail_gb() { ps1 "[math]::Floor((Get-Counter '\Memory\Available MBytes').CounterSamples[0].CookedValue/1024)"; }
maxp() { local m; m=$(tr -dc '123' < "$CF" 2>/dev/null | head -c 1); case "$m" in 2|3) echo "$m";; *) echo 1;; esac; }   # 2026-10-31 20:4x 作者：内存有剩余，可以三任务（第二、第三个都需可用内存 ≥4 GB）
errs() { find "$ROOT"/u42-J1/_u42 "$ROOT"/u42-J3/_u42 "$ROOT"/u42-J4/_u42 "$ROOT"/u42-J1/derived_local/U29_real/run1/logs "$ROOT"/u42-J1/derived_local/U29_real/run2/logs "$SRC/output_safe/U43_runs/logs" \
    -maxdepth 1 -type f -name "*try*" -mmin -60 $( [ -f "$ROOT/U42_queue_errs_reset" ] && echo "-newer $ROOT/U42_queue_errs_reset" ) 2>/dev/null | xargs -r grep -l -E "locked binding|namespace load failed|invalid filename argument|No process is on the other end" 2>/dev/null | wc -l; }
# 2026-10-31 20:4x（作者：继续双任务）：退回规则只计 U42_queue_errs_reset 这个标记文件之后出现的错误（作者已知此前的 2 次，同意恢复双任务）
FELL=0; declare -A PID=(); PEND=(); DO43=0; T0=$(date +%s)   # PID=() 必须写：set -u 下空的关联数组否则算未定义
for a in "$@"; do if [ "$a" = U43 ]; then DO43=1; else PEND+=("$a"); fi; done
q "队列开始：$*（同时运行的任务数上限 $(maxp)；已在运行的重跑：$(drivers | paste -sd ' ')；U43 运行中：$(u43_on && echo 是 || echo 否)）"
prog "队列" "开始：$*（先 U43，之后 J1 续跑、J3、J4；同时运行的任务数上限按 U42_queue_maxp.txt，现为 $(maxp)；可用内存 <3 GB 不启动，第二个需 ≥4 GB）" "—"
# ---------- 第 0 项：U43（一次一个 R 进程；之后才开始重跑） ----------
if [ $DO43 -eq 1 ]; then
  until [ -z "$(drivers)" ] && ! u43_on && [ "$(avail_gb)" -ge 3 ]; do sleep 60; done
  q "启动 U43（可用内存 $(avail_gb) GB）"; prog "U43" "启动（R/U43_run.sh：第 2 次运行从断点接着做，再由两次运行各自的缓存重新生成报告）" "—"
  bash R/U43_run.sh > /dev/null 2>&1; st=$?; q "U43 结束：退出码 $st"
  [ $st -eq 0 ] || prog "U43" "失败（退出码 $st；见 output_safe/U43_runs/logs/）；接着做重跑" "—"
fi
# ---------- J1、J3、J4 ----------
while :; do
  for j in "${!PID[@]}"; do p=${PID[$j]}; if ! kill -0 "$p" 2>/dev/null; then wait "$p"; st=$?; unset "PID[$j]"; q "$j 结束：退出码 $st"
      [ $st -eq 0 ] || [ $st -eq 1 ] || prog "U42 第 5 步 $j" "失败（退出码 $st，见 C:/mover/repro_20261027/U42_rerun_console.txt）；接着做其余各项" "—"; fi; done
  D=$(drivers); nd=$(echo "$D" | grep -c .)
  [ ${#PEND[@]} -eq 0 ] && [ $nd -eq 0 ] && break
  if [ $FELL -eq 0 ] && [ "$(errs)" -ge 2 ]; then FELL=1; q "一小时内 2 次 R 随机环境错误：退回一次只跑一个"; prog "队列" "一小时内出现 2 次本机 R 随机环境错误，退回一次只跑一个 R 任务" "—"; fi
  MAXP=$(maxp); [ $FELL -eq 1 ] && MAXP=1
  # 2026-10-31 16:4x（作者：开启双任务）：重跑可以与 U43 并行，U43 算一个任务；清单只按 R/U42_manifest_U43_paths.txt 逐个排除 U43 的文件
  if [ ${#PEND[@]} -gt 0 ]; then fg=$(avail_gb); on=0; u43_on && on=1; nd=$((nd + on))
    if [ $nd -lt $MAXP ] && [ "$fg" -ge 3 ] && { [ $nd -eq 0 ] || [ "$fg" -ge 4 ]; }; then j=${PEND[0]}; PEND=("${PEND[@]:1}")
      if [ "$j" = J1 ]; then U42_RESUME=1 bash R/U42_rerun.sh J1 > /dev/null 2>&1 & else bash R/U42_rerun.sh "$j" > /dev/null 2>&1 & fi; PID[$j]=$!
      q "启动 $j（同时运行的其他任务 $nd 个；可用内存 $fg GB）"; prog "U42 第 5 步 $j" "启动（同时运行的其他任务 $nd 个，可用内存 $fg GB$( [ "$j" = J1 ] && echo '；从断点续跑')）" "—"; sleep 120; continue; fi; fi
  sleep 60; done
for j in "${!PID[@]}"; do wait "${PID[$j]}"; st=$?; q "$j 结束：退出码 $st"; [ $st -eq 0 ] || [ $st -eq 1 ] || prog "U42 第 5 步 $j" "失败（退出码 $st，见 C:/mover/repro_20261027/U42_rerun_console.txt）" "—"; done
q "各项都已结束，开始回归检查与对照"
for s in R/U42_regress.R R/U42_j1_vs_j1m.R R/U42_old_vs_new.R; do n=0
  until [ "$(avail_gb)" -ge 3 ]; do sleep 60; done
  for a in 1 2 3; do n=$a; "$RS" --vanilla "$s" > "$ROOT/_u42q_$(basename "$s" .R)_try$a.txt" 2>&1 && break; n=0; sleep 20; done
  if [ $n -gt 0 ]; then prog "U42 $(basename "$s")" "完成（第 $n 次尝试）：$(tail -n 1 "$ROOT/_u42q_$(basename "$s" .R)_try$n.txt" | cut -c1-120)" "—"
  else prog "U42 $(basename "$s")" "失败（连续 3 次，日志 C:/mover/repro_20261027/_u42q_$(basename "$s" .R)_try*.txt）" "—"; fi; done
m=$(( ($(date +%s) - T0) / 60 )); q "队列结束（用时 $m 分钟）"; prog "队列" "结束；U42 第 6 步、U43 回报等 Claude Code 看过结果后做" "用时 $m 分钟"
