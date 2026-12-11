#!/usr/bin/env bash
# ============================================================
# U43：两个独立 R 进程各跑一遍 R/U43_feasibility.R（计划 protocol/U43_plan.md 第 4 节；只用暴露数据，不设口令）
#   本机 R 的随机环境错误按原规则重试：同一次运行连续失败 3 次就停止（记进度，不删除任何文件）；已完成的一次不重跑（断点续跑）
#   输出 output_safe/U43_runs/run1、run2；两次的 U43_feasibility.md 与 U43_feasibility_exact.md 必须逐字节相同，相同后复制为
#   output_safe/U43_feasibility.md、manuscript/_supp_parts/U43_feasibility_exact.md；计时复制为 output_safe/U43_timing_run<k>.md（不参与比较）
#   用法（在项目文件夹中）：bash R/U43_run.sh
# ============================================================
set -u
SRC=/c/mover/mover_gi_project; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"; PG="$SRC/manuscript/v4_input/夜间任务_20261030_进度.md"
export RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE
cd "$SRC" || exit 2
LG=output_safe/U43_runs/logs; mkdir -p "$LG"; S=$(date +%m%d%H%M)   # 每次启动的日志另起文件名，不覆盖以前的日志
prog() { printf "| %s | U43 %s | %s | %s |\n" "$(date '+%m-%d %H:%M')" "$1" "$2" "$3" >> "$PG"; }
for k in 1 2; do OD="output_safe/U43_runs/run$k"
  [ -f "$OD/.done" ] && continue
  t0=$(date +%s); ok=1; np=0
  # 2026-10-31 补：脚本有断点（derived_local/U43_cache/run<k>），重试从已完成的分块接着做；没有新完成分块的失败连续 3 次就停止，最多 8 次尝试（同 R/U29_real.sh）
  for a in 1 2 3 4 5 6 7 8; do c0=$(ls "$SRC/derived_local/U43_cache/run$k" 2>/dev/null | wc -l)
    env -u U_REAL_OUTCOME "$RS" R/U43_feasibility.R "$OD" > "$LG/run${k}_${S}_try$a.txt" 2>&1 && { ok=0; break; }
    c1=$(ls "$SRC/derived_local/U43_cache/run$k" 2>/dev/null | wc -l); if [ "$c1" -gt "$c0" ]; then np=0; else np=$((np + 1)); fi
    [ $np -ge 3 ] && break; sleep 20; done
  m=$(( ($(date +%s) - t0) / 60 ))
  if [ $ok -ne 0 ]; then prog "第 $k 次运行" "失败（没有新完成分块的失败连续 3 次或共 8 次；日志 $LG/run${k}_${S}_try*.txt）" "用时 $m 分钟"; exit 1; fi
  date '+%m-%d %H:%M:%S' > "$OD/.done"; prog "第 $k 次运行" "完成（第 $a 次尝试）" "用时 $m 分钟"
done
R1=output_safe/U43_runs/run1; R2=output_safe/U43_runs/run2
if cmp -s "$R1/U43_feasibility.md" "$R2/U43_feasibility.md" && cmp -s "$R1/U43_feasibility_exact.md" "$R2/U43_feasibility_exact.md"; then
  cp "$R1/U43_feasibility.md" output_safe/U43_feasibility.md; cp "$R1/U43_feasibility_exact.md" manuscript/_supp_parts/U43_feasibility_exact.md
  for k in 1 2; do cp "output_safe/U43_runs/run$k/U43_timing.md" "output_safe/U43_timing_run$k.md"; done
  prog "两次运行的比较" "逐字节相同；已复制到 output_safe/U43_feasibility.md 与 manuscript/_supp_parts/U43_feasibility_exact.md" "—"
else prog "两次运行的比较" "**不同**（没有复制，原因待查）" "—"; exit 1; fi
