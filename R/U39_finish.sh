#!/usr/bin/env bash
# ============================================================
# U39 第三轮收尾：会话两次结束都中断了后台任务（10-27 深夜 modBM；10-28 13:13 左右 v2E——PowerShell 在设置控制台标题时报
#   「No process is on the other end of the pipe」，是会话结束、控制台失效造成的，不是代码错误），所以本脚本由 PowerShell Start-Process
#   在独立的隐藏窗口中启动，会话结束不影响它。步骤：
#   1 等正在运行的上一段驱动（Windows 进程号作参数）结束，保证一次只有一个 R 进程
#   2 因环境失败的双次运行任务（v2E；u23in、u24in 若失败）：失败的克隆改名为 <原名>_fail_session（不删除，留作记录），按原名重新克隆重跑
#     （R/U39_repro.sh 正在被上一段驱动读取，运行中不能修改，所以用改名而不是加参数）
#   3 剩下的任务：t8a、modF、u27（不需要口令，运行时去掉口令变量）
#   4 双次运行任务的跨项目核对：U14_compare_runs.R 比较原项目的第 1 次运行与克隆的第 1 次运行（.rds 数值逐个 |差| ≤ 1e-12，
#     字符、名称完全相同；不比较属性，所以 rds 中只有重试记录一类属性不同时，MD5 不同而这里一致）；只输出是否一致与最大差
#   5 程序库核对（R/U39_lib_check.R）；6 v8c 图 PDF 的元数据比较（R/U39_pdf_meta.R）
#   用法（在原项目文件夹中）：bash R/U39_finish.sh <上一段驱动的 Windows 进程号>；模块 E、U23、U24 需要的口令只在启动本脚本的那条命令中设置
# ============================================================
set -u
SRC="$(cd "$(dirname "$0")/.." && pwd)"; ROOT=/c/mover/repro_20261027; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"
C="$ROOT/U39_console6.txt"; T="$ROOT/U39_jobs.tsv"
step() { echo "[$(date '+%H:%M:%S')] $*" >> "$C"; }
cd "$SRC"
step "收尾开始；等待进程 $1 结束"
while tasklist //FI "PID eq $1" 2>/dev/null | grep -q " $1 "; do sleep 30; done
step "上一段驱动已结束"
done_ok() { awk -F'\t' -v j="$1" '$1 == j { s = $4 } END { exit (s == "" ? 1 : 0) }' "$T"; }   # 该任务最后一行有文件计数 = 运行完成并比较过
rerun() { local j="$1" d="$ROOT/$2"
  if done_ok "$j"; then step "$j：已完成，不重跑"; return; fi
  [ -e "$d" ] && { mv "$d" "${d}_fail_session" || { step "$j：改名失败，跳过"; return; }; step "$j：失败的克隆改名为 $(basename "$d")_fail_session"; }
  bash R/U39_repro.sh "$j" >> "$C" 2>&1; }
rerun u23in u23-real-r1__in
rerun u24in u24-real-r1__in
rerun v2E u2-real-r1__E
env -u U_REAL_OUTCOME bash R/U39_repro.sh t8a modF u27 >> "$C" 2>&1
unset U_REAL_OUTCOME
X="$ROOT/U39_u14_cross.txt"
for p in u26:u26-real-r1:U26_real2 u24c:u24c-real-r1:U24c_real u24b:u24b-real-r1:U24b_real v2HIS:u2-real-r1__HIS:H_real v2HIS:u2-real-r1__HIS:I_real v2HIS:u2-real-r1__HIS:S_real \
         v2E:u2-real-r1__E:E_real_U17b u23in:u23-real-r1__in:U23_real u24in:u24-real-r1__in:U24_real; do
  IFS=: read -r j d n <<< "$p"; [ -d "$ROOT/$d/derived_local/U14_double/$n/run1" ] || { echo "== $j $n：克隆中没有第 1 次运行" >> "$X"; continue; }
  echo "== $j $n" >> "$X"
  "$RS" --vanilla "$SRC/U14_compare_runs.R" "$SRC/derived_local/U14_double/$n/run1" "$ROOT/$d/derived_local/U14_double/$n/run1" \
    "$SRC/output_safe/U9_tables/U14_double/$n/run1" "$ROOT/$d/output_safe/U9_tables/U14_double/$n/run1" >> "$X" 2>&1; done
step "跨项目核对完成：$X"
CL=""; for d in c0b-exposure-r3 v2-post-review-r1 u-real-r1 u26-real-r1 u24c-real-r1 u24b-real-r1 v2-post-review-r1__05bcd u-real-r1__CD u-real-r1__BV u-real-r1__BM \
                u2-real-r1__HIS u2-real-r1__E u23-real-r1__in u24-real-r1__in 1938a87__T8a u2-sim-r1__F u27-power-r2; do [ -d "$ROOT/$d/renv/library" ] && CL="$CL $ROOT/$d"; done
"$RS" --vanilla R/U39_lib_check.R $CL >> "$C" 2>&1; step "程序库核对完成"
"$RS" --vanilla R/U39_pdf_meta.R "$SRC" "$ROOT/ms-draft-v8c-pre" >> "$C" 2>&1; step "PDF 比较完成"
step "CHAIN_DONE"
