#!/usr/bin/env bash
# ============================================================
# U39 第三轮收尾之三：T8a（提交 1938a87）的第 3 个脚本 U9b_T8a_mover_moduleA.R 读取 output_safe/tables/U1_map_percentiles.csv
#   （U1_feasibility.R 的输出，不在 git 中），克隆中没有，三次都失败（前两个脚本：抽取、MOVER 队列都已完成）。
#   做法同 u23in：把这个文件加入只读输入复制到新克隆（记 MD5）。R/U39_repro.sh 中 t8a 的 INPUTS 写在任务定义里，且驱动正被其他进程读取、
#   运行中不能修改，所以这里读入驱动的函数（不带任务名，驱动末尾的循环什么也不做），把 run_job 包一层：调用时在原来的 INPUTS 之后追加 EXTRA_INPUTS，
#   任务定义（命令、不链接的项、比较的路径）原样使用
#   步骤：1 等 R/U39_finish2.sh（Windows 进程号作参数）结束；2 失败的克隆改名为 1938a87__T8a_fail_input（不删除）；3 按原名新克隆重跑 t8a；4 新克隆的程序库核对
#   用法：bash R/U39_finish3.sh <R/U39_finish2.sh 的 Windows 进程号>（不需要口令；U9b_run.sh 运行各脚本时也去掉口令变量）
# ============================================================
set -u
ROOT=/c/mover/repro_20261027; C="$ROOT/U39_console8.txt"; D="$ROOT/1938a87__T8a"
say() { echo "[$(date '+%H:%M:%S')] $*" >> "$C"; }
cd "$(dirname "$0")/.."
say "收尾之三开始；等待进程 $1 结束"
while tasklist //FI "PID eq $1" 2>/dev/null | grep -q " $1 "; do sleep 30; done
say "收尾之二已结束"
[ -e "$D" ] && { mv "$D" "${D}_fail_input" || { say "改名失败：停止"; exit 1; }; say "失败的克隆改名为 1938a87__T8a_fail_input"; }
unset U_REAL_OUTCOME
set --; source R/U39_repro.sh >> "$C" 2>&1   # 只定义函数
eval "orig_$(declare -f run_job)"
run_job() { INPUTS="${INPUTS:-} ${EXTRA_INPUTS:-}" orig_run_job "$@"; }
EXTRA_INPUTS="output_safe/tables/U1_map_percentiles.csv" job t8a >> "$C" 2>&1
[ -d "$D/renv/library" ] && "$RS" --vanilla R/U39_lib_check.R "$D" >> "$C" 2>&1
say "CHAIN3_DONE"
