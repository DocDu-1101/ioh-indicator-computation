#!/usr/bin/env bash
# ============================================================
# U39 第三轮收尾之二：模块 E（v2E，tag u2-real-r1）的汇总步骤（U15_moduleE_full.R 的 e4_table）读取 v1.1 模块 A 的内部结果
#   derived_local/U6_internal/real_moduleA.rds；U6_internal 是各模块的输出目录，按规则不链接，克隆中没有这个文件，所以两次运行的汇总都失败
#   （第一个克隆：12:57 起汇总失败，13:12 会话结束后各段又因控制台失效失败；第二个克隆：14:30 与 14:57 汇总失败，报错「找不到 v1.1 模块 A 的结果文件（E4）」）。
#   做法同 u23in：把原项目的这个文件作为只读输入复制（不链接）到新克隆，记 MD5（U39_inputs.tsv）；R/U39_repro.sh 的 v2E 任务本来就从环境变量读 INPUTS，不改代码
#   步骤：1 等 R/U39_finish.sh（Windows 进程号作参数）结束；2 第二个克隆改名为 u2-real-r1__E_fail_input（不删除）；3 按原名新克隆重跑 v2E；
#         4 v2E 的跨项目核对（U14_compare_runs.R，追加到 U39_u14_cross.txt）；5 新克隆的程序库核对
#   用法：bash R/U39_finish2.sh <R/U39_finish.sh 的 Windows 进程号>；模块 E 需要的口令只在启动本脚本的那条命令中设置
# ============================================================
set -u
SRC="$(cd "$(dirname "$0")/.." && pwd)"; ROOT=/c/mover/repro_20261027; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"
C="$ROOT/U39_console7.txt"; X="$ROOT/U39_u14_cross.txt"; D="$ROOT/u2-real-r1__E"
step() { echo "[$(date '+%H:%M:%S')] $*" >> "$C"; }
cd "$SRC"
step "收尾之二开始；等待进程 $1 结束"
while tasklist //FI "PID eq $1" 2>/dev/null | grep -q " $1 "; do sleep 30; done
step "收尾脚本已结束"
[ -e "$D" ] && { mv "$D" "${D}_fail_input" || { step "改名失败：停止"; exit 1; }; step "第二个克隆改名为 u2-real-r1__E_fail_input"; }
INPUTS="derived_local/U6_internal/real_moduleA.rds" bash R/U39_repro.sh v2E >> "$C" 2>&1
unset U_REAL_OUTCOME
echo "== v2E E_real_U17b（第三个克隆；模块 A 的内部结果作只读输入）" >> "$X"
if [ -d "$D/derived_local/U14_double/E_real_U17b/run1" ]; then
  "$RS" --vanilla "$SRC/U14_compare_runs.R" "$SRC/derived_local/U14_double/E_real_U17b/run1" "$D/derived_local/U14_double/E_real_U17b/run1" \
    "$SRC/output_safe/U9_tables/U14_double/E_real_U17b/run1" "$D/output_safe/U9_tables/U14_double/E_real_U17b/run1" >> "$X" 2>&1
else echo "克隆中没有第 1 次运行" >> "$X"; fi
[ -d "$D/renv/library" ] && "$RS" --vanilla R/U39_lib_check.R "$D" >> "$C" 2>&1
step "CHAIN2_DONE"
