#!/usr/bin/env bash
# ============================================================
# U39 第三轮收尾之四：
#   1 u27 重跑：u27-power-r2 克隆的 renv::restore（16:56）没有从本机缓存链接 arrow 25.0.1、xfun 0.61（缓存中都有），而是联网下载并装了
#     arrow 26.0.0、xfun 0.62（renv 自动「修复依赖树」），与 renv_v4.lock 不同（R/U39_lib_check.R 查出；其他 16 个克隆都从缓存链接，没有下载）。
#     结果虽然只差用时，仍按锁文件重跑：该克隆改名为 u27-power-r2_fail_lib（不删除），按原名新克隆；这次把 renv 的软件源指向一个不存在的本地路径
#     （RENV_CONFIG_REPOS_OVERRIDE），不能联网下载——缓存中的版本照常链接，链接不上就直接失败，不会换成别的版本
#   2 哈希不同的 .rds 逐元素比较（R/U39_check_rds.R：只输出不同元素的路径与数值最大差）：modF 的 S06_0381-0400.rds、u27 的两个结果文件夹、
#     T8a 的全库模块 A 结果、v2E 的第 1 次运行
#   3 新 u27 克隆的程序库核对
#   用法：bash R/U39_finish4.sh <R/U39_finish3.sh 的 Windows 进程号>（不需要口令）
# ============================================================
set -u
SRC="$(cd "$(dirname "$0")/.." && pwd)"; ROOT=/c/mover/repro_20261027; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"
C="$ROOT/U39_console9.txt"; D="$ROOT/u27-power-r2"
say() { echo "[$(date '+%H:%M:%S')] $*" >> "$C"; }
cd "$SRC"; unset U_REAL_OUTCOME
say "收尾之四开始；等待进程 $1 结束"
while tasklist //FI "PID eq $1" 2>/dev/null | grep -q " $1 "; do sleep 30; done
say "收尾之三已结束"
[ -e "$D" ] && { mv "$D" "${D}_fail_lib" || { say "改名失败：停止"; exit 1; }; say "u27 的克隆改名为 u27-power-r2_fail_lib"; }
RENV_CONFIG_REPOS_OVERRIDE="file:///C:/mover/repro_20261027/_no_repo" bash R/U39_repro.sh u27 >> "$C" 2>&1
[ -d "$D/renv/library" ] && "$RS" --vanilla R/U39_lib_check.R "$D" >> "$C" 2>&1
"$RS" --vanilla R/U39_check_rds.R "$SRC" "$ROOT/u2-sim-r1__F" modF output_safe/U9_tables/U13F_parts/S06_0381-0400.rds >> "$C" 2>&1
[ -d "$D/derived_local/u27r2_full" ] && "$RS" --vanilla R/U39_check_rds.R "$SRC" "$D" u27 derived_local/u27r2_full derived_local/u27r2_full2 >> "$C" 2>&1
[ -d "$ROOT/1938a87__T8a/derived_local" ] && "$RS" --vanilla R/U39_check_rds.R "$SRC" "$ROOT/1938a87__T8a" t8a derived_local/U9b_moduleA_mover_full.rds vitaldb_local/U9b_moduleA_vitaldb_full.rds >> "$C" 2>&1
[ -d "$ROOT/u2-real-r1__E/derived_local/U14_double/E_real_U17b/run1" ] && "$RS" --vanilla R/U39_check_rds.R "$SRC" "$ROOT/u2-real-r1__E" v2E derived_local/U14_double/E_real_U17b/run1 >> "$C" 2>&1
say "CHAIN4_DONE"
