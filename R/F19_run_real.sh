#!/usr/bin/env bash
# ============================================================
# F19 B 部分的真实运行（方案 protocol/F19_plan.md §3 B4；补充 19 第 4 节）。只由作者本人另开一个 Git Bash 窗口、在仓库根目录运行：
#     bash R/F19_run_real.sh
#   开头用 read -s 请作者输入口令：不回显，不进命令历史；只 export 给下面两个 R 进程，结束时（包括出错退出时）unset
#   经门控脚本 manuscript/_v18_build/rwait_r5.sh（可用内存 ≥3 GB 才启动；renv 检查不符即全停），依次启动两个独立的 R 进程，各写到 derived_local/F19/run1/、run2/
#   R 的随机错误：同一次运行最多试 3 次，每次记进 derived_local/F19/rand_errors.txt；重现守卫不符（返回码 3）或 renv 检查不符（返回码 98）不重试，停止
#   不显示、不记录口令的值；日志（derived_local/F19/run<k>/log_try<a>.txt）中也不写
# ============================================================
set -u
ROOT=/c/mover/mover_gi_project
cd "$ROOT" || { echo "找不到仓库根目录 $ROOT：停止"; exit 2; }
cleanup() { unset U_REAL_OUTCOME U28_MODE F19_OUT; }
trap cleanup EXIT INT TERM
for k in 1 2; do [ -e "derived_local/F19/run$k/F19_B_guard.txt" ] && { echo "derived_local/F19/run$k 中已有结果：停止（不覆盖）"; exit 2; }; done
IFS= read -r -s -p "请输入口令（屏幕上不显示），按回车：" U_REAL_OUTCOME; echo
[ -n "$U_REAL_OUTCOME" ] || { echo "没有输入口令：停止"; exit 2; }
export U_REAL_OUTCOME; export U28_MODE=real
mkdir -p derived_local/F19
for k in 1 2; do
  OUT="derived_local/F19/run$k"; mkdir -p "$OUT"; ok=0
  for a in 1 2 3; do
    echo "第 $k 次运行，第 $a 次尝试，开始：$(date '+%F %T')"
    F19_OUT="$OUT" bash manuscript/_v18_build/rwait_r5.sh R/F19_spline_ci.R > "$OUT/log_try$a.txt" 2>&1; rc=$?
    echo "第 $k 次运行，第 $a 次尝试，结束：$(date '+%F %T')，返回码 $rc"
    if [ "$rc" -eq 0 ]; then ok=1; break; fi
    if [ "$rc" -eq 3 ]; then echo "重现守卫不符（见 $OUT/F19_B_guard.txt）：停止，不重试。请告诉 Claude Code。"; exit 3; fi
    if [ "$rc" -eq 98 ]; then echo "renv 检查不符：全停。请告诉 Claude Code。"; exit 98; fi
    echo "$(date '+%F %T')  run$k 第 $a 次尝试返回码 $rc（日志 $OUT/log_try$a.txt）" >> derived_local/F19/rand_errors.txt
    [ -e "$OUT/F19_B_results.csv" ] && { echo "第 $k 次运行出错但已写出部分结果：停止，不重试。请告诉 Claude Code。"; exit 4; }
  done
  [ "$ok" -eq 1 ] || { echo "第 $k 次运行试了 3 次都没有成功：停止。请告诉 Claude Code。"; exit 5; }
done
echo "两次运行都完成。请回到 Claude Code，告诉它「B 部分跑完了」。"
