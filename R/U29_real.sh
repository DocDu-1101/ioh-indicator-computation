#!/usr/bin/env bash
# ============================================================
# U29 真实运行（OSF v3.0 登记之后，2026-10-23）：在项目根目录运行 bash R/U29_real.sh
#   冻结在 v3-prereal-freeze-r2 的分析脚本，真实模式，两次独立运行（derived_local/U29_real/run1、run2），每次依次在独立进程中运行：
#     M（R0、C、VDB）→ M 第 6 项 → C1 → L（C、R0、VDB）
#   每次运行之前先用 R/U29_v28d.R（99_verify 的 V28d 代码块）核对分析文件与冻结 tag 逐一相同，不通过即停止
#   口令 U_REAL_OUTCOME 只在本脚本的进程（及其子进程）中设置
#   本机 R 进程会随机崩溃：未完成的任务原地重试（最多 8 次）；每次尝试的输出写到 run<k>/logs/<任务>_try<次>.txt（derived_local 之下）
#   屏幕与 output_safe/U29/real_run_status.txt 只有每次运行是否完成，以及每个任务的尝试次数
# ============================================================
cd "$(dirname "$0")/.." || exit 1
RS="${RSCRIPT:-/c/Program Files/R/R-4.6.1/bin/Rscript.exe}"
ROOT=derived_local/U29_real
JOBS=("R/U28_m.R R0:M_R0" "R/U28_m.R C:M_C" "R/U28_m.R VDB:M_VDB" "R/U28_m6.R:M6" "R/U28_c1.R:C1" "R/U28_l.R C:L_C" "R/U28_l.R R0:L_R0" "R/U28_l.R VDB:L_VDB")
ST=output_safe/U29/real_run_status.txt; mkdir -p output_safe/U29; : > "$ST"
run_one() {
  local OUT="$ROOT/run$1"
  for a in 1 2 3 4; do "$RS" R/U29_v28d.R "第 3 步 真实运行 run$1 之前" > /dev/null 2>&1; tail -1 output_safe/U29_v28d_log.txt | grep -q "run$1 之前.*\[PASS\]" && break; tail -1 output_safe/U29_v28d_log.txt | grep -q "run$1 之前.*\[FAIL\]" && return 2; done
  tail -1 output_safe/U29_v28d_log.txt | grep -q "run$1 之前.*\[PASS\]" || return 2
  rm -rf "$OUT"; mkdir -p "$OUT/logs"
  export U28_MODE=real U_REAL_OUTCOME=YES_AFTER_OSF_V3 U28_OUT="$OUT"; unset U28_MASKED
  for job in "${JOBS[@]}"; do
    local cmd="${job%%:*}" id="${job##*:}" n=0
    for a in 1 2 3 4 5 6 7 8; do
      [ -f "$OUT/.done_$id" ] && break
      n=$a; timeout 7200 "$RS" $cmd > "$OUT/logs/${id}_try$a.txt" 2>&1
    done
    echo "run$1 $id 尝试次数 $n" >> "$ST"
    [ -f "$OUT/.done_$id" ] || return 1
  done
  return 0
}
for k in 1 2; do
  run_one $k; rc=$?
  if [ $rc -eq 0 ]; then echo "run$k：完成 是" | tee -a "$ST"; else echo "run$k：完成 否（代码 $rc）" | tee -a "$ST"; exit 1; fi
done
