#!/usr/bin/env bash
# ============================================================
# U28 遮蔽演练（OSF v3.0 §7「Masked runs on real data」）：在项目根目录运行 bash R/U28_drill.sh
#   两次运行（u28_masked/run1、run2），每次依次在独立进程中运行：M（R0、C、VDB）→ M 第 6 项 → C1 → 事件清点 → L（C、R0、VDB）
#   每个任务的标准输出与错误输出写到 u28_masked/run<k>/logs/；本机 R 进程会随机崩溃，未完成的任务原地重试（最多 8 次，不显示）
#   两次运行结束后比较结果文件（不含日志与完成标记）的 SHA-256；屏幕与 output_safe/U28_drill_status.txt 只有两行：是否完成、哈希是否相同
#   u28_masked/ 列入 .gitignore；冻结之后整个删除，删除前不打开
#   （第一版调度写在 R 里（R/U28_drill.R），由 R 进程启动子进程时演练没有完成；同样的任务由 bash 逐个启动都能完成，因此改用 bash）
# ============================================================
cd "$(dirname "$0")/.." || exit 1
RS="${RSCRIPT:-/c/Program Files/R/R-4.6.1/bin/Rscript.exe}"
ROOT=u28_masked
JOBS=("R/U28_m.R R0:M_R0" "R/U28_m.R C:M_C" "R/U28_m.R VDB:M_VDB" "R/U28_m6.R:M6" "R/U28_c1.R:C1" "R/U28_eventcount.R:EVENTCOUNT" "R/U28_l.R C:L_C" "R/U28_l.R R0:L_R0" "R/U28_l.R VDB:L_VDB")
run_one() {
  local OUT="$ROOT/run$1"; rm -rf "$OUT"; mkdir -p "$OUT/logs"
  export U28_MODE=masked U28_MASKED=1 U28_OUT="$OUT"; unset U_REAL_OUTCOME
  for job in "${JOBS[@]}"; do
    local cmd="${job%%:*}" id="${job##*:}"
    for a in 1 2 3 4 5 6 7 8; do
      [ -f "$OUT/.done_$id" ] && break
      timeout 7200 "$RS" $cmd > "$OUT/logs/${id}_try$a.txt" 2>&1
    done
    [ -f "$OUT/.done_$id" ] || return 1
  done
  return 0
}
hashes() { (cd "$ROOT/run$1" && find . -type f ! -path "./logs/*" ! -name ".done_*" -print0 | sort -z | xargs -0 sha256sum); }
ok="否（失败）"; same="否"
if run_one 1 && run_one 2; then
  ok="是"
  h1="$(hashes 1)"; h2="$(hashes 2)"
  if [ -n "$h1" ] && [ "$h1" = "$h2" ]; then same="是"; fi
fi
printf '遮蔽演练：完成 %s\n两次输出的 SHA-256 相同：%s\n' "$ok" "$same" | tee output_safe/U28_drill_status.txt
