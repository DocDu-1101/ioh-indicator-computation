#!/usr/bin/env bash
# ============================================================
# U42 第 5 步：在 tag u42-d3fix-code-r1 的干净克隆中重跑受影响的输出（计划 protocol/U42_plan.md 第 5 节；清单与顺序见 output_safe/U42_scope.md 第 4 节）
#   每个任务一个克隆 C:/mover/repro_20261027/u42-<任务>；输入用 R/U39_link_inputs2.ps1 只读链接，任务的输出目录不链接；
#   依赖登记结果的任务，derived_local/U29_real 只读链接到 J1 克隆中的更正结果（U35 的 derived_local/U33 链接到 J8 克隆）。程序包用主项目的库（与 renv_v4.lock 相同）
#   每项两个独立 R 进程各跑一遍；运行命令照原运行（R/U29_real.sh、R/U38b_repro_more.sh、reproduce/U32_reproduce_all.sh 中的写法）
#   J1：R/U29_real.sh 运行前要求 R/U29_v28d.R 通过（附录 E 的文件都未改动），更正后不可能通过；这里改为核对「附录 E 中除 R/U28_lib_m.R 外的文件与附录 E 记录的
#     SHA-256 相同，R/U28_lib_m.R 与 tag u42-d3fix-code-r1 中的相同」，不通过就停止；任务清单与重试照抄 R/U29_real.sh
#   真实结局的口令：J1–J4 需要，只从启动本脚本的命令的环境变量来，本脚本中不写；其余任务运行时去掉口令变量
#   每个任务前后各列一次主项目原输出的清单（R/U42_manifest.R），必须相同，否则停止。重跑的输出复制到主项目 output_safe/U42/<任务>/（文件名加 _d3fix）
#   用法（在原项目文件夹中）：bash R/U42_rerun.sh J1 J2 …
# ============================================================
set -u
SRC=/c/mover/mover_gi_project; ROOT=/c/mover/repro_20261027; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"; TAG=u42-d3fix-code-r1
LOG=$ROOT/U42_rerun_console.txt; JT=$ROOT/U42_rerun_jobs.tsv
export RENV_PATHS_LIBRARY="$SRC/renv/library" RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE GIT_CEILING_DIRECTORIES="$(cygpath -m "$ROOT")"
[ -f "$JT" ] || printf "job\tstatus\tstart\tend\n" > "$JT"
step() { echo "[$(date '+%m-%d %H:%M:%S')] $*" >> "$LOG"; }
jt() { printf "%s\t%s\t%s\t%s\n" "$1" "$2" "$3" "$(date '+%m-%d %H:%M:%S')" >> "$JT"; }
mani() { (cd "$SRC" && "$RS" --vanilla R/U42_manifest.R "$1" > /dev/null 2>&1); }
need_pw() { [ -n "${U_REAL_OUTCOME:-}" ] || { step "$1：需要真实结局的口令（启动命令的环境变量），没有设置：停止"; exit 4; }; }
clone() { local name="$1" excl="$2" d="$ROOT/u42-$1"
  # 2026-10-31 补：U42_RESUME=1 时，已存在且在 $TAG 上的克隆照原样续用（断点续跑；只用于 J1，J1 不建联接）
  if [ -e "$d" ] && [ "${U42_RESUME:-}" = 1 ] && [ "$(git -C "$d" rev-parse HEAD)" = "$(git -C "$SRC" rev-parse "$TAG^{commit}")" ]; then step "$name：续用已有的克隆 $d（断点续跑）"; echo "$d"; return 0; fi
  [ -e "$d" ] && { step "$name：$d 已存在，停止"; exit 2; }
  git clone -q "$SRC" "$d" && git -C "$d" checkout -q "$TAG" || { step "$name：克隆或 checkout 失败"; exit 2; }
  [ "$(git -C "$d" rev-parse HEAD)" = "$(git -C "$SRC" rev-parse "$TAG^{commit}")" ] || { step "$name：克隆不在 $TAG"; exit 2; }
  mkdir -p "$d/_u42"; powershell -NoProfile -ExecutionPolicy Bypass -File "$(cygpath -w "$SRC/R/U39_link_inputs2.ps1")" -Src "$(cygpath -w "$SRC")" -Dest "$(cygpath -w "$d")" -OutList "$excl" > "$d/_u42/link.txt" 2>&1 || { step "$name：链接失败"; exit 2; }
  grep -q '^OUT_DIR <- "output_safe"' "$d/config.R" && grep -q '^LOCAL_DIR <- "derived_local"' "$d/config.R" || { step "$name：config.R 的输出路径不是相对路径"; exit 2; }
  echo "$d"; }
junc() { local d="$1" sub="$2" from="$3"; [ -e "$d/derived_local/$sub" ] && { step "$d/derived_local/$sub 已存在（应不链接）：停止"; exit 2; }
  [ -d "$from" ] || { step "$from 不存在：停止"; exit 2; }
  powershell -NoProfile -Command "New-Item -ItemType Junction -Path '$(cygpath -w "$d/derived_local/$sub")' -Target '$(cygpath -w "$from")' | Out-Null" || { step "联接 $sub 失败"; exit 2; } }
try3() { local d="$1" log="$2"; shift 2; local k; for k in 1 2 3; do [ -e "$log.try$k" ] && mv "$log.try$k" "$log.try${k}_prev_$(date +%m%d%H%M%S)"   # 2026-10-31 补：以前的日志改名保留
    ( cd "$d" && eval "$@" ) > "$log.try$k" 2>&1 && return 0; step "  第 $k 次失败：$(tail -1 "$log.try$k" | cut -c1-150)"; sleep 20; done; return 1; }
snap() { local d="$1" k="$2"; shift 2; local p; mkdir -p "$d/_u42/run$k"; for p in "$@"; do [ -e "$d/$p" ] && { mkdir -p "$d/_u42/run$k/$(dirname "$p")"; cp -r "$d/$p" "$d/_u42/run$k/$p"; }; done; }
collect() { local d="$1" job="$2" mark="$d/_u42/start" f rel tgt
  ( cd "$d" && find output_safe manuscript/_supp_parts examples/synthetic_bp/out -type f -newer "$mark" 2>/dev/null ) | while read -r rel; do
    case "$rel" in */.done*|*.log) continue;; esac
    tgt="$SRC/output_safe/U42/$job/${rel%.*}_d3fix.${rel##*.}"
    case "$rel" in manuscript/_supp_parts/*) f="${rel#manuscript/_supp_parts/}"; tgt="$SRC/manuscript/_supp_parts/U42_rerun/$job/${f%.*}_d3fix.${f##*.}";; esac   # 精确数版不放进 output_safe（2026-10-31 改）
    mkdir -p "$(dirname "$tgt")"; cp "$d/$rel" "$tgt"; done; }
run_job() { local job="$1" t0; t0="$(date '+%m-%d %H:%M:%S')"; local m0="$ROOT/_u42_mani_${job}_0.txt" m1="$ROOT/_u42_mani_${job}_1.txt" f
  for f in "$m0" "$m1"; do [ -e "$f" ] && mv "$f" "${f%.txt}_prev_$(date +%m%d%H%M%S).txt"; done   # 2026-10-31 补：续跑时以前的清单改名保留，不覆盖
  mani "$m0" || { step "$job：清单失败"; exit 3; }
  step "$job：开始"; if "job_$job"; then st=完成; else st=失败; fi
  mani "$m1"; cmp -s "$m0" "$m1" || { step "$job：主项目原输出的清单在运行前后不同：停止"; jt "$job" "清单不同" "$t0"; exit 3; }
  step "$job：$st（主项目原输出的清单前后相同）"; jt "$job" "$st" "$t0"
  printf "| %s | U42 第 5 步 %s | %s | 开始 %s |\n" "$(date '+%m-%d %H:%M')" "$job" "$st" "$t0" >> "$SRC/manuscript/v4_input/夜间任务_20261030_进度.md"   # 夜间指令第 0 节第 3 条
  [ "$st" = 完成 ] || exit 1; }

# ---------- J1：登记的 U29 链条（任务清单与重试照抄 R/U29_real.sh） ----------
appendixE_ok() { local d="$1" ok=0 n=0 p h b; local PS=()
  # 与 99_verify.R 的 V28d 相同的算法：对 git 中的文件内容（git cat-file blob）算 SHA-256，再用 git diff --quiet 确认工作区未改动（不受 Windows 换行转换影响）
  while IFS='|' read -r _ p h _; do p="$(echo "$p" | tr -d ' `')"; h="$(echo "$h" | tr -d ' `')"; [ -n "$p" ] || continue; n=$((n + 1)); PS+=("$p")
    b="$(git -C "$d" cat-file blob "HEAD:$p" | sha256sum | cut -d' ' -f1)"
    if [ "$p" = "R/U28_lib_m.R" ]; then { [ "$b" = "$(git -C "$SRC" cat-file blob "$TAG:R/U28_lib_m.R" | sha256sum | cut -d' ' -f1)" ] && [ "$b" != "$h" ]; } || { step "  附录 E：R/U28_lib_m.R 不是 $TAG 中的更正版本"; ok=1; }
    else [ "$b" = "$h" ] || { step "  附录 E：$p 与记录的 SHA-256 不同"; ok=1; }; fi
  done < <(grep -E '^\| `[^`]+` \| `[0-9a-f]{64}` \|' "$d/protocol/appendix/Appendix_E.md")
  git -C "$d" diff --quiet HEAD -- "${PS[@]}" || { step "  附录 E：克隆的工作区与 HEAD 不同"; ok=1; }
  step "  附录 E：$n 个文件；除 R/U28_lib_m.R 外与记录的 SHA-256 相同、R/U28_lib_m.R 为 $TAG 中的更正版本、工作区未改动：$([ $ok -eq 0 ] && echo 是 || echo 否)"; return $ok; }
job_J1() { need_pw J1; local d; d="$(clone J1 U29_real)" || return 1; [ -f "$d/_u42/start" ] || touch "$d/_u42/start"; appendixE_ok "$d" || return 1   # 续跑时保留原来的开始标记
  local JOBS=("R/U28_m.R R0:M_R0" "R/U28_m.R C:M_C" "R/U28_m.R VDB:M_VDB" "R/U28_m6.R:M6" "R/U28_c1.R:C1" "R/U28_l.R C:L_C" "R/U28_l.R R0:L_R0" "R/U28_l.R VDB:L_VDB") k job cmd id a n
  mkdir -p "$d/output_safe/U29"; [ -f "$d/output_safe/U29/real_run_status.txt" ] || : > "$d/output_safe/U29/real_run_status.txt"   # 续跑时不清空
  for k in 1 2; do local OUT="derived_local/U29_real/run$k"; mkdir -p "$d/$OUT/logs"
    grep -qx "run$k：完成 是" "$d/output_safe/U29/real_run_status.txt" && continue
    for job in "${JOBS[@]}"; do cmd="${job%%:*}"; id="${job##*:}"; n=0
      [ -f "$d/$OUT/.done_$id" ] && continue                                    # 续跑：已完成的任务不重做（首次运行时没有完成标记，不受影响）
      for a in 1 2 3 4 5 6 7 8; do [ -f "$d/$OUT/.done_$id" ] && break; n=$a; lg="$d/$OUT/logs/${id}_try$a.txt"
        [ -e "$lg" ] && mv "$lg" "${lg%.txt}_prev_$(date +%m%d%H%M%S).txt"     # 被中断的尝试的日志改名保留
        ( cd "$d" && env -u U28_MASKED U28_MODE=real U28_OUT="$OUT" timeout 7200 "$RS" $cmd ) > "$lg" 2>&1; done
      echo "run$k $id 尝试次数 $n" >> "$d/output_safe/U29/real_run_status.txt"; [ -f "$d/$OUT/.done_$id" ] || { step "J1：run$k $id 8 次都没有完成"; return 1; }
    done; echo "run$k：完成 是" >> "$d/output_safe/U29/real_run_status.txt"; step "J1：run$k 完成"; done
  # 2026-10-31 补：R/U29_attempts.R 改用包装 R/U42_u29_attempts_redact.R（报错行中的本机路径替换为「<本机路径>」后再做原脚本的隐私检查；10-31 20:54 三次都因本机 R 随机错误的报错带有程序库路径而停止）
  local w2; w2="$(cygpath -m "$SRC")/R/U42_u29_attempts_redact.R"
  for s in R/U29_compare.R R/U29_meta.R "$w2" R/U29_report.R; do try3 "$d" "$d/_u42/$(basename "$s" .R)" "U28_MODE=real \"$RS\" \"$s\"" || return 1; done
  collect "$d" J1; }
# ---------- J1m（2026-10-30 夜间续跑；作者不在，不用口令）：只有模块 M 与第 6 项，用 R/U42_m_nomode.R、R/U42_m6_nomode.R（R/U28_m.R、R/U28_m6.R 去掉 u28_mode() 的副本）----------
#   C1 与模块 L 用真实结局，今晚不跑（见 manuscript/v4_input/U42_progress.md）；任务清单、输出目录与重试同 J1
job_J1m() { local d; d="$(clone J1m U29_real)" || return 1; touch "$d/_u42/start"; appendixE_ok "$d" || return 1
  local JOBS=("$SRC/R/U42_m_nomode.R R0:M_R0" "$SRC/R/U42_m_nomode.R C:M_C" "$SRC/R/U42_m_nomode.R VDB:M_VDB" "$SRC/R/U42_m6_nomode.R:M6") k job cmd id a n
  mkdir -p "$d/output_safe/U29"; : > "$d/output_safe/U29/real_run_status.txt"
  for k in 1 2; do local OUT="derived_local/U29_real/run$k"; mkdir -p "$d/$OUT/logs"
    for job in "${JOBS[@]}"; do cmd="${job%%:*}"; id="${job##*:}"; n=0
      for a in 1 2 3 4 5 6 7 8; do [ -f "$d/$OUT/.done_$id" ] && break; n=$a
        ( cd "$d" && env -u U_REAL_OUTCOME -u U28_MODE -u U28_MASKED U28_OUT="$OUT" timeout 7200 "$RS" $cmd ) > "$d/$OUT/logs/${id}_try$a.txt" 2>&1; done
      echo "run$k $id 尝试次数 $n" >> "$d/output_safe/U29/real_run_status.txt"; [ -f "$d/$OUT/.done_$id" ] || { step "J1m：run$k $id 8 次都没有完成"; return 1; }
    done; echo "run$k：完成 是" >> "$d/output_safe/U29/real_run_status.txt"; step "J1m：run$k 完成"; done
  try3 "$d" "$d/_u42/U29_compare" "env -u U_REAL_OUTCOME \"$RS\" R/U29_compare.R" || return 1
  collect "$d" J1m; }
# ---------- J2–J4：依赖 J1 的事后分析（J2 只用暴露数据；J3、J4 用真实结局）----------
J1D="$ROOT/u42-J1m/derived_local/U29_real"                                          # 2026-10-30 夜间：下游读 J1m 的模块 M 结果
J1R="$ROOT/u42-J1/derived_local/U29_real"                                           # 2026-10-31 更正：J3（U29c）、J4（U29d）还读模块 L 的输出，只有 J1 真实模式有，所以链接到 J1 的结果
job_J2() { local d; d="$(clone J2 U29_real)" || return 1; junc "$d" U29_real "$J1D"; touch "$d/_u42/start"
  for k in 1 2; do try3 "$d" "$d/_u42/U29b_run$k" "env -u U_REAL_OUTCOME \"$RS\" R/U29b_checks.R" || return 1; snap "$d" $k output_safe/U29b_checks.md; done; collect "$d" J2; }
job_J3() { need_pw J3; local d; d="$(clone J3 U29_real)" || return 1; junc "$d" U29_real "$J1R"; touch "$d/_u42/start"
  for k in 1 2; do try3 "$d" "$d/_u42/U29c_run$k" "U28_MODE=real \"$RS\" R/U29c_lboot_diag.R" || return 1; snap "$d" $k output_safe/U29c_lboot_diag.md output_safe/U29c; done; collect "$d" J3; }
job_J4() { need_pw J4; local d; d="$(clone J4 U29_real,U29d)" || return 1; junc "$d" U29_real "$J1R"; touch "$d/_u42/start"
  for k in 1 2; do try3 "$d" "$d/_u42/U29d_run$k" "U28_MODE=real \"$RS\" R/U29d_lboot_sens.R derived_local/U29d/run$k" || return 1; done
  try3 "$d" "$d/_u42/U29d_finalize" "\"$RS\" --vanilla R/U29d_finalize.R" || return 1; collect "$d" J4; }
# ---------- J5–J12：只用暴露数据（运行时去掉口令变量） ----------
job_J5() { local d; d="$(clone J5 U29_real,U30)" || return 1; junc "$d" U29_real "$J1D"; touch "$d/_u42/start"
  for k in 1 2; do try3 "$d" "$d/_u42/U30_run$k" "env -u U_REAL_OUTCOME U30_OUT=derived_local/U30/run$k \"$RS\" R/U30_aggregation.R" || return 1; done
  try3 "$d" "$d/_u42/U30_finalize" "\"$RS\" --vanilla R/U30_finalize.R" || return 1; collect "$d" J5; }
job_J6() { local d; d="$(clone J6 NONE)" || return 1; touch "$d/_u42/start"
  for k in 1 2; do try3 "$d" "$d/_u42/U30ex_run$k" "env -u U_REAL_OUTCOME \"$RS\" R/U30_examples.R" || return 1; snap "$d" $k output_safe/U30_examples.md manuscript/_supp_parts/U30_examples.md; done; collect "$d" J6; }
job_J7() { local d; d="$(clone J7 U29_real,U31F)" || return 1; junc "$d" U29_real "$J1D"; touch "$d/_u42/start"
  for k in 1 2; do for p in R0 C VDB; do try3 "$d" "$d/_u42/U31F_${p}_run$k" "env -u U_REAL_OUTCOME U31F_OUT=derived_local/U31F/run$k \"$RS\" R/U31F_run.R $p" || return 1; done; done
  try3 "$d" "$d/_u42/U31F_finalize" "\"$RS\" --vanilla R/U31F_finalize.R" || return 1; collect "$d" J7; }
job_J8() { local d; d="$(clone J8 U29_real,U33)" || return 1; junc "$d" U29_real "$J1D"; touch "$d/_u42/start"
  for k in 1 2; do for p in R0 C VDB; do try3 "$d" "$d/_u42/U33_${p}_run$k" "env -u U_REAL_OUTCOME U33_OUT=derived_local/U33/run$k \"$RS\" R/U33_run.R $p" || return 1; done; done
  try3 "$d" "$d/_u42/U33_finalize" "\"$RS\" --vanilla R/U33_finalize.R" || return 1; collect "$d" J8; }
job_J9() { local d; d="$(clone J9 U29_real,U34)" || return 1; junc "$d" U29_real "$J1D"; touch "$d/_u42/start"
  for k in 1 2; do for p in R0 C VDB; do try3 "$d" "$d/_u42/U34_${p}_run$k" "env -u U_REAL_OUTCOME U34_OUT=derived_local/U34/run$k \"$RS\" R/U34_run.R $p" || return 1; done; done
  try3 "$d" "$d/_u42/U34_finalize" "\"$RS\" --vanilla R/U34_finalize.R" || return 1; collect "$d" J9; }
job_J10() { local d; d="$(clone J10 U29_real,U33,U35)" || return 1; junc "$d" U29_real "$J1D"; junc "$d" U33 "$ROOT/u42-J8/derived_local/U33"; touch "$d/_u42/start"
  for k in 1 2; do for db in MOVER VDB; do local a; for a in 1 2 3 4 5 6; do [ -f "$d/derived_local/U35/run$k/.done_$db" ] && break
      ( cd "$d" && env -u U_REAL_OUTCOME U35_OUT=derived_local/U35/run$k "$RS" R/U35_run.R $db ) > "$d/_u42/U35_${db}_run${k}_try$a.txt" 2>&1; done
    [ -f "$d/derived_local/U35/run$k/.done_$db" ] || { step "J10：U35 run$k $db 没有完成"; return 1; }; done; done
  try3 "$d" "$d/_u42/U35_finalize" "\"$RS\" --vanilla R/U35_finalize.R" || return 1
  # J11：U41 B，读本克隆中更正后的 U35 逐台结果；点估计须与更正后的 U35 精确数版逐字相同（脚本中的检查）
  for k in 1 2; do try3 "$d" "$d/_u42/U41b_run$k" "env -u U_REAL_OUTCOME \"$RS\" R/U41b_cluster_bootstrap.R output_safe/U41_runs/B_run$k" || return 1; done
  collect "$d" J10; }
# J11（2026-10-31 补）：J10 中 U41b 第 12 行的核对 md5sum("R/U35_finalize.R") 因克隆的 Windows 换行不通过（git 中的内容与 tag u35-r1 相同），J10 在 U35 完成后停止。
#   在同一克隆中用 R/U42_u41b_blobcheck.R（这一行改为核对 git 中的内容，其余照原脚本）运行两次；日志另起文件名，不覆盖失败的日志；然后收集 J10 克隆的全部新输出
job_J11() { local d="$ROOT/u42-J10"; [ -f "$d/derived_local/U35/run2/.done_VDB" ] && [ -f "$d/output_safe/U35_results.md" ] || { step "J11：J10 的 U35 没有完成"; return 1; }
  local w; w="$(cygpath -m "$SRC")/R/U42_u41b_blobcheck.R"
  for k in 1 2; do try3 "$d" "$d/_u42/U41b_blob_run$k" "env -u U_REAL_OUTCOME \"$RS\" \"$w\" output_safe/U41_runs/B_run$k" || return 1; done
  collect "$d" J10; }
job_J12() { local d; d="$(clone J12 NONE)" || return 1; touch "$d/_u42/start"
  for k in 1 2; do try3 "$d" "$d/_u42/U38cex_run$k" "env -u U_REAL_OUTCOME \"$RS\" examples/synthetic_bp/U38c_run_example.R" || return 1; snap "$d" $k examples/synthetic_bp/out; done; collect "$d" J12; }

for j in "$@"; do run_job "$j"; done
step "全部完成：$*"
