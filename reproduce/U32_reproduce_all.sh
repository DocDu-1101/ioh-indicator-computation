#!/usr/bin/env bash
# ============================================================
# 作者复跑：在原项目文件夹中用 Git Bash 运行（口令只在这一条命令的进程中设置，见 README 第 3 步）
#   U_REAL_OUTCOME=<口令> bash reproduce/U32_reproduce_all.sh [复跑文件夹]
# 步骤：
#   1 从最新的 bundle（C:\mover\backup 中最新的 mover_gi_project_*.bundle）克隆到新文件夹（默认 reproduce/_run_<日期时间>，在项目文件夹之内）
#   2 新文件夹的 derived_local/、vitaldb_local/ 用目录联接与硬链接指向原项目的输入文件（reproduce/U32_link_inputs.ps1；不复制数据）；
#     各分析的输出文件夹不链接，由复跑重新生成；原始数据（config.R 的 DATA_DIR、VITALDB_DIR）原地读取
#   3 用 renv_v4.lock 恢复程序包
#   4 依次 checkout 下列 tag，各运行一次（本机 R 偶发环境错误：每个任务原地重试，最多 MAXTRY 次，默认 8）：
#       v3-real-r1：登记分析（与 R/U29_real.sh 相同的 8 个任务：M R0/C/VDB、M 第 6 项、C1、L C/R0/VDB）
#       u29d-r1、u30-r1、u31f-r1、u32-r1：各次事后分析；还不存在的 tag 跳过并注明
#   5 每个结果文件的 MD5 与原项目中同一分析第 1 次运行的输出比较（reproduce/U32_compare_hashes.R），PASS/FAIL 表写到 <复跑文件夹>/reproduce_result.md
#   不修改原项目的任何文件；屏幕上只显示进度、每个任务的尝试次数与结论
# ============================================================
set -u
SRC="$(cd "$(dirname "$0")/.." && pwd)"
RS="${RSCRIPT:-/c/Program Files/R/R-4.6.1/bin/Rscript.exe}"
BUNDLE="${BUNDLE:-$(ls -t /c/mover/backup/mover_gi_project_*.bundle 2>/dev/null | head -1)}"
DEST="${1:-$SRC/reproduce/_run_$(date +%Y%m%d_%H%M)}"
MAXTRY="${MAXTRY:-8}"
[ -n "${U_REAL_OUTCOME:-}" ] || { echo "没有设置口令：请按 reproduce/README_作者复跑.md 第 3 步，在同一条命令前写上 U_REAL_OUTCOME=<口令>"; exit 1; }
[ -f "$BUNDLE" ] || { echo "找不到 bundle：$BUNDLE"; exit 1; }
[ -e "$DEST" ] && { echo "复跑文件夹已存在：$DEST（请换一个名字）"; exit 1; }
[ -x "$RS" ] || { echo "找不到 Rscript：$RS（可用 RSCRIPT=<路径> 指定）"; exit 1; }
T0=$(date +%s)
step() { echo "[$(date '+%H:%M:%S')] $*"; }
step "1/5 克隆 $(basename "$BUNDLE") → $DEST"
git clone -q "$BUNDLE" "$DEST" || { echo "克隆失败"; exit 1; }
DESTW="$(cygpath -m "$DEST")"
# 安全措施：git 不得越过复跑文件夹去找上一级的仓库（复跑文件夹在原项目之内）；每次 checkout 前再核对仓库根目录就是复跑文件夹
export GIT_CEILING_DIRECTORIES="$(cygpath -m "$(dirname "$DEST")")"
in_dest() { [ "$(git -C "$DEST" rev-parse --show-toplevel 2>/dev/null)" = "$DESTW" ]; }
in_dest || { echo "安全检查失败：复跑文件夹不是一个独立的 git 仓库，停止"; exit 2; }
LOG="$DEST/_reproduce_logs"; mkdir -p "$LOG" "$DEST/output_safe"
touch "$LOG/RUNNING"; trap 'rm -f "$LOG/RUNNING"' EXIT          # 运行中的标记：拆除脚本见到它就拒绝删除复跑文件夹
step "2/5 链接输入文件（不复制数据）"
powershell -NoProfile -ExecutionPolicy Bypass -File "$(cygpath -w "$SRC/reproduce/U32_link_inputs.ps1")" -Src "$(cygpath -w "$SRC")" -Dest "$(cygpath -w "$DEST")" || { echo "链接失败"; exit 1; }
cd "$DEST" || exit 1
export RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE
step "3/5 用 renv_v4.lock 恢复程序包（第一次可能要较长时间）"
# renv 本身先从原项目的包库复制过来（只复制 renv 这个程序包，不涉及数据）；否则 renv 要先联网下载自己，下载失败时项目不会激活
RLIB="$(find "$SRC/renv/library" -mindepth 3 -maxdepth 3 -type d | head -1)"; [ -d "$RLIB/renv" ] || { echo "原项目的包库中没有 renv：$RLIB"; exit 1; }
mkdir -p "$DEST/${RLIB#"$SRC"/}" && cp -r "$RLIB/renv" "$DEST/${RLIB#"$SRC"/}/" || { echo "复制 renv 失败"; exit 1; }
"$RS" -e "renv::restore(lockfile = 'renv_v4.lock', prompt = FALSE)" > "$LOG/renv_restore.txt" 2>&1 || { echo "程序包恢复失败，见 $LOG/renv_restore.txt"; exit 1; }
grep -q "failed to bootstrap\|will not be loaded" "$LOG/renv_restore.txt" && { echo "renv 没有激活，停止（见 $LOG/renv_restore.txt）"; exit 1; }
"$RS" -e "stopifnot(grepl('renv/library', .libPaths()[1], fixed = TRUE), startsWith(normalizePath(.libPaths()[1], '/'), '$DESTW')); suppressPackageStartupMessages(library(data.table))" > "$LOG/renv_check.txt" 2>&1 \
  || { echo "程序包库不在复跑文件夹中，停止（见 $LOG/renv_check.txt）"; exit 1; }
STATUS="$DEST/reproduce_status.txt"; : > "$STATUS"
run_job() {   # run_job <任务名> <命令…>：成功 = 退出码 0
  local id="$1"; shift; local n=0 ok=0
  for a in $(seq 1 "$MAXTRY"); do n=$a; if "$@" > "$LOG/${id}_try$a.txt" 2>&1; then ok=1; break; fi; done
  if [ $ok -eq 1 ]; then echo "$id：完成（尝试 $n 次）" | tee -a "$STATUS"; else echo "$id：未完成（$MAXTRY 次都失败，见 $LOG）" | tee -a "$STATUS"; fi
  return $((1 - ok)); }
use_tag() { in_dest || { echo "安全检查失败：复跑文件夹的 git 仓库不在了，停止（不会去动原项目）"; exit 2; }
  if git -C "$DEST" rev-parse -q --verify "refs/tags/$1" > /dev/null; then git -C "$DEST" checkout -q "$1" && step "  checkout $1" && return 0; fi
  echo "$1：bundle 中没有这个 tag，跳过" | tee -a "$STATUS"; return 1; }
step "4/5 依次重跑"
export U28_MODE=real; unset U28_MASKED
if use_tag v3-real-r1; then export U28_OUT=derived_local/U29_real/run1; mkdir -p "$U28_OUT"
  run_job M_R0 "$RS" R/U28_m.R R0; run_job M_C "$RS" R/U28_m.R C; run_job M_VDB "$RS" R/U28_m.R VDB; run_job M6 "$RS" R/U28_m6.R
  run_job C1 "$RS" R/U28_c1.R; run_job L_C "$RS" R/U28_l.R C; run_job L_R0 "$RS" R/U28_l.R R0; run_job L_VDB "$RS" R/U28_l.R VDB; fi
if use_tag u29d-r1; then run_job U29d "$RS" R/U29d_lboot_sens.R derived_local/U29d/run1; fi
if use_tag u30-r1; then export U30_OUT=derived_local/U30/run1; run_job U30 "$RS" R/U30_aggregation.R; fi
if use_tag u31f-r1; then export U31F_OUT=derived_local/U31F/run1; for p in R0 C VDB; do run_job "U31F_$p" "$RS" R/U31F_run.R "$p"; done; fi
if use_tag u32-r1; then export U28_OUT=derived_local/U32/run1; run_job U32 "$RS" R/U32_poststrobe.R; fi
step "5/5 比较哈希"
"$RS" --vanilla "$SRC/reproduce/U32_compare_hashes.R" "$SRC" "$DEST" "$DEST/reproduce_result.md"
T1=$(date +%s); echo "总用时：$(( (T1 - T0) / 60 )) 分钟" | tee -a "$STATUS"
echo "结果表：$DEST/reproduce_result.md"
