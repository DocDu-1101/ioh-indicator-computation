#!/usr/bin/env bash
# ============================================================
# U38b（第 2 步）：U32 复跑包之外的 tag，各用一个独立的干净克隆复跑并比较（沿用 reproduce/U32_reproduce_all.sh 的做法）
#   用法：bash R/U38b_repro_more.sh <任务名> [<任务名> …]；任务名见下方 job()；在原项目文件夹中运行
#   每个任务：
#     1 从最新的 bundle 克隆到 C:/mover/repro_20261027/<tag>（已存在就停止），GIT_CEILING_DIRECTORIES 防止 git 越过克隆目录；checkout 该 tag
#     2 路径检查：config.R 的 OUT_DIR、LOCAL_DIR 必须是相对路径；任务的输出目录必须是 derived_local/<名>/run1 或 output_safe 或 manuscript 下的相对路径；
#       该输出目录不链接（R/U38b_link_inputs.ps1 -OutDirs <名>），其余输入照 U32 链接（目录联接与硬链接，只读使用）
#     3 用 renv_v4.lock 恢复程序包（本机缓存）
#     4 运行前后各算一次原项目中对应输出目录的 MD5 清单，必须相同（证明没有写回原项目）
#     5 运行（本机 R 偶发环境错误：同一任务最多 3 次）；比较（R/U38b_compare.R）；记录用时
#   一次只跑一个 R 进程；真实结局的口令只在调用本脚本的那一条命令中设置
# ============================================================
set -u
SRC="$(cd "$(dirname "$0")/.." && pwd)"; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"; ROOT=/c/mover/repro_20261027
BUNDLE="$(ls -t /c/mover/backup/mover_gi_project_*.bundle | head -1)"; MAXTRY=3
REPORT="$ROOT/U38b_jobs.tsv"; [ -f "$REPORT" ] || printf "job\ttag\tdir\tfiles\tsame\tmeta_only\tdifferent\tmissing\tminutes\tstatus\n" > "$REPORT"
step() { echo "[$(date '+%H:%M:%S')] $*"; }
run_job() {   # run_job <名> <tag> <输出目录> <链接时排除的目录名> <命令…>
  local name="$1" tag="$2" out="$3" excl="$4"; shift 4
  local dest="$ROOT/$tag"; local t0=$(date +%s)
  [ -e "$dest" ] && { step "$name：$dest 已存在，跳过"; return 1; }
  step "$name：克隆 $(basename "$BUNDLE") → $dest"
  git clone -q "$BUNDLE" "$dest" || { printf "%s\t%s\t%s\t\t\t\t\t\t\t克隆失败\n" "$name" "$tag" "$out" >> "$REPORT"; return 1; }
  export GIT_CEILING_DIRECTORIES="$(cygpath -m "$ROOT")"
  [ "$(git -C "$dest" rev-parse --show-toplevel)" = "$(cygpath -m "$dest")" ] || { echo "安全检查失败"; exit 2; }
  case "$out" in /*|*:*|*..*) printf "%s\t%s\t%s\t\t\t\t\t\t\t未运行：输出路径不是相对路径\n" "$name" "$tag" "$out" >> "$REPORT"; return 1;; esac
  mkdir -p "$dest/_logs" "$dest/output_safe"
  powershell -NoProfile -ExecutionPolicy Bypass -File "$(cygpath -w "$SRC/R/U38b_link_inputs.ps1")" -Src "$(cygpath -w "$SRC")" -Dest "$(cygpath -w "$dest")" -OutDirs "$excl" > "$dest/_logs/link.txt" 2>&1 || { printf "%s\t%s\t%s\t\t\t\t\t\t\t链接失败\n" "$name" "$tag" "$out" >> "$REPORT"; return 1; }
  [ -e "$dest/$out" ] && [ "$(cd "$dest" && cygpath -m "$(realpath "$out")")" != "$(cygpath -m "$dest")/$out" ] && { printf "%s\t%s\t%s\t\t\t\t\t\t\t未运行：输出目录是链接\n" "$name" "$tag" "$out" >> "$REPORT"; return 1; }
  local rlib; rlib="$(find "$SRC/renv/library" -mindepth 3 -maxdepth 3 -type d | head -1)"; mkdir -p "$dest/${rlib#"$SRC"/}" && cp -r "$rlib/renv" "$dest/${rlib#"$SRC"/}/"
  # 程序包在 bundle 的最新提交上按 renv_v4.lock 恢复（较早的 tag 中还没有这个文件），恢复后再 checkout 该 tag（同 U32 复跑包的顺序）
  ( cd "$dest" && RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE "$RS" -e "renv::restore(lockfile = 'renv_v4.lock', prompt = FALSE)" > _logs/renv.txt 2>&1 ) || ( cd "$dest" && RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE "$RS" -e "renv::restore(lockfile = 'renv_v4.lock', prompt = FALSE)" > _logs/renv2.txt 2>&1 )
  git -C "$dest" checkout -q "$tag" || { printf "%s\t%s\t%s\t\t\t\t\t\t\tcheckout 失败\n" "$name" "$tag" "$out" >> "$REPORT"; return 1; }
  # 路径检查（该 tag 的 config.R）
  grep -q '^OUT_DIR <- "output_safe"' "$dest/config.R" && grep -q '^LOCAL_DIR <- "derived_local"' "$dest/config.R" || { printf "%s\t%s\t%s\t\t\t\t\t\t\t未运行：config.R 的输出路径不是相对路径\n" "$name" "$tag" "$out" >> "$REPORT"; return 1; }
  local before; before="$( (cd "$SRC" && find "$out" -maxdepth 1 -type f -exec md5sum {} \; 2>/dev/null | sort) | md5sum)"
  step "$name：运行（checkout $tag）"
  local ok=0 k
  for k in 1 2 3; do ( cd "$dest" && export RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE && eval "$@" ) > "$dest/_logs/run_try$k.txt" 2>&1 && { ok=1; break; }; step "$name：第 $k 次失败（$(tail -1 "$dest/_logs/run_try$k.txt" | cut -c1-120)）"; done
  local after; after="$( (cd "$SRC" && find "$out" -maxdepth 1 -type f -exec md5sum {} \; 2>/dev/null | sort) | md5sum)"
  [ "$before" = "$after" ] || { echo "原项目的 $out 在运行前后不同：停止"; exit 3; }
  local mins=$(( ($(date +%s) - t0) / 60 ))
  if [ $ok -eq 1 ]; then RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE "$RS" --vanilla "$SRC/R/U38b_compare.R" "$SRC" "$dest" "$out" "$name" "$tag" "$mins" "$REPORT" > "$dest/_logs/compare.txt" 2>&1 || echo "比较失败：见 $dest/_logs/compare.txt"; step "$name：$(tail -1 "$dest/_logs/compare.txt")";
  else printf "%s\t%s\t%s\t\t\t\t\t\t%s\t未能完成（环境）：3 次都失败，见 %s/_logs\n" "$name" "$tag" "$out" "$mins" "$dest" >> "$REPORT"; fi
}
job() {
  case "$1" in
    u34) run_job u34 u34-r1 derived_local/U34/run1 U34 'for p in R0 C VDB; do U34_OUT=derived_local/U34/run1 "$RS" R/U34_run.R $p || exit 1; done' ;;
    u33) run_job u33 u33-r1 derived_local/U33/run1 U33 'for p in R0 C VDB; do U33_OUT=derived_local/U33/run1 "$RS" R/U33_run.R $p || exit 1; done' ;;
    u35) run_job u35 u35-r1 derived_local/U35/run1 U35 'for d in MOVER VDB; do until [ -f derived_local/U35/run1/.done_$d ]; do U35_OUT=derived_local/U35/run1 "$RS" R/U35_run.R $d || exit 1; done; done' ;;
    u29b) run_job u29b u29b-checks-r1 output_safe U29b 'U28_MODE=real "$RS" R/U29b_checks.R' ;;
    u29c) run_job u29c u29c-diag-r1 output_safe U29c 'U28_MODE=real "$RS" R/U29c_lboot_diag.R' ;;
    figs) run_job figs ms-draft-v8c-pre manuscript/figures_v8c NONE '"$RS" R/U38_figures.R' ;;
    *) echo "未知任务：$1"; return 1 ;;
  esac
}
export RS
for j in "$@"; do job "$j"; done
step "完成：$REPORT"
