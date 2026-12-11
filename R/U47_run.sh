#!/usr/bin/env bash
# ============================================================
# U47（夜间任务 J3）：从干净克隆复现 U44 的正式运行（tag u44-r1）→ 比较由 R/U47_compare.R 写 output_safe/U47_u44_repro.md
#   做法同 R/U38b_repro_more.sh：
#     1 从最新的 bundle 克隆到 C:/mover/repro_20261027/u47-u44（已存在就停止），GIT_CEILING_DIRECTORIES 防止 git 越过克隆目录
#     2 输入只读链接：R/U38b_link_inputs.ps1 -OutDirs U44（derived_local 中只有 U44 不链接，由复跑重新生成；vitaldb_local 全部链接）；
#       面板 B 的程序检查读的 output_safe/U42/J1/output_safe/U29_results_d3fix.md（不在 git 中）以硬链接放进克隆的 output_safe
#     3 renv_v4.lock 恢复程序包（本机缓存；http_proxy 指向本机不存在的端口，任何下载都会失败，不会从网络安装）；然后 checkout u44-r1
#     4 路径检查：config.R（R/U44_run.R 用的是 tag v3-prereal-freeze-r2 的版本）的 OUT_DIR、LOCAL_DIR 是相对路径；derived_local/U44、output_safe/U44_runs 不是链接
#     5 运行前后各算一次原项目 derived_local/U44 与 output_safe/U44_runs 的 MD5 清单，必须相同（没有写回原项目）
#     6 只跑一次（只跑 run1，单进程，每批 50 例）：Rscript R/U44_run.R run1（不经 R/U44_run.sh：它写死原项目的路径）；
#       重试照 R/U44_run.sh：每次启动前可用内存 ≥3 GB；没有新断点的失败连续 3 次就停止，最多 8 次；退出码 3、4（停止条件）不重试
#   日志在克隆的 _logs/；进度追加到原项目 manuscript/v4_input/夜间任务_20261101_进度.md。不用口令（运行 R 时去掉口令变量）
#   用法（原项目文件夹）：bash R/U47_run.sh
# ============================================================
set -u
SRC="$(cd "$(dirname "$0")/.." && pwd)"; RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"; ROOT=/c/mover/repro_20261027; DEST="$ROOT/u47-u44"; TAG=u44-r1
BUNDLE="$(ls -t /c/mover/backup/mover_gi_project_*.bundle | head -1)"; PG="$SRC/manuscript/v4_input/夜间任务_20261101_进度.md"
prog() { printf "| %s | J3 U47 | %s | — |\n" "$(date '+%m-%d %H:%M')" "$1" >> "$PG"; echo "[$(date '+%H:%M:%S')] $1"; }
avail() { powershell -NoProfile -Command "[math]::Floor((Get-Counter '\Memory\Available MBytes').CounterSamples[0].CookedValue/1024)" | tr -d '\r'; }
mlist() { (cd "$SRC" && find derived_local/U44 output_safe/U44_runs -type f -exec md5sum {} \; 2>/dev/null | sort) | md5sum | cut -c1-32; }
export GIT_CEILING_DIRECTORIES="$(cygpath -m "$ROOT")"
if [ -e "$DEST" ]; then                                                          # 续做：只接受本脚本已克隆并链接好、还没有开始运行的目录（克隆不删）
  [ -s "$DEST/_logs/link.txt" ] && [ -d "$DEST/derived_local/U35/run1" ] && [ -d "$DEST/vitaldb_local" ] && [ ! -f "$DEST/_logs/attempts.csv" ] || { prog "$DEST 已存在且不是可续做的状态，停止（不覆盖）"; exit 2; }
  prog "续做：$DEST 的克隆与链接已完成（$(tail -1 "$DEST/_logs/link.txt" | tr -d '\r')）"
else
  prog "克隆 $(basename "$BUNDLE") → $DEST"
  git clone -q "$BUNDLE" "$DEST" || { prog "克隆失败"; exit 2; }
  [ "$(git -C "$DEST" rev-parse --show-toplevel)" = "$(cygpath -m "$DEST")" ] || { prog "安全检查失败：克隆的 git 根目录不对"; exit 2; }
  mkdir -p "$DEST/_logs" "$DEST/output_safe/U42/J1/output_safe"
  powershell -NoProfile -ExecutionPolicy Bypass -File "$(cygpath -w "$SRC/R/U38b_link_inputs.ps1")" -Src "$(cygpath -w "$SRC")" -Dest "$(cygpath -w "$DEST")" -OutDirs U44 > "$DEST/_logs/link.txt" 2>&1 || { prog "链接失败（_logs/link.txt）"; exit 2; }
fi
[ "$(git -C "$DEST" rev-parse --show-toplevel)" = "$(cygpath -m "$DEST")" ] || { prog "安全检查失败：克隆的 git 根目录不对"; exit 2; }
# 面板 B 的核对文件：U42 时已强制加入 git，克隆中本来就有；核对它与原项目逐字节相同，没有时才建硬链接
U29F=output_safe/U42/J1/output_safe/U29_results_d3fix.md
if [ -f "$DEST/$U29F" ]; then [ "$(md5sum < "$DEST/$U29F")" = "$(md5sum < "$SRC/$U29F")" ] || { prog "克隆中的 $U29F 与原项目不同，停止"; exit 2; }
else powershell -NoProfile -Command "New-Item -ItemType HardLink -Path '$(cygpath -w "$DEST/$U29F")' -Target '$(cygpath -w "$SRC/$U29F")' | Out-Null" || { prog "$U29F 的硬链接失败"; exit 2; }; fi
rlib="$(find "$SRC/renv/library" -mindepth 3 -maxdepth 3 -type d | head -1)"; mkdir -p "$DEST/${rlib#"$SRC"/}" && cp -r "$rlib/renv" "$DEST/${rlib#"$SRC"/}/"
( cd "$DEST" && http_proxy=http://127.0.0.1:9 https_proxy=http://127.0.0.1:9 RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE "$RS" -e "renv::restore(lockfile = 'renv_v4.lock', prompt = FALSE)" > _logs/renv.txt 2>&1 ) \
  || ( cd "$DEST" && http_proxy=http://127.0.0.1:9 https_proxy=http://127.0.0.1:9 RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE "$RS" -e "renv::restore(lockfile = 'renv_v4.lock', prompt = FALSE)" > _logs/renv2.txt 2>&1 ) || { prog "renv 恢复失败（_logs/renv*.txt）"; exit 2; }
git -C "$DEST" checkout -q "$TAG" || { prog "checkout $TAG 失败"; exit 2; }
# 路径检查
git -C "$DEST" show v3-prereal-freeze-r2:config.R | grep -q '^OUT_DIR <- "output_safe"' && git -C "$DEST" show v3-prereal-freeze-r2:config.R | grep -q '^LOCAL_DIR <- "derived_local"' || { prog "未运行：config.R 的输出路径不是相对路径"; exit 2; }
for d in derived_local/U44 output_safe/U44_runs manuscript/_supp_parts/U44_runs; do [ -L "$DEST/$d" ] && { prog "未运行：$d 是链接"; exit 2; }; done
[ -e "$DEST/derived_local/U44" ] && { prog "未运行：克隆中已有 derived_local/U44"; exit 2; }
# u47-repro-r1 之后改（运行已结束）：原来用 cmd /c fsutil，Git Bash 把 /c 改写为 C:/，cmd 进入交互模式而卡住（2026-11-02 07:58–08:03）；改用 PowerShell 读属性
[ "$(powershell -NoProfile -Command "[int][bool]((Get-Item -LiteralPath '$(cygpath -w "$DEST/derived_local")').Attributes -band [IO.FileAttributes]::ReparsePoint)" | tr -d '\r')" = "0" ] || { prog "未运行：derived_local 本身是链接"; exit 2; }
B0="$(mlist)"; prog "准备完成（链接 $(tail -1 "$DEST/_logs/link.txt" | tr -d '\r')；原项目 U44 输出的 MD5 清单 ${B0:0:8}）；开始运行 run1"
t0=$(date +%s); np=0; st=1; echo "attempt,start,end,exit,new_checkpoints" > "$DEST/_logs/attempts.csv"
nck() { find "$DEST/derived_local/U44/run1" -name '*.rds' 2>/dev/null | wc -l; }
for a in 1 2 3 4 5 6 7 8; do
  until [ "$(avail)" -ge 3 ]; do sleep 60; done
  c0=$(nck); s0="$(date '+%F %T')"
  ( cd "$DEST" && export RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE && env -u U_REAL_OUTCOME "$RS" R/U44_run.R run1 ) > "$DEST/_logs/run1_try$a.txt" 2>&1; st=$?
  c1=$(nck); echo "$a,$s0,$(date '+%F %T'),$st,$((c1 - c0))" >> "$DEST/_logs/attempts.csv"
  [ $st -eq 0 ] && break
  [ $st -eq 3 ] || [ $st -eq 4 ] && { prog "run1 停止条件（退出码 $st）"; break; }
  # u47-repro-r1 之后改：失败记录写在克隆中（原来写进原项目的 output_safe/U44_runs/logs/rand_errors.txt，使「原项目 MD5 清单前后相同」的检查不能成立）
  echo "$(date '+%Y-%m-%d %H:%M:%S') U47 run1 第 $a 次尝试失败（退出码 $st；$(grep -m1 -i 'error' "$DEST/_logs/run1_try$a.txt" | cut -c1-120)）" >> "$DEST/_logs/rand_errors.txt"
  prog "run1 第 $a 次尝试失败（退出码 $st；新增断点 $((c1 - c0))），从断点重试"
  if [ "$c1" -gt "$c0" ]; then np=0; else np=$((np + 1)); fi; [ $np -ge 3 ] && break; sleep 20
done
B1="$(mlist)"; [ "$B0" = "$B1" ] && same=是 || same=**否**
prog "run1 结束（退出码 $st；$a 次尝试；$(( ($(date +%s) - t0) / 60 )) 分钟）；原项目 U44 输出的 MD5 清单前后相同：$same"
echo "$st" > "$DEST/_logs/run1_exit.txt"; echo "$same" > "$DEST/_logs/main_unchanged.txt"
( cd "$SRC" && "$RS" --vanilla R/U47_compare.R > "$DEST/_logs/compare.txt" 2>&1 ) || ( cd "$SRC" && "$RS" --vanilla R/U47_compare.R > "$DEST/_logs/compare2.txt" 2>&1 )
prog "比较：$(tail -1 "$DEST/_logs/compare.txt" 2>/dev/null | cut -c1-150)"
exit $st
