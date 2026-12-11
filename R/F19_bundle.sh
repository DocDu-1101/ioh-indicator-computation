#!/usr/bin/env bash
# ============================================================
# F19（补充 19 第 5 节第 5 条，照 U44b 第 5 节第 2 条）：三个仓库的 bundle 备份并核对；做法同 manuscript/_v17_build/U69_bundle.sh（不改它），另加：N1、F1 与各自最近一次 bundle 的引用不同时也重新打包
#   每个要打包的仓库：单线程 git bundle create --all → git bundle verify → 实际克隆（--no-checkout）→ 比对 master、全部引用数（主仓库另比对 tag）→ 克隆上 git fsck --full；最多试 5 次
#   引用与最近一次 bundle 相同的仓库沿用旧 bundle（只比对引用，不看工作区：bundle 只含已提交的内容）
#   打包前查可用内存（不少于 3 GB），不足就等；只读，不结束任何进程。bundle 与 MD5SUMS_<时间>_f19.txt 写到 C:/mover/backup；日志 output_safe/F19/F19_bundle_log.txt
#   用法（仓库根目录）：bash R/F19_bundle.sh f19-real-r1
# ============================================================
cd /c/mover/mover_gi_project || exit 2
TG=${1:?tag}; BK=/c/mover/backup; LG=output_safe/F19/F19_bundle_log.txt; mkdir -p output_safe/F19; : > "$LG"
log() { echo "[$(date '+%F %T')] $*" >> "$LG"; }
freemb() { powershell -NoProfile -Command "[int]((Get-CimInstance Win32_OperatingSystem).FreePhysicalMemory/1024)" | tr -d '\r'; }
w=0; m=$(freemb); while [ "${m:-0}" -lt 3072 ]; do [ $((w % 10)) -eq 0 ] && log "可用内存 ${m} MB < 3 GB，等待"; sleep 60; w=$((w+1)); m=$(freemb); done; log "可用内存 ${m} MB，开始（等了 ${w} 分钟）"
T=$(date +%Y%m%d_%H%M); LIST=()
# mk <仓库路径> <名称> [tag]：打包并核对，成功时把文件名加进 LIST
mk() { local RP=$1 NM=$2 TAGX=${3:-} HEADC NREF TAGC F CL CH CT NB FS k
  HEADC=$(git -C "$RP" rev-parse master); NREF=$(git -C "$RP" for-each-ref | wc -l); [ -n "$TAGX" ] && TAGC=$(git -C "$RP" rev-parse "$TAGX^{commit}")
  for k in 1 2 3 4 5; do F=$BK/${NM}_${T}_t$k.bundle; CL=$(mktemp -d "$BK/verify_${NM}_${T}_t${k}_XXXX")
    git -C "$RP" -c pack.threads=1 bundle create "$F" --all >/dev/null 2>&1 || { log "$NM t$k：create 失败"; continue; }
    git bundle verify "$F" >/dev/null 2>&1 || { log "$NM t$k：verify 失败"; continue; }
    git clone -q --no-checkout "$F" "$CL/repo" 2>/dev/null || { log "$NM t$k：克隆失败"; continue; }
    CH=$(git -C "$CL/repo" rev-parse origin/master 2>/dev/null); NB=$(git bundle list-heads "$F" | grep -vc " HEAD$")
    CT=ok; [ -n "$TAGX" ] && { [ "$(git -C "$CL/repo" rev-parse "$TAGX^{commit}" 2>/dev/null)" = "$TAGC" ] && CT=OK || CT=BAD; }
    FS=$(git -C "$CL/repo" fsck --full 2>&1 | grep -ci "error\|missing\|corrupt\|broken")
    log "$NM t$k：$(basename "$F") master=$([ "$CH" = "$HEADC" ] && echo OK || echo BAD)$([ -n "$TAGX" ] && echo " tag=$CT") refs=$NB/$NREF fsck_problems=$FS"
    if [ "$CH" = "$HEADC" ] && [ "$CT" != BAD ] && [ "$NB" = "$NREF" ] && [ "$FS" = "0" ]; then LIST+=("$(basename "$F")"); return 0; fi; done
  return 1; }
ok=1
mk /c/mover/mover_gi_project mover_gi_project "$TG" || { log "mover_gi_project：BUNDLE_NOT_VERIFIED"; ok=0; }
for r in N1_timing_feasibility F1_followup_feasibility; do
  last=$(ls "$BK" | grep -E "^${r}_[0-9]{8}_[0-9]{4}(_t[0-9])?\.bundle$" | sort | tail -1)
  a=$(git -C /c/mover/$r for-each-ref --format='%(objectname) %(refname)' | sort); b=""; [ -n "$last" ] && b=$(git bundle list-heads "$BK/$last" | grep -v " HEAD$" | sort)
  if [ -n "$last" ] && [ "$a" = "$b" ]; then log "$r：引用与最近一次 bundle $last 相同，沿用"; LIST+=("$last")
  else log "$r：引用与最近一次 bundle ${last:-（没有）} 不同，重新打包"; mk /c/mover/$r "$r" || { log "$r：BUNDLE_NOT_VERIFIED"; ok=0; }; fi; done
if [ $ok = 1 ]; then (cd "$BK" && md5sum "${LIST[@]}" > "MD5SUMS_${T}_f19.txt"); log "MD5SUMS_${T}_f19.txt：$(tr '\n' ';' < "$BK/MD5SUMS_${T}_f19.txt")"; log "BUNDLE_OK HEAD $(git rev-parse --short HEAD) tag $TG = $(git rev-parse --short "$TG^{commit}")"
else log BUNDLE_NOT_VERIFIED; exit 1; fi
