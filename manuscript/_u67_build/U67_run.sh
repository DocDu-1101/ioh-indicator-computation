#!/usr/bin/env bash
# U67：两次独立的正式运行（derived_local/U67/run1、run2），每个队列一个进程、同一时间只有一个 U67 的 R 进程；之后 R/U67_finalize.R 比较两次运行、写报告
#   每次启动 R 之前查可用内存（不少于 3 GB），不足就等（只读，不结束任何进程）
#   只在本机 R 的随机错误（locked binding、namespace 加载失败、could not find function、ReadItem）时重试，每步最多 8 次；实现检查不符（stop）不重试，链停下
cd /c/mover/mover_gi_project; export RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE
RS="/c/Program Files/R/R-4.6.1/bin/Rscript.exe"; B=manuscript/_u67_build; LG=$B/U67_run_log.txt; : > $LG; RE=output_safe/U44_runs/logs/rand_errors.txt
log() { echo "[$(date '+%H:%M:%S')] $*" >> $LG; }
freemb() { powershell -NoProfile -Command "[int]((Get-CimInstance Win32_OperatingSystem).FreePhysicalMemory/1024)" | tr -d '\r'; }
wait_mem() { local m; m=$(freemb); while [ "${m:-0}" -lt 3072 ]; do log "可用内存 ${m} MB < 3 GB，等待"; sleep 60; m=$(freemb); done; }
RAND="locked binding|namespace load failed|could not find function|ReadItem|onLoad failed|error reading from the connection|invalid or incomplete compressed data|被锁定的联编|名字空间|这个函数|读取连接时出错|压缩数据|ReadItem"
runone() { local run=$1 p=$2 k f; for k in 1 2 3 4 5 6 7 8; do wait_mem; f=$B/U67_${run}_${p}_try$k.txt
    U67_OUT=derived_local/U67/$run "$RS" R/U67_run.R $p > $f 2>&1
    if grep -q "all implementation checks passed\|already done" $f; then log "$run $p：第 $k 次完成"; return 0; fi
    if grep -Eq "$RAND" $f; then log "$run $p：第 $k 次 R 随机错误（$(grep -Em1 "$RAND" $f | cut -c1-90)），重试"; echo "$(date '+%Y-%m-%d %H:%M:%S') U67 $run $p 第 $k 次：$(grep -Em1 "$RAND" $f | cut -c1-90)（R 随机错误）" >> $RE; sleep 20; continue; fi
    log "$run $p：第 $k 次停止（不是随机错误）：$(grep -m1 -i "error\|错误" $f | cut -c1-150)"; return 1; done; return 1; }
log START
for run in run1 run2; do for p in R0 VDB C; do runone $run $p || { log RUN_FAILED; exit 1; }; done; done
for k in 1 2 3; do wait_mem; "$RS" --vanilla R/U67_finalize.R > $B/U67_finalize_try$k.txt 2>&1 && { log "finalize：$(tail -1 $B/U67_finalize_try$k.txt)"; break; }; log "finalize 第 $k 次失败：$(grep -m1 -i error $B/U67_finalize_try$k.txt | cut -c1-120)"; grep -q "两次运行不是逐字节相同" $B/U67_finalize_try$k.txt && { log RUNS_DIFFER; exit 1; }; sleep 20; done
log RUN_DONE
