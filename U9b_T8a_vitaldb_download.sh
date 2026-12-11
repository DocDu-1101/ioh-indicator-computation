#!/usr/bin/env bash
# ============================================================
# T8a（v2.1）：按 U3 的方法从 api.vitaldb.net 下载 ART_MBP / NIBP_MBP 数值通道（与 U3 相同：每个通道一个文件，存 vitaldb_local/trk/<tid>.raw）
# 清单：vitaldb_local/U9b_dl_todo.csv（由 U9b_T8a_vitaldb_dl_list.R 生成）；已存在的文件跳过（可断点续跑）
# 每个通道最多尝试 5 次，失败后依次等待 5、10、20、40、80 秒；仍失败的记入 vitaldb_local/U9b_dl_failed.csv，不中断
# 进度写 vitaldb_local/U9b_dl_log.txt。只下载血压数值通道，不涉及临床或结局字段
# ============================================================
cd "$(dirname "$0")"
TODO=vitaldb_local/U9b_dl_todo.csv; DIR=vitaldb_local/trk; FAIL=vitaldb_local/U9b_dl_failed.csv; LOG=vitaldb_local/U9b_dl_log.txt
mkdir -p "$DIR"; [ -f "$FAIL" ] || echo "tid,caseid,tname,last_http" > "$FAIL"
n=0; ok=0; skip=0; bad=0; retries=0
echo "$(date '+%F %T') 开始，待处理 $(($(wc -l < "$TODO") - 1)) 个" >> "$LOG"
tail -n +2 "$TODO" | while IFS=, read -r tid caseid tname; do
  n=$((n + 1)); f="$DIR/$tid.raw"
  if [ -s "$f" ]; then skip=$((skip + 1)); continue; fi
  got=0; code=""
  for k in 1 2 3 4 5; do
    code=$(curl -s -o "$f.tmp" -w "%{http_code}" --max-time 60 "https://api.vitaldb.net/$tid")
    if [ "$code" = "200" ] && [ -s "$f.tmp" ]; then mv "$f.tmp" "$f"; got=1; break; fi
    rm -f "$f.tmp"; retries=$((retries + 1))
    sleep $((5 * (1 << (k - 1))))
  done
  if [ "$got" = 1 ]; then ok=$((ok + 1)); else bad=$((bad + 1)); echo "$tid,$caseid,$tname,$code" >> "$FAIL"; fi
  if [ $((n % 200)) -eq 0 ]; then echo "$(date '+%F %T') 已处理 $n：成功 $ok，跳过 $skip，失败 $bad，重试 $retries 次" >> "$LOG"; fi
done
echo "$(date '+%F %T') 结束；失败清单行数（含表头）$(wc -l < "$FAIL")" >> "$LOG"
