# ============================================================
# U18 收尾（作者 2026-10-15 晚的指示；会话外独立运行，同驱动）。只按冻结清单第 3、4 步的命令调用冻结的运行计划 U16_pilot_plan.ps1，不改任何计算：
#   等驱动（-DriverPid）退出后：① 补跑情形 26 的剩余重复（P3s，准备每段 10 步，重复每段 20 个，n_sim = 1,000；已完成的段自动跳过）；
#   ② §3.4 bootstrap 验证（情形 2、6，各 100 个重复，每个重复 500 次配对 bootstrap）；③ 写进度行。
#   ① 没有完成时记进 U18_待决定.md，② 照做（与情形 26 无关）。全部完成（64 个情形 + 2 × 100 个 bootstrap 验证重复）时写 DRIVER_DONE。
#   不汇总、不查看任何表现指标（只数完成的情形与文件个数）
# ============================================================
param([int]$DriverPid = 38208)
Set-Location $PSScriptRoot
Remove-Item Env:U_REAL_OUTCOME -ErrorAction SilentlyContinue
$PROG = "output_safe\U18_progress.md"; $TODO = "output_safe\U18_待决定.md"; $ST = "output_safe\U9_tables\U13F_parts_status.tsv"; $PARTS = "output_safe\U9_tables\U13F_parts"
function Now { Get-Date -Format "yyyy-MM-dd HH:mm:ss" }
function Todo([string]$s) { "- {0}：{1}" -f (Now), $s | Add-Content -Encoding utf8 $TODO }
function Row([string]$stage, [string]$done, [string]$note) { "| {0} | {1} | {2} | — | — | — | — | — | {3} |" -f (Now), $stage, $done, $note | Add-Content -Encoding utf8 $PROG }
function DoneScen { @(Get-Content -Encoding utf8 $ST | Select-Object -Skip 1 | ForEach-Object { $c = $_ -split "`t"; if ($c.Count -ge 7 -and $c[1] -eq "reps" -and $c[6] -eq "0") { $c[0] } } | Sort-Object -Unique) }
function BootFiles([int]$s) { @(Get-ChildItem $PARTS -Filter ("S{0:00}_boot_*.rds" -f $s) -ErrorAction SilentlyContinue).Count }
function Plan([string[]]$extra) { & powershell.exe -NoProfile -ExecutionPolicy Bypass -File U16_pilot_plan.ps1 @extra | Out-Null; return $LASTEXITCODE }
# ---------- 等驱动退出 ----------
while (Get-Process -Id $DriverPid -ErrorAction SilentlyContinue) { Start-Sleep -Seconds 60 }
Row "收尾开始（U18_post_driver.ps1）" ("{0}" -f (DoneScen).Count) "驱动已退出；按作者指示依次：① 补跑情形 26；② §3.4 bootstrap 验证"
# ---------- ① 情形 26 ----------
$t0 = Get-Date
$c = Plan @("-Scen", "26", "-SetupSize", "10", "-RepSize", "20", "-Reps", "1000", "-Dir", "U13F_parts", "-LocalDir", "U14F_truth")
$ok26 = (DoneScen) -contains "26"
Row "① 补跑情形 26（P3s，n_sim = 1000）" ("{0}" -f (DoneScen).Count) ("运行计划退出码 {0}；用时 {1:N1} 小时；情形 26 {2}" -f $c, ((Get-Date) - $t0).TotalHours, $(if ($ok26) { "已完成" } else { "仍未完成" }))
if (-not $ok26) { Todo ("情形 26 补跑后仍未完成（运行计划退出码 {0}；见 {1} 与 U13_chunk_attempts.tsv）。按作者指示跳过此项、继续 bootstrap 验证" -f $c, $ST) }
if ($c -eq 5) { Todo "情形 26 的每情形抽查再次不一致（退出码 5），请作者决定；汇总前不使用该情形" }
# ---------- ② §3.4 bootstrap 验证 ----------
$t0 = Get-Date
$c2 = Plan @("-Scen", "2,6", "-SetupSize", "61", "-RepSize", "20", "-Reps", "1000", "-BootReps", "100", "-Dir", "U13F_parts", "-LocalDir", "U14F_truth")
$b2 = BootFiles 2; $b6 = BootFiles 6
Row "② §3.4 bootstrap 验证（情形 2、6，各 100 个重复）" ("{0}" -f (DoneScen).Count) ("运行计划退出码 {0}；用时 {1:N1} 小时；完成的验证重复：情形 2 {2} 个、情形 6 {3} 个" -f $c2, ((Get-Date) - $t0).TotalHours, $b2, $b6)
if ($b2 -lt 100 -or $b6 -lt 100) { Todo ("bootstrap 验证未全部完成：情形 2 {0}/100、情形 6 {1}/100（运行计划退出码 {2}）" -f $b2, $b6, $c2) }
# ---------- ③ 结束 ----------
$n = (DoneScen).Count
if ($n -eq 64 -and $b2 -ge 100 -and $b6 -ge 100) { Row "全部结束" "$n" "64 个情形与 bootstrap 验证（2 × 100）都已完成。DRIVER_DONE（之后由 Claude 按 U17b 第 17 项汇总，写 V2_moduleF_results.md）" }
else { Row "收尾结束（有未完成项）" "$n" "POST_DONE_INCOMPLETE：见 U18_待决定.md" }
