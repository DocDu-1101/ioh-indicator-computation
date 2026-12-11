# ============================================================
# U18：模块 F 正式试跑的驱动（冻结清单第 3、4 步；作者指令 U17b 第五部分）。会话外独立运行，会话结束也不中断。只用模拟结局。
# 只按冻结清单的命令依次调用冻结的运行计划 U16_pilot_plan.ps1（分段运行器为 u2-postreg-fix-r1 版本，模块 F 照常清除口令），不改任何计算：
#   第 1 组 P1、P2（情形 1–16、49–52、61–64，准备每段 61 步）→ P3s（25–32、55、56，每段 10 步）→ P4s（41–48、59、60，每段 20 步）
#   → P3 全人群（17–24、53、54，每段 10 步）→ P4 全人群（33–40、57、58，每段 20 步）；重复每段 20 个；每个情形 n_sim = 1,000
#   → 全部 64 个情形完成后 §3.4 bootstrap 验证（情形 2、6，各 100 个重复）
# 72 小时保底（作者决定，deviations 2026-10-14）：P3、P4 全人群逐个情形调用；开始每个情形前，若已累计运行（各次计划调用用时之和）超过 72 小时，
#   该情形改为 500 个重复（已开始或已完成的不动），并在进度表中标明
# 前提检查：output_safe/V2_moduleE_results.md 存在、tag u2-real-r1 存在；不满足就写进 U18_待决定.md 并停止
# 每组结束后在 output_safe/U18_progress.md 追加一行：完成的情形数、用时、失败尝试（超时 / 崩溃 / 其他）、写入核对失败、抽查结果；不汇总、不查看任何表现指标
# 运行计划以退出码 4（结局保护拦截）或 5（抽查再次不一致）结束时，写进 U18_待决定.md 并停止；某个情形的某一步 3 次都失败时，
#   运行计划记入状态表并跳过该情形继续，本驱动在该组结束后把这些情形写进 U18_待决定.md（需要删除文件时由作者处理）
# 续跑参数（2026-10-15 驱动意外中断后加入；默认值即原来的行为，不改任何计算）：
#   -ResumeAt <情形>：跳过第 1、2 组，从 P3 / P4 全人群的该情形接着跑（之前的情形已完成，不再重复抽查）
#   -CumOffsetHours <小时>：中断前已用掉的累计运行时间，计入 72 小时保底
#   -Since <时间>：异常计数的起点（续跑时用原来的开始时间，计数保持累计）
# ============================================================
param([int]$ResumeAt = 0, [double]$CumOffsetHours = 0, [string]$Since = "")
Set-Location $PSScriptRoot
Remove-Item Env:U_REAL_OUTCOME -ErrorAction SilentlyContinue
$PROG = "output_safe\U18_progress.md"; $TODO = "output_safe\U18_待决定.md"; $ST = "output_safe\U9_tables\U13F_parts_status.tsv"
$ATT = "output_safe\U9_tables\U13_chunk_attempts.tsv"; $WLOG = "output_safe\U9_tables\U16c_write_log.tsv"; $RLOG = "output_safe\U9_tables\U16c_repro_check.tsv"
$T_START = if ($Since) { [datetime]$Since } else { Get-Date }; $script:CUM = $CumOffsetHours * 3600   # 累计运行秒数（各次计划调用用时之和；续跑时加上中断前的部分）
function Now { Get-Date -Format "yyyy-MM-dd HH:mm:ss" }
if (-not (Test-Path $PROG)) {
  @("# U18 进度：模块 F 正式试跑（会话外独立运行）", "", "驱动：U18_moduleF_driver.ps1；命令同冻结清单第 3、4 步；不汇总、不查看任何表现指标，直到全部 64 个情形和 bootstrap 验证完成。", "",
    "| 时间 | 阶段 | 完成的情形（累计） | 本阶段用时 | 累计运行 | 失败尝试：超时 / 崩溃 / 其他 | 写入核对失败 | 抽查（相同 / 不一致 / 无法完成） | 说明 |",
    "| --- | --- | --- | --- | --- | --- | --- | --- | --- |") | Set-Content -Encoding utf8 $PROG }
function Todo([string]$s) { if (-not (Test-Path $TODO)) { "# U18 待决定事项（模块 F 正式试跑）`r`n" | Set-Content -Encoding utf8 $TODO }; "- {0}：{1}" -f (Now), $s | Add-Content -Encoding utf8 $TODO }
# ---------- 前提 ----------
$tagok = (& git rev-parse -q --verify "refs/tags/u2-real-r1" 2>$null); $eok = Test-Path "output_safe\V2_moduleE_results.md"
if (-not $tagok -or -not $eok) { Todo ("前提不满足，没有开始模块 F：tag u2-real-r1 {0}；V2_moduleE_results.md {1}" -f $(if ($tagok) { "存在" } else { "不存在" }), $(if ($eok) { "存在" } else { "不存在" })); exit 2 }
$rs = if ($ResumeAt -gt 0) { "；续跑：从情形 $ResumeAt 接着跑，此前累计运行 $CumOffsetHours 小时，计数起点 $T_START" } else { "" }
"| {0} | 开始 | — | — | {2:N1} 小时 | — | — | — | 前提满足（tag u2-real-r1、V2_moduleE_results.md）；HEAD {1}{3} |" -f (Now), (& git rev-parse --short HEAD), ($script:CUM / 3600), $rs | Add-Content -Encoding utf8 $PROG
# ---------- 计数（只数异常与完成情况） ----------
function Rows($f) { if (Test-Path $f) { @(Get-Content -Encoding utf8 $f | Select-Object -Skip 1 | ForEach-Object { , ($_ -split "`t") }) } else { @() } }
function Since($rows, [int]$tcol) { if ($null -eq $rows) { return @() }; @($rows | Where-Object { $t = [datetime]::MinValue; ($null -ne $_) -and [datetime]::TryParse($_[$tcol], [ref]$t) -and $t -ge $T_START }) }
function Counts {
  $st = Since (Rows $ST) 3
  $done = @($st | Where-Object { $_[1] -eq "reps" -and $_[6] -eq "0" } | ForEach-Object { $_[0] } | Sort-Object -Unique)
  $att = @(Since (Rows $ATT) 0 | Where-Object { $_.Count -ge 6 -and $_[1] -eq "U13_T5_run.R" -and $_[3] -ne "已完成，跳过" -and $_[4] -notlike "退出码 0（*" })
  $to = @($att | Where-Object { $_[4] -like "超时*" }).Count; $cr = @($att | Where-Object { $_[4] -match "0xC0000" }).Count; $ot = $att.Count - $to - $cr
  $w = @(Since (Rows $WLOG) 0).Count
  $rc = @($st | Where-Object { $_[1] -like "*抽查*" }); $r0 = @($rc | Where-Object { $_[6] -eq "0" }).Count; $r3 = @($rc | Where-Object { $_[6] -eq "3" }).Count; $r2 = $rc.Count - $r0 - $r3
  $bad = @($st | Where-Object { ($_[1] -in "setup", "reps", "bootval") -and $_[6] -ne "0" } | ForEach-Object { "{0}（{1}，退出码 {2}）" -f $_[0], $_[1], $_[6] })
  [pscustomobject]@{ done = $done; to = $to; cr = $cr; ot = $ot; w = $w; r0 = $r0; r3 = $r3; r2 = $r2; bad = $bad }
}
$script:REPORTED = @{}
function Stage([string]$name, [string]$scen, [int]$setup, [int]$reps, [int]$boot = 0) {
  $t0 = Get-Date
  $a = @("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", "U16_pilot_plan.ps1", "-Scen", $scen, "-SetupSize", $setup, "-RepSize", 20, "-Reps", $reps, "-Dir", "U13F_parts", "-LocalDir", "U14F_truth")
  if ($boot -gt 0) { $a += @("-BootReps", $boot) }
  $out = & powershell.exe @a; $code = $LASTEXITCODE
  $secs = ((Get-Date) - $t0).TotalSeconds; $script:CUM += $secs
  $c = Counts
  $note = if ($code -eq 0) { "运行计划正常结束" } else { "运行计划退出码 $code" }
  $newbad = @($c.bad | Where-Object { -not $script:REPORTED.ContainsKey($_) }); foreach ($b in $newbad) { $script:REPORTED[$b] = 1 }
  if ($newbad.Count) { $note += "；某步 3 次都失败而跳过的情形：" + ($newbad -join "、"); Todo ("{0}：以下情形的某一步 3 次都失败，运行计划已跳过该情形其余步骤（见 {1} 与 U13_chunk_attempts.tsv）：{2}。如需删除坏文件后续跑，请作者决定" -f $name, $ST, ($newbad -join "、")) }
  "| {0} | {1} | {2} | {3:N1} 小时 | {4:N1} 小时 | {5} / {6} / {7} | {8} | {9} / {10} / {11} | {12} |" -f (Now), $name, $c.done.Count, ($secs / 3600), ($script:CUM / 3600), $c.to, $c.cr, $c.ot, $c.w, $c.r0, $c.r3, $c.r2, $note | Add-Content -Encoding utf8 $PROG
  if ($code -eq 4) { Todo "$name：运行计划报告结局保护拦截（退出码 4），驱动停止"; exit 4 }
  if ($code -eq 5) { Todo ("{0}：抽查再次不一致（退出码 5），运行计划已停止，驱动停止。输出：{1}" -f $name, (($out | Select-Object -Last 3) -join " ")); exit 5 }
}
# ---------- 第 1、2 组 ----------
if ($ResumeAt -eq 0) {
  Stage "第 1 组 P1、P2（情形 1–16、49–52、61–64）" "1-16,49-52,61-64" 61 1000
  Stage "P3s（情形 25–32、55、56）" "25-32,55,56" 10 1000
  Stage "P4s（情形 41–48、59、60）" "41-48,59,60" 20 1000
}
$skip = $ResumeAt -gt 0
# ---------- 第 3 组：逐个情形，按 72 小时保底决定重复数 ----------
foreach ($g in @(@{ n = "P3 全人群"; s = @(17, 18, 19, 20, 21, 22, 23, 24, 53, 54); setup = 10 }, @{ n = "P4 全人群"; s = @(33, 34, 35, 36, 37, 38, 39, 40, 57, 58); setup = 20 })) {
  foreach ($s in $g.s) {
    if ($skip) { if ($s -eq $ResumeAt) { $skip = $false } else { continue } }       # 续跑：跳过此前已完成的情形
    $reps = 1000
    if ($script:CUM -gt 72 * 3600) { $reps = 500; "| {0} | 72 小时保底 | — | — | {1:N1} 小时 | — | — | — | 累计运行超过 72 小时：情形 {2}（{3}）改为 500 个重复 |" -f (Now), ($script:CUM / 3600), $s, $g.n | Add-Content -Encoding utf8 $PROG }
    Stage ("{0} 情形 {1}（n_sim = {2}）" -f $g.n, $s, $reps) "$s" $g.setup $reps
  }
}
# ---------- 第 4 步：§3.4 bootstrap 验证 ----------
$c = Counts
if ($c.done.Count -lt 64) { Todo ("全部情形完成后才做 bootstrap 验证：目前完成 {0} 个情形，bootstrap 验证未开始" -f $c.done.Count); "| {0} | 结束（未做 bootstrap 验证） | {1} | — | {2:N1} 小时 | — | — | — | 见 U18_待决定.md |" -f (Now), $c.done.Count, ($script:CUM / 3600) | Add-Content -Encoding utf8 $PROG; exit 1 }
Stage "§3.4 bootstrap 验证（情形 2、6，各 100 个重复）" "2,6" 61 1000 100
"| {0} | 全部结束 | {1} | — | {2:N1} 小时 | — | — | — | DRIVER_DONE（之后由 Claude 汇总，写 V2_moduleF_results.md） |" -f (Now), (Counts).done.Count, ($script:CUM / 3600) | Add-Content -Encoding utf8 $PROG
