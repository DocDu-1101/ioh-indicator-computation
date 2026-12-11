# ============================================================
# U16：模块 F 计时试跑的运行计划（方案 v2.0 §3.7；冻结清单第 1 步）。只用模拟结局，不读取任何真实结局。
# 对 -Scen 中的每个情形依次：
#   1. 准备步骤（β 校准与叠加真值，可续跑；每段 -SetupSize 步）
#   2. 第 1 至 -Reps 个重复（每段 -RepSize 个）
#   3. -BootReps > 0 且情形为 2 或 6 时，另做 §3.4 bootstrap 验证的前 -BootReps 个重复（每段 1 个）
# 每段一个新的 R 进程（U13_chunk_run.ps1：每段最多 3 次，已完成的段跳过）。
# 某个情形的某一步 3 次都失败：记入状态表并跳过该情形的其余步骤，继续下一个情形（不改代码、不绕过）；被结局保护拦截（退出码 4）则全部停止。
# 状态表：output_safe/U9_tables/<Dir>_status.tsv（情形、步骤、段大小、开始与结束时间、用时、退出码）
# 目录：output_safe/U9_tables/<Dir>（段文件、步骤记录与准备汇总）；derived_local/<LocalDir>、vitaldb_local/<LocalDir>（逐行真值影响量，只在本机）
# 用法：powershell -NoProfile -ExecutionPolicy Bypass -File U16_pilot_plan.ps1 -Scen "1-8,49,50" -SetupSize 4 -RepSize 5 [-Reps 20] [-BootReps 2] [-Dir U14F_pilot] [-LocalDir …] [-Check 1]
# U16c 改动（作者确认，U16 待决定第 7 项 (B)(C)；正式试跑的流程，只改进程控制）：
#   - -LocalDir：真值目录名（默认同 -Dir；正式试跑用 -Dir U13F_parts -LocalDir U14F_truth）
#   - -Check 1（默认）：每个情形完成后运行 U16_repro_check.R，在新进程中重跑第 1 段重复与 1 步真值准备并逐位比较。
#     不一致（退出码 3）→ 把该情形的文件移到 mismatch_<时间>/，该情形全部重跑一次，再抽查；再不一致 → 状态表记「抽查再次不一致」并停止（退出码 5）。
#     抽查本身无法完成（退出码 2 或超时）→ 记入状态表，最多 3 次，仍不行就记录并继续下一个情形（不绕过）
#   - 抽查进程同样有 -TimeoutSec 上限（默认 1,800 秒），超时即结束进程树
#   - 每一步的超时与重试由 U13_chunk_run.ps1 处理（每个 R 进程 30 分钟上限）
# ============================================================
param([string]$Scen, [int]$SetupSize = 1, [int]$RepSize = 2, [int]$Reps = 20, [int]$BootReps = 0, [string]$Dir = "U14F_pilot",
      [string]$LocalDir = "", [int]$Check = 1, [int]$TimeoutSec = 1800)
# -Scen 为字符串（用 -File 调用时 PowerShell 不解析数组）：逗号分隔，可含范围，如 "1-16,49-52,61-64"
$SCL = @(foreach ($tok in ($Scen -split '[,;\s]+')) { if ($tok -match '^(\d+)-(\d+)$') { [int]$Matches[1]..[int]$Matches[2] } elseif ($tok -match '^\d+$') { [int]$tok } elseif ($tok -ne "") { Write-Output "STOP：-Scen 无法解析：$tok"; exit 2 } })
Set-Location $PSScriptRoot
Remove-Item Env:U_REAL_OUTCOME -ErrorAction SilentlyContinue
if ($LocalDir -eq "") { $LocalDir = $Dir }
$env:U13F_PARTS = $Dir; $env:U13F_LOCAL = $LocalDir
$RSCRIPT = "C:\Program Files\R\R-4.6.1\bin\Rscript.exe"                  # 注意：PowerShell 变量名不区分大小写，不能用 $R（与 $r 冲突）
$ST = "output_safe\U9_tables\${Dir}_status.tsv"
if (-not (Test-Path $ST)) { "情形`t步骤`t段大小`t开始`t结束`t用时（秒）`t退出码" | Set-Content -Encoding utf8 $ST }
# 情形序号 → 人群（方案 §3.6 附表）：1–48 为 (人群序号 − 1) × 8 + 机制序号 + 1；49–60 为六个人群 × M1、M5；61–64 为 P1、P1、P2、P2
$POPS = @("P1", "P2", "P3", "P3s", "P4", "P4s")
function PopOf([int]$s) { if ($s -le 48) { $POPS[[Math]::Floor(($s - 1) / 8)] } elseif ($s -le 60) { $POPS[[Math]::Floor(($s - 49) / 2)] } elseif ($s -le 62) { "P1" } else { "P2" } }
$NSTEP = @{ P1 = 58; P2 = 61; P3 = 58; P3s = 58; P4 = 58; P4s = 58 }      # 准备步骤数 = 1 + 3 × 数据列数（P1、P3、P4：19 列；P2：20 列）
function Status([int]$s, [string]$task, $size, [datetime]$t0, $c) {
  $t1 = Get-Date
  "{0}`t{1}`t{2}`t{3}`t{4}`t{5}`t{6}" -f $s, $task, $size, $t0.ToString("yyyy-MM-dd HH:mm:ss"), $t1.ToString("yyyy-MM-dd HH:mm:ss"), [int]($t1 - $t0).TotalSeconds, $c | Add-Content -Encoding utf8 $ST
}
function RunStep([int]$s, [string]$task, [int]$last, [int]$size, [string]$pat) {
  $env:U13F_SCEN = $s; $env:U13F_TASK = $task; $t0 = Get-Date
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Join-Path $PSScriptRoot "U13_chunk_run.ps1") -Script U13_T5_run.R -FromVar U13F_FROM -ToVar U13F_TO -First 1 -Last $last -Size $size -PartPattern $pat -TimeoutSec $TimeoutSec | Out-Null
  $c = $LASTEXITCODE; Status $s $task $size $t0 $c
  return $c
}
# 一个 R 进程（抽查或移文件），有超时上限；超时返回 -2
function RunR([string[]]$argv) {
  $p = Start-Process -FilePath $RSCRIPT -ArgumentList $argv -NoNewWindow -PassThru -RedirectStandardOutput "output_safe\U9_tables\U16c_repro_run.log" -RedirectStandardError "output_safe\U9_tables\U16c_repro_run.err.log"
  $null = $p.Handle
  if (-not $p.WaitForExit($TimeoutSec * 1000)) { & taskkill.exe /PID $p.Id /T /F 2>&1 | Out-Null; $null = $p.WaitForExit(60000); return -2 }
  return $p.ExitCode
}
function RunCheck([int]$s, [string]$label) {
  for ($k = 1; $k -le 3; $k++) {
    $t0 = Get-Date; $c = RunR @("U16_repro_check.R", "check", "$s", $Dir, $LocalDir); Status $s ("{0}（第 {1} 次）" -f $label, $k) "-" $t0 $c
    if ($c -eq 0 -or $c -eq 3) { return $c }
    Start-Sleep -Seconds 30
  }
  return 2
}
function RunScenario([int]$s) {
  $p = PopOf $s; $base = "output_safe\U9_tables\$Dir\S{0:00}" -f $s
  $c = RunStep $s "setup" $NSTEP[$p] $SetupSize ($base + "_step_{0:000}.done"); if ($c -ne 0) { return $c }
  $c = RunStep $s "reps" $Reps $RepSize ($base + "_{0:0000}-{1:0000}.rds"); if ($c -ne 0) { return $c }
  if ($BootReps -gt 0 -and ($s -eq 2 -or $s -eq 6)) { $c = RunStep $s "bootval" $BootReps 1 ($base + "_boot_{0:0000}-{1:0000}.rds"); if ($c -ne 0) { return $c } }
  return 0
}
foreach ($s in $SCL) {
  $c = RunScenario $s
  if ($c -eq 4) { Write-Output "BLOCKED"; exit 4 }
  if ($c -ne 0 -or $Check -eq 0) { continue }
  $rc = RunCheck $s "抽查"
  if ($rc -eq 3) {                                                                   # 不一致：移走该情形的文件，全部重跑一次，再抽查
    for ($k = 1; $k -le 3; $k++) {                                                 # 移走文件：本机 R 启动偶有瞬时错误，最多 3 次
      $t0 = Get-Date; $m = RunR @("U16_repro_check.R", "archive", "$s", $Dir, $LocalDir); Status $s ("抽查不一致，移走文件后全部重跑（第 {0} 次）" -f $k) "-" $t0 $m
      if ($m -eq 0) { break }; Start-Sleep -Seconds 30 }
    if ($m -ne 0) { Write-Output "STOP：情形 $s 移动文件 3 次都失败"; exit 5 }
    $c = RunScenario $s
    if ($c -eq 4) { Write-Output "BLOCKED"; exit 4 }
    if ($c -ne 0) { continue }
    $rc = RunCheck $s "重跑后抽查"
    if ($rc -eq 3) { $t0 = Get-Date; Status $s "抽查再次不一致，停止" "-" $t0 5; Write-Output "REPRO_MISMATCH：情形 $s 重跑后抽查仍不一致，停止"; exit 5 }
  }
}
Remove-Item Env:U13F_SCEN, Env:U13F_TASK, Env:U13F_FROM, Env:U13F_TO -ErrorAction SilentlyContinue
Write-Output "PLAN_DONE"
