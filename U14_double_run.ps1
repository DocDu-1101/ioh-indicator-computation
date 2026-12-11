# ============================================================
# U14：真实结局分析的双次运行（方案 v2 §6）。同一脚本在两个独立的 R 进程中各运行一次，分别输出到两个目录，逐项比较；
# 全部数值差 ≤ 1e-12 才判为一致，一致时才把第 1 次的输出放回正式位置；不一致或任一次失败就停下，不合并任何结果。
# 每次运行最多 3 次（崩溃或瞬时错误后等 30 秒重试）；被结局保护拦截（stderr 含「已拦截」）不重试，记为「拦截」——两个进程各自检查口令。
# 用法：powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script <脚本.R> -Name <本次名称> -Outputs <输出文件1>,<输出文件2>
#   模式与口令等环境变量由调用者设置，两个子进程都继承（本包装不清除 U_REAL_OUTCOME）
# 目录：全精度结果（u14_save）→ derived_local\U14_double\<名称>\run1、run2；报告 → output_safe\U9_tables\U14_double\<名称>\run1、run2。目录已存在则停止（不覆盖、不删除）
# 记录：output_safe\U9_tables\U14_double_runs.tsv（每次尝试的完整退出码、用时，以及比较结果）
# ============================================================
# U15：-Plan <计划.ps1> 时，每次运行执行该 PowerShell 计划（如模块 E 的「分段 bootstrap + 汇总」，见 U15_moduleE_plan.ps1），而不是直接运行 Rscript；
#   计划以退出码 4 表示被结局保护拦截。计划内部的每个 R 进程各自检查口令
param([string]$Script = "", [string]$Name, [string[]]$Outputs = @(), [string]$Plan = "")
if (-not $Script) { $Script = $Plan }
Set-Location $PSScriptRoot
$R = "C:\Program Files\R\R-4.6.1\bin\Rscript.exe"
$LOGD = "output_safe\U9_tables"; $LOG = "$LOGD\U14_double_runs.tsv"
$LB = "derived_local\U14_double\$Name"; $SB = "$LOGD\U14_double\$Name"
function Log($s) { "{0}`t{1}`t{2}`t{3}" -f (Get-Date -Format "yyyy-MM-dd HH:mm:ss"), $Name, $Script, $s | Add-Content -Encoding utf8 $LOG }
if ((Test-Path $LB) -or (Test-Path $SB)) { Write-Output "STOP：目录已存在（$Name），请换一个名称"; Log "停止：目录已存在"; exit 2 }
$status = @{}
foreach ($k in 1, 2) {
  $env:U14_RESULT_DIR = "$LB\run$k"; New-Item -ItemType Directory -Force "$SB\run$k" | Out-Null
  $status[$k] = "失败"
  for ($a = 1; $a -le 3; $a++) {
    $t0 = Get-Date
    if ($Plan) { $p = Start-Process -FilePath "powershell.exe" -ArgumentList "-NoProfile -ExecutionPolicy Bypass -File `"$Plan`"" -NoNewWindow -Wait -PassThru -RedirectStandardOutput "$SB\run$k\_stdout.log" -RedirectStandardError "$SB\run$k\_stderr.log" }
    else { $p = Start-Process -FilePath $R -ArgumentList "`"$Script`"" -NoNewWindow -Wait -PassThru -RedirectStandardOutput "$SB\run$k\_stdout.log" -RedirectStandardError "$SB\run$k\_stderr.log" }
    $code = $p.ExitCode; $secs = [int]((Get-Date) - $t0).TotalSeconds
    $hex = if ($code -lt 0) { "0x{0:X8}" -f ([uint32]([int64]$code + 4294967296)) } else { "0x{0:X8}" -f $code }
    $blocked = ((Get-Content -Encoding utf8 "$SB\run$k\_stderr.log" -Raw) -match "已拦截") -or ($Plan -and $code -eq 4)
    Log ("第 {0} 次运行，第 {1} 次尝试`t退出码 {2}（{3}）`t{4} 秒{5}" -f $k, $a, $code, $hex, $secs, $(if ($blocked) { "`t被结局保护拦截" } else { "" }))
    if ($code -eq 0) { $status[$k] = "完成"; break }
    if ($blocked) { $status[$k] = "拦截"; break }
    Copy-Item "$SB\run$k\_stderr.log" "$SB\run$k\_stderr_fail$a.log" -Force; Start-Sleep -Seconds 30
  }
  if ($status[$k] -eq "完成") { foreach ($o in $Outputs) { if (Test-Path $o) { Move-Item $o "$SB\run$k\" -Force } else { Log "第 $k 次运行缺少输出 $o" } } }
}
Remove-Item Env:U14_RESULT_DIR -ErrorAction SilentlyContinue
if ($status[1] -ne "完成" -or $status[2] -ne "完成") { Write-Output ("STOP：第 1 次 {0}，第 2 次 {1}；不比较、不合并" -f $status[1], $status[2]); Log ("结束：第 1 次 {0}，第 2 次 {1}；未比较、未合并" -f $status[1], $status[2]); exit 1 }
$cmp = & $R U14_compare_runs.R "$LB\run1" "$LB\run2" "$SB\run1" "$SB\run2" 2>&1 | Where-Object { $_ -notmatch "^_" }
$ok = $LASTEXITCODE -eq 0
$cmp | Set-Content -Encoding utf8 "$SB\compare.txt"
$sum = ($cmp | Where-Object { $_ -match "^COMPARE:" }) -join " "
Log ("比较：{0}" -f $sum)
if (-not $ok) { Write-Output "STOP：两次运行不一致，不合并（$sum）"; exit 3 }
foreach ($o in $Outputs) { $f = Join-Path "$SB\run1" (Split-Path $o -Leaf); if (Test-Path $f) { Copy-Item $f $o -Force } }
Write-Output "DOUBLE_OK $sum"
