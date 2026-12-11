# ============================================================
# U15：模块 E 一次完整运行的计划（供 U14_double_run.ps1 -Plan 使用，也可单独运行）
#   1. 两个队列各自分段计算 bootstrap（每段 200 次重抽样，b = 0 为全样本），每段一个新的 R 进程（U13_chunk_run.ps1：每段最多 3 次，已完成的段跳过）
#   2. 汇总两个队列并写报告（一个 R 进程，最多 3 次）
# 分段目录：双次运行时为 $env:U14_RESULT_DIR\boot_parts；单独运行时由调用者设置 $env:U11E_BOOT_DIR
# 模式（U10E_MODE）与口令由调用者设置，每个 R 进程各自检查；被结局保护拦截时以退出码 4 结束（不重试）
# ============================================================
Set-Location $PSScriptRoot
$R = "C:\Program Files\R\R-4.6.1\bin\Rscript.exe"
if ($env:U14_RESULT_DIR) { $env:U11E_BOOT_DIR = Join-Path $env:U14_RESULT_DIR "boot_parts" }
if (-not $env:U11E_BOOT_DIR) { Write-Output "STOP：未设置分段目录"; exit 2 }
foreach ($co in "MOVER", "VitalDB") {
  $env:U11E_STAGE = "chunk"; $env:U11E_COHORTS = $co
  powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Join-Path $PSScriptRoot "U13_chunk_run.ps1") -Script U11_moduleE.R -FromVar U11E_BOOT_FROM -ToVar U11E_BOOT_TO -First 0 -Last 2000 -Size 200 -PartPattern ((Join-Path $env:U11E_BOOT_DIR $co) + "_b{0:0000}-{1:0000}.rds")
  $c = $LASTEXITCODE
  if ($c -eq 4) { [Console]::Error.WriteLine("已拦截（结局保护）"); exit 4 }
  if ($c -ne 0) { Write-Output "STOP：$co 的分段没有全部完成"; exit 1 }
}
Remove-Item Env:U11E_COHORTS -ErrorAction SilentlyContinue; $env:U11E_STAGE = "assemble"
for ($k = 1; $k -le 3; $k++) {
  $p = Start-Process -FilePath $R -ArgumentList "U11_moduleE.R" -NoNewWindow -Wait -PassThru -RedirectStandardOutput "output_safe\U9_tables\U15_plan_assemble.log" -RedirectStandardError "output_safe\U9_tables\U15_plan_assemble.err.log"
  "{0}`t汇总第 {1} 次`t退出码 {2}" -f (Get-Date -Format "yyyy-MM-dd HH:mm:ss"), $k, $p.ExitCode | Add-Content -Encoding utf8 "output_safe\U9_tables\U13_chunk_attempts.tsv"
  if ($p.ExitCode -eq 0) { Write-Output "PLAN_OK"; exit 0 }
  if ((Get-Content -Encoding utf8 "output_safe\U9_tables\U15_plan_assemble.err.log" -Raw) -match "已拦截") { [Console]::Error.WriteLine("已拦截（结局保护）"); exit 4 }
  Start-Sleep -Seconds 30
}
Write-Output "STOP：汇总三次都失败"; exit 1
