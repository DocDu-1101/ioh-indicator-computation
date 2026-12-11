# ============================================================
# U23：一次完整运行的计划（供 U14_double_run.ps1 -Plan R\U23_plan.ps1 使用）
#   通过分段运行器 U13_chunk_run.ps1 运行 R/U23_posthoc_clinical.R（单段；30 分钟超时即结束进程树；失败最多 3 次）。
#   模式（U23_MODE）与口令由调用者在进程环境中设置；运行器的口令白名单含 U23_posthoc_clinical.R（U23 改动）。
#   完成标记：脚本写 $env:U14_RESULT_DIR\U23_done_1.flag；被结局保护拦截时以退出码 4 结束（不重试）
# ============================================================
Set-Location (Split-Path -Parent $PSScriptRoot)
if (-not $env:U14_RESULT_DIR) { Write-Output "STOP：未设置 U14_RESULT_DIR"; exit 2 }
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "U13_chunk_run.ps1" -Script R/U23_posthoc_clinical.R -FromVar U23_SEG_A -ToVar U23_SEG_B -First 1 -Last 1 -Size 1 -PartPattern (Join-Path $env:U14_RESULT_DIR "U23_done_{0}.flag") -TimeoutSec 1800
$c = $LASTEXITCODE
if ($c -eq 4) { [Console]::Error.WriteLine("已拦截（结局保护）"); exit 4 }
if ($c -ne 0) { Write-Output "STOP：U23 运行没有完成（退出码 $c）"; exit 1 }
Write-Output "PLAN_OK"; exit 0
