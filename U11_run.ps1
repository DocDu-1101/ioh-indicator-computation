# ============================================================
# U11：R 脚本运行包装（PowerShell 版）。与 U9b_run.sh 相同：每个脚本最多运行 3 次、失败后等 30 秒、一次只运行一个 R 进程；
# 不同之处：用 Rscript.exe 的完整路径启动，并记录 Windows 的完整 32 位退出码（Git Bash 只显示低 8 位，如 127，无法判断真实原因）
# 用法：powershell -NoProfile -ExecutionPolicy Bypass -File U11_run.ps1 <脚本.R> [...]
# 日志：output_safe/U9_tables/U11_run_<脚本名>.log（stdout）与 .err.log（stderr）；尝试记录追加到 output_safe/U9_tables/U11_run_attempts.tsv
# 环境变量（如 U10E_MODE）由调用者设置，子进程继承；U_REAL_OUTCOME 在启动前清除
# ============================================================
param([Parameter(ValueFromRemainingArguments = $true)][string[]]$Scripts)
Set-Location $PSScriptRoot
$R = "C:\Program Files\R\R-4.6.1\bin\Rscript.exe"
$LOGD = "output_safe\U9_tables"; New-Item -ItemType Directory -Force $LOGD | Out-Null
if (-not (Test-Path $R)) { Write-Output "STOP：找不到 $R"; exit 2 }
Remove-Item Env:U_REAL_OUTCOME -ErrorAction SilentlyContinue
foreach ($s in $Scripts) {
  $base = [IO.Path]::GetFileNameWithoutExtension($s); $ok = $false
  for ($k = 1; $k -le 3; $k++) {
    $t0 = Get-Date
    $p = Start-Process -FilePath $R -ArgumentList "`"$s`"" -NoNewWindow -Wait -PassThru `
         -RedirectStandardOutput "$LOGD\U11_run_$base.log" -RedirectStandardError "$LOGD\U11_run_$base.err.log"
    $code = $p.ExitCode; $secs = [int]((Get-Date) - $t0).TotalSeconds
    $hex = if ($code -lt 0) { "0x{0:X8}" -f ([uint32]([int64]$code + 4294967296)) } else { "0x{0:X8}" -f $code }
    "{0}`t{1}`t第 {2} 次`t退出码 {3}（{4}）`t{5} 秒" -f (Get-Date -Format "yyyy-MM-dd HH:mm:ss"), $s, $k, $code, $hex, $secs | Add-Content -Encoding utf8 "$LOGD\U11_run_attempts.tsv"
    if ($code -eq 0) { $ok = $true; break }
    Copy-Item "$LOGD\U11_run_$base.err.log" "$LOGD\U11_run_${base}_fail$k.err.log" -Force
    Copy-Item "$LOGD\U11_run_$base.log" "$LOGD\U11_run_${base}_fail$k.log" -Force          # U13：失败时也保存 stdout（测试脚本的 PASS / FAIL 行在 stdout）
    Start-Sleep -Seconds 30
  }
  if (-not $ok) { Write-Output "STOP：$s 三次都失败"; exit 1 }
}
Write-Output "ALL_OK"
