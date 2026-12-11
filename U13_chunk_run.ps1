# ============================================================
# U13：分段运行包装（方案 v2 第 4 稿 §3.7）。本机 R 进程连续运行数分钟后会无报错崩溃（0xC000008F），因此每个 R 进程只跑一段重复 / 模拟，
# 跑完保存，再开新进程接着跑。每段最多运行 3 次（失败后等 30 秒）；某段 3 次都失败则停止并报告（不绕过）。
# 已完成的段（该段每个序号的结果文件都存在；PartPattern 含 {1} 时为该段的结果文件存在）不重跑；R 脚本本身也会跳过已存在的结果。
# 用法：powershell -NoProfile -ExecutionPolicy Bypass -File U13_chunk_run.ps1 -Script <脚本.R> -FromVar <变量> -ToVar <变量> -First <n> -Last <n> -Size <k> -PartPattern <路径模式，含 {0:000}>
#   其余环境变量（如 U10E_MODE、U11E_CHUNK、U11E_COHORTS）由调用者设置，子进程继承；U_REAL_OUTCOME 在启动前清除（U17b 起：白名单，只有 U11_moduleE.R 保留，见下）
# 日志：output_safe/U9_tables/U13_chunk_<脚本名>.log / .err.log（每段覆盖，失败时另存）；每次尝试追加到 output_safe/U9_tables/U13_chunk_attempts.tsv（完整 32 位退出码）
# U16c 改动（作者确认，U16 待决定第 7 项 (B)；只改进程控制）：每个 R 进程最多运行 -TimeoutSec 秒（默认 1,800 = 30 分钟），超时即结束整个进程树
#   （taskkill /T /F），记为一次失败尝试（运行记录写「超时」），按原规则重试（每段最多 3 次）；取代计时试跑期间会话中的独立看门狗。
#   -RetryWaitSec（失败后等待，默认 30 秒）与 -LogDir（运行记录目录，默认 output_safe\U9_tables）只供单元测试改小或改到临时目录
# U17b 改动（作者确认，U17 待决定第 1 项 (a)；登记之后、模块 E 任何真实结果之前；只改环境变量向子进程的传递）：
#   U_REAL_OUTCOME 默认清除；只有 -Script 的文件名恰好是 U11_moduleE.R（区分大小写）时保留，供模块 E 的分段 bootstrap 由结局保护自行检查。
#   白名单写法：模块 F（U13_T5_run.R）与以后新加的任何脚本都拿不到口令。原来无条件清除，使模块 E 的真实结局运行在第 1 段就被拦截（U17，2026-10-14 17:10）
# U23 改动（2026-10-20，作者指示；在 tag u23-plan-r1 之后、任何 U23 运行之前；只改环境变量向子进程的传递）：白名单加入 U23_posthoc_clinical.R（事后分析，
#   结局保护由该脚本自行检查）。其余脚本（含模块 F 的 U13_T5_run.R）仍拿不到口令；单元测试见 tests/test_U23.R
# U24 改动（2026-10-20，作者指示；在 tag u24-plan-r1 之后、任何 U24 运行之前；只改环境变量向子进程的传递）：白名单加入 U24_clinical_impact.R
#   （事后分析，结局保护由该脚本自行检查）。单元测试见 tests/test_U24.R（其 G0 取代 test_U23.R 的 G0）
# U24b 改动（2026-10-20，作者指示；在 tag u24b-plan-r1 之后、任何 U24b 运行之前；只改环境变量向子进程的传递）：白名单加入 U24b_explore.R
#   （探索性分析，结局保护由该脚本自行检查）。单元测试见 tests/test_U24b.R（其 G0 取代 test_U24.R 的 G0）
# U24c 改动（2026-10-21，作者指示；在 tag u24c-plan-r1 之后、任何 U24c 运行之前；只改环境变量向子进程的传递）：白名单加入 U24c_compare.R
#   （事后分析，结局保护由该脚本自行检查）。单元测试见 tests/test_U24c.R（其 G0 取代 test_U24b.R 的 G0）
# ============================================================
param([string]$Script, [string]$FromVar, [string]$ToVar, [int]$First, [int]$Last, [int]$Size, [string]$PartPattern,
      [int]$TimeoutSec = 1800, [int]$RetryWaitSec = 30, [string]$LogDir = "output_safe\U9_tables")
Set-Location $PSScriptRoot
$R = "C:\Program Files\R\R-4.6.1\bin\Rscript.exe"
$LOGD = $LogDir; New-Item -ItemType Directory -Force $LOGD | Out-Null
if (-not (Test-Path $R)) { Write-Output "STOP：找不到 $R"; exit 2 }
if (@("U11_moduleE.R", "U23_posthoc_clinical.R", "U24_clinical_impact.R", "U24b_explore.R", "U24c_compare.R", "U26_composite.R") -cnotcontains [IO.Path]::GetFileName($Script)) { Remove-Item Env:U_REAL_OUTCOME -ErrorAction SilentlyContinue }   # U17b：白名单；U23（2026-10-20，作者指示）加入 U23_posthoc_clinical.R；U24、U24b（同日）加入 U24_clinical_impact.R、U24b_explore.R；U24c（2026-10-21）加入 U24c_compare.R；U26（2026-10-21 夜）加入 U26_composite.R；其余脚本仍拿不到口令
$base = [IO.Path]::GetFileNameWithoutExtension($Script)
for ($a = $First; $a -le $Last; $a += $Size) {
  $b = [Math]::Min($a + $Size - 1, $Last)
  if ($PartPattern.Contains("{1")) { $done = Test-Path ($PartPattern -f $a, $b) }       # 每段一个结果文件（{0} = 段首，{1} = 段尾）
  else { $done = $true; for ($s = $a; $s -le $b; $s++) { if (-not (Test-Path ($PartPattern -f $s))) { $done = $false; break } } }   # 每个序号一个结果文件
  if ($done) { "{0}`t{1}`t段 {2}-{3}`t已完成，跳过`t-`t0 秒" -f (Get-Date -Format "yyyy-MM-dd HH:mm:ss"), $Script, $a, $b | Add-Content -Encoding utf8 "$LOGD\U13_chunk_attempts.tsv"; continue }
  Set-Item -Path "Env:$FromVar" -Value $a; Set-Item -Path "Env:$ToVar" -Value $b
  $ok = $false
  for ($k = 1; $k -le 3; $k++) {
    $t0 = Get-Date
    $p = Start-Process -FilePath $R -ArgumentList "`"$Script`"" -NoNewWindow -PassThru -RedirectStandardOutput "$LOGD\U13_chunk_$base.log" -RedirectStandardError "$LOGD\U13_chunk_$base.err.log"
    $null = $p.Handle                                                                 # 保留进程句柄，结束后才能取到退出码
    $timedOut = -not $p.WaitForExit($TimeoutSec * 1000)                               # U16c：超时上限
    if ($timedOut) { & taskkill.exe /PID $p.Id /T /F 2>&1 | Out-Null; $null = $p.WaitForExit(60000); $code = -2 } else { $code = $p.ExitCode }
    $secs = [int]((Get-Date) - $t0).TotalSeconds
    $hex = if ($code -lt 0) { "0x{0:X8}" -f ([uint32]([int64]$code + 4294967296)) } else { "0x{0:X8}" -f $code }
    $what = if ($timedOut) { "超时（{0} 秒），已结束进程树" -f $TimeoutSec } else { "退出码 {0}（{1}）" -f $code, $hex }
    "{0}`t{1}`t段 {2}-{3}`t第 {4} 次`t{5}`t{6} 秒" -f (Get-Date -Format "yyyy-MM-dd HH:mm:ss"), $Script, $a, $b, $k, $what, $secs | Add-Content -Encoding utf8 "$LOGD\U13_chunk_attempts.tsv"
    if ($code -eq 0) { $ok = $true; break }
    if ((Get-Content -Encoding utf8 "$LOGD\U13_chunk_$base.err.log" -Raw) -match "已拦截") { Write-Output "BLOCKED：$Script 段 $a-$b 被结局保护拦截（不重试）"; exit 4 }   # U15：结局保护拦截不重试
    Copy-Item "$LOGD\U13_chunk_$base.err.log" "$LOGD\U13_chunk_${base}_seg${a}_fail$k.err.log" -Force
    Start-Sleep -Seconds $RetryWaitSec
  }
  if (-not $ok) { Write-Output "STOP：$Script 段 $a-$b 三次都失败"; exit 1 }
}
Write-Output "ALL_OK"
