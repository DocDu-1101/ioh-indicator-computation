# 阶段 14：断点续跑等价性测试（R9，200 次模拟）
# 1) 在第 100 次断点后模拟中断 → 2) 续跑完成 → 保存每次重复的统计量
# 3) 删除断点，从头一次跑完 200 次 → 保存 → 4) 逐项比较
Set-Location C:\mover\mover_gi_project
$rs = "C:\Program Files\R\R-4.6.1\bin\Rscript.exe"
$out = "output_safe\R14_resume_test.txt"
$ck = "derived_local\R9_null_checkpoint_B200_seed20261009_f6.rds"
function RunR($a, $okcodes) { for ($i = 1; $i -le 8; $i++) { cmd /c """$rs"" R9_spec_curve.R $a > output_safe\_resume.log 2> output_safe\_resume.err"; if ($okcodes -contains $LASTEXITCODE) { return $LASTEXITCODE } }; throw "R9 $a failed 8 times" }
Remove-Item $ck -ErrorAction SilentlyContinue
"续跑测试 开始 $(Get-Date -Format 'HH:mm:ss')" | Out-File $out -Encoding utf8
$c1 = RunR "nnull=200 stopafter=100" @(3)
"1) 中断运行退出码 $c1；断点存在：$(Test-Path $ck)" | Out-File $out -Append -Encoding utf8
# 中断运行可能在到达第 100 次之前因瞬时错误重启：RunR 只接受退出码 3（即真正在第 100 次断点处中断）
$c2 = RunR "nnull=200" @(0)
"2) 续跑运行退出码 $c2；stderr 中「从断点继续」：$((Select-String output_safe\_resume.err -Pattern '从断点继续' -Encoding UTF8 | Measure-Object).Count) 次" | Out-File $out -Append -Encoding utf8
Copy-Item output_safe\tables\R9_null_replicates.csv "$env:TEMP\rep_resumed.csv" -Force
Remove-Item $ck -ErrorAction SilentlyContinue
$c3 = RunR "nnull=200" @(0)
"3) 从头一次跑完退出码 $c3" | Out-File $out -Append -Encoding utf8
Copy-Item output_safe\tables\R9_null_replicates.csv "$env:TEMP\rep_straight.csv" -Force
$h1 = (Get-FileHash "$env:TEMP\rep_resumed.csv" -Algorithm MD5).Hash; $h2 = (Get-FileHash "$env:TEMP\rep_straight.csv" -Algorithm MD5).Hash
"4) 每次重复统计量文件 MD5：续跑 $h1；一次跑完 $h2；逐字节相同：$($h1 -eq $h2)" | Out-File $out -Append -Encoding utf8
"结束 $(Get-Date -Format 'HH:mm:ss')" | Out-File $out -Append -Encoding utf8
