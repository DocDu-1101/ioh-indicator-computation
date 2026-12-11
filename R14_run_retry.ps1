# 分离运行一个 R 脚本，失败时最多重试 N 次（配合 R9 的断点续跑）；状态写入 output_safe/_<Tag>.status
param([string]$Script, [string]$ScriptArgs = "", [string]$Tag, [int]$MaxTries = 20)
Set-Location C:\mover\mover_gi_project
$rs = "C:\Program Files\R\R-4.6.1\bin\Rscript.exe"
$status = "output_safe\_$Tag.status"
"start $(Get-Date -Format 'HH:mm:ss')" | Out-File $status -Encoding utf8
for ($try = 1; $try -le $MaxTries; $try++) {
  cmd /c """$rs"" $Script $ScriptArgs > output_safe\_$Tag.log 2>> output_safe\_$Tag.err"
  $code = $LASTEXITCODE
  "try$try exit=$code $(Get-Date -Format 'HH:mm:ss')" | Out-File $status -Append -Encoding utf8
  if ($code -eq 0) { break }
}
"DONE exit=$code" | Out-File $status -Append -Encoding utf8
