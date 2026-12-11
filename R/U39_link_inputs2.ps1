# ============================================================
# U39（2026-10-27）：把原项目的输入链接到复跑文件夹。做法同 R/U38b_link_inputs.ps1（目录联接与硬链接，只读使用），
#   只改一处：不链接的项（-OutList，逗号分隔的名称）在 derived_local 与 vitaldb_local 两处都适用。
#   T8a 与模块 F 会写到 vitaldb_local（例如 U9b_vitaldb_cohort.csv、U14F_truth）；这些项若被链接，写入就会改到原项目，所以必须排除，由复跑重新生成
#   拆除（-Remove）照旧调用 R/U38b_link_inputs.ps1 -Remove（只删链接本身，不进入链接指向的文件夹；确认一个链接都不剩才删除复跑文件夹）
#   用法：powershell -NoProfile -ExecutionPolicy Bypass -File R\U39_link_inputs2.ps1 -Src <原项目> -Dest <复跑文件夹> -OutList a,b,c [-Remove]
# ============================================================
param([Parameter(Mandatory = $true)][string]$Src, [Parameter(Mandatory = $true)][string]$Dest, [string]$OutList = 'NONE', [switch]$Remove)
$ErrorActionPreference = 'Stop'
if ($Remove) { & (Join-Path $PSScriptRoot 'U38b_link_inputs.ps1') -Src $Src -Dest $Dest -Remove; return }
if ((Resolve-Path -LiteralPath $Dest).Path -eq (Resolve-Path -LiteralPath $Src).Path) { throw '复跑文件夹不能是原项目' }
$od = @($OutList -split ',' | ForEach-Object { $_.Trim() } | Where-Object { $_ -ne '' })
$nj = 0; $nh = 0; $nx = 0
foreach ($d in @('derived_local', 'vitaldb_local')) {
  $from = Join-Path $Src $d; $to = Join-Path $Dest $d
  if (-not (Test-Path -LiteralPath $from)) { throw "原项目中没有 $d" }
  New-Item -ItemType Directory -Force -Path $to | Out-Null
  Get-ChildItem -LiteralPath $from -Force | ForEach-Object {
    if ($od -contains $_.Name) { $nx++; return }
    $t = Join-Path $to $_.Name
    if ($_.PSIsContainer) { New-Item -ItemType Junction -Path $t -Target $_.FullName | Out-Null; $nj++ }
    else { New-Item -ItemType HardLink -Path $t -Target $_.FullName | Out-Null; $nh++ }
  }
}
"目录联接 $nj 个，硬链接 $nh 个，不链接 $nx 个"
