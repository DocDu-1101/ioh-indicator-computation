# ============================================================
# U39（2026-10-27）：R/U38b_link_inputs.ps1 的包装，只把不链接的项改为逗号分隔的一个参数 -OutList（从 bash 用 -File 调用时无法传数组）
#   不链接的项可以是 derived_local 下的文件夹，也可以是文件（例如 C0b r3 写在 derived_local 顶层的输出文件）；链接与安全拆除的做法不变
#   用法：powershell -NoProfile -ExecutionPolicy Bypass -File R\U39_link_inputs.ps1 -Src <原项目> -Dest <复跑文件夹> -OutList a,b,c [-Remove]
# ============================================================
param([Parameter(Mandatory = $true)][string]$Src, [Parameter(Mandatory = $true)][string]$Dest, [string]$OutList = 'NONE', [switch]$Remove)
$ErrorActionPreference = 'Stop'
$od = @($OutList -split ',' | ForEach-Object { $_.Trim() } | Where-Object { $_ -ne '' })
& (Join-Path $PSScriptRoot 'U38b_link_inputs.ps1') -Src $Src -Dest $Dest -OutDirs $od -Remove:$Remove
