# ============================================================
# U38b（2026-10-27）：由 reproduce/U32_link_inputs.ps1 生成，只把不链接的输出文件夹改为参数 -OutDirs；链接与安全拆除的做法不变
# 复跑包：把原项目的输入文件链接到复跑文件夹（不复制数据），或安全地拆除这些链接
#   链接：<复跑文件夹>\derived_local\<名> 与 \vitaldb_local\<名> 指向原项目的同名文件或文件夹
#     文件夹用目录联接（junction），文件用硬链接；只读使用。各分析的输出文件夹（U29_real、U29d、U30、U31F、U32）不链接，由复跑重新生成
#   拆除（-Remove）：逐层查找复跑文件夹中的全部联接与符号链接（不进入联接），只删除链接本身，不进入、不删除链接指向的文件夹；
#     这包括我们建的 derived_local、vitaldb_local 联接，以及 renv 把程序包链接到全局缓存的联接（renv/library 下；删除它们不影响缓存与原项目）。
#     确认复跑文件夹中一个链接都不剩，才删除复跑文件夹（Windows PowerShell 5.1 的递归删除会跟进联接，所以必须先拆光）
#     硬链接被删除时只去掉这个文件名，原项目中的文件不受影响
#   用法：powershell -NoProfile -ExecutionPolicy Bypass -File reproduce\U32_link_inputs.ps1 -Src <原项目> -Dest <复跑文件夹> [-Remove]
# ============================================================
param([Parameter(Mandatory = $true)][string]$Src, [Parameter(Mandatory = $true)][string]$Dest, [string[]]$OutDirs = @('U29_real', 'U29d', 'U30', 'U31F', 'U32', 'U33', 'U34', 'U35'), [switch]$Remove)
$ErrorActionPreference = 'Stop'
# U38b：输出文件夹由参数 -OutDirs 给出（默认加上 U33、U34、U35）；其余同 reproduce/U32_link_inputs.ps1
$Parts = @('derived_local', 'vitaldb_local')
if ($Remove) {
  if (-not (Test-Path -LiteralPath (Join-Path $Dest '.git'))) { throw "不是复跑文件夹（没有 .git）：$Dest" }
  if ((Resolve-Path -LiteralPath $Dest).Path -eq (Resolve-Path -LiteralPath $Src).Path) { throw '复跑文件夹不能是原项目' }
  if (Test-Path -LiteralPath (Join-Path $Dest '_reproduce_logs\RUNNING')) { throw '复跑可能仍在运行（有 _reproduce_logs\RUNNING 标记）。请先确认复跑窗口已经结束、没有 R 在运行，再删除这个标记文件后重试' }
  # 逐层遍历：遇到链接（ReparsePoint）就只删除链接本身，不进入；普通文件夹才进入下一层
  function Remove-Links([string]$dir, [bool]$doDelete) {
    $k = 0
    foreach ($c in [System.IO.Directory]::EnumerateFileSystemEntries($dir)) {
      $a = [System.IO.File]::GetAttributes($c)
      if ($a -band [IO.FileAttributes]::ReparsePoint) {
        if ($doDelete) { if ($a -band [IO.FileAttributes]::Directory) { [System.IO.Directory]::Delete($c) } else { [System.IO.File]::Delete($c) } }
        $k++
      } elseif ($a -band [IO.FileAttributes]::Directory) { $k += Remove-Links $c $doDelete }
    }
    return $k
  }
  $root = (Resolve-Path -LiteralPath $Dest).Path
  if ([System.IO.File]::GetAttributes($root) -band [IO.FileAttributes]::ReparsePoint) { throw '复跑文件夹本身是一个链接，停止' }
  $n = Remove-Links $root $true
  $left = Remove-Links $root $false
  if ($left -gt 0) { throw "仍有 $left 个链接，停止，不删除" }
  Remove-Item -LiteralPath $Dest -Recurse -Force
  "已拆除链接 $n 个（数据联接与程序包缓存联接），并删除复跑文件夹"
  return
}
$nj = 0; $nh = 0
foreach ($d in $Parts) {
  $from = Join-Path $Src $d; $to = Join-Path $Dest $d
  if (-not (Test-Path -LiteralPath $from)) { throw "原项目中没有 $d" }
  New-Item -ItemType Directory -Force -Path $to | Out-Null
  Get-ChildItem -LiteralPath $from -Force | ForEach-Object {
    if ($d -eq 'derived_local' -and $OutDirs -contains $_.Name) { return }
    $t = Join-Path $to $_.Name
    if ($_.PSIsContainer) { New-Item -ItemType Junction -Path $t -Target $_.FullName | Out-Null; $nj++ }
    else { New-Item -ItemType HardLink -Path $t -Target $_.FullName | Out-Null; $nh++ }
  }
}
"目录联接 $nj 个，硬链接 $nh 个"
