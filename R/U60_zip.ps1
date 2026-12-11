# U60: write a docx (zip) from an unpacked folder, entries in the order listed in -Order (one entry name per line; [Content_Types].xml first). Nothing else is changed.
# Usage: powershell -ExecutionPolicy Bypass -File R\U60_zip.ps1 -Dir <folder> -Out <file.docx> -Order <list.txt>
param([string]$Dir, [string]$Out, [string]$Order)
Add-Type -AssemblyName System.IO.Compression
$names = [IO.File]::ReadAllLines((Resolve-Path $Order).Path, (New-Object System.Text.UTF8Encoding $false)) | Where-Object { $_ -ne "" }
$root = (Resolve-Path $Dir).Path
$fs = [IO.File]::Open([IO.Path]::GetFullPath((Join-Path (Get-Location) $Out)), [IO.FileMode]::Create)
$zip = New-Object IO.Compression.ZipArchive($fs, [IO.Compression.ZipArchiveMode]::Create)
foreach ($n in $names) {
  $b = [IO.File]::ReadAllBytes([IO.Path]::Combine($root, ($n -replace "/", "\")))
  $e = $zip.CreateEntry($n, [IO.Compression.CompressionLevel]::Optimal); $s = $e.Open(); $s.Write($b, 0, $b.Length); $s.Close()
}
$zip.Dispose(); $fs.Close()
"zip written: $Out ($($names.Count) entries)"
