# U37 (generated from U36_docx_format.ps1 with the supplement and archive file names v8 replaced by v8b; the manuscript is not rebuilt in U37). Formatting as in U36: supplement and archive 1.5 spacing with line numbers.
#   manuscript_v8.docx: Times New Roman 12 pt, double spacing (line 480 = 2 x 240), no line numbers (U36), black headings
#   supplement_v8b.docx and online_archive_v8b.docx: Times New Roman 12 pt, 1.5 spacing (line 360), continuous line numbers (also in the landscape sections), black headings
# Usage (project folder): powershell -ExecutionPolicy Bypass -File R\U25e_docx_format.ps1
param([string[]]$Names = @("supplement_v8b", "online_archive_v8b"))   # one or more of the three files
Add-Type -AssemblyName System.IO.Compression, System.IO.Compression.FileSystem
$TNR = '<w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman" w:eastAsia="Times New Roman" w:cs="Times New Roman" />'

function Edit-Entry($zip, $name, [scriptblock]$fn) {
  $e = $zip.GetEntry($name)
  $sr = New-Object System.IO.StreamReader($e.Open()); $xml = $sr.ReadToEnd(); $sr.Close()
  $new = & $fn $xml
  $e.Delete(); $ne = $zip.CreateEntry($name)
  $sw = New-Object System.IO.StreamWriter($ne.Open(), (New-Object System.Text.UTF8Encoding $false)); $sw.Write($new); $sw.Close()
}

$SPACING = @{ "manuscript_v8" = "480"; "supplement_v8b" = "360"; "online_archive_v8b" = "360" }
foreach ($nm in $Names) {
  $line = $SPACING[$nm]
  $path = (Resolve-Path "manuscript\$nm.docx").Path
  $zip = [System.IO.Compression.ZipFile]::Open($path, "Update")
  Edit-Entry $zip "word/styles.xml" {
    param($x)
    # theme fonts (body and headings) -> Times New Roman; the Consolas of the code style is kept
    $x = [regex]::Replace($x, '<w:rFonts [^>]*Theme[^>]*/>', $TNR)
    # default size 12 pt (half-points)
    if ($x -match '<w:rPrDefault>\s*<w:rPr>') {
      $x = [regex]::Replace($x, '(<w:rPrDefault>\s*<w:rPr>)(.*?)(</w:rPr>)', {
        param($m) $inner = $m.Groups[2].Value -replace '<w:sz w:val="\d+"\s*/>', '' -replace '<w:szCs w:val="\d+"\s*/>', ''
        $m.Groups[1].Value + $inner + '<w:sz w:val="24" /><w:szCs w:val="24" />' + $m.Groups[3].Value }, 'Singleline')
    }
    # default paragraph spacing
    if ($x -match '<w:pPrDefault>\s*<w:pPr>') {
      $x = [regex]::Replace($x, '(<w:pPrDefault>\s*<w:pPr>)', ('$1<w:spacing w:line="' + $line + '" w:lineRule="auto" />'))
    } else {
      $x = $x.Replace('</w:docDefaults>', ('<w:pPrDefault><w:pPr><w:spacing w:line="' + $line + '" w:lineRule="auto" /></w:pPr></w:pPrDefault></w:docDefaults>'))
    }
    # spacing written in individual styles is set to the same value
    $x = [regex]::Replace($x, 'w:line="\d+" w:lineRule="auto"', ('w:line="' + $line + '" w:lineRule="auto"'))
    # title and headings in black (the pandoc default template uses a blue theme colour)
    $x = [regex]::Replace($x, '<w:style [^>]*w:styleId="(Heading\d|Title|Subtitle|Heading\dChar|TitleChar|SubtitleChar)"[^>]*>.*?</w:style>', {
      param($m) $s = $m.Value -replace '<w:color [^>]*/>', ''
      if ($s -match '<w:rPr>') { $s -replace '<w:rPr>', '<w:rPr><w:color w:val="000000" />' }
      else { $s -replace '</w:style>', '<w:rPr><w:color w:val="000000" /></w:rPr></w:style>' } }, 'Singleline')
    $x
  }
  Edit-Entry $zip "word/document.xml" {
    param($x)
    # continuous line numbers in the final section properties (lnNumType must follow pgMar)
    $x = $x -replace '<w:lnNumType[^>]*/>', ''
    if ($nm -eq "manuscript_v8") { Write-Host "  (U36) manuscript_v8: no line numbers"; return $x }   # U36: no line numbers in the manuscript (authors' decision for A&A)
    if ($x -match '<w:pgMar [^>]*/>') { $x = [regex]::Replace($x, '(<w:pgMar [^>]*/>)', '$1<w:lnNumType w:countBy="1" w:restart="continuous" />') }
    else { $x = $x.Replace('</w:sectPr>', '<w:lnNumType w:countBy="1" w:restart="continuous" /></w:sectPr>') }
    # U25e: with landscape sections the document has several section properties; any that still lacks line numbering
    # (the final one written by pandoc has no pgMar) gets it before its closing tag, so that line numbers run in every section
    $x = [regex]::Replace($x, '<w:sectPr\b(?:(?!</w:sectPr>).)*?</w:sectPr>', { param($m) if ($m.Value -match '<w:lnNumType') { $m.Value } else { $m.Value.Replace('</w:sectPr>', '<w:lnNumType w:countBy="1" w:restart="continuous" /></w:sectPr>') } }, 'Singleline')
    $x
  }
  $zip.Dispose()
  "formatted: $nm (line=$line)"
}
