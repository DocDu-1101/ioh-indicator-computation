# U25b step 7: docx post-processing, as 08_docx_format.ps1 (R0 file, not modified) but for the v4 files and with BJA line spacing.
#   manuscript_v4.docx: Times New Roman 12 pt, double spacing (line 480 = 2 x 240), continuous line numbers, black headings
#   supplement_v4.docx: Times New Roman 12 pt, 1.5 spacing (line 360, as the v3 supplement), continuous line numbers, black headings
# Usage (project folder): powershell -ExecutionPolicy Bypass -File R\U25b_docx_format.ps1
Add-Type -AssemblyName System.IO.Compression, System.IO.Compression.FileSystem
$TNR = '<w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman" w:eastAsia="Times New Roman" w:cs="Times New Roman" />'

function Edit-Entry($zip, $name, [scriptblock]$fn) {
  $e = $zip.GetEntry($name)
  $sr = New-Object System.IO.StreamReader($e.Open()); $xml = $sr.ReadToEnd(); $sr.Close()
  $new = & $fn $xml
  $e.Delete(); $ne = $zip.CreateEntry($name)
  $sw = New-Object System.IO.StreamWriter($ne.Open(), (New-Object System.Text.UTF8Encoding $false)); $sw.Write($new); $sw.Close()
}

$SPACING = @{ "manuscript_v4" = "480"; "supplement_v4" = "360" }
foreach ($nm in @("manuscript_v4", "supplement_v4")) {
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
    if ($x -match '<w:pgMar [^>]*/>') { $x = [regex]::Replace($x, '(<w:pgMar [^>]*/>)', '$1<w:lnNumType w:countBy="1" w:restart="continuous" />') }
    else { $x = $x.Replace('</w:sectPr>', '<w:lnNumType w:countBy="1" w:restart="continuous" /></w:sectPr>') }
    $x
  }
  $zip.Dispose()
  "formatted: $nm (line=$line)"
}
