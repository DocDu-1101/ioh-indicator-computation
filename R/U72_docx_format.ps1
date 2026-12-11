# U72 (v18 trial assembly): generated from R/U69_docx_format.ps1 by replacing, in the code lines only, manuscript_v17/supplement_v17/online_archive_v17 with the v18pre names, _v17_build with _v18_build and U69 with U72 (file names, build folder, guide targets, page and report files); comment lines kept as in U69; nothing else changed.
# U69 (R26, draft v17): generated from R/U66_docx_format.ps1 by replacing v16 with v17 and U66 with U69 in the code lines (file names, build folder _v17_build, guide targets, page and report files); comment lines kept as in U66; nothing else changed.
# U66 (R25, draft v16): generated from R/U64_docx_format.ps1 by replacing v15 with v16 and U64 with U66 in the code lines (file names, build folder _v16_build, guide targets, page and report files); comment lines kept as in U64; nothing else changed.
# U64 (R24, draft v15): generated from R/U62_docx_format.ps1 by replacing v14 with v15 and U62 with U64 (file names, build folder _v15_build, guide targets, page and report files); nothing else changed.
# U48 (generated from U37_docx_format.ps1 with the file names v8# U49 (generated from U37_docx_format.ps1 with the file names v8# U48 (generated from U37_docx_format.ps1 with the file names v8# U64 (generated from U37_docx_format.ps1 with the file names v8/v8b replaced by v9; no line numbers in any of the three files: A&A author instructions v8.1 section 7, decided for the supplementary files by Claude in U64). Page numbers kept.v8b replaced by v9; no line numbers in any of the three files: A# U64 (generated from U37_docx_format.ps1 with the file names v8/v8b replaced by v9; no line numbers in any of the three files: A&A author instructions v8.1 section 7, decided for the supplementary files by Claude in U64). Page numbers kept.A author instructions v8.1 section 7, decided for the supplementary files by Claude in U48). Page numbers kept.v8b replaced by v9; no line numbers in any of the three files: A# U48 (generated from U37_docx_format.ps1 with the file names v8# U64 (generated from U37_docx_format.ps1 with the file names v8/v8b replaced by v9; no line numbers in any of the three files: A&A author instructions v8.1 section 7, decided for the supplementary files by Claude in U64). Page numbers kept.v8b replaced by v9; no line numbers in any of the three files: A# U64 (generated from U37_docx_format.ps1 with the file names v8/v8b replaced by v9; no line numbers in any of the three files: A&A author instructions v8.1 section 7, decided for the supplementary files by Claude in U64). Page numbers kept.A author instructions v8.1 section 7, decided for the supplementary files by Claude in U48). Page numbers kept.A author instructions v8.1 section 7, decided for the supplementary files by Claude in U49). Page numbers kept.v8b replaced by v9; no line numbers in any of the three files: A# U49 (generated from U37_docx_format.ps1 with the file names v8# U48 (generated from U37_docx_format.ps1 with the file names v8# U64 (generated from U37_docx_format.ps1 with the file names v8/v8b replaced by v9; no line numbers in any of the three files: A&A author instructions v8.1 section 7, decided for the supplementary files by Claude in U64). Page numbers kept.v8b replaced by v9; no line numbers in any of the three files: A# U64 (generated from U37_docx_format.ps1 with the file names v8/v8b replaced by v9; no line numbers in any of the three files: A&A author instructions v8.1 section 7, decided for the supplementary files by Claude in U64). Page numbers kept.A author instructions v8.1 section 7, decided for the supplementary files by Claude in U48). Page numbers kept.v8b replaced by v9; no line numbers in any of the three files: A# U48 (generated from U37_docx_format.ps1 with the file names v8# U64 (generated from U37_docx_format.ps1 with the file names v8/v8b replaced by v9; no line numbers in any of the three files: A&A author instructions v8.1 section 7, decided for the supplementary files by Claude in U64). Page numbers kept.v8b replaced by v9; no line numbers in any of the three files: A# U64 (generated from U37_docx_format.ps1 with the file names v8/v8b replaced by v9; no line numbers in any of the three files: A&A author instructions v8.1 section 7, decided for the supplementary files by Claude in U64). Page numbers kept.A author instructions v8.1 section 7, decided for the supplementary files by Claude in U48). Page numbers kept.A author instructions v8.1 section 7, decided for the supplementary files by Claude in U49). Page numbers kept.A author instructions v8.1 section 7, decided for the supplementary files by Claude in U48). Page numbers kept.
#   manuscript_v8.docx: Times New Roman 12 pt, double spacing (line 480 = 2 x 240), no line numbers (U36), black headings
#   supplement_v15.docx and online_archive_v15.docx: Times New Roman 12 pt, 1.5 spacing (line 360), continuous line numbers (also in the landscape sections), black headings
# Usage (project folder): powershell -ExecutionPolicy Bypass -File R\U25e_docx_format.ps1
param([string[]]$Names = @("manuscript_v18pre", "supplement_v18pre", "online_archive_v18pre"))   # one or more of the three files
Add-Type -AssemblyName System.IO.Compression, System.IO.Compression.FileSystem
$TNR = '<w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman" w:eastAsia="Times New Roman" w:cs="Times New Roman" />'

function Edit-Entry($zip, $name, [scriptblock]$fn) {
  $e = $zip.GetEntry($name)
  $sr = New-Object System.IO.StreamReader($e.Open()); $xml = $sr.ReadToEnd(); $sr.Close()
  $new = & $fn $xml
  $e.Delete(); $ne = $zip.CreateEntry($name)
  $sw = New-Object System.IO.StreamWriter($ne.Open(), (New-Object System.Text.UTF8Encoding $false)); $sw.Write($new); $sw.Close()
}

$SPACING = @{ "manuscript_v18pre" = "480"; "supplement_v18pre" = "360"; "online_archive_v18pre" = "360" }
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
    Write-Host "  (U72) ${nm}: no line numbers"; return $x   # U36: no line numbers in the manuscript (authors' decision for A&A)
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
