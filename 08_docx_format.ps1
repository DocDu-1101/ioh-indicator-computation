# 第 8 步（续）：docx 后处理——Times New Roman 12 号、1.5 倍行距、连续行号；再用 Word 统计页数并导出 PDF 供检查
# 用法：powershell -File 08_docx_format.ps1
Add-Type -AssemblyName System.IO.Compression, System.IO.Compression.FileSystem
$TNR = '<w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman" w:eastAsia="Times New Roman" w:cs="Times New Roman" />'

function Edit-Entry($zip, $name, [scriptblock]$fn) {
  $e = $zip.GetEntry($name)
  $sr = New-Object System.IO.StreamReader($e.Open()); $xml = $sr.ReadToEnd(); $sr.Close()
  $new = & $fn $xml
  $e.Delete(); $ne = $zip.CreateEntry($name)
  $sw = New-Object System.IO.StreamWriter($ne.Open(), (New-Object System.Text.UTF8Encoding $false)); $sw.Write($new); $sw.Close()
}

foreach ($nm in @("manuscript", "supplement")) {
  $path = (Resolve-Path "manuscript\$nm.docx").Path
  $zip = [System.IO.Compression.ZipFile]::Open($path, "Update")
  Edit-Entry $zip "word/styles.xml" {
    param($x)
    # 主题字体（正文、标题）一律改为 Times New Roman；代码样式的 Consolas 保留
    $x = [regex]::Replace($x, '<w:rFonts [^>]*Theme[^>]*/>', $TNR)
    # 默认字号 12 pt（sz 以半磅计）
    if ($x -match '<w:rPrDefault>\s*<w:rPr>') {
      $x = [regex]::Replace($x, '(<w:rPrDefault>\s*<w:rPr>)(.*?)(</w:rPr>)', {
        param($m) $inner = $m.Groups[2].Value -replace '<w:sz w:val="\d+"\s*/>', '' -replace '<w:szCs w:val="\d+"\s*/>', ''
        $m.Groups[1].Value + $inner + '<w:sz w:val="24" /><w:szCs w:val="24" />' + $m.Groups[3].Value }, 'Singleline')
    }
    # 默认段落 1.5 倍行距（line 360 = 1.5 × 240）
    if ($x -match '<w:pPrDefault>\s*<w:pPr>') {
      $x = [regex]::Replace($x, '(<w:pPrDefault>\s*<w:pPr>)', '$1<w:spacing w:line="360" w:lineRule="auto" />')
    } else {
      $x = $x.Replace('</w:docDefaults>', '<w:pPrDefault><w:pPr><w:spacing w:line="360" w:lineRule="auto" /></w:pPr></w:pPrDefault></w:docDefaults>')
    }
    # 样式中若单独写了行距，也统一为 1.5 倍
    $x = [regex]::Replace($x, 'w:line="\d+" w:lineRule="auto"', 'w:line="360" w:lineRule="auto"')
    # 阶段 15：标题、各级标题、副标题的字体颜色设为黑色（pandoc 默认模板为蓝色主题色）
    $x = [regex]::Replace($x, '<w:style [^>]*w:styleId="(Heading\d|Title|Subtitle|Heading\dChar|TitleChar|SubtitleChar)"[^>]*>.*?</w:style>', {
      param($m) $s = $m.Value -replace '<w:color [^>]*/>', ''
      if ($s -match '<w:rPr>') { $s -replace '<w:rPr>', '<w:rPr><w:color w:val="000000" />' }
      else { $s -replace '</w:style>', '<w:rPr><w:color w:val="000000" /></w:rPr></w:style>' } }, 'Singleline')
    $x
  }
  Edit-Entry $zip "word/document.xml" {
    param($x)
    # 文末节属性加连续行号（lnNumType 须位于 pgMar 之后）
    $x = $x -replace '<w:lnNumType[^>]*/>', ''
    if ($x -match '<w:pgMar [^>]*/>') { $x = [regex]::Replace($x, '(<w:pgMar [^>]*/>)', '$1<w:lnNumType w:countBy="1" w:restart="continuous" />') }
    else { $x = $x.Replace('</w:sectPr>', '<w:lnNumType w:countBy="1" w:restart="continuous" /></w:sectPr>') }
    $x
  }
  $zip.Dispose()
}

# Word check and PDF export: see 08_docx_check.ps1
