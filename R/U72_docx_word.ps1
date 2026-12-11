# U72 (v18 trial assembly): generated from R/U69_docx_word.ps1 by replacing, in the code lines only, manuscript_v17/supplement_v17/online_archive_v17 with the v18pre names, _v17_build with _v18_build and U69 with U72 (file names, build folder, guide targets, page and report files); comment lines kept as in U69; nothing else changed.
# U69 (R26, draft v17): generated from R/U66_docx_word.ps1 by replacing v16 with v17 and U66 with U69 in the code lines (file names, build folder _v17_build, guide targets, page and report files); comment lines kept as in U66; nothing else changed.
# U66 (R25, draft v16): generated from R/U64_docx_word.ps1 by replacing v15 with v16 and U64 with U66 in the code lines (file names, build folder _v16_build, guide targets, page and report files); comment lines kept as in U64; nothing else changed.
# U64 (R24, draft v15): generated from R/U62_docx_word.ps1 by replacing v14 with v15 and U62 with U64 (file names, build folder _v15_build, guide targets, page and report files); nothing else changed.
# U48 (generated from U37_docx_word.ps1 with the file names replaced by v9 and the build folder _v9b_build; manuscript table pages, guide page targets and PDF heading bookmarks as before).
#   All tables: 10 pt, single spacing. Manuscript Tables 1 and 2: 9 pt, scaled to the page width (as U25b).
#   Supplement and online archive, tables with more than 6 columns (they sit in landscape sections made by R\U25e_build_docx.R):
#     8 pt (7-10 columns) or 7 pt (11 or more columns); column widths fitted to the content; if the table is then wider than the
#     usable width of its landscape page it is fitted to the page width. Then every header cell and every body cell outside the first
#     column is measured in Word: a cell is wrapped when its last character sits lower on the page than its first (Information(wdVerticalPositionRelativeToPage)).
#     Wrapped cells are counted separately for the header row, number cells and text cells (row labels and descriptions may wrap).
#     Tables of more than 80 rows (rows of the same format, e.g. the Module F scenario tables) are measured on the header, the first 60 and the last 10 rows.
#   All files: page numbers (footer, right) in every section; then page count, line numbering, body font and spacing, number of tables and
#   pictures, number of landscape sections, PDF export to manuscript\_v15_build\<name>.pdf.
# Report: output_safe\U64_docx_word_<name>.txt (one line per item; read by R\U25f_docx_check.R)
# Usage (project folder): powershell -ExecutionPolicy Bypass -File R\U25e_docx_word.ps1 -Name manuscript_v8   (or supplement_v15, online_archive_v15)
# U37: PDF with bookmarks from the headings (wdExportFormatPDF = 17, wdExportCreateHeadingBookmarks = 1)
param([string]$Name = "manuscript_v18pre")
$word = New-Object -ComObject Word.Application
$word.Visible = $false
$word.DisplayAlerts = 0
$path = (Resolve-Path "manuscript\$Name.docx").Path
$doc = $word.Documents.Open($path, $false, $false, $false)
$out = @()
foreach ($t in $doc.Tables) {
  $t.Range.Font.Size = 10
  $t.Range.ParagraphFormat.LineSpacingRule = 0      # wdLineSpaceSingle
  $t.Range.ParagraphFormat.SpaceBefore = 1
  $t.Range.ParagraphFormat.SpaceAfter = 1
  $t.AllowAutoFit = $true
}
if ($Name -eq "manuscript_v18pre") {
  $k = 0
  foreach ($t in $doc.Tables) {
    $k++
    $t.Range.Font.Size = 9
    $t.AutoFitBehavior(2)
    $t.PreferredWidthType = 2; $t.PreferredWidth = 100
    $sec = $t.Range.Sections(1)
    $usable = $sec.PageSetup.PageWidth - $sec.PageSetup.LeftMargin - $sec.PageSetup.RightMargin
    $tw = 0; foreach ($c in $t.Rows(1).Cells) { $tw += $c.Width }
    $out += ("table {0}: 9 pt; first cell '{1}'; rows {2}; table width {3:N0} pt; usable width {4:N0} pt; fits={5}" -f $k, ($t.Cell(1, 1).Range.Text -replace "[\r\a]", "").Trim(), $t.Rows.Count, $tw, $usable, ($tw -le $usable + 0.5))
  }
} else {
  # wide tables: the md tables with more than 6 header columns, as listed by R\U25e_build_docx.R (Word keeps the md table order)
  $wideIdx = @(Import-Csv ("manuscript\_v18_build\" + $Name + "_wide_tables.csv") | ForEach-Object { [int]$_.table_index })
  $WW = @(Import-Csv ("manuscript\_v18_build\" + $Name + "_wide_widths.csv"))
  $D =[string][char]0x2212 + [char]0x2013 + [char]0x00D7; $C = '[\s0-9.,%()\-+<>=/:;' + $D + 'e]'   # number cells: digits with signs, minus, en dash, times, 'e' of 1e-05, and 'to' between limits
  $NUM = '^' + $C + '*\d' + $C + '*$|^' + $C + '*\d.*\bto\b.*\d' + $C + '*$'
  $k = 0; $nwide = 0; $nland = 0; $hwrap = 0; $bwrap = 0; $xwrap = 0; $twrap = 0
  foreach ($t in $doc.Tables) {
    $k++
    if ($wideIdx -notcontains $k) { continue }
    $nc = $t.Rows(1).Cells.Count
    $nwide++
    $fs = 8; if ($nc -ge 11) { $fs = 7 }
    $t.Range.Font.Size = $fs
    # (widths are set below from the cell contents)
    $sec = $t.Range.Sections(1)
    $usable = $sec.PageSetup.PageWidth - $sec.PageSetup.LeftMargin - $sec.PageSetup.RightMargin
    $tw = 0; foreach ($c in $t.Rows(1).Cells) { $tw += $c.Width }
    # fixed column widths from the cell contents (R\U25e_build_docx.R writes <name>_wide_widths.csv; Word's own autofit often kept the portrait width):
    #   need = longest number cell or longest single word of the column (should not break); pref = longest cell (at most 45 characters)
    #   points = characters x 0.5 x font size (+ 8 percent for need) + 11.5 pt cell margins; if the preferred widths fit, they are scaled up to the usable width;
    #   otherwise each column gets its need and the rest is shared in proportion to (pref - need); if even the needs do not fit, the needs are scaled down
    $colw = @($WW | Where-Object { [int]$_.table_index -eq $k } | Sort-Object { [int]$_.col })
    $cwid = $fs * 0.5
    $need = @($colw | ForEach-Object { [double]$_.need * $cwid * 1.08 + 11.5 }); $pref = @($colw | ForEach-Object { [double]$_.pref * $cwid + 11.5 })
    for ($ci = 0; $ci -lt $nc; $ci++) { if ($pref[$ci] -lt $need[$ci]) { $pref[$ci] = $need[$ci] } }
    $sn = ($need | Measure-Object -Sum).Sum; $sp = ($pref | Measure-Object -Sum).Sum
    if ($sp -le $usable) { $wid = @($pref | ForEach-Object { $_ * $usable / $sp }); $fit = "preferred widths, scaled up to the page width" }
    elseif ($sn -le $usable) { $extra = $usable - $sn; $dif = @(for ($ci = 0; $ci -lt $nc; $ci++) { $pref[$ci] - $need[$ci] }); $sd = ($dif | Measure-Object -Sum).Sum
      $wid = @(for ($ci = 0; $ci -lt $nc; $ci++) { $need[$ci] + $extra * $dif[$ci] / $sd }); $fit = "needed widths, rest shared" }
    else { $wid = @($need | ForEach-Object { $_ * $usable / $sn }); $fit = "needed widths scaled down (wider than the page)" }
    $t.AutoFitBehavior(0)                                # wdAutoFitFixed
    $t.PreferredWidthType = 3; $t.PreferredWidth = $usable   # wdPreferredWidthPoints
    for ($ci = 1; $ci -le $nc; $ci++) { $t.Columns($ci).Width = [single]$wid[$ci - 1] }
    $tw = 0; foreach ($c in $t.Rows(1).Cells) { $tw += $c.Width }
    $land = ($sec.PageSetup.Orientation -eq 1); if ($land) { $nland++ }
    $h = 0; $b = 0; $x = 0
    $nrow = $t.Rows.Count
    $rset = @(1..$nrow); $meas = "all rows"
    if ($nrow -gt 80) { $rset = @(1..61) + @(($nrow - 9)..$nrow); $meas = "header, first 60 and last 10 rows" }   # very long tables (rows of the same format): measured on a sample, so that Word does not run out of resources
    $ncell = 0
    foreach ($r in $rset) {
      for ($ci = 1; $ci -le $nc; $ci++) {
        if ($r -gt 1 -and $ci -eq 1) { continue }
        $cr = $t.Cell($r, $ci).Range; $nch = $cr.Characters.Count; $wrapped = $false
        if ($nch -ge 3) { $c1 = $cr.Characters.Item(1); $c2 = $cr.Characters.Item($nch - 1); $y1 = $c1.Information(6); $y2 = $c2.Information(6); if ($y2 -gt $y1 + 1) { $wrapped = $true }
          [void][Runtime.InteropServices.Marshal]::ReleaseComObject($c1); [void][Runtime.InteropServices.Marshal]::ReleaseComObject($c2) }   # wdVerticalPositionRelativeToPage of the first and last character
        if ($wrapped) { if ($r -eq 1) { $h++ } else { $tx = ($cr.Text -replace "[\r\a]", "").Trim(); if ($tx -match $NUM) { $b++ } else { $x++ } } }
        [void][Runtime.InteropServices.Marshal]::ReleaseComObject($cr); $ncell++
        if ($ncell % 400 -eq 0) { [GC]::Collect(); [GC]::WaitForPendingFinalizers() }
      }
    }
    $hwrap += $h; $bwrap += $b; $xwrap += $x; if ($b -gt 0) { $twrap++ }
    $first = ($t.Cell(1, 1).Range.Text -replace "[\r\a]", "").Trim()
    $out += ("wide table {0}: columns {1}; rows {2}; {3} pt; fitted to {4}; landscape={5}; width {6:N0} / {7:N0} pt; measured {12}; wrapped header cells {8}; wrapped number cells {9}; wrapped text cells {10}; first cell '{11}'" -f $k, $nc, $nrow, $fs, $fit, $land, $tw, $usable, $h, $b, $x, $first, $meas)
  }
  $out += ("wide tables: {0}; in landscape sections: {1}; tables with a wrapped number cell: {2}; wrapped header cells: {3}; wrapped number cells: {4}; wrapped text cells (labels): {5}" -f $nwide, $nland, $twrap, $hwrap, $bwrap, $xwrap)
}
foreach ($s in $doc.Sections) { if ($s.Footers(1).PageNumbers.Count -eq 0) { [void]$s.Footers(1).PageNumbers.Add(2, $true) } }
$doc.Save()
$doc.Repaginate()
$pages = $doc.ComputeStatistics(2)
$ln = $doc.Sections(1).PageSetup.LineNumbering.Active
$lnall = $true; $nlandsec = 0; foreach ($s in $doc.Sections) { if ($s.PageSetup.LineNumbering.Active -eq 0) { $lnall = $false }; if ($s.PageSetup.Orientation -eq 1) { $nlandsec++ } }
$head = "Introduction"; if ($Name -eq "supplement_v18pre") { $head = "S1. STROBE and RECORD checklists" }; if ($Name -eq "online_archive_v18pre") { $head = "Supplementary File 2: online archive" }
$bp = $null; $seen = $false
$CJK = "[" + [char]0x4E00 + "-" + [char]0x9FFF + "]"
foreach ($p in $doc.Paragraphs) { $tx = $p.Range.Text.Trim(); if ($seen -and $tx.Length -gt 40 -and $p.Range.Font.Name -ne "" -and -not $p.Range.Information(12) -and $tx -notmatch $CJK) { $bp = $p; break }; if ($tx -eq $head) { $seen = $true } }
$pn = 0; foreach ($s in $doc.Sections) { $pn += $s.Footers(1).PageNumbers.Count }
$out += ("{0}: pages={1}; line numbering={2}; body font={3} {4}pt; line spacing={5}pt (rule {6}); tables={7}; inline shapes={8}; page numbers={9}" -f $Name, $pages, $ln, $bp.Range.Font.Name, $bp.Range.Font.Size, $bp.LineSpacing, $bp.LineSpacingRule, $doc.Tables.Count, $doc.InlineShapes.Count, [math]::Min($pn, 1))
$out += ("sections={0}; landscape sections={1}; line numbering in every section={2}; sections with page numbers={3}" -f $doc.Sections.Count, $nlandsec, $lnall, $pn)
if ($Name -eq "manuscript_v18pre") {
  # U36: page span of each table, from its heading paragraph to the next heading (each starts on a new page; the footnote is included)
  $hp = @{}
  foreach ($p in $doc.Paragraphs) { $tx = $p.Range.Text.Trim(); if (@("Table 1", "Table 2", "Figure legends") -contains $tx -and $p.OutlineLevel -le 2) { $hp[$tx] = $p.Range.Information(3) } }
  $hp["end"] = $pages + 1
  $s1 = $hp["Table 2"] - $hp["Table 1"]; $s2 = $hp["Figure legends"] - $hp["Table 2"]
  $out += ("table pages: Table 1 from page {0}, {1} page(s); Table 2 from page {2}, {3} page(s); at most two pages each={4}" -f $hp["Table 1"], $s1, $hp["Table 2"], $s2, (($s1 -le 2) -and ($s2 -le 2)))
}
if ($Name -eq "supplement_v18pre") {
  # U37: page of each target of the guide (first paragraph outside tables whose text starts with the target)
  $targets = @(Get-Content -Encoding UTF8 "manuscript\_v18_build\U72_guide_targets.txt" | Where-Object { $_ -ne "" })
  $found = @{}
  foreach ($p in $doc.Paragraphs) {
    if ($found.Count -eq $targets.Count) { break }
    $tx = $p.Range.Text.Trim(); if ($tx.Length -eq 0) { continue }
    foreach ($t in $targets) { if (-not $found.ContainsKey($t) -and $tx.StartsWith($t)) { if (-not $p.Range.Information(12)) { $found[$t] = $p.Range.Information(3) } } }
  }
  $pl = @(); foreach ($t in $targets) { $v = "NA"; if ($found.ContainsKey($t)) { $v = [string]$found[$t] }; $pl += ($t + "`t" + $v) }
  [IO.File]::WriteAllLines((Join-Path (Get-Location) "output_safe\U72_docx_pages.txt"), [string[]]$pl, (New-Object System.Text.UTF8Encoding $false))
  $out += ("guide targets: {0}; found {1}" -f $targets.Count, $found.Count)
}
$pdf = Join-Path (Resolve-Path "manuscript\_v18_build").Path "$Name.pdf"
$doc.ExportAsFixedFormat([string]$pdf, 17, $false, 0, 0, 1, 1, 0, $true, $true, 1, $true, $true, $false)
$doc.Close(0)
$word.Quit()
$out += ("pdf saved: " + (Test-Path $pdf) + "; heading bookmarks requested")
$out
[IO.File]::WriteAllLines((Join-Path (Get-Location) "output_safe\U72_docx_word_$Name.txt"), [string[]]$out)
