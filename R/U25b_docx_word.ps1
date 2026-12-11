# U25b step 7 (Word): as 08_docx_check.ps1 (R0 file, not modified), for the v4 files.
#   All tables: 10 pt, single spacing. Manuscript Tables 1 and 2: 9 pt, scaled to the page width with the column proportions of the build
#   (first column by content, the three cohort columns equal; text may wrap within cells); the table width
#   is compared with the usable text width. Both files: page numbers (footer, right). Then: page count, line numbering, body font and spacing,
#   number of tables and pictures, PDF export to manuscript\_v4_build\<name>.pdf for visual checking.
# Report: output_safe\U25b_docx_word_<name>.txt (one line per item; read by R/U25b_docx_check.R)
# Usage (project folder): powershell -ExecutionPolicy Bypass -File R\U25b_docx_word.ps1 -Name manuscript_v4   (or supplement_v4)
param([string]$Name = "manuscript_v4")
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
if ($Name -eq "manuscript_v4") {
  $k = 0
  foreach ($t in $doc.Tables) {
    $k++
    $t.Range.Font.Size = 9
    $t.AutoFitBehavior(2)                            # wdAutoFitWindow: fit to the text width, keeping the column proportions set in the build (no fit-to-content)
    $t.PreferredWidthType = 2; $t.PreferredWidth = 100   # wdPreferredWidthPercent: 100% of the text width (stable when the script is rerun)
    $sec = $t.Range.Sections(1)
    $usable = $sec.PageSetup.PageWidth - $sec.PageSetup.LeftMargin - $sec.PageSetup.RightMargin
    $tw = 0; foreach ($c in $t.Rows(1).Cells) { $tw += $c.Width }
    $out += ("table {0}: 9 pt; first cell '{1}'; rows {2}; table width {3:N0} pt; usable width {4:N0} pt; fits={5}" -f $k, ($t.Cell(1, 1).Range.Text -replace "[\r\a]", "").Trim(), $t.Rows.Count, $tw, $usable, ($tw -le $usable + 0.5))
  }
}
# page numbers (footer, right, first page included) in both files; added only once, so that the script can be rerun
foreach ($s in $doc.Sections) { if ($s.Footers(1).PageNumbers.Count -eq 0) { [void]$s.Footers(1).PageNumbers.Add(2, $true) } }
$doc.Save()
$doc.Repaginate()
$pages = $doc.ComputeStatistics(2)
$ln = $doc.Sections(1).PageSetup.LineNumbering.Active
# body paragraph: the first non-empty paragraph after the heading "Introduction" (manuscript) or after "S1. Protocol deviations..." (supplement)
$head = if ($Name -eq "manuscript_v4") { "Introduction" } else { "S1.1 Summary up to draft v3a" }
$bp = $null; $seen = $false
$CJK = "[" + [char]0x4E00 + "-" + [char]0x9FFF + "]"   # CJK unified ideographs (written with char codes so that the script stays ASCII)
foreach ($p in $doc.Paragraphs) { $tx = $p.Range.Text.Trim(); if ($seen -and $tx.Length -gt 40 -and $p.Range.Font.Name -ne "" -and -not $p.Range.Information(12) -and $tx -notmatch $CJK) { $bp = $p; break }; if ($tx -eq $head) { $seen = $true } }   # skip mixed fonts (inline code), table cells (wdWithInTable) and Chinese text
$pn = 0; foreach ($s in $doc.Sections) { $pn += $s.Footers(1).PageNumbers.Count }
$out += ("{0}: pages={1}; line numbering={2}; body font={3} {4}pt; line spacing={5}pt (rule {6}); tables={7}; inline shapes={8}; page numbers={9}" -f $Name, $pages, $ln, $bp.Range.Font.Name, $bp.Range.Font.Size, $bp.LineSpacing, $bp.LineSpacingRule, $doc.Tables.Count, $doc.InlineShapes.Count, $pn)
$pdf = Join-Path (Resolve-Path "manuscript\_v4_build").Path "$Name.pdf"
$doc.SaveAs2([string]$pdf, 17)
$doc.Close(0)
$word.Quit()
$out += ("pdf saved: " + (Test-Path $pdf))
$out
[IO.File]::WriteAllLines((Join-Path (Get-Location) "output_safe\U25b_docx_word_$Name.txt"), [string[]]$out)
