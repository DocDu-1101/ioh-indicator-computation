# Step 8 (Word): format tables (10 pt, single spacing), report pages / line numbering / font, export PDF for visual check
param([string]$Name = "manuscript")
$word = New-Object -ComObject Word.Application
$word.Visible = $false
$word.DisplayAlerts = 0
$path = (Resolve-Path "manuscript\$Name.docx").Path
$doc = $word.Documents.Open($path, $false, $false, $false)
foreach ($t in $doc.Tables) {
  $t.Range.Font.Size = 10
  $t.Range.ParagraphFormat.LineSpacingRule = 0      # wdLineSpaceSingle
  $t.Range.ParagraphFormat.SpaceBefore = 1
  $t.Range.ParagraphFormat.SpaceAfter = 1
  $t.AllowAutoFit = $true
}
if ($Name -eq "manuscript") {
  # Table 1: 9 pt, columns sized to content so that cells do not wrap. If the table is wider than the portrait text width,
  # put caption, table and notes on their own landscape page. The result is written to output_safe/R15_table1_fit.txt.
  $t1 = $null
  foreach ($t in $doc.Tables) { if ($t.Cell(1, 1).Range.Text -like "Characteristic*") { $t1 = $t; break } }
  if ($t1 -eq $null) { throw "Table 1 not found" }
  $t1.Range.Font.Size = 9
  $t1.AllowAutoFit = $true
  $t1.AutoFitBehavior(1)                               # wdAutoFitContent
  $sec = $t1.Range.Sections(1)
  $usable = $sec.PageSetup.PageWidth - $sec.PageSetup.LeftMargin - $sec.PageSetup.RightMargin
  $tw = 0; foreach ($c in $t1.Rows(1).Cells) { $tw += $c.Width }
  $layout = "portrait"
  if ($tw -gt $usable) {
    $f = $doc.Content; $f.Find.ClearFormatting()
    if (-not $f.Find.Execute("Table 1. Baseline characteristics")) { throw "Table 1 caption not found" }
    $capStart = $f.Paragraphs(1).Range.Start
    $g = $doc.Range($t1.Range.End, $doc.Content.End)
    $endPos = $null
    foreach ($p in $g.Paragraphs) { if ($p.Range.Text.Trim() -eq "Outcomes") { $endPos = $p.Range.Start; break } }
    if ($endPos -eq $null) { throw "Results 'Outcomes' heading after Table 1 not found" }
    $doc.Range($endPos, $endPos).InsertBreak(2)        # wdSectionBreakNextPage
    $doc.Range($capStart, $capStart).InsertBreak(2)
    $sec = $t1.Range.Sections(1)
    $sec.PageSetup.Orientation = 1                     # wdOrientLandscape
    $doc.Sections($sec.Index + 1).PageSetup.Orientation = 0
    $t1.AutoFitBehavior(1)
    $usable = $sec.PageSetup.PageWidth - $sec.PageSetup.LeftMargin - $sec.PageSetup.RightMargin
    $tw = 0; foreach ($c in $t1.Rows(1).Cells) { $tw += $c.Width }
    $layout = "landscape"
  }
  $msg = "Table 1: 9 pt; {0}; table width {1:N0} pt; usable width {2:N0} pt; fits without wrapping={3}" -f $layout, $tw, $usable, ($tw -le $usable)
  $msg
  [IO.File]::WriteAllText((Join-Path (Get-Location) "output_safe\R15_table1_fit.txt"), $msg)
}
$doc.Save()
$doc.Repaginate()
$pages = $doc.ComputeStatistics(2)
$ln = $doc.Sections(1).PageSetup.LineNumbering.Active
$p = $doc.Paragraphs(3)
"{0}: pages={1}; line numbering={2}; body font={3} {4}pt; line spacing={5}pt; tables={6}; inline shapes={7}" -f $Name, $pages, $ln, $p.Range.Font.Name, $p.Range.Font.Size, $p.LineSpacing, $doc.Tables.Count, $doc.InlineShapes.Count
$pdf = Join-Path (Resolve-Path "manuscript\_build").Path "$Name.pdf"
$doc.SaveAs2([string]$pdf, 17)
$doc.Close(0)
$word.Quit()
"pdf saved: " + (Test-Path $pdf)
