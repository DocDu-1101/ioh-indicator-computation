# U72 (v18 trial assembly, step 2): generated from R/U69_submission_word.ps1 by replacing, in the code lines only, manuscript_v17 with manuscript_v18pre, _v17_build with _v18_build and U69_docx_word_ with U72_docx_word_ (default name, build folder for the PDF, report file); comment lines kept as in U69; nothing else changed.
# U69 (R26, draft v17): generated from R/U66_submission_word.ps1 by replacing v16 with v17 and U66 with U69 in the code lines (file names, build folder _v17_build, guide targets, page and report files); comment lines kept as in U66; nothing else changed.
# U66 (R25, draft v16): generated from R/U64_submission_word.ps1 by replacing v15 with v16 and U64 with U66 in the code lines (file names, build folder _v16_build, guide targets, page and report files); comment lines kept as in U64; nothing else changed.
# U64 (R24 step 2; copied from R/U63_submission_word.ps1, names only): Word measurement of the submission docx manuscript_v15.docx, read-only (opened read-only, measured, exported to PDF, closed without saving).
# Reports pages, line numbering, page numbers, body font and line spacing, and for each table the page of its caption and the page where its note ends (the table with its note).
# Also checks that every XML part of the docx is well-formed. Output: output_safe\U64_docx_word_manuscript_v15.txt; PDF: manuscript\_v15_build\manuscript_v15.pdf
param([string]$Name = "manuscript_v18pre", [string]$Dir = "manuscript")
$out = @()
$path = (Resolve-Path "$Dir\$Name.docx").Path
Add-Type -AssemblyName System.IO.Compression.FileSystem
$z = [IO.Compression.ZipFile]::OpenRead($path); $bad = 0; $nx = 0
foreach ($e in $z.Entries) { if ($e.FullName -match '\.(xml|rels)$') { $nx++; $r = New-Object IO.StreamReader($e.Open()); $t = $r.ReadToEnd(); $r.Close(); try { [void]([xml]$t) } catch { $bad++; $out += ("not well-formed: " + $e.FullName) } } }
$z.Dispose(); $out += ("xml parts={0}; not well-formed={1}" -f $nx, $bad)
$word = New-Object -ComObject Word.Application
$word.Visible = $false
$word.DisplayAlerts = 0
$doc = $word.Documents.Open($path, $false, $true, $false)        # ConfirmConversions=false, ReadOnly=true, AddToRecentFiles=false
$doc.Repaginate()
$pages = $doc.ComputeStatistics(2)
$ln = 0; foreach ($s in $doc.Sections) { if ($s.PageSetup.LineNumbering.Active -ne 0) { $ln++ } }
$pn = 0; foreach ($s in $doc.Sections) { $pn += $s.Footers(1).PageNumbers.Count; foreach ($f in $s.Footers(1).Range.Fields) { if ($f.Code.Text -match 'PAGE') { $pn++ } } }
$mg = @(); foreach ($s in $doc.Sections) { $mg += ("{0}/{1}/{2}/{3}" -f $s.PageSetup.TopMargin, $s.PageSetup.RightMargin, $s.PageSetup.BottomMargin, $s.PageSetup.LeftMargin) }
$bp = $null; $seen = $false
foreach ($p in $doc.Paragraphs) { $tx = $p.Range.Text.Trim(); if ($seen -and $tx.Length -gt 40 -and -not $p.Range.Information(12)) { $bp = $p; break }; if ($tx -eq "Introduction") { $seen = $true } }
$hl = 0; foreach ($p in $doc.Paragraphs) { if ($p.Range.HighlightColorIndex -ne 0) { $hl++ } }
$out += ("{0}: pages={1}; sections={2}; sections with line numbering={3}; page-number fields={4}; margins (pt, top/right/bottom/left)={5}; body font={6} {7}pt; body line spacing={8}pt (rule {9}); tables={10}; inline shapes={11}; paragraphs with highlight={12}" -f $Name, $pages, $doc.Sections.Count, $ln, $pn, (($mg | Select-Object -Unique) -join ","), $bp.Range.Font.Name, $bp.Range.Font.Size, $bp.LineSpacing, $bp.LineSpacingRule, $doc.Tables.Count, $doc.InlineShapes.Count, $hl)
$out += ("first paragraph: " + ($doc.Paragraphs(1).Range.Text.Trim() -replace '\s+', ' ').Substring(0, [Math]::Min(60, ($doc.Paragraphs(1).Range.Text.Trim()).Length)))
$k = 0
foreach ($t in $doc.Tables) {
  $k++
  $cap = $t.Range.Paragraphs.First.Previous(1); $note = $t.Range.Paragraphs.Last.Next(1)
  $p0 = $doc.Range($cap.Range.Start, $cap.Range.Start).Information(3); $p1 = $t.Range.Information(3); $p2 = $note.Range.Information(3)
  $hdr = $t.Rows(1).HeadingFormat; $cs = 0; foreach ($r in $t.Rows) { if ($r.AllowBreakAcrossPages -eq 0) { $cs++ } }
  $ps = $t.Range.Paragraphs(1)
  $out += ("table {0}: caption '{1}' on page {2}; table ends on page {3}; note '{4}' ends on page {5}; pages with note={6}; rows={7}; rows that cannot break={8}; header row repeats={9}; table paragraph line spacing={10}pt (rule {11}), font {12} {13}pt, space before/after {14}/{15}" -f $k,
    ($cap.Range.Text.Trim().Substring(0, [Math]::Min(30, $cap.Range.Text.Trim().Length))), $p0, $p1, ($note.Range.Text.Trim().Substring(0, [Math]::Min(30, $note.Range.Text.Trim().Length))), $p2, ($p2 - $p0 + 1), $t.Rows.Count, $cs, $hdr,
    $ps.LineSpacing, $ps.LineSpacingRule, $ps.Range.Font.Name, $ps.Range.Font.Size, $ps.SpaceBefore, $ps.SpaceAfter)
}
$pdf = Join-Path (Resolve-Path "manuscript\_v18_build").Path "$Name.pdf"
$doc.ExportAsFixedFormat([string]$pdf, 17, $false, 0, 0, 1, 1, 0, $true, $true, 1, $true, $true, $false)
$doc.Close(0)
$word.Quit()
$out += ("pdf saved: " + (Test-Path $pdf) + "; docx opened read-only and closed without saving")
$out
[IO.File]::WriteAllLines((Join-Path (Get-Location) "output_safe\U72_docx_word_$Name.txt"), [string[]]$out)
