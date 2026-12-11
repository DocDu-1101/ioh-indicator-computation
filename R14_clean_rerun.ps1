# ============================================================
# 投稿前审查 阶段 14：干净重跑（两次）与逐项比对
# 用法（项目根目录，PowerShell）：.\R14_clean_rerun.ps1 -Run A   然后   .\R14_clean_rerun.ps1 -Run B
# 每次运行前：保留 derived_local/flow_bp_parts/（血压原始行抽取，耗时最长），删除其余全部中间结果与数值输出，
# 然后按顺序运行全部分析脚本（不含 06 作图、08 Word）。MAKE_FIGURES 不设置，因此不生成任何图。
# 模型登记：MODEL_LOG = output_safe/R14_model_registry.csv（供 99_verify.R 检查）
# 运行结束后把全部数值输出复制到 output_safe/R14_run_<A|B>/，供比对
# ============================================================
param([Parameter(Mandatory = $true)][ValidateSet("A", "B")][string]$Run)
$ErrorActionPreference = "Stop"
Set-Location C:\mover\mover_gi_project
$rs = "C:\Program Files\R\R-4.6.1\bin\Rscript.exe"
$sum = "output_safe\_R14_run_$Run.txt"

# ---------- 清理 ----------
if (Get-Process Rscript -ErrorAction SilentlyContinue) { throw "有其他 Rscript 正在运行" }
Get-ChildItem derived_local -Force | Where-Object { $_.Name -ne "flow_bp_parts" } | Remove-Item -Recurse -Force
Get-ChildItem output_safe -File | Where-Object { $_.Extension -in ".txt", ".csv" -and $_.Name -notlike "_R14_*" } | Remove-Item -Force
Get-ChildItem output_safe\tables -File -ErrorAction SilentlyContinue | Remove-Item -Force
Remove-Item "output_safe\R14_run_$Run" -Recurse -Force -ErrorAction SilentlyContinue
foreach ($f in "Table1.md", "TableS_selection.md", "flow_counts.md") { Remove-Item "manuscript\$f" -Force -ErrorAction SilentlyContinue }
"run $Run start $(Get-Date -Format 'yyyy-MM-dd HH:mm:ss')；保留：derived_local/flow_bp_parts（$((Get-ChildItem derived_local\flow_bp_parts).Count) 个文件）" | Out-File $sum -Encoding utf8
$env:MODEL_LOG = (Join-Path (Get-Location) "output_safe\R14_model_registry.csv")
Remove-Item $env:MODEL_LOG -ErrorAction SilentlyContinue
Remove-Item Env:\MAKE_FIGURES -ErrorAction SilentlyContinue

$steps = @("02_feasibility.R", "03_intraop_bp_exposure.R", "04_outcomes_covariates.R", "04a_data_audit.R", "05e_blood_scan.R",
           "05_main_analysis.R real", "05_main_analysis.R real spec", "05b_posthoc.R", "05c_posthoc2.R", "05d_posthoc3.R", "07_manuscript_tables.R",
           "R2_date_audit.R", "R3_spline_check.R", "R4_cohort_audit.R", "R5_exposure_audit.R", "R5b_exposure_posthoc.R", "R6_confounding.R",
           "R7_missingness_audit.R", "R7b_missingness_posthoc.R", "R8_outcomes.R", "R9_spec_curve.R nnull=2000", "R9_spec_curve.R spot", "R10_other.R",
           "R_compare_versions.R R14", "tests/test_exposure_engine.R")
$ErrorActionPreference = "Continue"
foreach ($s in $steps) {
  $name = ((($s -split ' ')[0]) -replace '[\\/]', '_') -replace '\.R$', ''
  $log = "output_safe\_R14_${Run}_$name.log"
  $code = 1
  for ($try = 1; $try -le 8; $try++) {
    $t0 = Get-Date
    if ($s -like "tests/*") { cmd /c """$rs"" -e ""source('config.R'); source('$s')"" > $log 2> $log.err" } else { cmd /c """$rs"" $s > $log 2> $log.err" }
    $code = $LASTEXITCODE
    $min = [math]::Round(((Get-Date) - $t0).TotalMinutes, 1)
    "STEP $s try$try exit=$code min=$min" | Out-File $sum -Append -Encoding utf8
    if ($code -eq 0) { break }
    # 本机 R 4.6.1 的瞬时错误（locked binding、stats.dll 浮点异常 0xc000008f 等）有时不在 stderr 留下可识别的信息，所以任何失败都重试（最多 8 次）
  }
  if ($code -ne 0) { "ABORT at $s" | Out-File $sum -Append -Encoding utf8; break }
}
$st = cmd /c """$rs"" -e ""s <- renv::status(); cat(if (isTRUE(s[['synchronized']])) 'RENV_OK' else 'RENV_CHANGED')"" 2>nul"
"renv=$st" | Out-File $sum -Append -Encoding utf8

# ---------- 保存本次全部数值输出（汇总文件；derived_local 只存 MD5，不复制数据） ----------
$dst = "output_safe\R14_run_$Run"; New-Item -ItemType Directory -Force $dst, "$dst\tables", "$dst\manuscript" | Out-Null
Get-ChildItem output_safe -File | Where-Object { $_.Extension -in ".txt", ".csv" -and $_.Name -notlike "_*" } | Copy-Item -Destination $dst
Get-ChildItem output_safe\tables -File | Copy-Item -Destination "$dst\tables"
foreach ($f in "Table1.md", "TableS_selection.md", "flow_counts.md") { if (Test-Path "manuscript\$f") { Copy-Item "manuscript\$f" "$dst\manuscript" } }
Get-ChildItem derived_local -Recurse -File | Where-Object { $_.FullName -notmatch "flow_bp_parts" } |
  ForEach-Object { "{0}`t{1}" -f $_.FullName.Substring((Get-Location).Path.Length + 1), (Get-FileHash $_.FullName -Algorithm MD5).Hash } | Out-File "$dst\derived_local_md5.tsv" -Encoding utf8
"run $Run end $(Get-Date -Format 'yyyy-MM-dd HH:mm:ss')" | Out-File $sum -Append -Encoding utf8
