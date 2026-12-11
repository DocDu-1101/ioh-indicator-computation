# ============================================================
# U38a 第 11 项：词表之外的英式拼写也改为美式（Claude 对 U36 待决定第 3 条的决定）。由 R/U38_supplement.R、R/U38_consistency.R 读入（source），不单独运行
#   在 R/U36_spelling.R 的词表（anaesthesia 等）之后加：anaemia → anemia、oesophag- → esophag-、haemoglobin → hemoglobin、tumour → tumor、grey → gray、colour → color、
#   generalised → generalized、gynaecological → gynecological、licence → license（「licence」只作普通名词；不是许可证的名称）
#   不改的范围与 U36 相同（代码块、反引号、图片行、引号中的原文、doi 著录、网址、标明 retained verbatim 的历史记录、登记方案附录的逐字转载），
#   另加：STROBE 与 RECORD 条目原文（补充材料 S1 表中的题目一栏，如 Generalisability；不在本词表中，本来就不改）
# ============================================================
source("R/U36_spelling.R")
US_RULES <- c(US_RULES, list(
  anemia         = c("\\b([Aa])naemi(a|as|c)\\b", "\\1nemi\\2"),
  `esophag-`     = c("\\b([Oo])esophag([a-z]*)\\b", "\\1sophag\\2"),
  hemoglobin     = c("\\b([Hh])aemoglobin\\b", "\\1emoglobin"),
  tumor          = c("\\b([Tt])umour(s?)\\b", "\\1umor\\2"),
  gray           = c("\\b([Gg])rey\\b", "\\1ray"),
  color          = c("\\b([Cc])olour(s|ed|ing)?\\b", "\\1olor\\2"),
  generalized    = c("\\b([Gg])eneralised\\b", "\\1eneralized"),
  gynecological  = c("\\b([Gg])ynaecolog(ical|y)\\b", "\\1ynecolog\\2"),
  license        = c("\\b([Ll])icence(s?)\\b", "\\1icense\\2")))
# 「Oesophag」改为「Esophag」时首字母大小写：O → E、o → e
US_RULES$`esophag-` <- c("\\b(O|o)esophag([a-z]*)\\b", "ESOPHAG_\\1\\2")
us_fix_case <- function(x) { x <- gsub("ESOPHAG_O", "Esophag", x, fixed = TRUE); gsub("ESOPHAG_o", "esophag", x, fixed = TRUE) }
us_apply2 <- function(x, extra_heads = character()) { r <- us_apply(x, extra_heads); r$x <- us_fix_case(r$x); r }
