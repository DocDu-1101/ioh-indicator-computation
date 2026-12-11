# ============================================================
# 方案 v2 第 2 稿 §3.2：模拟结局中的协变量效应 γ（事先确定，不由任何结局数据估计）——模块 E 与模块 F 共用的唯一定义处
# 2026-10-12（U11 第 4 项）。数值（OR）：
#   年龄：每 10 岁 OR 1.15
#   ASA 3 对 1–2：OR 1.5；ASA 4–5 对 1–2：OR 2.5（有 ASA 的人群）
#   开放对腔镜或机器人：OR 1.5（只在 P1、P2）。代码中 mis = 1 表示腔镜或机器人、0 表示开放，所以 mis 的系数是 −log(1.5)
#   log 手术时长：每 1 个单位 OR 2.0
#   性别、术式组、专科：没有效应（系数 0）
# γ = 0 只作敏感性分析（P1、P2 的 M1 与 M5）：gamma_for(..., zero = TRUE)
# 单元测试：tests/test_U11_gamma_releff.R
# ============================================================
GAMMA_V2_OR <- c(age_per10y = 1.15, asa3_vs_12 = 1.5, asa45_vs_12 = 2.5, open_vs_mis = 1.5, log_dur_per_unit = 2.0)

# 设计矩阵列名 → 每单位的 log OR。允许的列：age（岁）、asa33、asa34-5、mis、log_dur；术式组（proc*）、性别（sex*）、专科（spec*）为 0。
# 其他任何列名都报错（防止新协变量被悄悄当作 0）；截距列不在这里处理
# extra_zero（U12 增加）：调用者显式声明「§3.2 未列出、在该模拟中取 0」的列名正则（如模块 H、I 代码检查中的合并症 "^dx_"）；默认不允许
gamma_for <- function(colnames_Z, zero = FALSE, extra_zero = NULL) {
  g <- vapply(colnames_Z, function(nm) {
    if (nm == "age") log(GAMMA_V2_OR[["age_per10y"]]) / 10
    else if (nm == "asa33") log(GAMMA_V2_OR[["asa3_vs_12"]])
    else if (nm == "asa34-5") log(GAMMA_V2_OR[["asa45_vs_12"]])
    else if (nm == "mis") -log(GAMMA_V2_OR[["open_vs_mis"]])
    else if (nm == "log_dur") log(GAMMA_V2_OR[["log_dur_per_unit"]])
    else if (grepl("^(proc|sex|spec)", nm) || nm == "female") 0          # female = 性别（U12 增加列名映射，§3.2：性别没有效应）
    else if (!is.null(extra_zero) && grepl(extra_zero, nm)) 0
    else stop("gamma_for：未定义 γ 的协变量列 ", nm)
  }, numeric(1))
  if (zero) g[] <- 0
  g
}
