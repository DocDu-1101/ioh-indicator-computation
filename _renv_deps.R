# 只供 renv 识别依赖，不需要运行。
# 这些包在分析脚本里通过 requireNamespace() 或字符串调用（如 WeightIt 的 method = "gbm"），
# renv 的代码扫描识别不到，所以在这里显式列出，保证 renv.lock 完整。
if (FALSE) {
  library(gbm)
}
