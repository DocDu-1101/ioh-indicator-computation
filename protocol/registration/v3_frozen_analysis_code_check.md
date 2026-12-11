# 冻结代码包的内容检查（U28b，2026-10-22）

- 文件：`protocol/registration/v3_frozen_analysis_code.zip`（登记时上传 OSF）
- SHA-256：`c2e036a6d0f44c15abb6c976530e84c6b5da1f25faea5dae878edecfe63918c8`
- 生成：`git -c core.autocrlf=false archive --format=zip -o protocol/registration/v3_frozen_analysis_code.zip v3-prereal-freeze-r2 -- <附录 E 所列的 39 个文件>`
  - 关闭 autocrlf：本机 git 设置 core.autocrlf=true，`git archive` 会把文本文件转为 CRLF；关闭后 zip 中的文件与冻结提交中的内容逐字节相同。
- 与附录 E 的核对：zip 解压后共 39 个文件，与附录 E 的文件表一一对应；每个文件的 SHA-256 与附录 E 所列相同（不同 0 个）。

## 内容检查（对解压后的 39 个文件逐一扫描）

| 检查 | 方法 | 结果 |
|---|---|---|
| 文件类型 | 按扩展名计数 | 36 个 .R、2 个 .md、1 个 .sh；没有任何数据文件 |
| 逐行数据 | 找 ≥5 个数值字段、以逗号或制表符分隔的行；找把文本当数据读入的写法（`fread(text=`、`read.table(text=`、`textConnection`）；找最长的数值常量向量 | 数据样式的行 0 行；读入文本数据的写法 0 处；最长的数值常量向量 17 个数（代码常量） |
| MRN、LOG_ID 等标识符的取值 | 找 MRN、LOG_ID、PAT_ID 与字面值比较的写法 | 6 行，都在 `tests/test_U28_m.R`，是合成测试数据的编号（"1"、"2"、"z"、"w"、"d"、"e"） |
| | 找 ≥7 位的连续数字（排除 32/64 位十六进制哈希） | 只有随机种子（20261012、20261022、20261099、20261101、20261401、20261403、20261404、27000000）和方案参考文献的 DOI 片段（3698197、0000000000007505、0000000000005287） |
| | 找 ≥8 位、字母与数字混合的带引号字符串 | 只有 4 个文件的 MD5 校验值（方案、附录 C 的新旧版本） |
| 密钥 | 不区分大小写地找 api key、secret、password、token、bearer、私钥头、常见云密钥前缀 | 0 处；只有结局口令 `YES_AFTER_OSF`、`YES_AFTER_OSF_V2`、`YES_AFTER_OSF_V3` |
| 真实时间 | 找带时刻的日期时间常量，以及全部日期常量 | 只有注释中的工作日期（2026-10-10 至 2026-10-22，含两处工作时刻），以及计算时间差用的固定起点 `2000-01-01`；没有病人的时间 |
| 本机路径 | 找 `C:/`、`/c/`、`Users`、用户名 | 只有数据与工具的安装目录（`config.R` 的 `C:/mover`、`C:/vitaldb`；Rscript、pandoc、Chrome 的安装路径）；没有用户名 |

结论：没有逐行数据，没有标识符的具体取值，没有口令以外的密钥。
