# 外部文件来源记录

| 文件 | 地址 | 最终地址（跟随跳转后） | 下载时间 | 字节数 | SHA-256 |
|---|---|---|---|---|---|
| `MPOG_SDF_MeasureAppendix2020.pdf` | https://mpog.org/files/downloads_research/SDF_MeasureAppendix2020.pdf | https://mpog.org/files/downloads_research/SDF_MeasureAppendix2020.pdf（没有跳转；HTTP 200，Content-Type application/pdf） | 2026-10-24 23:33:11 +0800 | 2,592,671 | `6f1c6243d7eb7c84e8a26e73378d03d22720076699b592e8c3b3d023336c1b61` |

## 下载方式与授权

- 下载工具：`curl.exe`，没有登录，没有 cookie。
- 授权：作者同意下载这一份（U33 指令与转发消息：「同意下载 SDF_MeasureAppendix2020.pdf」），只下了这一份。

## 文件内容

- 封面：Standardized Data File - Appendix 2, Measure Specifications, Version 2020, Updated 10/5/2021。
- BP-03 一节：在 PDF 第 15–18 页（文内页码 13–16），页脚为「Date Published: 09/2019; Date Reviewed: 09/2019; Last Updated: 09/20/2021」。

## 处理方式

外部文件按不可信处理。只用 pdftotext（`-layout` 与普通两种模式）提取文字，没有打开或运行其中的任何内容。

## 摘录核对

U33 指令第 0 节的摘录，在原文中逐字存在：

1. 「Baseline MAP < 65 mmHG (Highest MAP documented under MPOG concepts 71120, 70211, 70212)」：**逐字存在**。
2. 「if systolic and diastolic blood pressures are present, the values must be at least 5 mmHg apart; otherwise the values will be excluded. MAP values less than 10 are excluded.」：**逐字存在**。原文跨两行，按空白合并后比较。
3. 其他排除条目，即年龄 <18、ASA 5 和 6、CPT 01996、01958、01999、心脏手术、心脏、肝、肺移植、分娩镇痛硬膜外：**都存在**。
   - 原文另有两条，摘录没有列出：
     - 器官获取（CPT 01990）；
     - 「Measure End Time」早于「Measure Start Time」、标为 invalid 的病例。
   - 心脏手术在原文中按 CPT 逐条列出：00561、00562、00563、00566、00567。

逐条清单见 `BP-03_2020_public_rules.md`。

## 许可原文记录（U25f 第 0 项）

| 文件 | 内容 | 来源 | 读取日期 | 字节数 | MD5 |
|---|---|---|---|---|---|
| `licence_texts_20261024.txt` | MOVER 下载页（download.html）的协议原文；VitalDB 数据集页的 Data Use Agreement 原文 | MOVER 网站下载页；VitalDB 网站数据集页 | 2026-10-24 | 6,983 | `07cf78a54cab2145cba454bebdaa6872` |

- 这两段原文**由 Claude Science 读取，Claude 转存**放入本文件夹。Claude Code 没有访问这两个网页，只记录文件本身。
- 文件为纯英文，分两段：每段一个标题行与一个正文行，两段之间空一行。
