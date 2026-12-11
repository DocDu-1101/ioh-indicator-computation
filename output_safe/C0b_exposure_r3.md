# C0b r3：登记前的人群与协变量定稿（不含结局）

生成时间：2026-10-21 17:25　　脚本：`R/UC0b3_exposure.R`（人群与定义：`R/UC0b3_lib.R`；血压行沿用 r1、r2 的提取）。r1、r2 的脚本与输出不改，本文件为 r3。

- 规则同 C0b：只算暴露和协变量，不读、不算、不连接任何结局；没有读取 DISCH_DISP、LOS、HOSP_DISCH_TIME。计数 1–10 显示为 <11，0 直接写 0。
- 相对 r2 的改动（作者授权 Claude 决定，2026-10-21 17:40）：
  1. 前列腺切除：名称含 PROSTATECTOMY，且不含 TRANSURETHRAL、SIMPLE；名称含 SUPRAPUBIC 而不含 RADICAL 的也排除（次全／单纯切除）。
  2. 「任何恶性肿瘤」的排除词加 hypertens、increased cancer syndrome。
  3. 术式固定为 8 组：结直肠、上消化道、肝胆胰、膀胱切除、肾或肾输尿管切除、前列腺切除、子宫切除、廓清/减灭/HIPEC。不再按台数合并。
  4. 34 名重叠病人留在确认人群中；确认方案中事先写明排除 N4／N5 人群中出现过的病人、重做 CH1–CH3b 的敏感性分析。
- 新增三列（只在 derived_local/C0b3_confirm_exposure.parquet）：g8、neo_any3、in_n4（另有 n4_half、in_n5）。N4 的对照表只在本机读取，不进任何 git。

## 1. 核对：同一段代码在 R0 上重算

R0 队列 730 台的累计 MAP<65 分钟逐台最大差 **0**；R0 候选 823 台的血压合格标记逐台相同，数据源逐台相同。发作列表：各发作之和与累计分钟逐台最大差 0.0e+00。

## 2. 人群流程（r3）

| 步骤 | 手术数 | 患者数 |
| --- | --- | --- |
| 腹盆腔大手术（胃肠：R0 的名称规则；泌尿、妇科、其他：C0b 的名称规则；前列腺切除用 r3 规则） | 3,940 | 3,774 |
| 排除 R0 队列的病人（按 MRN） | 3,158 | 3,044 |
| 排除减重手术 | 3,158 | 3,044 |
| 排除移植手术（TRANSPLANT…、PROCUREMENT） | 3,074 | 2,964 |
| 排除活体供体手术（DONOR） | 3,074 | 2,964 |
| 排除门诊手术（Hospital Outpatient Surgery） | 2,011 | 1,924 |
| 年龄 ≥18 岁 | 2,010 | 1,923 |
| 术中血压数据合格（读数 ≥10 且覆盖 ≥50% 手术时长；03） | 1,776 | 1,732 |
| 无透析／终末期肾病诊断（04） | 1,733 | 1,690 |
| 每名患者保留首次符合条件的手术（扩大确认人群 r3） | 1,690 | 1,690 |

## 3. 与 r2 对照

| 项目 | 结果 |
| --- | --- |
| r2 人群（台） | 1,691 |
| r3 人群（台） | 1,690 |
| r2 中有、r3 中没有的病人 | <11 |
| r3 中有、r2 中没有的病人 | 0 |
| 两者都有的病人 | 1,690 |
| 其中首台改变（不同 LOG_ID） | 0 |
| 两者都有且首台相同者累计 MAP<65 分钟逐台最大差 | 0.0e+00 |
| r2 候选中、r3 候选中没有的手术（候选阶段） | <11 |

**r2 中有、r3 中没有的病人的手术名称**

| 手术名称 | 台数 |
| --- | --- |
| PROSTATECTOMY, SUPRAPUBIC OR RETROPUBIC APPROACH | <11 |

**r2 候选中、r3 候选中没有的手术名称（候选阶段，经排除前）**

| 手术名称 | 台数 |
| --- | --- |
| PROSTATECTOMY, SUPRAPUBIC OR RETROPUBIC APPROACH | <11 |

- 更正 r2 报告：`C0b_exposure_r2.md` 第 3 节「r1 病人在 r2 中不在」显示为 <11，实际为 0（r1 的 1,657 名病人全部在 r2 中）。r2 文件按规则不改，在此更正。

## 4. 术式 8 组的台数

| 组 | 台数 |
| --- | --- |
| 结直肠 | 413 |
| 上消化道 | 45 |
| 肝胆胰 | 119 |
| 膀胱切除 | 57 |
| 肾或肾输尿管切除 | 341 |
| 前列腺切除 | 79 |
| 子宫切除 | 413 |
| 廓清/减灭/HIPEC | 223 |

## 5. 「任何恶性肿瘤」

| 项目 | 结果 |
| --- | --- |
| 任何恶性肿瘤：r2 定义 | 831 (49.2%) |
| 任何恶性肿瘤：r3 定义（排除词加 hypertens、increased cancer syndrome） | 830 (49.1%) |
| r2 定义为是、r3 定义为否的台数 | <11 |
| r2 定义为否、r3 定义为是的台数 | 0 |

## 6. 在 N4／N5 人群中出现过的病人（结局只在时段汇总中用过，从未与低血压暴露连接）

| 项目 | 台数 |
| --- | --- |
| 在 N4 人群中出现过的病人（= 台数，每人一台） | 33 |
| 　在 N4 探索半数 | 15 |
| 　在 N4 封存半数 | 18 |
| 　　其中在 N5 人群中（封存半数 D 级择期、有时段） | 18 |
| 不在 N4 人群中 | 1,657 |

## 7. 暴露分布：C0b r3、r2、C0 与 R0 并列

| 项目 | C0b r3（n = 1,690） | C0b r2（n = 1,691） | C0（n = 590） | R0（n = 730） |
| --- | --- | --- | --- | --- |
| 累计 MAP<65 分钟：中位数 (IQR); P90 | 7.0 (0.0–21.0); P90 42.1 | 7.0 (0.0–21.0); P90 43.0 | 7.0 (0.0–19.0); P90 38.1 | 9.0 (2.0–26.8); P90 63.1 |
| MAP<65 > 0 分钟 | 1,263 (74.7%) | 1,264 (74.7%) | 425 (72.0%) | 581 (79.6%) |
| > 15 分钟 | 516 (30.5%) | 517 (30.6%) | 173 (29.3%) | 271 (37.1%) |
| > 30 分钟 | 264 (15.6%) | 265 (15.7%) | 78 (13.2%) | 167 (22.9%) |
| > 60 分钟 | 88 (5.2%) | 88 (5.2%) | 29 (4.9%) | 78 (10.7%) |
| MAP<55 分钟 | 0.0 (0.0–2.0); P90 7.0 | 0.0 (0.0–2.0); P90 7.0 | 0.0 (0.0–2.0); P90 7.0 | 0.0 (0.0–4.0); P90 12.0 |
| TWA65（mmHg） | 0.11 (0.00–0.35); P90 0.82 | 0.11 (0.00–0.35); P90 0.82 | 0.10 (0.00–0.36); P90 0.75 | 0.12 (0.02–0.43); P90 1.00 |
| AUC65（mmHg·min） | 29 (0–105); P90 267 | 29 (0–105); P90 269 | 28 (0–102); P90 218 | 42 (6–162); P90 440 |
| 监测分钟数 | 277 (209–386); P90 519 | 277 (209–386); P90 519 | 270 (203–384); P90 506 | 326 (232–463); P90 650 |
| 手术时长（分钟） | 289 (222–405); P90 544 | 289 (222–404); P90 544 | 282 (218–399); P90 522 | 342 (247–495); P90 671 |
| 有动脉监测 | 534 (31.6%) | 534 (31.6%) | 152 (25.8%) | 320 (43.8%) |

- R0 有动脉监测台数的说明：本表与 r2 报告的「有动脉监测」用 03 的数据源规则（时间窗内有创读数 ≥10 条才以有创为数据源），为 320 台；`M_prep_coverage.md` 的「时间窗内有任何有创 MAP」只要 ≥1 条，为 321 台；两者之差（时间窗内有创读数 1–9 条的手术）为 <11 台。

## 8. 协变量缺失（r3）

| 变量 | 缺失 |
| --- | --- |
| 年龄 | 0 |
| 性别 | 0 |
| ASA 三类（ASA 6 设为缺失） | 0 |
| 术式（8 组） | 0 |
| 入路 | 0 |
| log 手术时长 | 0 |
| 高血压 | 0 |
| 糖尿病 | 0 |
| 慢性肾病 | 0 |
| 贫血（诊断） | 0 |
| 任何恶性肿瘤诊断（r3） | 0 |
| 择期与否 | 0 |
| 是否在 N4／N5 人群中出现过 | 0 |

合并症按 04 的写法「无记录 = 无」，因此不会缺失。

## 9. 手术名称（供审核；共 63 个名称）

| 八组 | 手术名称 | 台数 |
| --- | --- | --- |
| 结直肠 | COLECTOMY, SIGMOID, LAPAROSCOPY-ASSISTED | 107 |
| 结直肠 | ILEOCOLECTOMY, LAPAROSCOPIC ASSISTED | 45 |
| 结直肠 | PROCTOCOLECTOMY, TOTAL, LAPAROSCOPIC, ROBOT-ASSISTED | 39 |
| 结直肠 | COLECTOMY, PARTIAL, LAPAROSCOPIC, WITH END COLOSTOMY CREATION | 36 |
| 结直肠 | COLECTOMY, RIGHT, PARTIAL, LAPAROSCOPIC, WITH TERMINAL ILEUM REMOVAL AND ILEOCOLOSTOMY | 27 |
| 结直肠 | COLECTOMY, TOTAL, ABDOMINAL, WITH ILEOSTOMY OR ILEOPROCTOSTOMY CREATION, WITHOUT PROCTECTOMY | 23 |
| 结直肠 | COLECTOMY, LEFT, LAPAROSCOPY-ASSISTED | 21 |
| 结直肠 | COLECTOMY | 21 |
| 结直肠 | HEMICOLECTOMY, RIGHT, LAPAROSCOPIC | 16 |
| 结直肠 | RESECTION, RECTUM, LOW ANTERIOR, ROBOT-ASSISTED | 16 |
| 结直肠 | COLECTOMY, ABDOMINAL, TOTAL, WITH ILEOSTOMY OR ILEOPROCTOSTOMY | 16 |
| 结直肠 | RESECTION, RECTUM, LOW ANTERIOR, LAPAROSCOPIC | <11 |
| 结直肠 | COLECTOMY, RIGHT, LAPAROSCOPIC | <11 |
| 结直肠 | PROCTOCOLECTOMY, TOTAL, LAPAROSCOPY-ASSISTED | <11 |
| 结直肠 | COLECTOMY, SUBTOTAL, LAPAROSCOPIC-ASSISTED | <11 |
| 结直肠 | PROCTOCOLECTOMY | <11 |
| 结直肠 | HEMICOLECTOMY, LEFT | <11 |
| 结直肠 | RESECTION, ABDOMINOPERINEAL, ROBOT-ASSISTED | <11 |
| 结直肠 | RESECTION, RECTUM, LOW ANTERIOR | <11 |
| 结直肠 | HEMICOLECTOMY, RIGHT | <11 |
| 上消化道 | GASTRECTOMY, PARTIAL, LAPAROSCOPIC | 28 |
| 上消化道 | GASTRECTOMY, SUBTOTAL, LAPAROSCOPIC | <11 |
| 上消化道 | GASTRECTOMY, LAPAROSCOPIC | <11 |
| 上消化道 | ESOPHAGECTOMY, PARTIAL, LAPAROSCOPIC | <11 |
| 上消化道 | GASTRECTOMY, TOTAL | <11 |
| 上消化道 | ESOPHAGECTOMY | <11 |
| 肝胆胰 | PANCREATECTOMY, DISTAL, SUBTOTAL, WITH SPLENECTOMY | 39 |
| 肝胆胰 | WHIPPLE PROCEDURE, LAPAROSCOPIC | 33 |
| 肝胆胰 | WHIPPLE PROCEDURE | 19 |
| 肝胆胰 | LAPAROSCOPY, DIAGNOSTIC, WITH EXPLORATORY LAPAROTOMY AND LIVER RESECTION | 14 |
| 肝胆胰 | LAPAROSCOPY, EXPLORATORY, WITH LIVER RESECTION | <11 |
| 肝胆胰 | PANCREATECTOMY, LAPAROSCOPIC | <11 |
| 肝胆胰 | PANCREATECTOMY, OPEN | <11 |
| 膀胱切除 | CYSTECTOMY | 37 |
| 膀胱切除 | CYSTECTOMY, TOTAL, WITH ILEAL CONDUIT CONSTRUCTION | 13 |
| 膀胱切除 | CYSTECTOMY, LAPAROSCOPIC | <11 |
| 肾或肾输尿管切除 | NEPHRECTOMY, RADICAL, LAPAROSCOPIC | 71 |
| 肾或肾输尿管切除 | NEPHRECTOMY, PARTIAL, ROBOT-ASSISTED, LAPAROSCOPIC | 61 |
| 肾或肾输尿管切除 | NEPHRECTOMY, LAPAROSCOPIC | 52 |
| 肾或肾输尿管切除 | NEPHRECTOMY, RADICAL | 37 |
| 肾或肾输尿管切除 | NEPHROURETERECTOMY, LAPAROSCOPIC | 31 |
| 肾或肾输尿管切除 | NEPHRECTOMY, PARTIAL, LAPAROSCOPIC | 30 |
| 肾或肾输尿管切除 | NEPHRECTOMY | 26 |
| 肾或肾输尿管切除 | NEPHRECTOMY, PARTIAL, OPEN | 15 |
| 肾或肾输尿管切除 | NEPHROURETERECTOMY, LAPAROSCOPIC, ROBOT-ASSISTED | <11 |
| 肾或肾输尿管切除 | DA VINCI XI- NEPHRECTOMY, RADICAL, ROBOT-ASSISTED | <11 |
| 肾或肾输尿管切除 | NEPHRECTOMY, LAPAROSCOPIC, WITH TOTAL URETERECTOMY | <11 |
| 肾或肾输尿管切除 | NEPHRECTOMY, LAPAROSCOPIC, WITH RETROPERITONEAL LYMPHADENECTOMY | <11 |
| 前列腺切除 | DA VINCI XI- PROSTATECTOMY, RADICAL, ROBOT-ASSISTED | 36 |
| 前列腺切除 | PROSTATECTOMY, ROBOT-ASSISTED | 33 |
| 前列腺切除 | DA VINCI SI- PROSTATECTOMY, RADICAL, ROBOT-ASSISTED | <11 |
| 前列腺切除 | PROSTATECTOMY, RADICAL | <11 |
| 子宫切除 | HYSTERECTOMY, TOTAL, ABDOMINAL, ROBOT-ASSISTED, LAPAROSCOPIC, WITH BSO | 148 |
| 子宫切除 | HYSTERECTOMY, TOTAL, ABDOMINAL | 130 |
| 子宫切除 | HYSTERECTOMY, TOTAL ABDOMINAL, WITH BILATERAL SALPINGO-OOPHORECTOMY, WITH LYMPHADENECTOMY | 77 |
| 子宫切除 | HYSTERECTOMY, TOTAL, ABDOMINAL, WITH BILATERAL SALPINGO-OOPHORECTOMY | 22 |
| 子宫切除 | HYSTERECTOMY, RADICAL, WITH LYMPHADENECTOMY | 15 |
| 子宫切除 | HYSTERECTOMY, ABDOMINAL, LAPAROSCOPIC | 12 |
| 子宫切除 | HYSTERECTOMY, TOTAL, ABDOMINAL, RADICAL | <11 |
| 子宫切除 | HYSTERECTOMY, TOTAL, ABDOMINAL, WITH BILATERAL SALPINGO-OOPHORECTOMY, WITH OMENTECTOMY AND LYMPHADENECTOMY | <11 |
| 廓清/减灭/HIPEC | HYSTERECTOMY, TOTAL, ABDOMINAL, WITH BSO AND NEOPLASM DEBULKING | 161 |
| 廓清/减灭/HIPEC | HIPEC - CHEMOTHERAPY, INTRAPERITONEAL, HYPERTHERMIC | 43 |
| 廓清/减灭/HIPEC | EXENTERATION, PELVIS | 19 |
