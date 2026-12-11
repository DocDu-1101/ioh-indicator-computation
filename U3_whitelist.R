# ============================================================
# 升级第 3 批（U3）：VitalDB 疾病与手术白名单（固定文本列表，不依赖正则）
# 标准与 MOVER 一致：消化道原发恶性肿瘤（约相当于 ICD-10 C15–C26）；排除继发/转移、原位、既往史。
# 文本按 clinical_data.csv 原样（去除首尾空格）匹配，大小写不同视为不同文本，分别列出。
# 标签：纳入 / 排除 / 不确定 / 敏感性（只写 tumor、mass、IPMN 等未写明性质的文本：主分析排除，敏感性分析纳入）
# 「不确定」的诊断（GIST、神经内分泌肿瘤等）：主分析排除，敏感性分析纳入。
# 未在下表中列出的 dx 一律为「排除：非肿瘤性或良性疾病」；U3_vitaldb_cohort.R 会检查没有任何疑似肿瘤的文本落入这一默认类别。
# 决定日期：2026-10-11（看任何关联之前），由用户复核 output_safe/U3_whitelist.md 后定稿。
# 第二轮（2026-10-11，用户复核后，看任何关联之前）：
#   - 5 条笼统或部位不明的 dx 由「不确定」改为「敏感性」
#   - 新增胸外科食管癌的 dx 与食管切除术
#   - 术式按 opname 映射到与 MOVER 相同的五组（OP_WL$group）：结直肠、胃、胰腺、肝胆、食管；
#     胆囊癌根治与胆管节段切除归入肝胆组并纳入；胃楔形切除、小肠切除改为「敏感性」（主分析排除）
# ============================================================
wl <- function(label, reason, ...) data.table(text = c(...), label = label, reason = reason)

DX_WL <- rbind(
  # ---------- 纳入：消化道原发恶性肿瘤 ----------
  wl("纳入", "胃原发恶性肿瘤",
     "Early gastric cancer", "Advanced gastric cancer", "Unspecified gastric cancer", "Stomach cancer unspecified",
     "Early gastric cancer, adenocarcinoma", "Stomach cancer early", "Early gastric cancer (C1690)", "Stomach cancer advanced",
     "early gastric cancer", "Advanced gastric cancer, adenocarcinoma", "Advanced gastric cancer, signet ring cell carcinoma",
     "advanced gastric cancer"),
  wl("纳入", "残胃原发癌（胃原发，非复发转移）", "Remnant stomach cancer unspecified", "Remnant stomach cancer early"),
  wl("纳入", "结直肠原发恶性肿瘤",
     "Rectal cancer", "Colon cancer, sigmoid", "Colon cancer", "Colon cancer, ascending", "Colon cancer, rectosigmoid",
     "Colon cancer, hepatic flexure", "Colorectal cancer", "Colon cancer, transverse", "Cecal cancer", "Colon cancer, descending",
     "Adenocarcinoma of colon", "Colon cancer, splenic flexure", "rectal cancer", "Adenocarcinoma of rectum", "colon cancer",
     "Malignant neoplasm of anorectal junction", "Malignant neoplasm of colon, descending", "Malignant neoplasm of colorectum",
     "Malignant neoplasm of ileocecal valve", "Malignant neoplasm of rectosigmoid junction", "Mucinous adenocarcinoma of colon"),
  wl("纳入", "阑尾原发恶性肿瘤（ICD-10 C18.1，属结肠）", "Appendiceal cancer", "Malignant neoplasm of appendix"),
  wl("纳入", "食管原发恶性肿瘤（C15；第二轮新增，来自胸外科）", "Esophageal cancer"),
  wl("纳入", "肛门原发恶性肿瘤（C21）", "Anal cancer"),
  wl("纳入", "小肠（十二指肠、空肠）原发恶性肿瘤（C17）", "Duodenal cancer", "Jejunal cancer", "Squamous cell carcinoma of small intestine"),
  wl("纳入", "肝细胞癌（C22.0）", "Hepatocellular carcinoma", "hepatocellular carcinoma"),
  wl("纳入", "肝原发恶性肿瘤（C22.9，未写明组织类型；按原发处理）", "Malignant neoplasm of liver"),
  wl("纳入", "胆管癌（肝内 C22.1 / 肝外 C24.0；Klatskin 瘤为肝门部胆管癌）",
     "Cholangiocarcinoma, intrahepatic", "Cholangiocarcinoma, extrahepatic", "Klatskin tumor",
     "Common bile duct cancer", "Common bile duct cancer, distal", "Common bile duct cancer, middle"),
  wl("纳入", "胆道原发恶性肿瘤（胆管囊腺癌）", "biliary cystadenocarcinoma"),
  wl("纳入", "胆囊原发恶性肿瘤（C23）", "Gallbladder cancer", "Adenocarcinoma of gallbladder"),
  wl("纳入", "壶腹原发恶性肿瘤（C24.1）", "Ampulla of vater cancer", "Malignant neoplasm of ampulla of vater", "Adenocarcinoma of ampulla of vater"),
  wl("纳入", "胰腺原发恶性肿瘤（C25）",
     "Pancreatic cancer", "Malignant neoplasm of pancreas", "Malignant neoplasm of pancreas head", "Pancreatic ductal carcinoma",
     "Pancreatic tail cancer", "Malignant neoplasm of pancreas tail", "Pancreatic head cancer"),
  wl("纳入", "胰腺/胆管 IPMN 或 MCN，写明浸润性或恶性（即已癌变，C25/C24）",
     "Intraductal papillary mucinous neoplasm of pancreas, invasive", "Intraductal papillary mucinous neoplasm of pancreas, malignant",
     "Intraductal papillary mucinous neoplasm of bile duct, malignant", "Mucinous cystic neoplasm of pancreas, malignant"),
  wl("纳入", "胰腺实性假乳头状肿瘤，写明恶性（ICD-O 行为码 /3，C25）", "Solid pseudopapillary tumor of pancreas, malignant"),
  # ---------- 不确定：GIST、神经内分泌肿瘤及部位或性质不明的恶性诊断（主分析排除，敏感性纳入） ----------
  wl("不确定", "胃肠间质瘤（GIST）：按预设规则列为不确定",
     "Gastrointestinal stromal tumor", "Gastrointestinal stromal tumor of stomach", "Gastrointestinal stromal tumor of small intestine",
     "Gastrointestinal stromal tumor, malignant", "Gastrointestinal stromal tumor of rectum", "Gastrointestinal stromal tumor of duodenum",
     "Gastrointestinal stromal tumor of rectum, malignant", "Gastrointestinal stromal tumor of stomach, malignant unspecified"),
  wl("不确定", "胃黏膜下肿瘤写明恶性（多为 GIST）：按 GIST 处理", "Gastric submucosal tumor, malignant early", "Gastric submucosal tumor, malignant unspecified"),
  wl("不确定", "神经内分泌肿瘤 / 癌、类癌：按预设规则列为不确定",
     "Neuroendocrine tumor of pancreas, G1", "Neuroendocrine tumor of pancreas, G2", "Neuroendocrine tumor of pancreas, G3",
     "Neuroendocrine tumor of duodenum, G1", "Neuroendocrine tumor of rectum, G1", "Neuroendocrine carcinoma of pancreas",
     "Neuroendocrine carcinoma", "Neuroendocrine carcinoma of duodenum", "Carcinoid tumor, unspecified site",
     "Rectal carcinoid tumor, malignant", "Endocrine tumor", "Insulinoma, uncertain behavior", "Multiple endocrine neoplasia type 1"),
  wl("敏感性", "恶性，但原发部位未写明（肝样腺癌可原发于胃或其他器官）；用户 2026-10-11 复核：改为敏感性组", "Hepatoid adenocarcinoma"),
  wl("敏感性", "恶性梗阻，未写明原发病；用户 2026-10-11 复核：改为敏感性组", "Malignant gastric outlet obstruction"),
  wl("敏感性", "腹膜假黏液瘤：多源于阑尾黏液性肿瘤，但性质与原发灶未写明；用户 2026-10-11 复核：改为敏感性组", "Pseudomyxoma peritonei"),
  wl("敏感性", "诊断过于笼统，可能包含胰腺/胆管肿瘤（手术多为胰十二指肠切除）；用户 2026-10-11 复核：改为敏感性组",
     "Pancreatic disease", "Common bile duct disease"),
  # ---------- 敏感性：只写 tumor / mass / 未定性肿瘤（主分析排除，敏感性纳入） ----------
  wl("敏感性", "只写 mass / tumor，未写明性质",
     "Gastric subepithelial mass", "Abdominal mass", "Gastric submucosal tumor, unknown behavior", "Colon submucosal tumor, unknown behavior",
     "Neoplasm of gastrointestine, uncertain behavior", "Neoplasm of appendix, uncertain behavior"),
  wl("敏感性", "只写 mass，未写明性质与部位（可能非消化道）", "Pelvic mass"),
  wl("敏感性", "阑尾黏液囊肿，未写明良恶性（可能为阑尾黏液性肿瘤）", "Appendix mucocele"),
  # ---------- 排除：原位癌、非浸润性 ----------
  wl("排除", "原位癌", "Carcinoma in situ of anus", "Carcinoma in situ of colon", "Carcinoma in situ of rectum"),
  wl("排除", "非浸润性 / 高级别异型增生（相当于原位）",
     "Mucinous cystadenocarcinoma of pancreas, non-invasive", "Intraductal papillary mucinous neoplasm of pancreas, non-invasive",
     "Intraductal papillary mucinous neoplasm of pancreas, high grade dysplasia"),
  # ---------- 排除：转移灶 ----------
  wl("排除", "转移灶（继发）",
     "Metastatic cancer to the liver", "Lymph node metastasis", "Metastasis of unknown origin", "Metastatic cancer to the inguinal area",
     "Metastatic cancer to the pancreas", "Metastatic cancer to the pelvis"),
  wl("排除", "Krukenberg 瘤（卵巢转移癌）", "Krukenberg tumor right", "Krukenberg tumor unspecified side"),
  # ---------- 排除：非消化道原发 ----------
  wl("排除", "非消化道原发恶性肿瘤",
     "Malignant melanoma", "Melanoma", "Renal cell carcinoma left", "Renal cell carcinoma unspecified side", "renal cell carcinoma Left",
     "Bladder cancer", "Invasive bladder cancer", "Cervical cancer, stage 2B", "Cervical cancer unknown stage", "Ovarian cancer",
     "Unclassified epithelial ovarian cancer unspecified side", "Ureter cancer unspecified side",
     "Infiltrating lobular carcinoma of breast unspecified side", "Squamous cell carcinoma of skin, toe", "Extramammary Paget's disease",
     "Liposarcoma", "Osteosarcoma", "Undifferentiated pleomorphic sarcoma of pelvis", "Undifferentiated pleomorphic sarcoma of unspecified site",
     "Malignant neoplasm of retroperitoneum", "Paraganglioma", "Paraganglioma, malignant"),
  wl("排除", "血液系统恶性肿瘤（不属 C15–C26）", "Lymphoma", "Acute myeloid leukemia"),
  wl("排除", "非消化道肿物或未定性肿瘤", "Neoplasm of ovary, uncertain behavior right", "Bony mass", "Thyroid nodule", "Vestibular schwannoma",
     "Benign neoplasm of retroperitoneum"),
  # ---------- 排除：明确良性 ----------
  wl("排除", "明确良性（GIST、类癌写明良性）",
     "Gastrointestinal stromal tumor of stomach, benign", "Gastrointestinal stromal tumor of jejunum, benign",
     "Gastrointestinal stromal tumor of small intestine, benign", "Rectal carcinoid, benign"),
  wl("排除", "明确良性或交界性（胰腺/胆管囊性肿瘤）",
     "Intraductal papillary mucinous neoplasm of pancreas, borderline", "Intraductal papillary mucinous neoplasm of pancreas, benign",
     "Intraductal papillary mucinous neoplasm of pancreas, moderate dysplasia", "Intraductal papillary mucinous neoplasm, benign",
     "Mucinous cystic neoplasm of pancreas, benign", "Mucinous cystic neoplasm of pancreas, borderline",
     "Serous cystic tumor of pancreas, benign", "Pancreatic cyst", "Pancreatic pseudocyst", "Choledochal cyst", "Cystic disease of liver"),
  wl("排除", "明确良性（黏膜下肿瘤、腺瘤、息肉、良性肝肿瘤等）",
     "Gastric submucosal tumor, benign", "Colon submucosal tumor, benign", "Duodenal submucosal tumor, benign", "Islet cell adenoma",
     "Ampulla of vater adenoma", "Hepatocellular adenoma", "Focal nodular hyperplasia of liver", "Benign neoplasm of appendix",
     "Tubular adenoma, colon", "Tubular adenoma, duodenum", "Tubular adenoma, stomach", "Tubulovillous adenoma, colon",
     "Tubulovillous adenoma, rectum", "Villous adenoma, colon", "Colonic adenoma", "Colorectal adenomatous polyp", "Gastric adenomatous polyp",
     "Familial adenomatous polyposis", "Colonic polyp", "Colorectal polyp", "Rectal polyp", "Anal polyp", "Appendix polyp", "Duodenal polyp",
     "Gallbladder polyp", "Gallbladder cholesterol polyp", "Gallbladder adenomyoma", "Adenomyomatosis of gallbladder",
     "Squamous cell papilloma", "Condyloma acuminata"),
  wl("排除", "明确良性（食管；第二轮新增，来自胸外科）", "Esophageal submucosal tumor, benign", "Esophageal leiomyoma")
)
DX_DEFAULT <- list(label = "排除", reason = "非肿瘤性或良性疾病（结石、炎症、疝、梗阻、外伤、既往状态等），未列入白名单")

# 术式白名单（第二轮）：每条带 MOVER 五组之一（group）；非切除术 group 为 NA
wlg <- function(label, group, reason, ...) data.table(text = c(...), label = label, group = group, reason = reason)
OP_WL <- rbind(
  # ---------- 纳入：切除术，按 MOVER 五组 ----------
  wlg("纳入", "胃", "胃切除",
      "Distal gastrectomy", "Total gastrectomy", "Pylorus preserving gastrectomy", "Subtotal gastrectomy", "Partial gastrectomy",
      "Remnant total gastrectomy", "Proximal gastrectomy", "Extended total gastrectomy"),
  wlg("纳入", "结直肠", "结直肠切除",
      "Anterior resection", "anterior resection", "Hemicolectomy", "Low anterior resection", "Ultralow anterior resection",
      "Extended hemicolectomy", "Hartmann procedure", "Abdominoperineal resection", "subtotal colectomy", "Subtotal colectomy",
      "Total colectomy", "Total proctocolectomy", "Ileocecectomy", "Ileocolectomy", "Cecectomy", "Segmental resection of colon",
      "Transverse colectomy"),
  wlg("纳入", "胰腺", "胰十二指肠切除（含保留幽门 PPPD；肝胰十二指肠切除按 MOVER 规则归胰腺）",
      "Pylorus preserving pancreaticoduodenectomy", "Pancreaticoduodenectomy", "Hepatopancreaticoduodenectomy"),
  wlg("纳入", "胰腺", "远端胰切除（含保脾、联合脾切除）",
      "Distal pancreatectomy", "Spleen preserving distal pancreatectomy", "Pancreatosplenectomy"),
  wlg("纳入", "胰腺", "其他胰腺切除（部分、中段、次全、全胰切除）",
      "Partial pancreatectomy", "Median pancreatectomy", "Central pancreatectomy", "Subtotal pancreatectomy", "Total pancreatectomy"),
  wlg("纳入", "肝胆", "肝切除",
      "Liver segmentectomy", "Hemihepatectomy", "Liver sectionectomy", "Extended hemihepatectomy", "Liver bisegmentectomy",
      "Liver tumorectomy", "Hepatic hilar resection"),
  wlg("纳入", "肝胆", "胆囊癌根治性手术（用户 2026-10-11 复核：归入肝胆组并纳入）", "Extended cholecystectomy", "Radical cholecystectomy"),
  wlg("纳入", "肝胆", "胆管节段切除（用户 2026-10-11 复核：归入肝胆组并纳入）", "Segmental resection of bile duct"),
  wlg("纳入", "食管", "食管切除（第二轮新增，来自胸外科）", "Esophagectomy", "Total esophagectomy", "Ivor Lewis operation"),
  # ---------- 敏感性：主分析排除，只进入敏感性分析 ----------
  wlg("敏感性", "胃", "胃楔形切除（局部切除）；用户 2026-10-11 复核：主分析排除，只进入敏感性分析", "Gastric wedge resection"),
  wlg("敏感性", "小肠", "小肠切除（不属 MOVER 五组）；用户 2026-10-11 复核：主分析排除，只进入敏感性分析",
      "Small bowel segmental resection", "Resection of intestine"),
  # ---------- 排除 ----------
  wlg("排除", NA, "局部切除 / 经肛或内镜手术（非标准切除术）",
      "Transanal excision", "Transanal endoscopic microsurgery", "Ampullectomy", "Transduodenal ampullectomy", "Enucleation of pancreas",
      "Excision", "Enucleation of esophageal tumor"),
  wlg("排除", NA, "旁路或引流吻合（非切除）",
      "Gastrojejunostomy", "Hepaticojejunostomy", "Gastric bypass", "Pancreatic cystojejunostomy", "Pancreaticojejunostomy",
      "Bile duct anastomosis", "Revision of small intestine anastomosis"),
  wlg("排除", NA, "单纯造口或造口还纳",
      "Colostomy", "Ileostomy", "Ileostomy repair", "Colostomy repair", "Transverse loop colostomy", "Gastrostomy",
      "Feeding jejunostomy", "Cervical esophagostomy"),
  wlg("排除", NA, "探查、活检、取石、内镜", "Biopsy", "Exploration of common bile duct", "Choledochoscopic bile duct stone removal",
      "Rigid bronchoscopy"),
  wlg("排除", NA, "非消化道肿瘤切除的其他手术",
      "Cholecystectomy", "Hernia repair", "Incisional hernia repair", "Inguinal hernia", "Appendectomy", "Splenectomy", "Fistulectomy",
      "Hemorrhoidectomy", "Delorme's operation", "Rectal prolapse operation", "Rrectocele repair", "Anal fistulotomy", "Sphincteroplasty",
      "Sphincterotomy", "Incision of rectal stricture", "Incision and drainage", "Marsupialization", "Fundoplication",
      "Choledochal cyst excision", "Transplantation of gracilis muscle", "Inguinal lymph node dissection", "Radical excision of iliac lymph nodes",
      "Lung wedge resection", "Oophorectomy", "Salpingo-oophorectomy", "Total hysterectomy", "Orchiectomy", "Radical prostatectomy",
      "Varicocelectomy", "Insertion of continuous ambulatory peritoneal dialysis catheter",
      "Reposition of continuous ambulatory peritoneal dialysis catheter",
      "Lung lobectomy", "Decortication", "Exploration of wound", "Debridement of wound", "Mediastinal lymph node dissection",
      "Radical excision of cervical lymph nodes")
)
OP_DEFAULT <- list(label = "排除", reason = "未列入切除术白名单")
stopifnot(!anyDuplicated(DX_WL$text), !anyDuplicated(OP_WL$text))
