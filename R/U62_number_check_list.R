# ---------- U62（R23 指令第 7 步）：V8c 清单补到 v14（r23）（R/U62_number_check.R 把本文件插入到 U60 清单之后、「运行核对」之前；原清单不改） ----------
# 按 U60 为止的清单先在 v14 上跑一次（23:15，manuscript/_v14_build/U62_v8c_firstrun_without_list.txt）：5 条预期文字因 r23 改写句子而找不到，另有方法 Q1 末句的「5」随句子改写
#   （"compared 5- and 15-minute arterial-only carry-forward"）失去预期文字；结果 Q1 新加的 49% 没有预期文字。
# 原则同 U48–U60：数字的定义、来源与算法不变，只把预期文字换成 v14 的句子（新 id 以 _r23 结尾）；r23 新出现的数字照 R23_修改记录 第五节的出处：
#   0.695：S11.1（析因的 12 个分辨率比较中 kappa 的最小值：确认队列 f_eng_15_0 → f_eng_15_full；与同句的 6.3–14.6 同口径，CS19-01）；
#   49%：S11.5 表 B3（U34 精确数版 B3「全部」组，VitalDB 149 / 302）；0.071 与 33：结果 Q3（同原 r3_33 的来源）；
#   不带符号的 3.2、4.4、0.3 及其区间：S11.3（U30 D-b 五分钟取点，取负号，区间上下互换；同原 r1_snap22 的来源）；模型名 claude-opus-5-5 中的数字按 V8c 的取数规则本来就不计为数字
DROP23 <- c("abs_ch2", "abs_snap20", "r1_k22", "r1_all22", "r1_snap22", "m1_u44lim19")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP23 %in% ids), !any(grepl("_r23$", ids))); CK <- CK[!ids %in% DROP23]
# 摘要
add("abs_ch2_r23", "abs", sprintf("(P = %s; %s excluding %d previously screened patients)", f3(es("CH2", "p")), f3(e33[hyp == "CH2"]$p), es("CH1", "n") - n33),
    "C1_estimates.csv｜CH2｜p（同原 abs_ch2）；C1_excl33.csv｜CH2｜p；33 = C1_estimates.csv CH1 n − C1_excl33.csv CH1 n（同 r3_33；结果 Q3）")
add("abs_snap_r23", "abs", sprintf("keeping one reading every 5 minutes lowered it by %s–%s points (post hoc)", f1(min(snp)), f1(max(snp))),
    "U30（U42 更正后，J5）｜D-b 五分钟取点（>15）｜net difference in flagged proportion 的点估计（取负号，最小–最大）；5 分钟取自该节的定义（同原 abs_snap20）")
# 方法 Q1 末句（R23 替换表 M3，CS19-17：masking stress test、arterial-only）
cons("m1_u44lim_r23", "m1", "compared 5- and 15-minute arterial-only carry-forward", c("5 minutes", "15 minutes"))
# 结果 Q1
kres <- unlist(lapply(P3, function(p) { r <- IP[[p]][grepl("_0 → f_.*_full$", 比较)]; stopifnot(nrow(r) == 4, "kappa" %in% names(r)); setNames(r$kappa, paste(p, r$比较)) }))
stopifnot(length(kres) == 12, length(res_p) == 12)                                                    # 与同句 6.3–14.6（res_p，r1_fac22）同为析因的 12 个分辨率比较
add("r1_k_r23", "r1", sprintf("agreed less with full resolution (kappa %s–%s) than the specification did with the engine (%s and %s in MOVER)", f3(min(kres)), f3(max(kres)), f3(kae[["C"]]), f3(kae[["R0"]])),
    "M_<R0|C|VDB>_item3_paths.csv｜f_*_*_0 → f_*_*_full（析因的 12 个分辨率比较，与同句的 6.3–14.6 同口径）｜kappa（最小–最大；补充材料 S11.1）；M_<C|R0>_item1.csv｜引擎 >15 vs 规格 >15｜动脉线｜kappa（同原 r1_k22）")
add("r1_all_r23", "r1", sprintf("or %s–%s points among all cohort cases (Supplementary Material S11)", f1(min(allc)), f1(max(allc))),
    "推算：M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例（同原 r1_all22；推算方法写在补充材料 S11.1 的注中）", "derived")
sn3 <- lapply(SN, function(s) { s <- gsub("−", "-", s, fixed = TRUE); v <- as.numeric(c(sub(" .*$", "", s), sub("^[^(]*\\(([^ ]+) to .*$", "\\1", s), sub("^.* to ([^)]+)\\)$", "\\1", s))); stopifnot(!anyNA(v), v[2] <= v[1], v[1] <= v[3]); -v[c(1, 3, 2)] })
ci23 <- function(v) if (v[2] < 0) sprintf("%s to %s", sg1(v[2]), sg1(v[3])) else sprintf("%s–%s", f1(v[2]), f1(v[3]))           # 区间：下限为负时写 "a to b"，否则 "a–b"（同摘要的写法）
add("r1_snap_r23", "r1", sprintf("Post hoc, keeping one reading every 5 minutes lowered the flagged proportion in arterial-line cases much less than aggregation: by %s points in the confirmation cohort (95%% CI %s), %s (%s) in the discovery cohort and %s (%s) in VitalDB",
    sg1(sn3$C[1]), ci23(sn3$C), sg1(sn3$R0[1]), ci23(sn3$R0), sg1(sn3$VDB[1]), ci23(sn3$VDB)),
    "U30（U42 更正后，J5）｜D-b 五分钟取点（>15）｜net difference in flagged proportion (95% CI)，取负号（lowered by），区间上下互换（同原 r1_snap22；补充材料 S11.3）")
v34 <- trimws(strsplit(r34, "|", fixed = TRUE)[[1]])[-1][2:4]; n34v <- as.integer(sub(" .*$", "", v34[3])); stopifnot(!is.na(n34v), d34[3] > 0)
add("r1_vdb49_r23", "r1", sprintf("In VitalDB, %s%% of indeterminate cases lacked coverage only after the last reading, before recording end", f0(100 * n34v / d34[3])),
    sprintf("U34（U42 更正后，J9）：U34_results_exact_d3fix.md｜B3｜All cases｜longest interval ≤5 minutes (uncovered time only after the last reading)｜VitalDB n / indeterminate n（%d / %d；补充材料 S11.5 表 B3）", n34v, d34[3]))
# 记录：新 id 与被替换的原 id
writeLines(c("新 id\t节\t预期文字", vapply(Filter(function(k) grepl("_r23$", k$id), CK), function(k) paste(k$id, k$sec, k$phrase, sep = "\t"), ""), "", paste("删去的原 id：", paste(DROP23, collapse = "、"))), file.path("manuscript", "_v14_build", "U62_v8c_anchor.txt"), useBytes = TRUE)
