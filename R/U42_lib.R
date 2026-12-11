# ============================================================
# U42 第 4.2 步：只用于计数的函数（计划 protocol/U42_plan.md 第 4.2 节；不改 R/U28_lib_m.R）。须先 source 更正后的 R/U28_lib_m.R（tag u42-d3fix-code-r1）
#   u42_variant_sensA()：敏感性 (a)——按 U28 第 4 条推论的读法，袖带值所在的这一分钟全部被同一个有效中位数窗口覆盖时，不论它是否赢得这一分钟，都不沿用。
#     由更正后的 m_segments_d3 deparse 后只去掉条件「m > c」得到，其余与更正版本逐字相同
#   u42_d3_inputs()：更正后的 m_segments_d3 在算出沿用终点 e 之后直接返回它的中间表 cu（每个袖带值一行：g、r0、r1、c、e）与 iv（有效中位数区间）；
#     由 deparse 后在 e 之后插入 return 得到，前面的计算与更正版本逐字相同
#   u42_d3_flags()：据此给出每个袖带值：这一分钟是否全部被同一个有效中位数窗口覆盖、与中位数的大小关系（lost：中位数较高；won：袖带值较高；equal：相等）、
#     是否只被部分覆盖（与某个中位数区间重叠但不被任何一个完整覆盖）
#   u42_frozen(path)：从 tag v3-prereal-freeze-r2 导出的 R/U28_lib_m.R 中取出冻结的 m_segments_d3（在单独的环境中 source，不影响全局）
# ============================================================
u42_dep <- function() deparse(m_segments_d3)
u42_variant_sensA <- function() { s <- u42_dep(); i <- grep("[m > c, unique(id)]", s, fixed = TRUE); stopifnot(length(i) == 1)
  s[i] <- sub("[m > c, unique(id)]", "[, unique(id)]", s[i], fixed = TRUE); eval(parse(text = s)) }
u42_d3_inputs <- function() { s <- u42_dep(); i <- grep("^ *br <- unique\\(", s); stopifnot(length(i) == 1)
  s <- c(s[seq_len(i - 1)], "    return(list(cu = data.table::copy(cu), iv = data.table::copy(iv)))", s[i:length(s)]); eval(parse(text = s)) }
u42_d3_flags <- function(x) { cu <- x$cu; iv <- x$iv
  if (!nrow(cu)) return(data.table(LOG_ID = character(), c = numeric(), r0 = numeric(), r1 = numeric(), e = numeric(), m = numeric(), full = logical(), rel = character(), partial = logical()))
  out <- cu[, .(LOG_ID, id, c, r0, r1, e)]; out[, m := NA_real_]
  if (nrow(iv)) { fc <- iv[cu, on = .(LOG_ID, t0 <= r0, t1 >= r1), .(id = i.id, m = x.m), nomatch = NULL]; stopifnot(!anyDuplicated(fc$id))
    ov <- unique(iv[cu, on = .(LOG_ID, t0 < r1, t1 > r0), .(id = i.id), nomatch = NULL]$id); out[fc, m := i.m, on = "id"] } else ov <- integer()
  out[, full := !is.na(m)][, rel := fifelse(!full, "", fifelse(m > c, "lost", fifelse(m < c, "won", "equal")))][, partial := !full & id %in% ov]
  out[, id := NULL][] }
u42_frozen <- function(path) { e <- new.env(parent = globalenv()); sys.source(path, envir = e); stopifnot(is.function(e$m_segments_d3)); e$m_segments_d3 }
