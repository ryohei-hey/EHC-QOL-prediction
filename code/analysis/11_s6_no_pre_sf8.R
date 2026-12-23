# =============================================================================
# 11_s6_no_pre_sf8.R  感度分析 S6: 健診前の SF-8 がない人を含めた時間的外部検証
# -----------------------------------------------------------------------------
# 目的 : 主解析は、健診前の SF-8 (PCS・MCS) がある人だけを対象にしている (§5。HRQOL ベースモデルと
#        同じ対象者で比べるため)。しかし健診ベースモデルは健診前の SF-8 を使わないので、健診前の調査に
#        回答しなかった人や、回答したが SF-8 を算出できなかった人にも当てはめられる。
#        この条件を外した外部検証コホート (Vx) で、固定した最終モデル (健診ベース) の性能を確かめる。
#        2026-12-22 に追加した。プロトコルにはない解析
# 対象 : Vx = FY2022・FY2023 の健診受診者で、健診前の SF-8 以外の条件 (75 歳以上、質問票と健診項目がそろう、
#        健診時に要介護 3 以上でない) を満たし、開発コホート (D) に入っていない人。条件を初めて満たした年度に
#        割り当てる (主解析の V と同じ規則)。V の人は全員 Vx に同じ年度で入る (下で確かめる)
# 評価 : 約 1 年半後の PCS 複合・MCS 複合。健診ベースモデルの AUC・較正と、予測リスク上位 10・20・30% の感度・PPV。
#        重みなし (結果確定者) と IPW。IPW の重みの作り方は S1 (05) と同じだが、回答確率のモデルに
#        健診前の PCS・MCS を入れない (この対象者では欠測のため。年齢・性別・質問票・健診項目だけ)
#        95% CI は年度で層化した bootstrap (N_BOOT_IPW 回) のパーセンタイル法。回答確率のモデルは標本ごとに推定し直す
# 入力 : data/processed/cleaned.rds (00), data/processed/analysis_sets.rds (01), output/derived/final_models.rds (03)
# 出力 : output/derived/s6_no_pre_sf8.rds  (人数の内訳と性能。集計値だけで個人単位のデータは含まない)
# 時間 : 本番で数分
# =============================================================================

source("code/analysis/00_setup.R", encoding = "UTF-8")
suppressPackageStartupMessages(library(WeightedROC))
cl      <- readRDS(file.path(DIR_PROCESSED, "cleaned.rds"))
as_sets <- readRDS(file.path(DIR_PROCESSED, "analysis_sets.rds"))
final   <- read_derived("final_models")
D <- as_sets$D; V <- as_sets$V
E4_FRACS <- c(0.1, 0.2, 0.3)

# ---- 1. 健診前の SF-8 を条件にしない外部検証コホート (Vx) ----
E22x <- build_eligible(cl, fy = "2022", pre_yr = 2022, require_sf8 = FALSE)
E23x <- build_eligible(cl, fy = "2023", pre_yr = 2022, require_sf8 = FALSE)
V22x <- E22x$data |> filter(!id %in% D$id)
V23x <- E23x$data |> filter(!id %in% D$id, !id %in% V22x$id)
sf <- cl$sf
Vx <- bind_rows(V22x |> add_outcome(sf, 2024, "18m") |> mutate(val_fy = "FY2022"),
                V23x |> add_outcome(sf, 2025, "18m") |> mutate(val_fy = "FY2023"))
# 健診前の調査 (2022 年 3 月) に回答したか。回答したが SF-8 を算出できない人と、未回答の人を分ける
pre_returned <- sf$id[sf$yr == 2022]
Vx <- Vx |>
  mutate(in_primary = id %in% V$id,
         pre_status = case_when(!is.na(pcs_pre) & !is.na(mcs_pre) ~ "score",
                                id %in% pre_returned ~ "returned_noscore",
                                .default = "not_returned"))
# V の人は全員 Vx に同じ年度で入り、アウトカムも一致する。加わるのは健診前の SF-8 がない人だけ
stopifnot(!anyDuplicated(Vx$id), all(V$id %in% Vx$id))
local({
  m <- Vx |> filter(in_primary) |> arrange(id)
  v <- V |> arrange(id)
  stopifnot(identical(m$id, v$id), identical(m$val_fy, v$val_fy),
            identical(m$y_pcs_18m, v$y_pcs_18m), identical(m$y_mcs_18m, v$y_mcs_18m))
})
stopifnot(all(Vx$pre_status[Vx$in_primary] == "score"), all(Vx$pre_status[!Vx$in_primary] != "score"))

# 人数の内訳 (集合ごと: 全体・主解析の V・加わった人)
count_rows <- function(d, set) {
  map_dfr(c("pcs", "mcs"), \(dom) {
    y <- d[[paste0("y_", dom, "_18m")]]
    reg <- (d$ltc3_18m | d$death_18m) & !d$moved_18m
    tibble(set = set, outcome = paste0("y_", dom, "_18m"), n = nrow(d),
           n_fy2022 = sum(d$val_fy == "FY2022"), n_fy2023 = sum(d$val_fy == "FY2023"),
           pre_returned_noscore = sum(d$pre_status == "returned_noscore"),
           pre_not_returned = sum(d$pre_status == "not_returned"),
           n_known = sum(!is.na(y)), events = sum(y %in% 1), registry_events = sum(reg),
           unknown = sum(is.na(y)), unknown_moved = sum(is.na(y) & d$moved_18m),
           unknown_not_returned = sum(is.na(y) & !d$moved_18m & !d$returned_18m),
           unknown_returned_noscore = sum(is.na(y) & !d$moved_18m & d$returned_18m))
  })
}
SETS <- list(Vx = Vx, V = filter(Vx, in_primary), added = filter(Vx, !in_primary))
counts <- imap_dfr(SETS, count_rows)
print(counts, width = Inf)

# ---- 2. 性能 (重みなしと IPW) ----
lp_of <- function(d, yv) {
  f <- final[[yv]][["checkup"]]
  x <- make_x(d, f$vars)
  stopifnot(identical(colnames(x), f$x_colnames))
  predict_lp(f$coef, x)
}
# IPW の重み (S1 [05] と同じ作り方。回答確率のモデルの変数だけが違う: 健診前の PCS・MCS を入れない)
#   台帳で結果が確定する人 (判定日までに要介護 3 以上または死亡): 1
#   それ以外 (転出者を除く) の回答者: 1 / 推定回答確率 (99 パーセンタイルで切り詰める。安定化しない)
#   未回答者・転出者: 0
IPW_VARS <- MODELS$checkup
ipw_weights <- function(d, y) {
  moved  <- d$moved_18m
  ledger <- (d$ltc3_18m | d$death_18m) & !moved
  need   <- !ledger & !moved
  resp   <- need & !is.na(y)
  X <- cbind(1, make_x(d, IPW_VARS))
  fit <- tryCatch(suppressWarnings(glm.fit(X[need, , drop = FALSE], as.numeric(resp[need]),
                                            family = binomial())),
                  error = function(e) NULL)
  if (is.null(fit)) return(list(ok = FALSE))
  b <- fit$coefficients
  b[is.na(b)] <- 0
  p <- plogis(drop(X %*% b))
  if (!isTRUE(fit$converged) || !all(is.finite(p[resp])) || !all(p[resp] > 1e-8)) return(list(ok = FALSE))
  w <- numeric(nrow(d))
  w[ledger] <- 1
  w[resp]   <- 1 / p[resp]
  cap <- unname(quantile(w[resp], 0.99))
  w[resp] <- pmin(w[resp], cap)
  list(w = w, cap = cap, n_need = sum(need), n_resp = sum(resp), ok = all(is.finite(w)))
}
weighted_perf <- function(y, lp, w) {
  k <- w > 0 & !is.na(y)
  c(auc = WeightedAUC(WeightedROC(lp[k], y[k], w[k])), calib_stats(y[k], lp[k], weights = w[k]))
}
# 1 つの標本での値 (名前つきベクトル)。with_e4 = TRUE なら高リスク者の抽出も計算する
s6_eval <- function(d, dom, with_e4) {
  yv <- paste0("y_", dom, "_18m")
  y <- d[[yv]]; lp <- lp_of(d, yv); p <- plogis(lp)
  out <- c(unw = weighted_perf(y, lp, as.numeric(!is.na(y))))
  e4_names <- if (with_e4) as.vector(outer(c("sensitivity", "ppv"), E4_FRACS, \(m, fr) paste("e4", fr, m, sep = "|")))
              else character(0)
  if (with_e4) for (fr in E4_FRACS)
    out[paste("unw_e4", fr, c("sensitivity", "ppv"), sep = "|")] <- highrisk_stats(p, y, fr)[c("sensitivity", "ppv")]
  ipw_part <- setNames(rep(NA_real_, 3 + length(e4_names)),
                       c("ipw.auc", "ipw.slope", "ipw.citl", if (with_e4) paste0("ipw_", e4_names)))
  wt <- tryCatch(ipw_weights(d, y), error = function(e) list(ok = FALSE))
  if (isTRUE(wt$ok)) {
    ipw_part[c("ipw.auc", "ipw.slope", "ipw.citl")] <- weighted_perf(y, lp, wt$w)
    if (with_e4) for (fr in E4_FRACS)
      ipw_part[paste("ipw_e4", fr, c("sensitivity", "ppv"), sep = "|")] <-
        highrisk_stats(p, y, fr, w = wt$w)[c("sensitivity", "ppv")]
  }
  c(out, ipw_part, ipw_ok = as.numeric(isTRUE(wt$ok)))
}
s6_boot <- function(d, dom, with_e4, seed) {
  est <- s6_eval(d, dom, with_e4)
  if (!isTRUE(est[["ipw_ok"]] == 1)) stop("元のデータで回答確率モデルの推定が正常に終わりませんでした (S6)")
  set.seed(seed)
  groups <- split(seq_len(nrow(d)), d$val_fy)
  bs <- t(replicate(N_BOOT_IPW, {
    ix <- unlist(lapply(groups, \(g) g[sample.int(length(g), replace = TRUE)]))
    s6_eval(d[ix, ], dom, with_e4)
  }))
  stopifnot(identical(colnames(bs), names(est)))
  tibble(quantity = names(est), estimate = unname(est),
         lo = apply(bs, 2, quantile, 0.025, na.rm = TRUE),
         hi = apply(bs, 2, quantile, 0.975, na.rm = TRUE),
         n_boot = N_BOOT_IPW, n_boot_valid = sum(bs[, "ipw_ok"] == 1))
}

message("S6 ...")
# 高リスク者の抽出は Vx の全員の中で順位を決める (全体だけ)。加わった人だけの集合では AUC と較正を示す
perf <- imap_dfr(SETS, \(d, set) map_dfr(c("pcs", "mcs"), \(dom)
  s6_boot(d, dom, with_e4 = set == "Vx", seed = SEED + 630) |>
    mutate(set = set, outcome = paste0("y_", dom, "_18m"))))
print(perf |> filter(str_detect(quantity, "auc|slope|citl")) |>
        mutate(across(c(estimate, lo, hi), \(x) round(x, 3))) |> select(set, outcome, quantity, estimate, lo, hi, n_boot_valid),
      n = Inf)
print(perf |> filter(str_detect(quantity, "e4")) |>
        mutate(across(c(estimate, lo, hi), \(x) round(100 * x, 1))) |> select(set, outcome, quantity, estimate, lo, hi),
      n = Inf)
# 主解析の V の重みなしの値が、04 (perf_ext) の値と一致すること
local({
  pe <- read_derived("perf_ext")$perf |> filter(set == "V", model == "checkup", str_ends(outcome, "18m"))
  for (yv in unique(pe$outcome)) for (st in c("auc", "slope", "citl")) {
    a <- pe$estimate[pe$outcome == yv & pe$stat == st]
    b <- perf$estimate[perf$set == "V" & perf$outcome == yv & perf$quantity == paste0("unw.", st)]
    # (04 の列は名前つきのことがあるので、名前を外して比べる)
    if (length(a) != 1 || length(b) != 1 || abs(as.numeric(a) - as.numeric(b)) > 1e-6)
      stop("主解析の V の値が 04 と一致しません: ", yv, " ", st, " (04: ", format(a, digits = 10),
           "、11: ", paste(format(b, digits = 10), collapse = ", "), ")")
  }
})

# IPW の重みの分布 (内部診断)
ipw_diag <- imap_dfr(SETS, \(d, set) map_dfr(c("pcs", "mcs"), \(dom) {
  wt <- ipw_weights(d, d[[paste0("y_", dom, "_18m")]])
  q <- quantile(wt$w[wt$w > 0], c(0, 0.5, 0.99, 1))
  tibble(set = set, outcome = paste0("y_", dom, "_18m"), n_need_sf8 = wt$n_need, n_responded = wt$n_resp,
         cap_99pct = wt$cap, w_min = q[1], w_median = q[2], w_p99 = q[3], w_max = q[4])
}))
print(ipw_diag, width = Inf)

save_derived(list(counts = counts, perf = perf, ipw_diag = ipw_diag), "s6_no_pre_sf8")
message("11 完了")
