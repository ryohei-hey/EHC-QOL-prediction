# =============================================================================
# 06_missing_comparison.R  結果が確定した人と結果不明の人の比較 (eTable 2)
# -----------------------------------------------------------------------------
# 目的 : 約 1 年半後の primary アウトカム (PCS 複合) で、結果が確定した人と結果不明の人の
#        健診時の特性を比べ、complete case による選択バイアスの方向を検討する材料にする (§7.8)。
#        開発 (D) と外部検証 (V) のそれぞれで比べる。
# 入力 : data/processed/analysis_sets.rds (01), data/processed/cleaned.rds (00)
# 出力 : output/derived/etbl4.rds  (gtsummary の表の中身。集計済みの文字列だけで個人単位のデータは含まない)
#        output/derived/missing_desc.rds  変数ごとの欠測の人数 (eTable 2A。2026-12-22 追加)
# 対応 : protocol §6.3 (b)・§7.8・§7.13 (b) eTable 2
# 時間 : 数秒
# =============================================================================

source("code/analysis/00_setup.R", encoding = "UTF-8")
suppressPackageStartupMessages(library(gtsummary))
as_sets <- readRDS(file.path(DIR_PROCESSED, "analysis_sets.rds"))

# 比べる変数: 年齢・性別・質問票 15 項目・健診項目 (元の単位)・健診前の PCS/MCS (§7.8)
ETBL4_VARS <- c("age", "sex", ITEMS,
                "bmi", "sbp", "dbp", "hdl", "ldl", "raw_tg", "fasting",
                "raw_ast", "raw_alt", "raw_ggtp", "hba1c", "egfr", "upro", "uglu",
                "pcs_pre", "mcs_pre")

make_etbl4 <- function(d, set) {
  dd <- d |>
    mutate(status = factor(if_else(is.na(y_pcs_18m), "Unknown", "Known"),
                           levels = c("Known", "Unknown"))) |>
    select(status, all_of(ETBL4_VARS))
  tb <- tbl_summary(dd, by = status,
                    statistic = list(all_continuous() ~ "{median} ({p25}, {p75})",
                                     all_categorical() ~ "{n} ({p}%)"),
                    digits = list(all_continuous() ~ 1, all_categorical() ~ c(0, 1)),
                    missing = "no")
  list(body = tb$table_body |> select(variable, var_type, row_type, label, stat_1, stat_2),
       n = c(Known = sum(dd$status == "Known"), Unknown = sum(dd$status == "Unknown")),
       set = set)
}

etbl4 <- list(D = make_etbl4(as_sets$D, "Development"),
              V = make_etbl4(as_sets$V, "Validation"))
save_derived(etbl4, "etbl4")

# ---- 欠測の記述 (eTable 2A。2026-12-22 追加) ----
# 変数ごとの欠測の人数を示す。
# 対象は、各年度の健診受診者のうち質問票の記録があり、健診時に 75 歳以上の人 (予測の対象になりうる人)。
# フロー図 (eFigure 2) は除外理由を上から順に 1 人 1 つ数えるが、ここでは変数ごとに重なりを含めて数える。
#   健診前の調査: 未回答 / 回答したが SF-8 を算出できない (FY2023 の健診前の調査は 2022 年 3 月。§4)
#   質問票 (性別と 15 項目) と健診の計測・検査 (モデルに入れる変換後の値。クレアチニンは eGFR の計算に使う)
cl <- readRDS(file.path(DIR_PROCESSED, "cleaned.rds"))
MISS_CHK <- c(bmi = "bmi", sbp = "sbp", dbp = "dbp", hdl = "hdl", ldl = "ldl", raw_tg = "log_tg",
              fasting = "fasting", raw_ast = "log_ast", raw_alt = "log_alt", raw_ggtp = "log_ggtp",
              hba1c = "hba1c", egfr = "cre1", upro = "upro", uglu = "uglu")   # 名前 = 表示に使う変数名
missing_one <- function(fy, pre_yr) {
  d <- cl$qx |> filter(exam_fy == fy, coalesce(age >= 75, FALSE)) |>
    left_join(cl$chk, by = c("id", "exam_fy", "exam_ymd"))
  stopifnot(!anyDuplicated(d$id))
  pre <- cl$sf |> filter(yr == pre_yr)
  returned <- d$id %in% pre$id
  scored <- d$id %in% pre$id[!is.na(pre$pcs) & !is.na(pre$mcs)]
  bad <- \(x) if (is.numeric(x)) !is.finite(x) else is.na(x)
  item_miss <- map_int(set_names(c("sex", ITEMS)), \(v) sum(is.na(d[[v]])))
  # クレアチニンは eGFR の計算に正の値が要る (recode_checkup の chk_ok と同じ条件)
  chk_miss  <- map_int(MISS_CHK, \(v) if (v == "cre1") sum(bad(d$cre1) | d$cre1 <= 0, na.rm = TRUE) else sum(bad(d[[v]])))
  bind_rows(
    tibble(block = "pre", variable = c("pre_not_returned", "pre_returned_noscore"),
           n_missing = c(sum(!returned), sum(returned & !scored))),
    tibble(block = "qmcoo", variable = c("any_item", names(item_miss)),
           n_missing = c(sum(!complete.cases(d[c("sex", ITEMS)])), unname(item_miss))),
    tibble(block = "checkup", variable = c("any_measurement", names(chk_miss)),
           n_missing = c(sum(!(d$chk_ok %in% TRUE)), unname(chk_miss)))) |>
    mutate(fy = paste0("FY", fy), n = nrow(d))
}
missing_desc <- bind_rows(missing_one("2020", 2020), missing_one("2022", 2022), missing_one("2023", 2022))
# 分母がフロー図の「75 歳以上」の人数と一致すること
for (fy in c("FY2020", "FY2022", "FY2023"))
  stopifnot(as.numeric(as_sets$flow[[fy]][["Aged >=75 years"]]) == missing_desc$n[missing_desc$fy == fy][1])
print(missing_desc |> select(fy, variable, n_missing, n) |> pivot_wider(names_from = fy, values_from = c(n_missing, n)),
      n = Inf)
save_derived(missing_desc, "missing_desc")
message("06 完了")
