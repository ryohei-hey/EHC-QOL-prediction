# =============================================================================
# 99_RENDER_outputs.R  論文用の図表を作る唯一のファイル
# -----------------------------------------------------------------------------
# 目的 : 02–07 が output/derived/ に保存したデータだけを読み、論文用の図と表を作る。
#        ここでは計算をしない (見た目を変えるだけなら、このファイルだけを実行し直せばよい)。
# 入力 : output/derived/*.rds
# 出力 : output/figures/  Figure 1–3, eFigure 1–4 (PNG と PDF)
#        output/tables/   Table 1–2, eTable 1–12 (Word と、同じ表の本体の csv)、software.csv (R とパッケージの版)
#        output/figures/Figure1_footnote.txt, Figure3_footnote.txt, output/tables/Table2_footnote.txt
#                                       脚注に入れる数値 (IPW の値・イベントの内訳など)
#        output/tables/eMethods6_values.txt  eMethods 6 の本文に書く感度分析 S1・S5 の値
#        output/checks/diag_*.png       内部診断の図 (非公表)
# 対応 : protocol §7.13 (図表の一覧・軸・出現順の原則)
# 見た目を変えるには: まず「0. スタイルの設定」を編集する。個々の図表は各セクションの関数を編集する
# =============================================================================

source("code/analysis/00_setup.R", encoding = "UTF-8")
suppressPackageStartupMessages({
  library(patchwork)   # 図を上下に並べる (Figure 2 の較正曲線 + ヒストグラム)
  library(flextable)   # Word の表
  library(officer)     # Word ファイルの書き出し
  library(grid)        # eFigure 2 のフロー図 (consort は R/flow_helpers.R で読み込む)
})

# 投稿先ごとの書式 (2026-11-23 追加。Annals of Internal Medicine 用)。
# 環境変数 EHC_JOURNAL=annals で実行すると、Annals の規定に合わせて次の 4 点だけを変える。既定 (jama) は従来どおり
#   (1) 出力先を output/tables_annals/、output/figures_annals/ にする (JAMA 用の図表は上書きしない)
#   (2) 表の脚注記号を上付きの a, b から *, † にする (Annals: 記号は *, †, ‡ …、文字や数字は不可)
#   (3) 表の中の Supplement の呼び方を eTable → Supplement Table、eMethods → Supplement Methods、
#       eFigure → Supplement Figure にし、"in Supplement 1" を削る (docx_supp_names)
#   (4) 本文の表 (Table 2) の割合を、分母が 200 未満なら整数にする (Annals: n<200 は小数なし)
# 2026-12-04 追加 (Age and Ageing 用)。EHC_JOURNAL=aa で実行すると次の 4 点を変える。
# 脚注記号 (a, b) と割合の小数 (常に 1 桁) は JAMA と同じ
#   (1) 出力先を output/tables_aa/、output/figures_aa/ にする
#   (2) 表の中の Supplement の呼び方を Supplementary Table / Supplementary Methods / Supplementary Figure にする
#   (3) 図と表の文字を英国式の綴りにする (checkup → check-up、favor → favour、hemoglobin → haemoglobin、
#       -ize → -ise、"March 31" → "31 March")。固有名詞 (QMCOO と NGSP の正式名) は変えない (uk_text)
#   (4) 二重匿名査読のため、コホート名 (Sukagawa Study) を図表から消す
# 2026-12-07 追加 (Quality of Life Research 用)。EHC_JOURNAL=qolr で実行すると、AA の (2) と (3) に加えて
#   (1) 出力先を output/tables_qolr/、output/figures_qolr/ にする
#   (4') 単盲検なのでコホート名は消さない
#   (5) 図の文字を仕上がり 8 pt 以上にする (QLR: 8–12 pt)。base_size を 10 にし (目盛りは 0.8 倍で 8 pt)、
#       本文の図は EPS (QLR が勧めるベクター形式) も書き出す
# 2026-12-22 変更 (投稿先によらず共通):
#   Table 2 に IPW の感度・PPV の列を足して横向きにした。eTable 2 に欠測の記述 (2A) を足した。
#   eTable 8B を感度分析 S6 (11_s6_no_pre_sf8.R) に置き換えた (以前の 8B の値は Table 2 に移した)
JOURNAL <- Sys.getenv("EHC_JOURNAL", "jama")
stopifnot(JOURNAL %in% c("jama", "annals", "aa", "qolr"))
UK_SPELLING <- JOURNAL %in% c("aa", "qolr")   # 英国式の綴り (AA と QLR)
if (JOURNAL %in% c("annals", "aa", "qolr")) {
  DIR_FIGURES <- file.path("output", paste0("figures_", JOURNAL))
  DIR_TABLES  <- file.path("output", paste0("tables_", JOURNAL))
  for (d in c(DIR_FIGURES, DIR_TABLES)) dir.create(d, showWarnings = FALSE, recursive = TRUE)
}
# Age and Ageing: 英国式の綴りと匿名化 (文字列ベクトル。factor は水準を書き換える)。他の雑誌では何もしない
uk_text <- function(x) {
  if (!UK_SPELLING || is.null(x) || !(is.character(x) || is.factor(x))) return(x)
  if (is.factor(x)) { levels(x) <- uk_text(levels(x)); return(x) }
  months <- "(January|February|March|April|May|June|July|August|September|October|November|December)"
  s <- x
  s <- gsub("Medical Checkup of Old-Old", "\001Q\001", s, fixed = TRUE)            # QMCOO の正式名
  s <- gsub("Glycohemoglobin Standardization Program", "\001N\001", s, fixed = TRUE)  # NGSP の正式名
  if (JOURNAL == "aa") s <- gsub("Sukagawa Study members", "Cohort members", s, fixed = TRUE)
  s <- gsub("Checkup", "Check-up", s, fixed = TRUE)
  s <- gsub("checkup", "check-up", s, fixed = TRUE)
  s <- gsub("\\b([Ff])avor", "\\1avour", s, perl = TRUE)
  s <- gsub("\\b([Hh])emoglobin", "\\1aemoglobin", s, perl = TRUE)
  s <- gsub("\\b([Aa])nemia", "\\1naemia", s, perl = TRUE)
  s <- gsub("([Ss]tandard|[Pp]enal|[Cc]ategor|[Ss]ummar|[Cc]haracter|[Mm]inim|[Mm]axim|[Rr]ecogn|[Ee]mphas|[Nn]ormal|[Uu]til|[Gg]eneral|[Ss]tabil|[Rr]andom)iz",
            "\\1is", s, perl = TRUE)
  s <- gsub("\\b([Aa]naly)z", "\\1s", s, perl = TRUE)
  s <- gsub("\\b([Bb]ehavi|[Cc]ol)or", "\\1our", s, perl = TRUE)
  s <- gsub("\\b([Mm]odel|[Ll]abel)(ing|ed)\\b", "\\1l\\2", s, perl = TRUE)
  s <- gsub("\\bgray\\b", "grey", s, perl = TRUE)
  s <- gsub("\\b([Cc])enter(ed|ing)\\b", "\\1entr\\2", s, perl = TRUE)   # 単独の "center" は XML の属性値 (jc、vAlign) なので変えない
  s <- gsub(paste0("\\b", months, " ([0-9]{1,2}), ([0-9]{4})"), "\\2 \\1 \\3", s, perl = TRUE)
  s <- gsub(paste0("\\b", months, " ([0-9]{1,2})(?![0-9])"), "\\2 \\1", s, perl = TRUE)
  s <- gsub("\001Q\001", "Medical Checkup of Old-Old", s, fixed = TRUE)
  s <- gsub("\001N\001", "Glycohemoglobin Standardization Program", s, fixed = TRUE)
  if (JOURNAL == "aa") stopifnot(!any(grepl("Sukagawa", s, fixed = TRUE)))
  s
}
# Age and Ageing: ggplot (patchwork を含む) の中の文字 (ラベル、データの文字列、目盛りのラベル) に uk_text をかける
uk_plot <- function(p) {
  if (!UK_SPELLING) return(p)
  # データの列は表示用の文字 (空白か改行を含む) だけを書き換える。"checkup" や "checkup_direct" のような
  # 識別子は色・形の対応表 (scale_*_manual の values の名前) のキーなので変えない
  label_only <- function(v) {
    if (is.factor(v)) { lv <- levels(v); levels(v) <- ifelse(grepl("[ \n]", lv), uk_text(lv), lv); return(v) }
    ifelse(grepl("[ \n]", v), uk_text(v), v)
  }
  fix_df <- function(d) {
    if (!is.data.frame(d)) return(d)
    for (k in names(d)) if (is.character(d[[k]]) || is.factor(d[[k]])) d[[k]] <- label_only(d[[k]])
    d
  }
  if (inherits(p, "ggplot")) {
    lb <- p$labels   # ggplot2 4.x: <ggplot2::labels> の型を保ったまま要素だけ書き換える
    for (k in names(lb)) if (is.character(lb[[k]])) lb[[k]] <- uk_text(lb[[k]])
    p$labels <- lb
    p$data <- fix_df(p$data)
    for (ly in p$layers) {
      if (is.data.frame(ly$data)) ly$data <- fix_df(ly$data)
      if (is.character(ly$aes_params$label)) ly$aes_params$label <- uk_text(ly$aes_params$label)
    }
    for (sc in p$scales$scales) {
      if (is.character(sc$labels)) sc$labels <- uk_text(sc$labels)
      if (is.character(sc$name)) sc$name <- uk_text(sc$name)
    }
  }
  if (inherits(p, "patchwork")) p$patches$plots <- lapply(p$patches$plots, uk_plot)
  p
}
message("投稿先: ", JOURNAL, " (表: ", DIR_TABLES, ", 図: ", DIR_FIGURES, ")")
# 脚注記号 (JAMA は a, b のまま。Annals は *, †, ‡)
foot_mark <- function(m) if (JOURNAL == "annals") c(a = "*", b = "†", c = "‡")[[m]] else m
# 割合の小数の桁数 (分母 n。JAMA は常に 1 桁)
pct_digits <- function(n) if (JOURNAL == "annals") ifelse(n < 200, 0, 1) else rep(1, length(n))
# Annals: 表の docx の中の Supplement の呼び方を書き換える (表題と脚注。本文と Supplement の qmd は別に書き換える)
docx_supp_names <- function(path) {
  path <- normalizePath(path)
  tmp <- tempfile()
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = tmp)
  f <- file.path(tmp, "word", "document.xml")
  x <- readLines(f, encoding = "UTF-8", warn = FALSE)
  supp <- if (UK_SPELLING) "Supplementary" else "Supplement"
  x <- gsub(" in Supplement 1", "", x, fixed = TRUE)
  x <- gsub("\\beMethods\\b", paste(supp, "Methods"), x, perl = TRUE)
  x <- gsub("\\beTable(s?)\\b", paste(supp, "Table\\1"), x, perl = TRUE)
  x <- gsub("\\beFigure(s?)\\b", paste(supp, "Figure\\1"), x, perl = TRUE)
  x <- uk_text(x)   # Age and Ageing のときだけ英国式の綴りにする (XML のタグには当たらない語だけを置き換える)
  writeLines(enc2utf8(x), f, useBytes = TRUE)
  unlink(path)
  zip::zip(path, files = list.files(tmp, recursive = TRUE, all.files = TRUE), root = tmp)
}

# =============================================================================
# 0. スタイルの設定 (全図表で共通。ここを変えれば全体が変わる)
# =============================================================================
# JAMA Network の配色 (ggsci::pal_jama: #374E55 #DF8F44 #00A1D5 #B24745 #79AF97 #6A6599 #80796B)
JAMA_COLS <- substr(ggsci::pal_jama()(7), 1, 7)
STYLE <- list(
  # モデルの色は全図で固定する (§7.13 (d))。JAMA Intern Med 投稿に合わせて JAMA の配色にした (2026-09-25)
  model_colors = c(checkup = JAMA_COLS[1], direct = JAMA_COLS[2], checkup_direct = JAMA_COLS[3],
                   questionnaire = JAMA_COLS[4]),
  # 開発と検証は点の形で区別する
  cohort_shapes = c("Development" = 16, "Temporal validation" = 17),
  # 開発 (optimism 補正) は実線、外部検証は破線 (Figure 2)
  cohort_linetypes = c("Development" = "solid", "Temporal validation" = "dashed"),
  auc_limits  = c(0.5, 1.0),          # AUC の軸 (Figure 1・3・eFigure 3 で共通)
  auc_refs    = c(0.7, 0.8),          # 参照線 (記述の目安。判定には使わない)
  calib_limit = 0.8,                  # 較正曲線の軸の上限 (0–80%)
  base_size   = if (JOURNAL == "qolr") 10 else 9,   # 文字の大きさ (pt)。QLR は目盛り (0.8 倍) も 8 pt 以上
  font        = "Arial",              # 名前で指定する ("sans" は EMF にそのまま書かれ、Word が別の書体に置き換える)
  width_2col  = 174,                  # 図の幅 (mm)。2 段幅
  dpi         = 600,
  # eFigure は編集部が描き直さず、そのまま公開される。JAMA の規定 (Online-Only Figures) は
  # 「図の中の文字は Arial 10 pt、グラフはベクター形式で Word に挿入」。
  # Supplement には実寸で貼る。pandoc は reference_supplement.docx (用紙サイズの指定がない) の本文幅を
  # 5.83 インチ (148 mm) とみなし、それより広い図を縮める (縮むと文字が 10 pt 未満になる) ので、148 mm で作る
  efig_width  = 148,                  # eFigure の幅 (mm)
  efig_text   = 10                    # eFigure の文字の大きさ (pt)。軸の目盛・凡例・パネル名もすべてこの大きさ
)
# フロー図の大きさは pdf(NULL) で文字の幅を測って決める (R/flow_helpers.R)。pdf() は "Arial" を知らないので、
# 字幅が同じ Helvetica を Arial の名前で登録しておく (登録しないと警告が大量に出る)
if (is.null(grDevices::pdfFonts()[[STYLE$font]])) {
  do.call(grDevices::pdfFonts, setNames(list(grDevices::pdfFonts()$Helvetica), STYLE$font))
}
MODEL_LABELS <- c(checkup = "Checkup-based model", questionnaire = "Questionnaire-based model",
                  direct = "HRQOL-based model", checkup_direct = "Combined model")
# 各モデルの予測因子 (表の脚注。表ごとに、その表に出るモデルだけを model_note() で並べる)
MODEL_PREDICTORS <- c(checkup = "checkup questionnaire items, checkup measurements, age, and sex",
                      questionnaire = "checkup questionnaire items, age, and sex",
                      direct = "pre-checkup PCS and MCS scores, age, and sex",
                      checkup_direct = "predictors of the checkup-based model and pre-checkup PCS and MCS scores")
model_note <- function(...) {
  m <- c(...)
  paste0(MODEL_LABELS[m], ": ", MODEL_PREDICTORS[m], ".", collapse = " ")
}
OUTCOME_LABELS <- c(pcs = "PCS composite", mcs = "MCS composite")
DOMAIN_OF <- function(y) if_else(str_detect(y, "pcs"), "pcs", "mcs")
TIME_OF   <- function(y) if_else(str_detect(y, "18m"), "18m", "6m")

# 変数の表示名 (表で使う)
VAR_LABELS <- c(
  age = "Age, years", sex = "Sex",
  health_stts = "Self-rated health (Q1)", mental_stts = "Life satisfaction (Q2)",
  eat_habit = "Eats three meals a day (Q3)", chew = "Chewing difficulty (Q4)",
  swallow = "Choking (Q5)", bwchange = "Weight loss ≥2 kg in 6 months (Q6)",
  gaitspeed = "Slower walking (Q7)", fall = "Fall in the past year (Q8)",
  exercise = "Walks for exercise weekly (Q9)", memory = "Memory complaints (Q10)",
  orient = "Disorientation to date (Q11)", smoke = "Smoking (Q12)",
  goout = "Goes out weekly (Q13)", socnw = "Regular contact with family or friends (Q14)",
  socsppt = "Has someone to consult when unwell (Q15)",
  bmi = "Body mass index, kg/m²", sbp = "Systolic blood pressure, mm Hg",
  dbp = "Diastolic blood pressure, mm Hg", hdl = "HDL cholesterol, mg/dL",
  ldl = "LDL cholesterol, mg/dL", raw_tg = "Triglycerides, mg/dL", log_tg = "Triglycerides (log mg/dL)",
  fasting = "Time since last meal", raw_ast = "AST, U/L", log_ast = "AST (log U/L)",
  raw_alt = "ALT, U/L", log_alt = "ALT (log U/L)", raw_ggtp = "γ-GTP, U/L",
  log_ggtp = "γ-GTP (log U/L)", hba1c = "HbA1c (NGSP), %",
  egfr = "eGFR, mL/min/1.73 m²", upro = "Urine protein", uglu = "Urine glucose",
  pcs_pre = "Pre-checkup SF-8 PCS, score", mcs_pre = "Pre-checkup SF-8 MCS, score"
)

theme_paper <- function(base_size = STYLE$base_size) {
  theme_bw(base_size = base_size, base_family = STYLE$font) +
    theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95"),
          legend.position = "bottom", legend.title = element_blank())
}
# eFigure 用: theme_bw は目盛・凡例・パネル名を本文の 0.8 倍にするので、すべて efig_text にそろえる
theme_efig <- function() {
  txt <- element_text(size = STYLE$efig_text)
  theme_paper(STYLE$efig_text) +
    theme(axis.text = txt, strip.text = txt, legend.text = txt, plot.title = txt)
}
save_fig <- function(p, name, height_mm, width_mm = STYLE$width_2col) {
  p <- uk_plot(p)
  ggsave(file.path(DIR_FIGURES, paste0(name, ".png")), p, width = width_mm, height = height_mm,
         units = "mm", dpi = STYLE$dpi, bg = "white")
  ggsave(file.path(DIR_FIGURES, paste0(name, ".pdf")), p, width = width_mm, height = height_mm,
         units = "mm", device = cairo_pdf)
  # QLR: 本文の図は EPS も出す (ファイル名は Fig1.eps の形。eFigure は Supplement の PDF に入るので不要)
  if (JOURNAL == "qolr" && grepl("^Figure[0-9]+$", name))
    ggsave(file.path(DIR_FIGURES, paste0(sub("^Figure", "Fig", name), ".eps")), p, width = width_mm,
           height = height_mm, units = "mm", device = cairo_ps, fallback_resolution = STYLE$dpi)
  message("図: ", name)
}
# EMF (ベクター) を書き出す。draw は描画する関数。Supplement (Word) には 600 dpi の PNG を貼る
# (2026-11-02 変更。EMF は Google Drive のプレビューで表示されないため。EMF は Word で編集したいときのために残す)
# 非 ASCII のパスで保存に失敗しないよう、一時ファイルに描いてからコピーする
write_emf <- function(name, width_mm, height_mm, draw) {
  tmp <- tempfile(name, fileext = ".emf")
  devEMF::emf(tmp, width = width_mm / 25.4, height = height_mm / 25.4, family = "Arial", bg = "white")
  draw(); dev.off()
  stopifnot(file.copy(tmp, file.path(DIR_FIGURES, paste0(name, ".emf")), overwrite = TRUE))
  unlink(tmp)
}
# eFigure: PNG (Supplement に貼る) と PDF (確認用・レポート用) に加えて EMF を書き出す
save_efig <- function(p, name, height_mm, width_mm = STYLE$efig_width) {
  p <- uk_plot(p)
  save_fig(p, name, height_mm, width_mm)
  write_emf(name, width_mm, height_mm, \() print(p))
}
# AMA Manual of Style: 表の中に負の値を含む範囲 ("−0.05 to 0.30") が 1 つでもあれば、その表の範囲は
# 負の値がなくてもすべて "to" で書く (AMA Style Insider, 2013-10-08)。本文は範囲ごとに書き分ける (jama_range)。
# 表の本体のセルだけを書き換える (見出し・脚注は変えない)。上付きの記号などの書式は残す
AMA_NUM <- "[0-9]+(?:\\.[0-9]+)?%?"
ama_ranges_to <- function(ft) {
  chunks <- ft$body$content$data
  txt_all <- unlist(lapply(chunks, `[[`, "txt"))
  if (!any(grepl(sprintf("\\(−?%s to −?%s\\)", AMA_NUM, AMA_NUM), txt_all, perl = TRUE))) return(ft)
  to_to <- \(x) gsub(sprintf("\\((%s)-(%s)\\)", AMA_NUM, AMA_NUM), "(\\1 to \\2)", x, perl = TRUE)
  for (k in seq_along(chunks)) chunks[[k]]$txt <- to_to(chunks[[k]]$txt)
  ft$body$content$data <- chunks
  # csv (save_tables) は dataset から書くので、表に出る文字列とそろえる
  chr <- vapply(ft$body$dataset, is.character, logical(1))
  ft$body$dataset[chr] <- lapply(ft$body$dataset[chr], to_to)
  ft
}
# 本文 (manuscript.qmd) と補遺 (supplement.qmd) は、ここで書いた docx の表をそのまま埋め込む
# (embed_docx_table) ので、表の文字の大きさ・列幅はここで決まる (2026-10-30)。
# 文字は JAMA の規定どおり Arial 10 pt (縮めない)。脚注は本文の表 10 pt、補遺の表 (eTable) 8 pt。
# ページは原稿と同じ US レター。左右の余白は、横向きと補遺の表 (eTable) で 0.5 インチ、本文の縦向きの表
# (Table 1) で原稿と同じ 1 インチ (manuscript/_read_docx_table.R の sect_end と合わせる)。表の幅は
# 縦 7.5 インチ (本文の表は 6.5 インチ)・横 10 インチ。列幅は文字の幅を測って決める (R/fn_table_layout.R)
# min_w: 列の最小幅 (インチ、列の名前つき)。自動で決まる幅では狭すぎる列を広げる
save_tables <- function(tabs, name, landscape = FALSE, fontsize = 10, min_w = NULL) {
  side <- if (landscape || startsWith(name, "e")) 0.5 else 1
  table_width <- (if (landscape) 11 else 8.5) - 2 * side
  # 複数の表を 1 つの Word ファイルに順に書き出す
  doc <- read_docx() |>
    body_set_default_section(prop_section(page_size = page_size(width = 8.5, height = 11),
                                          page_margins = page_mar(1, 1, side, side, header = 0.5, footer = 0.5, gutter = 0)))
  footer_size <- if (startsWith(name, "e")) 8 else fontsize
  for (i in seq_along(tabs)) {
    ft <- ama_ranges_to(tabs[[i]]) |>   # 列幅を決める前に置き換える ("to" のほうが長い)
      fontsize(size = fontsize, part = "header") |> fontsize(size = fontsize, part = "body") |>
      fontsize(size = footer_size, part = "footer") |> font(fontname = "Arial", part = "all") |>
      # 行間はシングルのまま (JAMA の規定)、セルの上下の余白を flextable 既定の 5 pt から詰める
      padding(padding.top = 1.5, padding.bottom = 1.5, part = "all")
    # 表題は太字の本文段落にする (officer 既定の "heading 2" には "1.1" の自動番号がつくため使わない)
    if (!is.null(names(tabs)[i]) && nzchar(names(tabs)[i]))
      doc <- body_add_fpar(doc, fpar(ftext(names(tabs)[i], fp_text(bold = TRUE, font.size = 12, font.family = "Arial"))))
    fit <- fit_table_widths(ft, table_width, fontsize,
                            min_w = min_w[names(min_w) %in% ft$col_keys])
    # 脚注だけ (または見出しだけ) が次のページに送られないようにする
    ft_doc <- keep_together(ft, fit$keep_ci) |> width(width = fit$widths) |>
      set_table_properties(layout = "fixed", opts_word = list(split = FALSE)) |>   # 1 つの行をページで分けない
      keep_hdr_ftr()
    doc <- body_add_flextable(doc, ft_doc)
    doc <- body_add_par(doc, "")
    # 同じ表の本体を csv にも書く (結果レポートの check チャンクが、本文に書いた数値をこれと照合する)。
    # 列名は flextable の列の名前、値は表に出る文字列のまま (改行の位置を入れる前)
    csv <- if (length(tabs) == 1) paste0(name, ".csv") else sprintf("%s_%d.csv", name, i)
    readr::write_excel_csv(ft$body$dataset[, ft$col_keys, drop = FALSE], file.path(DIR_TABLES, csv), na = "")
  }
  if (landscape) {
    doc <- body_end_block_section(doc, block_section(prop_section(
      page_size = page_size(width = 8.5, height = 11, orient = "landscape"),
      page_margins = page_mar(1, 1, side, side, header = 0.5, footer = 0.5, gutter = 0), type = "nextPage")))
  }
  target <- file.path(DIR_TABLES, paste0(name, ".docx"))
  print(doc, target = target)
  docx_no_break_hyphen(target)
  if (JOURNAL %in% c("annals", "aa", "qolr")) docx_supp_names(target)
  message("表: ", name)
}
# 解析を回した R とパッケージの版 (結果レポートの Methods に書く)
local({
  pk <- c("glmnet", "pROC", "WeightedROC", "pmsampsize", "tidyverse", "gtsummary", "flextable", "officer",
          "ggplot2", "patchwork", "consort", "summarytools")
  ver <- vapply(pk, \(p) tryCatch(as.character(packageVersion(p)), error = \(e) NA_character_), "")
  readr::write_excel_csv(tibble(software = c("R", pk), version = c(paste(R.version$major, R.version$minor, sep = "."), ver)),
                         file.path(DIR_TABLES, "software.csv"))
})
# JAMA 形式 (AMA Manual of Style): 範囲はハイフン "0.74-0.80"。下限か上限が負のときは "−0.05 to 0.30"
# (en dash は使わない)。表では、負の値を含む範囲がある表の範囲をすべて "to" にする (ama_ranges_to)
jama_range <- function(lo, hi, fmt) {
  ifelse(lo < 0 | hi < 0, paste(sprintf(fmt, lo), "to", sprintf(fmt, hi)),
         paste0(sprintf(fmt, lo), "-", sprintf(fmt, hi)))
}
fmt_ci <- function(est, lo, hi, digits = 2) {
  f <- paste0("%.", digits, "f")
  paste0(sprintf(f, est), " (", jama_range(lo, hi, f), ")")
}
fmt_pct_ci <- function(est, lo, hi, digits = 1) fmt_ci(100 * est, 100 * lo, 100 * hi, digits = digits)
# JAMA 形式の整数: 4 桁以下は区切りなし (1478)、5 桁以上は細いスペース (10 340)
jama_int <- function(x) {
  s <- formatC(x, format = "d", big.mark = " ")
  ifelse(abs(x) < 10000, gsub(" ", "", s, fixed = TRUE), s)
}
# gtsummary の統計量の文字列を JAMA 形式にする: "1,483 (56.9%)" -> "1483 (56.9)"、
# "79.6 (77.1, 83.2)" -> "79.6 (77.1-83.2)"
jama_stat <- function(x) {
  replace_na(as.character(x), "") |>
    str_replace_all("\\d{1,3}(,\\d{3})+", \(m) jama_int(as.numeric(gsub(",", "", m)))) |>
    str_replace_all("%\\)", ")") |>
    str_replace_all("\\(([0-9.]+), ([0-9.]+)\\)", "(\\1-\\2)")
}
# 表の文字の手直し: 負の数の符号をマイナス記号 (−) にし、"-0.00" は "0.00" にする
fix_minus <- function(x) {
  x |> str_replace_all("(?<![\\w.])-(?=\\d)", "−") |> str_replace_all("−(0(\\.0+)?)(?![0-9.])", "\\1")
}
# 水準名の ASCII 表記 (">=10 h", "+/-", "-") を記号にする
pretty_level <- function(x) {
  x |> str_replace_all(">=", "≥") |> str_replace_all("\\+/-", "±") |> str_replace("^(\\s*)-$", "\\1−")
}
# 表の区切り線 (ブロックの境目に引く細い線) と、表全体にまたがる見出し行
thin_rule <- fp_border(width = 0.5, color = "grey60")
span_rows <- function(ft, i) {
  for (k in i) ft <- merge_at(ft, i = k, j = seq_len(ncol_keys(ft)))
  # 見出し行だけがページの最後に残らないよう、次の行と同じページにまとめる
  ft |> bold(i = i, part = "body") |> bg(i = i, bg = "grey92", part = "body") |>
    keep_with_next(i = i, value = TRUE, part = "body")
}
ABBREV_NOTE <- "Abbreviations: AUC, area under the receiver operating characteristic curve; HRQOL, health-related quality of life; MCS, mental component summary; PCS, physical component summary; PPV, positive predictive value."
ABBREV_NOTE_NOPPV <- "Abbreviations: AUC, area under the receiver operating characteristic curve; HRQOL, health-related quality of life; MCS, mental component summary; PCS, physical component summary."
# 略語の定義の一覧。表ごとに、その表で使う略語だけを並べた Abbreviations 行を abbrev_note() で作る
ABBREV_DEF <- c(
  "γ-GTP" = "γ-glutamyltransferase", ALT = "alanine aminotransferase", AST = "aspartate aminotransferase",
  AUC = "area under the receiver operating characteristic curve", "ΔAUC" = "difference in AUC",
  Cr = "serum creatinine", eGFR = "estimated glomerular filtration rate", FY = "fiscal year",
  HbA1c = "hemoglobin A1c", HDL = "high-density lipoprotein", HRQOL = "health-related quality of life",
  LDL = "low-density lipoprotein", MCS = "mental component summary",
  NGSP = "National Glycohemoglobin Standardization Program", PCS = "physical component summary",
  QMCOO = "Questionnaire for Medical Checkup of Old-Old", SD = "standard deviation",
  PPV = "positive predictive value", "SF-8" = "8-item Short-Form Health Survey")
abbrev_note <- function(...) {
  keys <- c(...)
  stopifnot(all(keys %in% names(ABBREV_DEF)))
  paste0("Abbreviations: ", paste(keys, ABBREV_DEF[keys], sep = ", ", collapse = "; "), ".")
}
# 検査値の略語と SI 換算 (eTable 1・eTable 3。Table 1 は summary_flextable に同じ内容がある)
LAB_ABBREV_E1 <- abbrev_note("γ-GTP", "ALT", "AST", "Cr", "eGFR", "HbA1c", "HDL", "LDL", "NGSP", "QMCOO")
LAB_ABBREV_E3 <- abbrev_note("γ-GTP", "ALT", "AST", "eGFR", "HbA1c", "HDL", "LDL", "MCS", "NGSP", "PCS", "QMCOO", "SD")
SI_NOTE <- "SI conversion factors: To convert HDL and LDL cholesterol to mmol/L, multiply by 0.0259; triglycerides to mmol/L, multiply by 0.0113; AST, ALT, and γ-GTP to μkat/L, multiply by 0.0167; HbA1c to proportion of total hemoglobin, multiply by 0.01; serum creatinine to μmol/L, multiply by 88.4; eGFR to mL/s/1.73 m², multiply by 0.0167."
# eTable 3 にはクレアチニンの行がないので、その換算を除いた版
SI_NOTE_NOCR <- sub("serum creatinine to μmol/L, multiply by 88.4; ", "", SI_NOTE, fixed = TRUE)
stopifnot(SI_NOTE_NOCR != SI_NOTE)
# 変数の区分 (Table 1・eTable 3・eTable 2 で区分の見出し行を入れる)
VAR_SECTION <- c(
  setNames(rep("Demographics", 2), c("age", "sex")),
  setNames(rep("Questionnaire for Medical Checkup of Old-Old (QMCOO)", 15),
           c("health_stts", "mental_stts", "eat_habit", "chew", "swallow", "bwchange", "gaitspeed", "fall",
             "exercise", "memory", "orient", "smoke", "goout", "socnw", "socsppt")),
  setNames(rep("Checkup measurements", 17),
           c("bmi", "sbp", "dbp", "hdl", "ldl", "raw_tg", "log_tg", "fasting", "raw_ast", "log_ast",
             "raw_alt", "log_alt", "raw_ggtp", "log_ggtp", "hba1c", "egfr", "upro")),
  uglu = "Checkup measurements",
  setNames(rep("Pre-checkup SF-8", 2), c("pcs_pre", "mcs_pre"))
)
# 区分が変わる行の前に見出し行を入れる。見出し行の番号 (section_i) を属性で返す
add_sections <- function(df, var, sec = unname(VAR_SECTION[var])) {   # sec: 各行の区分 (直接渡してもよい)
  stopifnot(!anyNA(sec))
  blocks <- split(df, factor(sec, levels = unique(sec)))
  out <- imap_dfr(blocks, \(b, s) bind_rows(tibble(!!names(df)[1] := s), b)) |>
    mutate(across(everything(), \(x) replace_na(as.character(x), "")))
  attr(out, "section_i") <- which(out[[1]] %in% names(blocks) & rowSums(out[-1] != "") == 0)
  out
}
# JAMA 形式の脚注記号: 上付きの a, b ... (記号 † などは使わない)。Annals では foot_mark() が *, † にする
sup_header <- function(ft, j, label, mark = "a") {
  compose(ft, i = nrow_part(ft, "header"), j = j, part = "header",
          value = as_paragraph(label, as_sup(foot_mark(mark))))
}
sup_footer <- function(ft, i, text = ft$footer$dataset[[1]][i], mark = "a") {
  compose(ft, i = i, j = 1, part = "footer", value = as_paragraph(as_sup(foot_mark(mark)), text))
}
# 式の指数 "^x" (x は次の空白・カンマ・閉じ括弧の前まで) を上付きの x にして書き直す。
# mark を渡すと脚注記号を先頭に付ける (sup_footer と同じ)
sup_powers <- function(ft, i, j, part = "body", mark = NULL) {
  txt <- ft[[part]]$dataset[[j]][i]
  m <- gregexpr("\\^[^ ,)]+", txt)
  base <- regmatches(txt, m, invert = TRUE)[[1]]
  pows <- sub("^\\^", "", regmatches(txt, m)[[1]])
  stopifnot(length(pows) > 0)
  chunks <- list(base[1])
  for (k in seq_along(pows)) chunks <- c(chunks, list(as_sup(pows[k]), base[k + 1]))
  if (!is.null(mark)) chunks <- c(list(as_sup(foot_mark(mark))), chunks)
  compose(ft, i = i, j = j, part = part, value = do.call(as_paragraph, chunks))
}
write_footnote <- function(lines, name, dir = DIR_FIGURES) {
  writeLines(uk_text(lines), file.path(dir, paste0(name, "_footnote.txt")), useBytes = TRUE)
}

# 時点の表示名は、実データの間隔 (02 の eFigure 1 のデータ) から作る (小数第 1 位に四捨五入, §6.2)
tl <- read_derived("efig1_timeline")$timeline
rng <- function(s) { x <- filter(tl, survey == s); sprintf("%.1f–%.1f y", min(x$min), max(x$max)) }
TIME_LABELS <- c("6m" = paste0("≈6 months\n(", rng("6m"), ")"),
                 "18m" = paste0("≈18 months\n(", rng("18m"), ")"))
# 表の列ラベル・セルでは時点名だけを使い、間隔の幅は脚注 (TIME_NOTE) に書く
TIME_SHORT <- c("6m" = "≈6 months", "18m" = "≈18 months")
time_note <- function(times = c("6m", "18m")) {
  paste0("Actual intervals from the checkup to the outcome assessment: ",
         paste0(TIME_SHORT[times], ", ", map_chr(times, rng), collapse = "; "), ".")
}
# 表のアウトカム名 (PCS composite / MCS composite) と本文の呼び方 (主・副次アウトカム) の対応を全表の脚注に書く (2026-10-10)
OUTCOME_NOTE <- "PCS composite (primary outcome): physical component summary (PCS) score <40, care-need level ≥3, or death. MCS composite (secondary outcome): mental component summary (MCS) score <40, care-need level ≥3, or death."

# 読み込み
perf_dev <- read_derived("perf_dev"); perf_ext <- read_derived("perf_ext")
sens <- read_derived("sens"); flow <- read_derived("efig2_flow")
# Age and Ageing: フロー図の箱と除外理由の文字を英国式・匿名化する
if (UK_SPELLING) flow$diagrams <- lapply(flow$diagrams, \(f) {
  f$boxes <- lapply(f$boxes, \(b) { b$label <- uk_text(b$label); b })
  f$exclusions <- lapply(f$exclusions, \(e) { e$label <- uk_text(e$label); names(e$reasons) <- uk_text(names(e$reasons)); e })
  f
})
# 結果レポートが本文の人数を照合するため、フロー図の人数 (集計値) を output/tables にも置く
if (UK_SPELLING) {
  local({ x <- readr::read_csv(file.path(DIR_DERIVED, "efig2_flow_counts.csv"), show_col_types = FALSE)
          x$label <- uk_text(x$label); readr::write_csv(x, file.path(DIR_TABLES, "eFigure2_counts.csv")) })
} else {
  file.copy(file.path(DIR_DERIVED, "efig2_flow_counts.csv"), file.path(DIR_TABLES, "eFigure2_counts.csv"), overwrite = TRUE)
}

# derived が TEST_MODE (bootstrap の回数を減らした動作確認) で作られていたら警告する。
# 論文には TEST_MODE <- FALSE で作り直した図表を使うこと
meta <- attr(perf_dev, "meta")
if (isTRUE(meta$test_mode)) {
  warning("derived は TEST_MODE (N_BOOT = ", meta$n_boot, ") で作られています。論文用には本番の設定で作り直してください",
          call. = FALSE)
}

# =============================================================================
# Table 1. 背景特性
# =============================================================================
# gtsummary の table_body を、表示名つき・区分の見出し行つきの表にする (Table 1・eTable 2 で共通)
summary_rows <- function(body, stat_cols) {
  body <- body |>
    mutate(label = case_when(
      row_type == "label" & var_type == "dichotomous" ~ paste0(VAR_LABELS[variable], ", yes"),
      # 連続変数は「名前, median (IQR), 単位」(JAMA 形式。表の既定は No. (%))
      row_type == "label" & str_detect(var_type, "continuous") ~
        str_replace(unname(VAR_LABELS[variable]), "^(.*), ([^,]+)$", "\\1, median (IQR), \\2"),
      row_type == "label" ~ unname(VAR_LABELS[variable]),
      .default = paste0("    ", pretty_level(label))))
  # 二値の項目で「はい」がリスクの低い回答のもの (Q3・Q9・Q13–15) も、表示は「yes」の割合にそろえている
  body <- body |> mutate(across(all_of(stat_cols), jama_stat))
  # 整数で記録される測定値 (血圧・脂質・肝酵素など) は、行の値がすべて ".0" で終わるときは小数を付けない ("136 (127-144)")
  int_row <- str_detect(body$var_type, "continuous") %in% TRUE &
    pmap_lgl(body[stat_cols], \(...) all(str_detect(unlist(str_extract_all(c(...), "\\d+\\.\\d+")), "\\.0$")))
  body <- body |> mutate(across(all_of(stat_cols), \(x) if_else(int_row, str_replace_all(x, "(\\d+)\\.0(?!\\d)", "\\1"), x)))
  add_sections(body |> select(label, all_of(stat_cols)), body$variable)
}
# 健診前の SF-8 の時期 (Table 1・eTable 2 の脚注)。本文の Table 1 では eMethods に "in Supplement 1" を付ける
pre_sf8_note <- function(supp = "") {
  paste0("Pre-checkup SF-8: scores in the most recent March survey before the checkup that included the SF-8 (0.2 to 1.8 years before the checkup; eMethods 2", supp, ").")
}
summary_flextable <- function(out, supp = "") {
  sec_i <- attr(out, "section_i")
  flextable(out) |> span_rows(sec_i) |>
    align(j = seq(2, ncol(out)), align = "center", part = "all") |>
    add_footer_lines(c("Abbreviations: γ-GTP, γ-glutamyltransferase; ALT, alanine aminotransferase; AST, aspartate aminotransferase; eGFR, estimated glomerular filtration rate; HbA1c, hemoglobin A1c; HDL, high-density lipoprotein; IQR, interquartile range; LDL, low-density lipoprotein; MCS, mental component summary; NGSP, National Glycohemoglobin Standardization Program; PCS, physical component summary; QMCOO, Questionnaire for Medical Checkup of Old-Old; SF-8, 8-item Short-Form Health Survey.",
                       "SI conversion factors: To convert HDL and LDL cholesterol to mmol/L, multiply by 0.0259; triglycerides to mmol/L, multiply by 0.0113; AST, ALT, and γ-GTP to μkat/L, multiply by 0.0167; HbA1c to proportion of total hemoglobin, multiply by 0.01; eGFR to mL/s/1.73 m², multiply by 0.0167.",
                       pre_sf8_note(supp))) |>
    font(fontname = "Arial", part = "all")
}
# extra: 表の最後に足す区分 (list(section = 見出し, rows = label と stat_cols の列を持つ表))
make_summary_table <- function(body, n, stat_cols, header_names, extra = NULL) {
  out <- summary_rows(body, stat_cols)
  sec_i <- attr(out, "section_i")
  if (!is.null(extra)) {
    sec_i <- c(sec_i, nrow(out) + 1)
    out <- bind_rows(out, tibble(label = extra$section), select(extra$rows, label, all_of(stat_cols))) |>
      mutate(across(everything(), \(x) replace_na(x, "")))
  }
  names(out) <- c("Characteristic", paste0(header_names, "\n(n = ", jama_int(n), ")"))
  attr(out, "section_i") <- sec_i
  # JAMA 形式: 値は No. (%) が既定 (連続変数は行ラベルに median (IQR) と書く)
  summary_flextable(out, supp = " in Supplement 1") |>
    add_header_row(values = c("Characteristic", "No. (%)"), colwidths = c(1, ncol(out) - 1)) |>
    merge_v(j = 1, part = "header") |> align(i = 1, part = "header", align = "center") |>
    font(fontname = "Arial", part = "all")
}
tbl1 <- read_derived("tbl1")
# 約 1 年半後のアウトカムの区分 (2026-10-18 追加。本文 Results の結果確定・イベントの人数を表でも示す)
T1_OUTCOME_LABELS <- c(
  known = "Outcome known",
  pcs = "PCS composite (primary outcome)", pcs_low = "    PCS score <40", pcs_ltc3 = "    Care-need level ≥3",
  pcs_death = "    Death",
  mcs = "MCS composite (secondary outcome)", mcs_low = "    MCS score <40", mcs_ltc3 = "    Care-need level ≥3",
  mcs_death = "    Death")
stopifnot(setequal(names(T1_OUTCOME_LABELS), tbl1$outcome$key))
t1_outcome <- tbl1$outcome |> mutate(label = unname(T1_OUTCOME_LABELS[key]))
T1_OUTCOME_SECTION <- "Outcome at ≈18 months"
ft1 <- make_summary_table(tbl1$body, tbl1$n, c("stat_0", "stat_1", "stat_2"),
                          c("Overall", "Development", "Temporal validation"),
                          extra = list(section = T1_OUTCOME_SECTION, rows = t1_outcome)) |>
  add_footer_lines(c(
    paste0(T1_OUTCOME_SECTION, ": percentages for outcome known are of all participants in the column; percentages for the outcomes ",
           "and their components are of participants with known outcomes. Components were classified hierarchically ",
           "(score <40, then care-need level ≥3, then death)."),
    OUTCOME_NOTE, time_note("18m"))) |>
  font(fontname = "Arial", part = "all")
save_tables(list(`Table 1. Characteristics of the development and temporal validation cohorts` = ft1), "Table1")

# =============================================================================
# Figure 1. 健診モデルの判別能 (約 1 年半後)
# =============================================================================
fig1_data <- bind_rows(
  perf_dev$perf |> filter(model == "checkup", stat == "auc", str_detect(outcome, "18m")) |>
    transmute(outcome, cohort = "Development", est = corrected, lo, hi),
  perf_ext$perf |> filter(model == "checkup", stat == "auc", set == "V", str_detect(outcome, "18m")) |>
    transmute(outcome, cohort = "Temporal validation", est = estimate, lo, hi)
) |>
  mutate(domain = factor(OUTCOME_LABELS[DOMAIN_OF(outcome)], levels = OUTCOME_LABELS),
         cohort = factor(cohort, levels = names(STYLE$cohort_linetypes)))
# ROC 曲線 (開発は見かけの曲線、外部検証は V)。パネル内に AUC (95% CI) を書く
# (開発の AUC は optimism 補正の値。曲線そのものは補正できないため見かけのまま)
roc_curves <- read_derived("roc_curves")
fig1_roc <- roc_curves |>
  filter(model == "checkup", set %in% c("D", "V")) |>
  mutate(domain = factor(OUTCOME_LABELS[DOMAIN_OF(outcome)], levels = OUTCOME_LABELS),
         cohort = factor(cohort, levels = names(STYLE$cohort_linetypes)))
# 凡例は Figure 3 と同じ形で、パネルごとに「線種 コホート名 AUC (95% CI)」の 2 行をパネル右下に置く
fig1_key <- fig1_data |>
  mutate(y = 0.05 + 0.075 * (nlevels(cohort) - as.integer(cohort)),
         name = as.character(cohort),
         auc = paste0("AUC ", fmt_ci(est, lo, hi)))
fig1 <- ggplot(fig1_roc, aes(fpr, tpr, linetype = cohort)) +
  geom_abline(intercept = 0, slope = 1, colour = "grey70", linewidth = 0.3) +
  geom_step(colour = STYLE$model_colors[["checkup"]], linewidth = 0.5, direction = "hv") +
  # 凡例の後ろに白い背景を敷く (対角線と重ならないように)
  annotate("rect", xmin = 0.18, xmax = 1, ymin = 0.01, ymax = max(fig1_key$y) + 0.045,
           fill = "white", colour = NA) +
  geom_segment(data = fig1_key, aes(x = 0.20, xend = 0.27, y = y, yend = y),
               colour = STYLE$model_colors[["checkup"]], linewidth = 0.6) +
  geom_text(data = fig1_key, aes(x = 0.29, y = y, label = name), inherit.aes = FALSE,
            hjust = 0, size = 2.3) +
  geom_text(data = fig1_key, aes(x = 0.98, y = y, label = auc), inherit.aes = FALSE,
            hjust = 1, size = 2.3) +
  facet_wrap(~domain) +
  scale_linetype_manual(values = STYLE$cohort_linetypes, guide = "none") +
  scale_x_continuous(breaks = seq(0, 1, 0.2), expand = expansion(mult = 0.01)) +
  scale_y_continuous(breaks = seq(0, 1, 0.2), expand = expansion(mult = 0.01)) +
  coord_equal() +
  # 予測の時点と、健診からの間隔の幅は脚注に書く (§6.2)
  labs(x = "1 − Specificity", y = "Sensitivity") +
  theme_paper() +
  theme(panel.spacing = unit(5, "mm"))   # 隣のパネルの目盛 (1.0 と 0.0) が重ならないように
save_fig(fig1, "Figure1", height_mm = 92)
# 脚注の数値: イベントの内訳 (排他的な分類: 低 HRQOL > 要介護 3 以上 > 死亡) と、外部検証の IPW の AUC (S1)
fo <- flow$outcomes |> filter(time == "18m", set %in% c("Development", "Validation"))
s1v <- sens$s1_ext |> filter(quantity == "ipw.auc")
write_footnote(c(
  paste0("Outcome at ", str_replace(TIME_LABELS[["18m"]], "\n", " "), " after the checkup."),
  "Development AUC is optimism-corrected (bootstrap); the development ROC curve is the apparent curve of the final model in the development cohort. Temporal validation AUC is for the final model (DeLong 95% CI).",
  "The gray diagonal line indicates no discrimination (AUC 0.5).",
  "Values without correction are the performance among participants with a known outcome.",
  pmap_chr(fo, \(set, domain, n_known, events, low, ltc3, death, ...) sprintf(
    "%s, %s: %d events among %d with known outcome (poor HRQOL %d, care-need level ≥3 %d, death %d; mutually exclusive, poor HRQOL first).",
    set, toupper(domain), events, n_known, low, ltc3, death)),
  pmap_chr(s1v, \(outcome, estimate, lo, hi, ...) sprintf(
    "Inverse probability weighted AUC, temporal validation, %s: %s.", toupper(DOMAIN_OF(outcome)),
    fmt_ci(estimate, lo, hi)))
), "Figure1")

# =============================================================================
# Figure 2. 健診モデルの較正曲線 (約 1 年半後)
# =============================================================================
calib <- bind_rows(
  read_derived("calib_dev") |> filter(str_detect(outcome, "18m")) |>
    transmute(outcome, p, observed = corrected, cohort = "Development"),
  read_derived("calib_ext") |> filter(set == "V", model == "checkup") |>
    transmute(outcome, p, observed, cohort = "Temporal validation")
) |>
  mutate(domain = factor(OUTCOME_LABELS[DOMAIN_OF(outcome)], levels = OUTCOME_LABELS)) |>
  filter(!is.na(observed))
hist_d <- bind_rows(
  read_derived("pred_hist_dev") |> filter(model == "checkup", str_detect(outcome, "18m")) |>
    mutate(cohort = "Development"),
  read_derived("pred_hist_ext") |> filter(model == "checkup", set == "V") |> mutate(cohort = "Temporal validation")
) |>
  # 全体に対する割合を先に計算してから、表示範囲 (0–80%) の外を除く
  group_by(outcome, cohort) |> mutate(prop = count / sum(count)) |> ungroup() |>
  filter(mid <= STYLE$calib_limit) |>
  # 開発は上向き、検証は下向き (向かい合わせのヒストグラム)
  mutate(prop = if_else(cohort == "Development", prop, -prop),
         domain = factor(OUTCOME_LABELS[DOMAIN_OF(outcome)], levels = OUTCOME_LABELS))
lim <- c(0, STYLE$calib_limit)
# 凡例は Figure 1・3 と同じ形で、パネルごとに「線種 コホート名」の 2 行を右下 (対角線より下の空いた所) に置く
# 線の長さは破線の模様が 2 周期以上見える長さにする
fig2_key <- tidyr::expand_grid(domain = factor(OUTCOME_LABELS, levels = OUTCOME_LABELS),
                               cohort = names(STYLE$cohort_linetypes)) |>
  mutate(y = STYLE$calib_limit * (0.03 + 0.07 * (cohort == "Development")),
         name = c(Development = "Development (optimism-corrected)",
                  `Temporal validation` = "Temporal validation (final model)")[cohort])
fig2_x <- STYLE$calib_limit * c(seg0 = 0.33, seg1 = 0.42, txt = 0.44)
fig2_top <- ggplot(calib, aes(p, observed, linetype = cohort)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_line(colour = STYLE$model_colors[["checkup"]], linewidth = 0.7) +
  geom_segment(data = fig2_key, aes(x = fig2_x[["seg0"]], xend = fig2_x[["seg1"]], y = y, yend = y),
               colour = STYLE$model_colors[["checkup"]], linewidth = 0.7) +
  geom_text(data = fig2_key, aes(x = fig2_x[["txt"]], y = y, label = name), inherit.aes = FALSE,
            hjust = 0, size = 2.3) +
  facet_wrap(~domain) +
  scale_linetype_manual(values = STYLE$cohort_linetypes, guide = "none") +
  scale_x_continuous(labels = scales::percent) +
  scale_y_continuous(labels = scales::percent) +
  coord_cartesian(xlim = lim, ylim = lim) +   # 範囲外の線は切るだけで、データは落とさない
  labs(x = NULL, y = "Observed proportion") + theme_paper() +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
fig2_bottom <- ggplot(hist_d, aes(mid, prop, fill = cohort)) +
  geom_col(width = 0.018) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  facet_wrap(~domain) +
  scale_fill_manual(values = c("Development" = "grey40", "Temporal validation" = "grey70"), guide = "none") +
  scale_x_continuous(labels = scales::percent) +
  scale_y_continuous(labels = \(x) scales::percent(abs(x))) +
  coord_cartesian(xlim = lim) +
  labs(x = "Predicted risk", y = "Share") + theme_paper() +
  theme(strip.text = element_blank(), strip.background = element_blank())
fig2 <- fig2_top / fig2_bottom + plot_layout(heights = c(3, 1))
save_fig(fig2, "Figure2", height_mm = 105)

# =============================================================================
# Table 2. 高リスク者の抽出 (約 1 年半後、外部検証)
# =============================================================================
tbl2 <- read_derived("tbl2_highrisk")
s1e4 <- sens$s1_ext |> filter(str_starts(quantity, "e4")) |>
  separate(quantity, into = c("x", "model", "group", "frac", "measure"), sep = "\\|") |>
  mutate(frac = as.numeric(frac))
# 主たる結果 (E4) なので健診ベースモデルだけを示す。HRQOL ベース・統合モデル (探索的解析) の値は eTable 10
# (2026-10-31 変更。以前は HRQOL ベースモデルを右に並べていた)。
# 対象集団の人数・結果確定者数と抽出した人数は、行の見出し側に書く。
# 非抽出群の人数と無作為抽出の期待値は本文の表には載せない (2026-09-23 決定。
# 査読で求められたら tbl2_highrisk.rds の n_unsel*・selected_prop・prevalence から出す)
stopifnot(tbl2 |> group_by(outcome, group, frac) |>
            summarise(k = n_distinct(n_sel, n_sel + n_unsel, n_sel_unknown + n_unsel_unknown), .groups = "drop") |>
            pull(k) |> max() == 1)
big <- jama_int
tbl2_out <- tbl2 |>
  filter(model == "checkup") |>
  arrange(match(DOMAIN_OF(outcome), c("pcs", "mcs")), match(group, c("all", "pre_not_low")), frac) |>
  mutate(Outcome = OUTCOME_LABELS[DOMAIN_OF(outcome)],
         # 結果が分かっている人ではなく、結果が欠測の人数を示す (読者には欠測のほうが分かりやすい)
         # 割合の分母: 外れの割合は結果確定者、感度と最大感度はイベント数、PPV は選ばれた結果確定者 (pct_digits)
         n_known = n_sel + n_unsel - n_sel_unknown - n_unsel_unknown,
         Population = sprintf("%s\nn = %s\n(outcome unknown, %s)\nOutcome, %s%%",
                              if_else(group == "all", "All eligible", "Pre-checkup score ≥40"),
                              big(n_sel + n_unsel), big(n_sel_unknown + n_unsel_unknown),
                              sprintf(paste0("%.", pct_digits(n_known), "f"), 100 * prevalence)),
         Top = sprintf("Top %d%%\n(n = %s)", round(100 * frac), big(n_sel)),
         sens = fmt_pct_ci(sensitivity, sens_lo, sens_hi, digits = pct_digits(ev_total)),
         ppv = fmt_pct_ci(ppv, ppv_lo, ppv_hi, digits = pct_digits(n_sel_known)),
         missing = big(n_sel_unknown),
         # 最大感度: 選ばれた結果確定者が全員イベントだった場合 (選ばれた結果確定者数 ÷ イベント数、上限 100%)
         max = sprintf(paste0("%.", pct_digits(ev_total), "f"), 100 * pmin(1, n_sel_known / ev_total))) |>
  # 2026-12-22 追加: IPW (S1) による重みつきの感度・PPV を、重みなしの値の右に並べる
  # (結果確定者だけの解析にしないため。以前は eTable 8B に示していた)
  left_join(s1e4 |> filter(model == "checkup") |>
              mutate(v = fmt_pct_ci(estimate, lo, hi)) |>
              select(outcome, group, frac, measure, v) |>
              pivot_wider(names_from = measure, values_from = v, names_prefix = "ipw_"),
            by = c("outcome", "group", "frac")) |>
  select(Outcome, Population, Top, sens, max, ppv, ipw_sens = ipw_sensitivity, ipw_ppv, missing)
stopifnot(!anyNA(tbl2_out))
t2_model_hdr <- list(sens = "Sensitivity, %\n(95% CI)", max = "Maximum sensitivity, %",
                     ppv = "PPV, %\n(95% CI)", ipw_sens = "Sensitivity, %\n(95% CI)",
                     ipw_ppv = "PPV, %\n(95% CI)", missing = "Selected with\noutcome unknown, No.")
# 列見出しへの注 (上付き a: 抽出の定義、b: 最大感度)
T2_NOTE_A <- "Participants in the top 10%, 20%, or 30% of predicted risk among all eligible participants in the population, regardless of whether the outcome was known; ties at the threshold were all included."
T2_NOTE_B <- "The highest sensitivity possible for the number selected, ie, if every selected participant with a known outcome had the outcome (selected participants with known outcomes divided by participants with the outcome, up to 100%)."
ft2 <- flextable(tbl2_out) |>
  set_header_labels(values = c(list(Top = "Selected as high risk"), t2_model_hdr)) |>
  add_header_row(values = c("", "Participants with known outcomes, unweighted", "Inverse probability weighted", ""),
                 colwidths = c(3, 3, 2, 1)) |>
  merge_v(j = c("Outcome", "Population")) |> valign(j = 1:2, valign = "top", part = "body") |>
  align(j = 3:9, align = "center", part = "all") |> align(i = 1, align = "center", part = "header") |>
  hline(i = seq(3, nrow(tbl2_out) - 1, by = 3), border = thin_rule) |>
  # JAMA の順: Abbreviations → 一般の注 → 上付き a, b (列見出しへの注)
  add_footer_lines(c(
    abbrev_note("HRQOL", "MCS", "PCS", "PPV"),
    "Sensitivity: proportion of participants with the outcome who were selected. PPV: proportion of selected participants who had the outcome. Unweighted values were estimated among participants with known outcomes. 95% CIs: bootstrap percentile (stratified by fiscal year; threshold recomputed in each sample).",
    "Inverse probability weighted: participants with known outcomes were weighted to represent all eligible participants, including those with unknown outcomes. Participants whose outcome was determined by registry events had a weight of 1; survey respondents without registry events, the inverse of their estimated probability of response (eMethods 11); the response model was re-estimated in each bootstrap sample.",
    "Outcome, %: proportion with the outcome among participants with known outcomes (the PPV expected with random selection).",
    paste(model_note("checkup"), "Values for the HRQOL-based and combined models (exploratory analyses) are shown in eTable 10 in Supplement 1."),
    "Pre-checkup score ≥40: PCS score (PCS composite) or MCS score (MCS composite) of 40 or higher in the survey before the checkup.",
    OUTCOME_NOTE, time_note("18m"),
    T2_NOTE_A,
    T2_NOTE_B
  )) |>
  sup_header("Top", "Selected as high risk") |>
  sup_header("max", t2_model_hdr$max, mark = "b") |>
  (\(ft) { f <- ft$footer$dataset[[1]]
           sup_footer(sup_footer(ft, match(T2_NOTE_A, f)), match(T2_NOTE_B, f), mark = "b") })() |>
  font(fontname = "Arial", part = "all") |>
  # 対象集団ごとの 3 行のブロックが、ページをまたいで切れないようにする
  paginate(group = "Population", group_def = "rle")
save_tables(list(`Table 2. Identification of high-risk participants in the temporal validation cohort (outcome at ≈18 months)` = ft2),
            "Table2", landscape = TRUE)   # 2026-12-22: IPW の 2 列を足したので横向きにする
write_footnote(pmap_chr(s1e4, \(model, group, frac, measure, estimate, lo, hi, outcome, ...) sprintf(
  "IPW (S1) %s, %s, %s, top %d%%: %s %s%%", toupper(DOMAIN_OF(outcome)), model, group, round(100 * frac),
  measure, fmt_pct_ci(estimate, lo, hi))), "Table2", dir = DIR_TABLES)

# =============================================================================
# Figure 3. 構成要素ごとの判別能 (探索的解析 E9、外部検証、約 1 年半後)
# =============================================================================
# 2026-09-29 変更: 以前はモデル比較の ROC 曲線 (E5–E7、約半年後・約 1 年半後) だった。
# Key message (健診データは要介護・死亡を捉えるが、低い HRQOL の判別は HRQOL を加えると上がる) に
# 直接対応する、構成要素ごとの AUC と ΔAUC (統合 − 健診, E7) のフォレストプロットに差し替えた。
# モデル比較の AUC・ΔAUC は eTable 4・eTable 9 に、構成要素ごとの値は eTable 11 にある
fig3_models <- c("checkup", "direct", "checkup_direct")
FIG3_COMPONENTS <- c(composite = "Composite outcome", low_hrqol = "(a) Poor HRQOL among survivors",
                     ltc3_death = "(b) Care-need level ≥3 or death")
# 行の位置: 上から複合・(a)・(b)。同じ行の中でモデルを上下にずらす
fig3_pos <- function(d) d |>
  mutate(domain = factor(paste0("Model for the ", OUTCOME_LABELS[DOMAIN_OF(outcome)]),
                         levels = paste0("Model for the ", OUTCOME_LABELS)),
         y = match(component, rev(names(FIG3_COMPONENTS))))
fig3_auc <- bind_rows(
  perf_ext$perf |> filter(set == "V", stat == "auc", outcome %in% c("y_pcs_18m", "y_mcs_18m"),
                          model %in% fig3_models) |> mutate(component = "composite"),
  perf_ext$comp |> filter(set == "V", stat == "auc", model %in% fig3_models)
) |>
  fig3_pos() |>
  mutate(model = factor(model, levels = fig3_models),
         y = y + c(0.22, 0, -0.22)[as.integer(model)])
fig3_delta <- bind_rows(
  perf_ext$delta |> filter(set == "V", contrast == "E7", outcome %in% c("y_pcs_18m", "y_mcs_18m")) |>
    mutate(component = "composite"),
  perf_ext$comp_delta |> filter(set == "V", contrast == "E7")
) |> fig3_pos()
stopifnot(nrow(fig3_auc) == 2 * 3 * length(fig3_models), nrow(fig3_delta) == 2 * 3)
fig3_y <- scale_y_continuous(breaks = 1:3, labels = rev(FIG3_COMPONENTS), limits = c(0.6, 3.4), expand = c(0, 0))
fig3_left <- ggplot(fig3_auc, aes(estimate, y, colour = model)) +
  geom_vline(xintercept = STYLE$auc_refs, colour = "grey75", linewidth = 0.3) +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.12, orientation = "y") +
  # QLR: 白黒でも区別できるよう、モデルを色に加えて点の形でも分ける (他の雑誌の図は従来どおり丸だけ)
  (if (JOURNAL == "qolr") geom_point(aes(shape = model), size = 1.8) else geom_point(size = 1.6)) +
  facet_grid(domain ~ .) +
  scale_colour_manual(values = STYLE$model_colors[fig3_models], labels = MODEL_LABELS[fig3_models]) +
  scale_shape_manual(values = setNames(c(16, 17, 15), fig3_models), labels = MODEL_LABELS[fig3_models]) +
  scale_x_continuous(limits = STYLE$auc_limits) + fig3_y +
  labs(x = "AUC (95% CI)", y = NULL, title = "Discrimination in temporal validation") +
  theme_paper() +
  theme(plot.title = element_text(size = STYLE$base_size), strip.text.y = element_blank())
d3_rng <- range(c(fig3_delta$lo, fig3_delta$hi, 0))
fig3_right <- ggplot(fig3_delta, aes(estimate, y)) +
  geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.3) +
  # 差はどのモデルの値でもないので、モデルの色を使わず黒の菱形で描く
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.12, orientation = "y", colour = "black") +
  geom_point(size = 2.4, shape = 18, colour = "black") +
  facet_grid(domain ~ .) +
  scale_x_continuous(limits = d3_rng + c(-0.01, 0.01),
                     labels = scales::label_number(accuracy = 0.01, style_negative = "minus")) + fig3_y +
  labs(x = "ΔAUC (95% CI)", y = NULL, title = "Combined − checkup-based model") +
  theme_paper() +
  theme(plot.title = element_text(size = STYLE$base_size), axis.text.y = element_blank(),
        axis.ticks.y = element_blank())
fig3 <- fig3_left + fig3_right + plot_layout(widths = c(1.4, 1), guides = "collect") &
  theme(legend.position = "bottom")
save_fig(fig3, "Figure3", height_mm = 120)
# 脚注の数値: 構成要素ごとの対象者数とイベント数 (モデルによらない)
fig3_n <- fig3_auc |> filter(model == "checkup") |> arrange(match(DOMAIN_OF(outcome), c("pcs", "mcs")), desc(y))
write_footnote(c(
  "Exploratory analysis (E9). Models fitted for the composite outcome at ≈18 months, evaluated for each component without refitting, in the temporal validation cohort (DeLong 95% CI; paired DeLong for ΔAUC).",
  pmap_chr(fig3_n, \(outcome, component, n, events, ...) sprintf("%s, %s: %d events among %d.",
    toupper(DOMAIN_OF(outcome)), FIG3_COMPONENTS[[component]], events, n)),
  "(a) Participants alive without care-need level ≥3 who had an SF-8 score; outcome, SF-8 score <40. (b) All participants with a known composite outcome.",
  "In (a), the HRQOL-based and combined models share the SF-8 measurement with the outcome.",
  time_note("18m")
), "Figure3")

# =============================================================================
# eTable 1. 予測因子の定義
# =============================================================================
etbl1 <- read_derived("etbl1_predictors") |>
  mutate(predictor = recode(predictor, "Regular meals (Q3)" = "Eats three meals a day (Q3)",
                            "Slow walking (Q7)" = "Slower walking (Q7)", "Falls (Q8)" = "Fall in the past year (Q8)"),
         response = str_replace(response, "^mmHg$", "mm Hg"))
# 領域 (QMCOO の 10 類型など) と出典の列は使わず、eTable 2・3 と同じ区分の見出し行で分ける (2026-10-30)
e1_body <- etbl1 |> select(predictor, wording, response, coding) |>
  add_sections(sec = case_when(etbl1$domain == "Demographics" ~ "Demographics",
                               etbl1$source == "QMCOO" ~ "Questionnaire for Medical Checkup of Old-Old (QMCOO)",
                               .default = "Checkup measurements"))
stopifnot(all(etbl1$source[etbl1$source != "QMCOO"] == "Checkup record"))
ft_e1 <- flextable(e1_body) |>
  set_header_labels(predictor = "Predictor", wording = "Question wording or measurement",
                    response = "Response categories or unit", coding = "Coding in the model") |>
  span_rows(attr(e1_body, "section_i")) |>
  add_footer_lines(c(LAB_ABBREV_E1, SI_NOTE,
                     "Ref, reference category (for questionnaire items, the lowest-risk response). Predictors were standardized before penalization in ridge regression. Demographics and checkup measurements were taken from the checkup record. —, not applicable.",
                     "QMCOO wording follows the official English version (eMethods 1); the Japanese wording is that of the Ministry of Health, Labour and Welfare questionnaire. Total: 39 parameters.")) |>
  # eGFR の式の指数を上付きにする
  (\(ft) { i <- grep("^", e1_body$wording, fixed = TRUE); stopifnot(length(i) == 1)
           sup_powers(ft, i, "wording") })() |>
  font(fontname = "Arial", part = "all")
save_tables(list(`eTable 1. Definition of predictors` = ft_e1), "eTable1")

# =============================================================================
# eTable 3. 健診モデルの係数
# =============================================================================
# 列名 (例 "health_sttsGood") を表示名 (例 "Self-rated health (Q1): Good") に直す
label_coef <- function(nm, vars) {
  map_chr(nm, \(x) {
    if (x == "(Intercept)") return("Intercept")
    v <- vars[startsWith(x, vars)]; v <- v[which.max(nchar(v))]
    lev <- substring(x, nchar(v) + 1)
    if (nzchar(lev)) paste0(VAR_LABELS[[v]], ": ", lev) else VAR_LABELS[[v]]
  })
}
final <- read_derived("final_models")
coef_var <- function(nm, vars) {
  map_chr(nm, \(x) { v <- vars[startsWith(x, vars)]; if (length(v)) v[which.max(nchar(v))] else NA_character_ })
}
etbl2 <- imap_dfr(final, \(fm, yv) {
  f <- fm$checkup
  tibble(term = names(f$coef), coef = f$coef, coef_std = c(NA, f$coef_std),
         label = pretty_level(label_coef(names(f$coef), f$vars)), var = coef_var(names(f$coef), f$vars),
         outcome = yv, lambda = f$lambda)
})
# 列は PCS → MCS、各アウトカムの中で ≈18 months (主解析) → ≈6 months の順に並べる
E2_COLS <- c("y_pcs_18m", "y_pcs_6m", "y_mcs_18m", "y_mcs_6m")
stopifnot(setequal(unique(etbl2$outcome), E2_COLS))
etbl2_wide <- etbl2 |>
  mutate(value = fix_minus(if_else(term == "(Intercept)", sprintf("%.4f", coef),
                                   sprintf("%.4f [%.2f]", coef, coef_std)))) |>
  select(term, var, label, outcome, value) |>
  pivot_wider(names_from = outcome, values_from = value) |>
  select(term, var, label, all_of(E2_COLS))
lambda_row <- etbl2 |> distinct(outcome, lambda) |>
  mutate(value = sprintf("%.4g", lambda)) |> select(outcome, value) |>
  pivot_wider(names_from = outcome, values_from = value) |> mutate(label = "Selected λ (penalty)")
e2_body <- bind_rows(
  etbl2_wide |> filter(term == "(Intercept)") |> select(label, all_of(E2_COLS)),
  add_sections(etbl2_wide |> filter(term != "(Intercept)") |> select(label, all_of(E2_COLS)),
               etbl2_wide$var[etbl2_wide$term != "(Intercept)"]),
  lambda_row |> select(label, all_of(E2_COLS))
)
e2_sec <- which(e2_body$label %in% unique(VAR_SECTION) & rowSums(e2_body[-1] != "") == 0)
ft_e2 <- flextable(e2_body) |>
  set_header_labels(label = "Predictor", y_pcs_18m = TIME_SHORT[["18m"]], y_pcs_6m = TIME_SHORT[["6m"]],
                    y_mcs_18m = TIME_SHORT[["18m"]], y_mcs_6m = TIME_SHORT[["6m"]]) |>
  add_header_row(values = c("", OUTCOME_LABELS[["pcs"]], OUTCOME_LABELS[["mcs"]]), colwidths = c(1, 2, 2)) |>
  span_rows(e2_sec) |>
  hline(i = c(1, nrow(e2_body) - 1), border = thin_rule) |>
  align(j = 2:5, align = "center", part = "all") |>
  add_footer_lines(c(
    LAB_ABBREV_E3, SI_NOTE_NOCR,
    "Values are log-odds coefficients per unit of the predictor in original units, reported to 4 decimal places so that the model can be applied [standardized log-odds coefficient in brackets: per SD of the predictor in the development data, for continuous predictors and dummy variables alike]. The predicted risk is 1/(1 + exp(−LP)), where LP is the intercept plus the sum of coefficients multiplied by predictor values; triglycerides, AST, ALT, and γ-GTP enter as natural logarithms.",
    "Standardized coefficients indicate relative contribution to prediction and are not causal effects; contributions are shared among correlated laboratory values.",
    "The ≈18-month models are the main analysis; the ≈6-month models are exploratory.",
    OUTCOME_NOTE
  )) |>
  font(fontname = "Arial", part = "all")
save_tables(list(`eTable 3. Coefficients of the checkup-based model (ridge regression)` = ft_e2), "eTable3")

# =============================================================================
# eTable 4・9・6. 予測性能の詳細 (判別と較正 / ΔAUC / 高リスク者の抽出の開発での見かけの値)
# =============================================================================
boot_dist <- read_derived("boot_dist")
slope_dist <- boot_dist |> group_by(outcome, model) |>
  summarise(slope_boot = fmt_ci(median(slope_test, na.rm = TRUE),
                                 quantile(slope_test, 0.025, na.rm = TRUE), quantile(slope_test, 0.975, na.rm = TRUE)),
            lambda_boot = sprintf("%.3g (%.3g-%.3g)", median(lambda, na.rm = TRUE),
                                  quantile(lambda, 0.025, na.rm = TRUE), quantile(lambda, 0.975, na.rm = TRUE)),
            .groups = "drop")
# 最終モデルで選ばれた λ (§7.5 で報告する)
lambda_final <- imap_dfr(final, \(fm, yv) imap_dfr(fm, \(f, m) tibble(outcome = yv, model = m, lambda_final = f$lambda)))
dev_rows <- perf_dev$perf |>
  mutate(value = if_else(stat == "auc", fmt_ci(corrected, lo, hi), sprintf("%.2f", corrected))) |>
  select(outcome, model, stat, value, optimism) |>
  pivot_wider(names_from = stat, values_from = c(value, optimism)) |>
  left_join(slope_dist, by = c("outcome", "model")) |>
  left_join(lambda_final, by = c("outcome", "model")) |>
  left_join(perf_dev$perf |> distinct(outcome, model, n, events), by = c("outcome", "model")) |>
  # 列は「性能 (開発と検証で共通)」→「開発の bootstrap の詳細」の順に並べる
  transmute(outcome, model, cohort = "Development (optimism-corrected)",
            `Events/participants, No.` = sprintf("%d/%d", events, n), AUC = value_auc,
            `Calibration slope` = value_slope, `Calibration-in-the-large` = value_citl,
            `AUC optimism` = sprintf("%.3f", optimism_auc),
            `Slope in bootstrap samples` = slope_boot,
            `λ, final model` = sprintf("%.3g", lambda_final),
            `λ in bootstrap samples` = lambda_boot)
# 外部検証の集合の表示名 (eTable 4 の行・eTable 9 の列で共通)
VAL_SET_LABELS <- c(V        = "Temporal validation (FY2022 and FY2023 checkups combined)",
                    V_FY2022 = "Temporal validation, FY2022 checkup only",
                    V_FY2023 = "Temporal validation, FY2023 checkup only",
                    V_6m     = "Temporal validation at ≈6 months (FY2023 checkup)")
# eTable 4 の行と eTable 9 の列に、健診前の HRQOL が低くなかった人での値を足す (2026-10-11。Table 2 の同じ集団に対応)
E3_SET_LABELS <- c(VAL_SET_LABELS, V_pre40 = "Temporal validation, pre-checkup score ≥40")
# 開発の location-shifted CI が点推定を中心にしない理由 (eTable 4・9・10 の脚注で共通、2026-10-11)。
# bootstrap 標本での見かけの値は、パラメータの多いモデルほど元のデータより大きく膨らむ (03 の boot_dist で確認)
LS_CI_NOTE <- "Development 95% CIs are location-shifted bootstrap intervals, which are not centered on the optimism-corrected estimates (eMethods 5)."
ext_rows <- perf_ext$perf |>
  filter(set %in% names(E3_SET_LABELS)) |>
  mutate(value = fmt_ci(estimate, lo, hi)) |>
  select(outcome, model, set, stat, value, n, events) |>
  pivot_wider(names_from = stat, values_from = value) |>
  transmute(outcome, model, cohort = E3_SET_LABELS[set],
            `Events/participants, No.` = sprintf("%d/%d", events, n), AUC = auc, `Calibration slope` = slope, `Calibration-in-the-large` = citl)
e3a <- bind_rows(dev_rows, ext_rows) |>
  mutate(Outcome = paste0(OUTCOME_LABELS[DOMAIN_OF(outcome)], ", ", TIME_SHORT[TIME_OF(outcome)]),
         Model = MODEL_LABELS[model],
         # 主たる結果 = 健診モデルの約 1 年半後 (primary・E1–E3)。約半年後 (E6) と他のモデルは探索的解析
         Analysis = if_else(model == "checkup" & TIME_OF(outcome) == "18m",
                            "Main results (primary, E1–E3)", "Exploratory (E5–E8)")) |>
  arrange(Analysis != "Main results (primary, E1–E3)", match(TIME_OF(outcome), c("18m", "6m")),
          match(DOMAIN_OF(outcome), c("pcs", "mcs")), match(model, names(MODEL_LABELS)), cohort) |>
  select(Analysis, Outcome, Model, Cohort = cohort, everything(), -outcome, -model) |>
  mutate(across(everything(), \(x) fix_minus(replace_na(as.character(x), ""))))
# 解析の区分 (主解析 / 探索的解析) は列ではなく、表全体にまたがる見出し行にする
e3_body <- split(e3a, factor(e3a$Analysis, levels = unique(e3a$Analysis))) |>
  map_dfr(\(d) bind_rows(tibble(Outcome = recode(d$Analysis[1],
                                                 "Main results (primary, E1–E3)" = "Primary and secondary outcomes",
                                                 "Exploratory (E5–E8)" = "Exploratory analyses")),
                         select(d, -Analysis))) |>
  mutate(across(everything(), \(x) replace_na(x, "")))
e3_sec <- which(e3_body$Model == "")
# モデル (アウトカム × モデル) の境目に細い線を引く
e3_key <- paste(e3_body$Outcome, e3_body$Model)
e3_key[e3_sec] <- NA
e3_key <- Reduce(\(a, b) if (is.na(b)) a else b, e3_key, accumulate = TRUE)
e3_rule <- setdiff(which(head(e3_key, -1) != tail(e3_key, -1)), c(e3_sec, e3_sec - 1))
# 検証でイベントが 100 未満の行は慎重に解釈する印をつける (eMethods 6、2026-10-10。2026-10-13 に「参考値」から変更)
e3_ev  <- suppressWarnings(as.integer(sub("/.*", "", e3_body$`Events/participants, No.`)))
e3_ref <- which(e3_body$Cohort != "Development (optimism-corrected)" & !is.na(e3_ev) & e3_ev < 100)
# 開発だけの列 (bootstrap の詳細) は検証の行で空くので、別の表 (B) に分ける (2026-10-30)
E3B_COLS <- c("AUC optimism", "Slope in bootstrap samples", "λ, final model", "λ in bootstrap samples")
# A の対象集団は短い表記にして、各行を 1 行に収める (どの集団かは脚注で説明する、2026-10-31)
E4A_COHORT <- setNames(c("Development", "Validation, FY2022 and FY2023", "Validation, FY2022 only",
                         "Validation, FY2023 only", "Validation at ≈6 months (FY2023)", "Validation, pre-checkup score ≥40"),
                       c("Development (optimism-corrected)", unname(E3_SET_LABELS[c("V", "V_FY2022", "V_FY2023", "V_6m", "V_pre40")])))
stopifnot(all(e3_body$Cohort[-e3_sec] %in% names(E4A_COHORT)))
# 上付き a の脚注 (JAMA の順で一般の注の後に置き、行番号ではなく本文で探す)
E4A_NOTE_A <- "Fewer than 100 events in validation; interpret with caution (eMethods 6)."
E4B_NOTE_A <- "Median (2.5th to 97.5th percentile) across bootstrap samples."
ft_e3 <-flextable(select(e3_body, -all_of(E3B_COLS)) |>
                     mutate(Cohort = if_else(Cohort %in% names(E4A_COHORT), E4A_COHORT[Cohort], Cohort))) |>
  merge_v(j = c("Outcome", "Model")) |> valign(j = 1:3, valign = "top", part = "body") |>
  hline(i = e3_rule, border = thin_rule) |>
  span_rows(e3_sec) |>
  align(j = 4:7, align = "center", part = "all") |>
  add_footer_lines(c(
    abbrev_note("AUC", "FY", "HRQOL", "MCS", "PCS"),
    "Values in parentheses are 95% CIs. Development values are optimism-corrected by bootstrap; validation values are for the final models fitted in the development cohort, in the temporal validation cohort by fiscal year of the checkup (DeLong 95% CI for the AUC; Wald 95% CIs for calibration). Calibration in development is shown without CIs (eMethods 5).",
    model_note("checkup", "questionnaire", "direct", "checkup_direct"),
    "Calibration slope <1 indicates predictions that are too extreme, >1 predictions that are too moderate; calibration-in-the-large >0 indicates that risk was underestimated on average.",
    LS_CI_NOTE,
    "Pre-checkup score ≥40: participants with a PCS score (PCS composite) or MCS score (MCS composite) of 40 or higher in the survey before the checkup.",
    OUTCOME_NOTE,
    E4A_NOTE_A
  )) |>
  compose(i = e3_ref, j = "Events/participants, No.", part = "body",
          value = as_paragraph(e3_body$`Events/participants, No.`[e3_ref], as_sup(foot_mark("a")))) |>
  (\(ft) sup_footer(ft, match(E4A_NOTE_A, ft$footer$dataset[[1]])))()
# B: 開発の行と区分の見出し行だけ
e3b_body <- e3_body |> filter(Model == "" | Cohort == "Development (optimism-corrected)") |>
  select(Outcome, Model, all_of(E3B_COLS))
e3b_sec <- which(e3b_body$Model == "")
e3b_rule <- setdiff(which(head(e3b_body$Outcome, -1) != tail(e3b_body$Outcome, -1)), c(e3b_sec, e3b_sec - 1))
ft_e3b <- flextable(e3b_body) |>
  set_header_labels(`Slope in bootstrap samples` = "Calibration slope in bootstrap samples") |>
  merge_v(j = c("Outcome")) |> valign(j = 1, valign = "top", part = "body") |>
  hline(i = e3b_rule, border = thin_rule) |>
  span_rows(e3b_sec) |>
  align(j = 3:6, align = "center", part = "all") |>
  add_footer_lines(c(
    abbrev_note("AUC", "HRQOL", "MCS", "PCS"), "λ indicates the penalty parameter of the ridge regression.",
    "AUC optimism: mean difference between the AUC of each bootstrap model in its bootstrap sample and in the original development data.",
    model_note("checkup", "questionnaire", "direct", "checkup_direct"),
    "Calibration slope <1 indicates predictions that are too extreme, >1 predictions that are too moderate.",
    OUTCOME_NOTE,
    E4B_NOTE_A
  )) |>
  sup_header("Slope in bootstrap samples", "Calibration slope in bootstrap samples") |>
  sup_header("λ in bootstrap samples", "λ in bootstrap samples") |>
  (\(ft) sup_footer(ft, match(E4B_NOTE_A, ft$footer$dataset[[1]])))()
delta_rows <- bind_rows(
  perf_dev$delta |> transmute(outcome, contrast, cohort = "Development (optimism-corrected)",
                              value = fmt_ci(corrected, lo, hi, 3)),
  perf_ext$delta |> filter(set %in% names(E3_SET_LABELS)) |>
    transmute(outcome, contrast, cohort = E3_SET_LABELS[set], value = fmt_ci(estimate, lo, hi, 3))
) |>
  mutate(Outcome = paste0(OUTCOME_LABELS[DOMAIN_OF(outcome)], ", ", TIME_SHORT[TIME_OF(outcome)]),
         Contrast =recode(contrast, E5 = "HRQOL-based − checkup-based", E7 = "Combined − checkup-based",
                           E7_ref = "Combined − HRQOL-based (reference)", E8 = "Checkup-based − questionnaire-based")) |>
  select(Outcome, Contrast, cohort, value) |>
  pivot_wider(names_from = cohort, values_from = value) |>
  select(Outcome, Contrast, `Development (optimism-corrected)`, all_of(unname(E3_SET_LABELS))) |>
  # 該当しない組み合わせ (≈18 months の年度別と ≈6 months) は "—" と書く
  mutate(across(everything(), \(x) fix_minus(replace_na(x, "—"))))
# 検証の列は「Temporal validation」を上の見出し行にまとめ、下の行には集合の違いだけを書く
e4_val_sub <- c(V = "FY2022 and FY2023\ncheckups combined", V_FY2022 = "FY2022 checkup only",
                V_FY2023 = "FY2023 checkup only", V_6m = "At ≈6 months\n(FY2023 checkup)",
                V_pre40 = "Pre-checkup score ≥40\n(FY2022 and FY2023)")
stopifnot(identical(names(e4_val_sub), names(E3_SET_LABELS)))
ft_e4 <- flextable(delta_rows) |>
  set_header_labels(values = setNames(as.list(e4_val_sub), unname(E3_SET_LABELS))) |>
  set_header_labels(`Development (optimism-corrected)` = "Development\n(optimism-corrected)") |>
  add_header_row(values = c("", "", "", "Temporal validation"), colwidths = c(1, 1, 1, 5)) |>
  align(i = 1, align = "center", part = "header") |> align(j = 3:8, align = "center", part = "all") |>
  merge_v(j = "Outcome") |> valign(j = 1, valign = "top", part = "body") |>
  hline(i = which(head(delta_rows$Outcome, -1) != tail(delta_rows$Outcome, -1)), border = thin_rule) |>
  add_footer_lines(c(
    abbrev_note("AUC", "ΔAUC", "FY", "HRQOL", "MCS", "PCS"),
    "Values are ΔAUC (95% CI). ΔAUC >0 indicates a higher AUC for the first-named model. Temporal validation 95% CIs are paired DeLong intervals.",
    "Combined − HRQOL-based (reference): the information that checkup data add to pre-checkup HRQOL.",
    model_note("checkup", "questionnaire", "direct", "checkup_direct"),
    LS_CI_NOTE,
    "Pre-checkup score ≥40: participants with a PCS score (PCS composite) or MCS score (MCS composite) of 40 or higher in the survey before the checkup.",
    "—, not applicable.",
    OUTCOME_NOTE
  ))
# Table 2 の開発での値なので、Table 2 にそろえて健診ベースモデルだけを示す (2026-10-31 変更。以前は HRQOL ベース
# モデルを右に並べていた。見かけの値は予測因子の多いモデルほど楽観的になり、モデル間の比較には向かない)
e4dev_raw <- read_derived("e4_dev_apparent") |> filter(model == "checkup")
# 対象集団の人数と結果の割合 (無作為に抽出したときの PPV) はモデルによらないので、集団のセルに書く
stopifnot(e4dev_raw |> group_by(outcome, group, frac) |>
            summarise(k = n_distinct(prevalence, n_sel + n_unsel), .groups = "drop") |> pull(k) |> max() == 1)
e4dev <- e4dev_raw |>
  arrange(match(DOMAIN_OF(outcome), c("pcs", "mcs")), match(group, c("all", "pre_not_low")), frac) |>
  mutate(Outcome = OUTCOME_LABELS[DOMAIN_OF(outcome)],
         Population = sprintf("%s\nn = %s\nOutcome, %.1f%%",
                              if_else(group == "all", "All eligible", "Pre-checkup score ≥40"),
                              jama_int(n_sel + n_unsel), 100 * prevalence),
         Top = sprintf("Top %d%%", round(100 * frac)),
         sens = sprintf("%.1f", 100 * sensitivity), ppv = sprintf("%.1f", 100 * ppv)) |>
  select(Outcome, Population, Top, sens, ppv)
ft_e5 <- flextable(e4dev) |>
  set_header_labels(Population = "Population", Top = "Selected as high risk",
                    sens = "Sensitivity, %", ppv = "PPV, %") |>
  add_header_row(values = c("", MODEL_LABELS[["checkup"]]), colwidths = c(3, 2)) |>
  merge_v(j = c("Outcome", "Population")) |> valign(j = 1:2, valign = "top", part = "body") |>
  align(j = 3:5, align = "center", part = "all") |> align(i = 1, align = "center", part = "header") |>
  hline(i = seq(3, nrow(e4dev) - 1, by = 3), border = thin_rule) |>
  # Table 2 と同じ順: Abbreviations → 一般の注 → 上付き a (抽出の定義は Table 2 の T2_NOTE_A と同じ)
  add_footer_lines(c(
    abbrev_note("MCS", "PCS", "PPV"),
    "Apparent performance: the final model was applied to the same development data on which it was fitted, so the values are expected to be optimistic. Performance in the temporal validation cohort is shown in Table 2.",
    model_note("checkup"),
    "Sensitivity: proportion of participants with the outcome who were selected. PPV: proportion of selected participants who had the outcome. Both were calculated among participants with a known outcome. Outcome, %: proportion with the outcome among those with a known outcome (the PPV expected if participants were selected at random).",
    "Pre-checkup score ≥40: PCS score (PCS composite) or MCS score (MCS composite) of 40 or higher in the survey before the checkup.",
    OUTCOME_NOTE,
    T2_NOTE_A
  )) |>
  sup_header("Top", "Selected as high risk") |>
  (\(ft) { i <- match(T2_NOTE_A, ft$footer$dataset[[1]]); stopifnot(!is.na(i)); sup_footer(ft, i) })()
# 文字の大きさと書体は、脚注・見出し行を足したあとに最後にかける (先にかけると足した行が既定の 11 pt になる)
tf <- \(ft) ft |> font(fontname = "Arial", part = "all")
# 感度分析 S1・S5 の値を照合用のテキストファイルにまとめる (output/tables/eMethods6_values.txt)。
# S1 の詳細は eTable 8 に示す (2026-10-10 変更。以前は eMethods の本文)
# S1 (IPW): 固定した最終モデルの、重みなし (結果確定者、見かけ) と重みつきの AUC・較正 (§7.7 S1)
s1_rows <- bind_rows(sens$s1_dev, sens$s1_ext) |>
  filter(str_detect(quantity, "^(unw|ipw)\\.(auc|slope|citl)$")) |>
  separate(quantity, into = c("weighting", "stat"), sep = "\\.") |>
  transmute(line = sprintf("S1, %s, %s, %s, %s: %s",
                           if_else(set == "D", "development (apparent)", "temporal validation"),
                           OUTCOME_LABELS[DOMAIN_OF(outcome)],
                           if_else(weighting == "unw", "unweighted (known outcome)", "inverse probability weighted"),
                           recode(stat, auc = "AUC", slope = "calibration slope", citl = "calibration-in-the-large"),
                           fmt_ci(estimate, lo, hi)))
# S5: 罰則なし + 一様縮小。縮小係数、optimism 補正 AUC、E5・E8 の ΔAUC、縮小後のモデルの外部検証での較正 (§7.7 S5)
s5 <- sens$s5
s5_rows <- bind_rows(
  s5$perf |> filter(stat == "auc") |>
    transmute(line = paste0("S5, AUC, ", MODEL_LABELS[model], " (development, optimism-corrected): ",
                            fmt_ci(corrected, lo, hi))),
  s5$delta |> transmute(line = paste0("S5, ΔAUC ", contrast, " (development, optimism-corrected): ",
                                      fmt_ci(corrected, lo, hi, 3))),
  s5$ext |> filter(stat != "auc") |>
    transmute(line = paste0("S5, ", recode(stat, slope = "calibration slope", citl = "calibration-in-the-large"),
                            ", ", MODEL_LABELS[model], " (temporal validation; shrinkage factor ",
                            sprintf("%.2f", shrinkage), "): ", fmt_ci(estimate, lo, hi)))
)
writeLines(uk_text(c(s1_rows$line, s5_rows$line)), file.path(DIR_TABLES, "eMethods6_values.txt"), useBytes = TRUE)
save_tables(list(`eTable 4A. Discrimination and calibration of the checkup-based, questionnaire-based, HRQOL-based, and combined models` = tf(ft_e3),
                 `eTable 4B. Bootstrap internal validation in the development cohort` = tf(ft_e3b)),
            "eTable4", landscape = TRUE)
save_tables(list(`eTable 9. Differences in AUC between models (ΔAUC, 95% CI)` = tf(ft_e4)),
            "eTable9", landscape = TRUE)
save_tables(list(`eTable 6. Identification of high-risk participants in the development cohort (apparent performance; outcome at ≈18 months)` = tf(ft_e5)),
            "eTable6", landscape = TRUE)

# =============================================================================
# eTable 8. 感度分析 S1 (IPW) の詳細
# =============================================================================
# 2026-10-10 変更: 以前は eMethods の本文に書いていた (2026-09-23 決定) が、eMethods を簡潔にするため表に移した。
# 表 1: 固定した最終モデルの、重みなし (結果確定者、見かけ) と重みつきの AUC・較正 (開発と外部検証)
# (外部検証での高リスク者の抽出の重みつきの感度・PPV は、2026-12-22 から本文の Table 2 に並べる。
#  健診ベースモデルだけを示す。HRQOL ベースモデルの値は sens.rds にある)
S1_STATS <- c(auc = "AUC", slope = "Calibration slope", citl = "Calibration-in-the-large")
s1_tab <- bind_rows(sens$s1_dev, sens$s1_ext) |>
  filter(str_detect(quantity, "^(unw|ipw)\\.(auc|slope|citl)$")) |>
  separate(quantity, into = c("weighting", "stat"), sep = "\\.") |>
  mutate(Outcome = OUTCOME_LABELS[DOMAIN_OF(outcome)],
         Cohort = if_else(set == "D", "Development (apparent)", "Temporal validation"),
         Measure = S1_STATS[stat], value = fix_minus(fmt_ci(estimate, lo, hi))) |>
  arrange(match(DOMAIN_OF(outcome), c("pcs", "mcs")), match(set, c("D", "V")), match(stat, names(S1_STATS))) |>
  select(Outcome, Cohort, Measure, weighting, value) |>
  pivot_wider(names_from = weighting, values_from = value)
ft_s1 <- flextable(s1_tab, col_keys = c("Outcome", "Cohort", "Measure", "unw", "ipw")) |>
  set_header_labels(unw = "Unweighted (95% CI)", ipw = "Inverse probability weighted (95% CI)") |>
  merge_v(j = c("Outcome", "Cohort")) |> valign(j = 1:2, valign = "top", part = "body") |>
  align(j = 4:5, align = "center", part = "all") |>
  hline(i = seq(3, nrow(s1_tab) - 1, by = 3), border = thin_rule) |>
  add_footer_lines(c(
    "Abbreviations: AUC, area under the receiver operating characteristic curve; MCS, mental component summary; PCS, physical component summary.",
    "The final models were applied without refitting. Unweighted: participants with known outcomes; in development, this is the apparent performance of the final model.",
    "Inverse probability weighted: participants whose outcome was determined by registry events had a weight of 1; survey respondents without registry events, the inverse of their estimated probability of response (truncated at the 99th percentile); nonrespondents and all participants who relocated, including those with an event before relocation, 0 (eMethods 11).",
    "95% CIs: bootstrap percentile intervals from 1000 samples (stratified by fiscal year in temporal validation), repeating the response model and truncation in each sample. Unweighted estimates in temporal validation are those in eTable 4; their 95% CIs differ slightly because eTable 4 uses DeLong (AUC) and Wald (calibration) intervals.",
    OUTCOME_NOTE
  ))
# 2026-12-22 変更: 重みつきの高リスク者の抽出 (以前の eTable 8B) は本文の Table 2 に移した。
# 表 2 (新しい eTable 8B): 感度分析 S6。健診前の SF-8 がない人を含めた外部検証コホートでの健診ベースモデルの性能
# (11_s6_no_pre_sf8.R)。重みなしと IPW (回答確率のモデルに健診前の PCS・MCS を入れない)
s6 <- read_derived("s6_no_pre_sf8")
if (isTRUE(attr(s6, "meta")$test_mode)) warning("s6_no_pre_sf8 は TEST_MODE で作られています", call. = FALSE)
s6_cnt <- s6$counts |> filter(outcome == "y_pcs_18m")
s6_n <- \(set, col) s6_cnt[[col]][s6_cnt$set == set]
S6_COHORT <- c(
  Vx = sprintf("Expanded validation cohort\n(n = %s; outcome unknown, %s)", jama_int(s6_n("Vx", "n")), jama_int(s6_n("Vx", "unknown"))),
  added = sprintf("Participants without a pre-checkup SF-8 score\n(n = %s; outcome unknown, %s)",
                  jama_int(s6_n("added", "n")), jama_int(s6_n("added", "unknown"))))
s6_tab <- s6$perf |>
  filter(set %in% names(S6_COHORT), quantity != "ipw_ok") |>
  mutate(weighting = str_extract(quantity, "^(unw|ipw)"),
         key = str_remove(quantity, "^(unw|ipw)[._]"),
         is_e4 = str_starts(key, "e4"),
         frac = if_else(is_e4, as.numeric(str_extract(key, "(?<=\\|)[0-9.]+(?=\\|)")), NA_real_),
         stat = if_else(is_e4, str_extract(key, "[a-z]+$"), key),
         Measure = case_when(!is_e4 ~ S1_STATS[stat],
                             stat == "sensitivity" ~ sprintf("Sensitivity, top %d%%, %%", round(100 * frac)),
                             .default = sprintf("PPV, top %d%%, %%", round(100 * frac))),
         value = fix_minus(if_else(is_e4, fmt_pct_ci(estimate, lo, hi), fmt_ci(estimate, lo, hi))),
         Outcome = OUTCOME_LABELS[DOMAIN_OF(outcome)], Cohort = S6_COHORT[set]) |>
  arrange(match(DOMAIN_OF(outcome), c("pcs", "mcs")), match(set, names(S6_COHORT)), is_e4,
          match(stat, c(names(S1_STATS), "sensitivity", "ppv")), frac) |>
  select(Outcome, Cohort, Measure, weighting, value) |>
  pivot_wider(names_from = weighting, values_from = value)
stopifnot(!anyNA(s6_tab), nrow(s6_tab) == 2 * (9 + 3))
s6_blocks <- cumsum(rle(paste(s6_tab$Outcome, s6_tab$Cohort))$lengths)
ft_s6 <- flextable(s6_tab, col_keys = c("Outcome", "Cohort", "Measure", "unw", "ipw")) |>
  set_header_labels(unw = "Unweighted (95% CI)", ipw = "Inverse probability weighted (95% CI)") |>
  merge_v(j = c("Outcome", "Cohort")) |> valign(j = 1:2, valign = "top", part = "body") |>
  align(j = 4:5, align = "center", part = "all") |>
  hline(i = head(s6_blocks, -1), border = thin_rule) |>
  add_footer_lines(c(
    abbrev_note("AUC", "FY", "MCS", "PCS", "PPV", "SF-8"),
    sprintf("Sensitivity analysis S6 (eMethods 11). The checkup-based model does not use pre-checkup SF-8 scores, so the final model was applied without refitting to an expanded validation cohort: FY2022 and FY2023 checkup participants who met all eligibility criteria except a pre-checkup SF-8 score and were never in the development cohort (FY2022, %s; FY2023, %s). It comprises the temporal validation cohort (n = %s) and %s participants without a pre-checkup SF-8 score (%s had not returned the pre-checkup survey and %s had returned it without a computable score).",
            jama_int(s6_n("Vx", "n_fy2022")), jama_int(s6_n("Vx", "n_fy2023")), jama_int(s6_n("V", "n")),
            jama_int(s6_n("added", "n")), jama_int(s6_n("added", "pre_not_returned")),
            jama_int(s6_n("added", "pre_returned_noscore"))),
    sprintf("Participants with known outcomes: expanded validation cohort, %s (PCS composite, %s events; MCS composite, %s events); participants without a pre-checkup SF-8 score, %s (%s and %s events).",
            jama_int(s6_n("Vx", "n_known")), jama_int(s6_n("Vx", "events")),
            jama_int(s6$counts$events[s6$counts$set == "Vx" & s6$counts$outcome == "y_mcs_18m"]),
            jama_int(s6_n("added", "n_known")), jama_int(s6_n("added", "events")),
            jama_int(s6$counts$events[s6$counts$set == "added" & s6$counts$outcome == "y_mcs_18m"])),
    "Unweighted: participants with known outcomes. Inverse probability weighted: as in eTable 8A, except that the response model included age, sex, the checkup questionnaire items, and checkup measurements but not pre-checkup scores, and was estimated within each cohort shown.",
    "Sensitivity and PPV: selection of the top 10%, 20%, or 30% of predicted risk among all participants in the expanded validation cohort, as in Table 2.",
    "95% CIs: bootstrap percentile intervals from 1000 samples stratified by fiscal year, repeating the response model and truncation in each sample.",
    OUTCOME_NOTE
  ))
save_tables(list(`eTable 8A. Discrimination and calibration with inverse probability weighting (sensitivity analysis S1)` = tf(ft_s1),
                 `eTable 8B. Performance of the checkup-based model in a validation cohort including participants without a pre-checkup SF-8 score (sensitivity analysis S6)` = tf(ft_s6)),
            "eTable8", landscape = TRUE)

# =============================================================================
# eTable 2. 結果が確定した人と結果不明の人の比較
# =============================================================================
etbl4 <- read_derived("etbl4")
# 開発と外部検証を横に並べて 1 つの表にする (行は変数・水準で対応させる)
e6_key <- c("variable", "row_type", "label")
stopifnot(identical(etbl4$D$body[e6_key], etbl4$V$body[e6_key]))
e6_body <- etbl4$D$body |>
  rename(D_known = stat_1, D_unknown = stat_2) |>
  bind_cols(etbl4$V$body |> select(V_known = stat_1, V_unknown = stat_2)) |>
  summary_rows(c("D_known", "D_unknown", "V_known", "V_unknown"))
e6_n <- \(s, g) paste0(g, " outcome\n(n = ", jama_int(etbl4[[s]]$n[[g]]), ")")
ft_e6 <- summary_flextable(e6_body) |>
  set_header_labels(label = "Characteristic",
                    D_known = e6_n("D", "Known"), D_unknown = e6_n("D", "Unknown"),
                    V_known = e6_n("V", "Known"), V_unknown = e6_n("V", "Unknown")) |>
  add_header_row(values = c("Characteristic", "Development, No. (%)", "Temporal validation, No. (%)"),
                 colwidths = c(1, 2, 2)) |>
  merge_v(j = 1, part = "header") |>
  align(i = 1, part = "header", align = "center") |>
  add_footer_lines("Unknown outcome at approximately 18 months: no SF-8 score and neither care-need level ≥3 nor death by March 31 of the outcome survey year, or relocation out of the city without a prior event (eMethods 10).") |>
  font(fontname = "Arial", part = "all")
# eTable 2A (2026-12-22 追加): 変数ごとの欠測の人数 (06 の missing_desc)。1 人も欠測のない変数は行を省き、脚注に書く
miss <- read_derived("missing_desc")
MISS_LABELS <- c(pre_not_returned = "Survey not returned",
                 pre_returned_noscore = "Survey returned without a computable SF-8 score",
                 any_item = "Any item missing", any_measurement = "Any measurement missing",
                 sex = "Sex", egfr = "Serum creatinine (for eGFR)")
MISS_BLOCKS <- c(pre = "Pre-checkup survey", qmcoo = "Questionnaire for Medical Checkup of Old-Old (QMCOO)",
                 checkup = "Checkup measurements")
miss_n <- miss |> distinct(fy, n)
miss_none <- miss |> group_by(variable) |> filter(all(n_missing == 0)) |> pull(variable) |> unique()
stopifnot(setequal(miss_none, c("sex", "smoke")))   # 脚注の文と合わせる
miss_wide <- miss |>
  filter(!variable %in% miss_none) |>
  mutate(label = if_else(variable %in% names(MISS_LABELS), MISS_LABELS[variable],
                         str_remove(VAR_LABELS[variable], ", [^,]*$")),
         value = sprintf("%s (%.1f)", jama_int(n_missing), 100 * n_missing / n)) |>
  select(block, label, fy, value) |>
  pivot_wider(names_from = fy, values_from = value)
stopifnot(!anyNA(miss_wide))
miss_body <- add_sections(miss_wide |> select(label, FY2020, FY2022, FY2023), sec = MISS_BLOCKS[miss_wide$block])
ft_miss <- flextable(miss_body) |>
  set_header_labels(values = c(list(label = "Variable"),
                               setNames(as.list(sprintf("%s\n(n = %s)", miss_n$fy, jama_int(miss_n$n))), miss_n$fy))) |>
  add_header_row(values = c("Variable", "Participants with the variable missing, No. (%)"), colwidths = c(1, 3)) |>
  merge_v(j = 1, part = "header") |>
  align(j = 2:4, align = "center", part = "all") |>
  span_rows(attr(miss_body, "section_i")) |>
  add_footer_lines(c(
    abbrev_note("eGFR", "FY", "QMCOO", "SF-8"),
    "Denominators: Sukagawa Study members who attended the checkup at 75 years or older and had a QMCOO record in each fiscal year, before the other eligibility criteria were applied. Participants could attend in more than 1 fiscal year. Counts are not mutually exclusive; eFigure 2 shows the same participants classified hierarchically.",
    "Pre-checkup survey: the most recent March survey before the checkup that included the SF-8 (March 2020 for FY2020; March 2022 for FY2022 and FY2023). The SF-8 score was not computable when any SF-8 item was missing.",
    "Sex and smoking (Q12) had no missing values. Outcome status at approximately 18 months is shown in eFigure 2 and eTable 2B."
  )) |>
  font(fontname = "Arial", part = "all")
save_tables(list(`eTable 2A. Missing data in pre-checkup SF-8 scores and predictors among checkup participants` = ft_miss,
                 `eTable 2B. Participants with known and unknown outcomes (PCS composite, ≈18 months) in the development and temporal validation cohorts` = ft_e6),
            "eTable2")

# =============================================================================
# eTable 11. 複合アウトカムの構成要素ごとの判別能 (E9, §7.5)
# =============================================================================
# 約 1 年半後の PCS 複合・MCS 複合で推定したモデル (健診・健診前 HRQOL・統合) の AUC と ΔAUC を、
# 2 つの構成要素 ((a) 低い HRQOL、(b) 要介護 3 以上・死亡) ごとに示す。
# 開発は同じ bootstrap 標本で optimism 補正した値、外部検証は V (年度を統合) の値。
# 複合アウトカムの値は eTable 4・eTable 9 と重なるので示さない (2026-10-31。以前は参考の行として示した)
E9_MODELS <- c("checkup", "direct", "checkup_direct")
E9_CONTRASTS <- c(E5 = "ΔAUC, HRQOL-based − checkup-based", E7 = "ΔAUC, combined − checkup-based")
e9_comp_label <- function(comp, dom) {
  sc <- toupper(dom)
  recode(comp, composite = "Composite outcome",
         low_hrqol = paste0("(a) ", sc, " <40 among participants alive without care-need level ≥3 who had an SF-8 score"),
         ltc3_death = "(b) Care-need level ≥3 or death")
}
e9_auc <- bind_rows(
  perf_dev$comp |> filter(model %in% E9_MODELS) |>
    transmute(outcome, component, row = model, cohort = "dev", value = fmt_ci(corrected, lo, hi), n, events),
  perf_ext$comp |> filter(model %in% E9_MODELS) |>
    transmute(outcome, component, row = model, cohort = "val", value = fmt_ci(estimate, lo, hi), n, events)
)
e9_delta <- bind_rows(
  perf_dev$comp_delta |> transmute(outcome, component, row = contrast, cohort = "dev",
                                   value = fmt_ci(corrected, lo, hi, 3)),
  perf_ext$comp_delta |> transmute(outcome, component, row = contrast, cohort = "val",
                                   value = fmt_ci(estimate, lo, hi, 3))
)
# 外部検証の較正: 構成要素の換算前と換算後 (Gondrie らの方法)
e9_cal <- perf_ext$comp_cal |> filter(model %in% E9_MODELS) |>
  transmute(outcome, component, row = model, col = paste0(stat, "_", version), value = fmt_ci(estimate, lo, hi)) |>
  pivot_wider(names_from = col, values_from = value)
# 構成要素の対象の人数とイベント数 (モデルによらないので、構成要素のセルに書く)
e9_n <- e9_auc |> distinct(outcome, component, cohort, n, events)
stopifnot(!anyDuplicated(select(e9_n, outcome, component, cohort)))
e9_n <- e9_n |>
  mutate(txt = sprintf("%s n = %s (%s events)", if_else(cohort == "dev", "Development", "Validation"),
                       jama_int(n), jama_int(events))) |>
  group_by(outcome, component) |>
  summarise(n_txt = paste(txt[order(cohort)], collapse = "\n"), .groups = "drop") |>
  left_join(perf_ext$comp_k |> select(outcome, component, k), by = c("outcome", "component")) |>
  mutate(n_txt = if_else(is.na(k), n_txt, sprintf("%s\nConversion factor k = %.2f", n_txt, k)))
e9_body <- bind_rows(select(e9_auc, -n, -events), e9_delta) |>
  pivot_wider(names_from = cohort, values_from = value) |>
  left_join(e9_cal, by = c("outcome", "component", "row")) |>
  left_join(e9_n, by = c("outcome", "component")) |>
  arrange(match(DOMAIN_OF(outcome), c("pcs", "mcs")),
          match(component, c("low_hrqol", "ltc3_death")),
          match(row, c(E9_MODELS, names(E9_CONTRASTS)))) |>
  # 較正は換算後の値だけを示す (換算前は複合アウトカムのリスクをそのまま使うので
  # 過大になるのが当然で、示す必要がない。2026-10-31)
  transmute(Outcome = paste0("Models for the ", OUTCOME_LABELS[DOMAIN_OF(outcome)]),
            Component = paste0(e9_comp_label(component, DOMAIN_OF(outcome)), "\n", n_txt),
            Model = if_else(row %in% names(E9_CONTRASTS), E9_CONTRASTS[row], MODEL_LABELS[row]),
            Development = dev, Validation = val, citl = citl_adapted, slope = slope_adapted) |>
  mutate(across(everything(), \(x) fix_minus(replace_na(x, "—"))))
stopifnot(nrow(e9_body) == 2 * 2 * (length(E9_MODELS) + length(E9_CONTRASTS)))
# モデルを推定したアウトカム (PCS 複合・MCS 複合) は列ではなく、表全体にまたがる見出し行にする (2026-10-31)
e9_tab <- split(e9_body, factor(e9_body$Outcome, levels = unique(e9_body$Outcome))) |>
  map_dfr(\(d) bind_rows(tibble(Component = sub("^Models for", "Models fitted for", d$Outcome[1])),
                         select(d, -Outcome))) |>
  mutate(across(everything(), \(x) replace_na(x, "")))
e9_sec <- which(e9_tab$Model == "")
e9_rule <- setdiff(which(head(e9_tab$Component, -1) != tail(e9_tab$Component, -1)), c(e9_sec, e9_sec - 1))
ft_e7 <- flextable(e9_tab) |>
  set_header_labels(Component = "Outcome evaluated", Model = "Model or contrast",
                    Development = "Development\n(optimism-corrected)", Validation = "Temporal validation",
                    citl = "Calibration-in-the-large", slope = "Calibration slope") |>
  add_header_row(values = c("", "AUC or ΔAUC", "Calibration (temporal validation)"), colwidths = c(2, 2, 2)) |>
  align(i = 1, align = "center", part = "header") |>
  merge_v(j = "Component") |> valign(j = 1, valign = "top", part = "body") |>
  align(j = 3:6, align = "center", part = "all") |>
  hline(i = e9_rule, border = thin_rule) |>
  span_rows(e9_sec) |>
  add_footer_lines(c(
    abbrev_note("AUC", "ΔAUC", "HRQOL", "MCS", "PCS", "SF-8"),
    "Values are AUC or ΔAUC (95% CI). ΔAUC >0 indicates a higher AUC for the first-named model. Values for the composite outcome are shown in eTable 4 (AUC and calibration) and eTable 9 (ΔAUC).",
    "Models were fitted for the composite outcome at ≈18 months (poor HRQOL, care-need level ≥3, or death) and were not refitted for each component. Development values are optimism-corrected using the same bootstrap samples as for the composite outcome (location-shifted 95% CI); temporal validation values are for the final models (DeLong 95% CI; paired DeLong for ΔAUC).",
    model_note("checkup", "direct", "checkup_direct"),
    LS_CI_NOTE,
    "Components, among participants with a known composite outcome: (a) a score <40 among those alive without care-need level ≥3 who had an SF-8 score (conditional on survival, not reaching care-need level ≥3, and survey response); (b) care-need level ≥3 or death among all.",
    "In component (a), the HRQOL-based and combined models share the SF-8 measurement with the outcome, which may favor these models.",
    "Calibration slope <1 indicates predictions that are too extreme, >1 predictions that are too moderate; calibration-in-the-large >0 indicates that risk was underestimated on average. —, not applicable.",
    OUTCOME_NOTE,
    "For the components, predicted risks p of the composite outcome were converted to component-specific risks, 1 − (1 − p)^k, where k is the incidence of the component divided by that of the composite outcome in the development cohort (eMethods 13; an approximation of the original Cox-model method). Calibration for (a) was assessed among all participants with a known composite outcome, counting those who reached care-need level ≥3 or died without a score <40 as nonevents. Conversion does not change the AUC; calibration was not assessed in development, where k was estimated."
  )) |>
  font(fontname = "Arial", part = "all") |>
  sup_header("citl", "Calibration-in-the-large") |> sup_header("slope", "Calibration slope") |>
  # 脚注 a (換算の定義) は行番号ではなく本文で探す (脚注の行が増減してもずれないように)。
  # 式の指数 k も上付きにする
  (\(ft) { i <- grep("^For the components, predicted risks p", ft$footer$dataset[[1]]); stopifnot(length(i) == 1)
           sup_powers(ft, i, 1, part = "footer", mark = "a") })() |>
  font(fontname = "Arial", part = "all")
save_tables(list(`eTable 11. Discrimination and calibration for each component of the composite outcome (≈18 months)` = ft_e7),
            "eTable11", landscape = TRUE, min_w = c(Component = 2.2, Model = 1.6))   # 構成要素の説明と "Checkup-based model" を読みやすく

# =============================================================================
# eTable 12. 健診前 PCS と MCS の上乗せ (E10, §7.5。10_e10_pcs_mcs.R)
# =============================================================================
# 健診ベースモデルに健診前の PCS だけ・MCS だけを加えたモデルの AUC と ΔAUC を、複合アウトカムと
# 構成要素ごとに示す。健診ベースモデルと統合モデルの AUC は eTable 4 (複合アウトカム) と eTable 11 (構成要素) にある
e10 <- read_derived("e10_pcs_mcs")
E10_LABELS <- c(checkup_pcs = "Checkup + PCS model", checkup_mcs = "Checkup + MCS model",
                E10_pcs = "ΔAUC, checkup + PCS − checkup-based", E10_mcs = "ΔAUC, checkup + MCS − checkup-based",
                E10_mcs_given_pcs = "ΔAUC, combined − checkup + PCS", E10_pcs_given_mcs = "ΔAUC, combined − checkup + MCS")
E10_COLS <- c(dev = "dev", V = "val", V_FY2022 = "fy22", V_FY2023 = "fy23")
e10_cells <- bind_rows(
  e10$perf_dev |> filter(stat == "auc", model %in% names(E10_LABELS)) |>
    transmute(outcome, component = "composite", row = model, col = "dev", value = fmt_ci(corrected, lo, hi), n, events),
  e10$comp_dev |> filter(model %in% names(E10_LABELS)) |>
    transmute(outcome, component, row = model, col = "dev", value = fmt_ci(corrected, lo, hi), n, events),
  e10$perf_ext |> filter(stat == "auc", model %in% names(E10_LABELS)) |>
    transmute(outcome, component = "composite", row = model, col = E10_COLS[set], value = fmt_ci(estimate, lo, hi), n, events),
  e10$comp_ext |> filter(model %in% names(E10_LABELS)) |>
    transmute(outcome, component, row = model, col = "val", value = fmt_ci(estimate, lo, hi), n, events),
  e10$delta_dev |> filter(contrast %in% names(E10_LABELS)) |>
    transmute(outcome, component = "composite", row = contrast, col = "dev", value = fmt_ci(corrected, lo, hi, 3)),
  e10$comp_delta_dev |> filter(contrast %in% names(E10_LABELS)) |>
    transmute(outcome, component, row = contrast, col = "dev", value = fmt_ci(corrected, lo, hi, 3)),
  e10$delta_ext |> filter(contrast %in% names(E10_LABELS)) |>
    transmute(outcome, component = "composite", row = contrast, col = E10_COLS[set], value = fmt_ci(estimate, lo, hi, 3)),
  e10$comp_delta_ext |> filter(contrast %in% names(E10_LABELS)) |>
    transmute(outcome, component, row = contrast, col = "val", value = fmt_ci(estimate, lo, hi, 3))
)
# 対象の人数とイベント数 (開発と外部検証 [年度を統合])。モデルによらないので、構成要素のセルに書く
e10_n <- e10_cells |> filter(!is.na(n), col %in% c("dev", "val")) |> distinct(outcome, component, col, n, events)
stopifnot(!anyDuplicated(select(e10_n, outcome, component, col)))
e10_n <- e10_n |>
  mutate(txt = sprintf("%s n = %s (%s events)", if_else(col == "dev", "Development", "Validation"),
                       jama_int(n), jama_int(events))) |>
  group_by(outcome, component) |>
  summarise(n_txt = paste(txt[order(col)], collapse = "\n"), .groups = "drop")
e10_body <- e10_cells |>
  select(-n, -events) |>
  pivot_wider(names_from = col, values_from = value) |>
  left_join(e10_n, by = c("outcome", "component")) |>
  arrange(match(DOMAIN_OF(outcome), c("pcs", "mcs")),
          match(component, c("composite", "low_hrqol", "ltc3_death")), match(row, names(E10_LABELS))) |>
  transmute(Outcome = paste0("Models for the ", OUTCOME_LABELS[DOMAIN_OF(outcome)]),
            Component = paste0(e9_comp_label(component, DOMAIN_OF(outcome)), "\n", n_txt),
            Model = E10_LABELS[row], Development = dev, Validation = val, FY2022 = fy22, FY2023 = fy23) |>
  mutate(across(everything(), \(x) fix_minus(replace_na(x, "—"))))
stopifnot(nrow(e10_body) == 2 * 3 * length(E10_LABELS))
# eTable 11 と同じく、モデルを推定したアウトカムは見出し行にする (2026-10-31)
e10_tab <- split(e10_body, factor(e10_body$Outcome, levels = unique(e10_body$Outcome))) |>
  map_dfr(\(d) bind_rows(tibble(Component = sub("^Models for", "Models fitted for", d$Outcome[1])),
                         select(d, -Outcome))) |>
  mutate(across(everything(), \(x) replace_na(x, "")))
e10_sec <- which(e10_tab$Model == "")
e10_rule <- setdiff(which(head(e10_tab$Component, -1) != tail(e10_tab$Component, -1)), c(e10_sec, e10_sec - 1))
ft_e10 <- flextable(e10_tab) |>
  set_header_labels(Component = "Outcome evaluated", Model = "Model or contrast",
                    Development = "Development\n(optimism-corrected)", Validation = "FY2022 and FY2023\ncombined",
                    FY2022 = "FY2022 checkup only", FY2023 = "FY2023 checkup only") |>
  add_header_row(values = c("", "AUC or ΔAUC", "Temporal validation"), colwidths = c(2, 1, 3)) |>
  align(i = 1, align = "center", part = "header") |>
  merge_v(j = "Component") |> valign(j = 1, valign = "top", part = "body") |>
  align(j = 3:6, align = "center", part = "all") |>
  hline(i = e10_rule, border = thin_rule) |>
  span_rows(e10_sec) |>
  add_footer_lines(c(
    abbrev_note("AUC", "ΔAUC", "FY", "MCS", "PCS", "SF-8"),
    "Values are AUC or ΔAUC (95% CI). ΔAUC >0 indicates a higher AUC for the first-named model. The checkup + PCS and checkup + MCS models added the pre-checkup PCS or MCS score, respectively, to the predictors of the checkup-based model. AUCs of the checkup-based and combined models are shown in eTable 4 (composite outcome) and eTable 11 (components).",
    model_note("checkup", "checkup_direct"),
    "Models, 95% CIs, and components (a) and (b) as in eTable 11, with the same bootstrap samples for all models; components were evaluated in the combined temporal validation cohort only.",
    "Adding the score of the same domain as the outcome (PCS for the PCS composite, MCS for the MCS composite) shares the SF-8 measurement with the outcome, which may favor that model. In the FY2023 checkup cohort, the pre-checkup SF-8 score was from 1 year earlier than in the other cohorts (eMethods 2). —, not estimated.",
    OUTCOME_NOTE
  )) |>
  font(fontname = "Arial", part = "all")
save_tables(list(`eTable 12. Discrimination after adding the pre-checkup PCS or MCS score to the checkup-based model (≈18 months)` = ft_e10),
            "eTable12", landscape = TRUE, min_w = c(Component = 2.2, Model = 1.6))

# =============================================================================
# eTable 10. HRQOL ベース・統合モデルによる高リスク者の抽出 (探索的解析。E4 の HRQOL ベースモデルと、04 の 5b の post hoc)
# =============================================================================
# HRQOL ベース・統合モデルの感度・陽性的中率と、健診ベースモデルとの差 (E5・E7、パーセントポイント)。
# 健診ベースモデルの値は Table 2。本文の Results で引用する (2026-10-27)。post hoc であることは eMethods 9 に書く。
# 2026-10-31 変更: HRQOL ベースモデルの値を Table 2 から移し、モデルごとに値と差を並べた
e4_delta <- read_derived("e4_delta")
e12_direct <- tbl2 |> filter(model == "direct") |>
  transmute(outcome, group, frac,
            direct_sensitivity = fmt_ci(100 * sensitivity, 100 * sens_lo, 100 * sens_hi, 1),
            direct_ppv = fmt_ci(100 * ppv, 100 * ppv_lo, 100 * ppv_hi, 1))
# 対象集団の人数と結果の割合は Table 2 と同じ書き方にする (モデルによらない)
e12_pop <- tbl2 |> filter(model == "checkup") |>
  transmute(outcome, group, frac,
            Population = sprintf("%s\nn = %s\n(outcome unknown, %s)\nOutcome, %.1f%%",
                                 if_else(group == "all", "All eligible", "Pre-checkup score ≥40"),
                                 jama_int(n_sel + n_unsel), jama_int(n_sel_unknown + n_unsel_unknown), 100 * prevalence),
            Top = sprintf("Top %d%%\n(n = %s)", round(100 * frac), jama_int(n_sel)))
e12_body <- e4_delta |>
  mutate(col = paste(if_else(kind == "model", model1, contrast), measure, sep = "_"),
         value = fmt_ci(100 * estimate, 100 * lo, 100 * hi, 1)) |>
  select(outcome, group, frac, col, value) |>
  pivot_wider(names_from = col, values_from = value) |>
  left_join(e12_direct, by = c("outcome", "group", "frac")) |>
  left_join(e12_pop, by = c("outcome", "group", "frac")) |>
  arrange(match(DOMAIN_OF(outcome), c("pcs", "mcs")), match(group, c("all", "pre_not_low")), frac) |>
  transmute(Outcome = OUTCOME_LABELS[DOMAIN_OF(outcome)], Population, Top,
            direct_sensitivity, direct_ppv, E5_sensitivity, E5_ppv,
            checkup_direct_sensitivity, checkup_direct_ppv, E7_sensitivity, E7_ppv) |>
  mutate(across(everything(), fix_minus))
stopifnot(nrow(e12_body) == 12, !anyNA(e12_body))
E12_NOTE_A <- T2_NOTE_A
e12_hdr <- list(sensitivity = "Sensitivity, %\n(95% CI)", ppv = "PPV, %\n(95% CI)")
ft_e12 <- flextable(e12_body) |>
  set_header_labels(values = c(
    list(Top = "Selected as high risk",
         E5_sensitivity = "Δ Sensitivity\n(95% CI)", E5_ppv = "Δ PPV\n(95% CI)",
         E7_sensitivity = "Δ Sensitivity\n(95% CI)", E7_ppv = "Δ PPV\n(95% CI)"),
    setNames(e12_hdr, paste0("direct_", names(e12_hdr))),
    setNames(e12_hdr, paste0("checkup_direct_", names(e12_hdr))))) |>
  add_header_row(values = c("", MODEL_LABELS[["direct"]], MODEL_LABELS[["checkup_direct"]]), colwidths = c(3, 4, 4)) |>
  merge_v(j = c("Outcome", "Population")) |> valign(j = 1:2, valign = "top", part = "body") |>
  align(j = 3:11, align = "center", part = "all") |> align(i = 1, align = "center", part = "header") |>
  hline(i = seq(3, nrow(e12_body) - 1, by = 3), border = thin_rule) |>
  add_footer_lines(c(
    abbrev_note("HRQOL", "MCS", "PCS", "PPV"),
    "Temporal validation cohort (exploratory analyses). Sensitivity and PPV of the checkup-based model are shown in Table 2. Δ: difference from the checkup-based model (model named above minus checkup-based model), in percentage points.",
    model_note("checkup", "direct", "checkup_direct"),
    sprintf("Sensitivity and PPV were calculated among participants with known outcomes. 95%% CIs: bootstrap percentile intervals from %d samples stratified by fiscal year (the same samples as in Table 2); in each sample, the selection threshold was recomputed for each model and the difference was calculated within the sample.", e4_delta$n_boot[1]),
    "Because the number of selected participants with unknown outcomes differs between models, differences in sensitivity and PPV partly reflect differences in the number of selected participants with known outcomes.",
    "Pre-checkup score ≥40: PCS score (PCS composite) or MCS score (MCS composite) of 40 or higher in the survey before the checkup.",
    OUTCOME_NOTE,
    E12_NOTE_A
  )) |>
  sup_header("Top", "Selected as high risk") |>
  (\(ft) { i <- match(E12_NOTE_A, ft$footer$dataset[[1]]); stopifnot(!is.na(i)); sup_footer(ft, i) })() |>
  tf() |>
  paginate(group = "Population", group_def = "rle")
save_tables(list(`eTable 10. Identification of high-risk participants by the HRQOL-based and combined models in the temporal validation cohort (outcome at ≈18 months)` = ft_e12),
            "eTable10", landscape = TRUE)

# =============================================================================
# eTable 7. 性別ごとの主たる結果 (外部検証、約 1 年半後。08_by_sex.R)
# =============================================================================
# JAMA Network の投稿規定 (主なアウトカムを性別ごとに示す) に合わせた記述的な提示。
# 抽出の閾値は男女合わせた全適格者で決め、感度と陽性的中率を性別ごとに集計する
by_sex <- read_derived("by_sex")
e8_perf <- by_sex$perf |>
  mutate(val = if_else(stat == "auc", fmt_ci(estimate, lo, hi), fmt_ci(estimate, lo, hi))) |>
  select(outcome, sex, stat, val, n, events) |>
  pivot_wider(names_from = stat, values_from = val)
e8_e4 <- by_sex$e4 |>
  mutate(val = paste0(fmt_pct_ci(sensitivity, sens_lo, sens_hi), "\n", fmt_pct_ci(ppv, ppv_lo, ppv_hi)),
         frac = paste0("top", round(100 * frac))) |>
  select(outcome, sex, frac, val) |>
  pivot_wider(names_from = frac, values_from = val)
e8_body <- e8_perf |>
  left_join(e8_e4, by = c("outcome", "sex")) |>
  arrange(match(DOMAIN_OF(outcome), c("pcs", "mcs")), sex) |>
  transmute(Outcome = OUTCOME_LABELS[DOMAIN_OF(outcome)], Sex = sex,
            Events = sprintf("%s/%s (%.1f)", jama_int(events), jama_int(n), 100 * events / n),
            AUC = auc, Slope = slope, CITL = citl, top10, top20, top30) |>
  mutate(across(everything(), fix_minus))
ft_e8 <- flextable(e8_body) |>
  set_header_labels(Outcome = "Outcome", Sex = "Sex",
                    Events = "Events/participants with\nknown outcome, No. (%)",
                    AUC = "AUC (95% CI)", Slope = "Calibration slope\n(95% CI)",
                    CITL = "Calibration-in-the-large\n(95% CI)",
                    top10 = "Top 10%", top20 = "Top 20%", top30 = "Top 30%") |>
  add_header_row(values = c("Outcome", "Sex", "Events/participants with\nknown outcome, No. (%)",
                            "Discrimination and calibration", "Sensitivity and PPV, % (95% CI)"),
                 colwidths = c(1, 1, 1, 3, 3)) |>
  merge_v(j = 1:3, part = "header") |>
  merge_v(j = "Outcome") |> valign(j = 1, valign = "top", part = "body") |>
  align(j = 3:9, align = "center", part = "all") |> align(i = 1, align = "center", part = "header") |>
  hline(i = 2, border = thin_rule) |>
  add_footer_lines(c(
    "Abbreviations: AUC, area under the receiver operating characteristic curve; FY, fiscal year; MCS, mental component summary; PCS, physical component summary; PPV, positive predictive value.",
    "Differences between sexes were not tested.",
    "Checkup-based model (final model, coefficients fixed) applied to the temporal validation cohort (FY2022 and FY2023 checkups combined). AUC, DeLong 95% CI; calibration slope and calibration-in-the-large, Wald 95% CI.",
    model_note("checkup"),
    "Sensitivity and PPV (first and second line in each cell): participants in the top 10%, 20%, or 30% of predicted risk among all eligible participants of both sexes were selected as high risk, as at the checkup; sensitivity and PPV were then calculated within each sex among participants with known outcomes. 95% CIs: bootstrap percentile (stratified by fiscal year; threshold recomputed in each sample).",
    OUTCOME_NOTE
  )) |>
  font(fontname = "Arial", part = "all")
save_tables(list(`eTable 7. Performance of the checkup-based model by sex in the temporal validation cohort (≈18 months)` = ft_e8),
            "eTable7", landscape = TRUE)

# =============================================================================
# eTable 5. 外部検証での再較正 (09_recalibration.R)
# =============================================================================
recal <- read_derived("recal")
e9_coef <- recal$coef |>
  mutate(val = fmt_ci(estimate, lo, hi)) |>
  select(outcome, term, val) |>
  pivot_wider(names_from = term, values_from = val)
e9_perf <- recal$perf |>
  mutate(val = fmt_ci(estimate, lo, hi),
         key = paste(if_else(version == "Original", "orig", "recal"), stat, sep = "_")) |>
  select(outcome, group, key, val) |>
  pivot_wider(names_from = key, values_from = val)
e9_body <- e9_perf |>
  left_join(e9_coef, by = "outcome") |>
  arrange(match(DOMAIN_OF(outcome), c("pcs", "mcs")), match(group, c("All", "Female", "Male"))) |>
  mutate(intercept = if_else(group == "All", intercept, "—"), slope = if_else(group == "All", slope, "—")) |>
  transmute(Outcome = OUTCOME_LABELS[DOMAIN_OF(outcome)],
            Participants = recode(group, All = "All", Female = "Female", Male = "Male"),
            intercept, slope, orig_slope, orig_citl, recal_slope, recal_citl) |>
  mutate(across(everything(), fix_minus))
ft_e9 <- flextable(e9_body) |>
  set_header_labels(Outcome = "Outcome", Participants = "Participants",
                    intercept = "Intercept (a)", slope = "Slope (b)",
                    orig_slope = "Calibration slope", orig_citl = "Calibration-in-the-large",
                    recal_slope = "Calibration slope", recal_citl = "Calibration-in-the-large") |>
  add_header_row(values = c("Outcome", "Participants", "Recalibration coefficients (95% CI)",
                            "Original model (95% CI)", "After recalibration, cross-validated (approximate 95% CI)"),
                 colwidths = c(1, 1, 2, 2, 2)) |>
  merge_v(j = 1:2, part = "header") |>
  merge_v(j = "Outcome") |> valign(j = 1, valign = "top", part = "body") |>
  align(j = 3:8, align = "center", part = "all") |> align(i = 1, align = "center", part = "header") |>
  hline(i = 3, border = thin_rule) |>
  add_footer_lines(c(
    "Abbreviations: AUC, area under the receiver operating characteristic curve; MCS, mental component summary; PCS, physical component summary.",
    "Recalibrated risk =1/(1 + exp(−[a + b × LP])), where LP is the linear predictor of the final checkup-based model (eTable 3); a and b were estimated in all participants with known outcomes in the temporal validation cohort (Wald 95% CIs; eMethods 8).",
    "Calibration after recalibration was estimated from pooled held-out predictions of 10-fold cross-validation (folds stratified by fiscal year and outcome; a common recalibration for both sexes); its Wald 95% CIs are approximate because they ignore uncertainty from fitting the recalibration. Recalibration with a positive slope does not change the AUC.",
    "Calibration slope <1 indicates predictions that are too extreme, >1 predictions that are too moderate; calibration-in-the-large >0 indicates that risk was underestimated on average. —, not applicable (coefficients were estimated in all participants).",
    OUTCOME_NOTE
  )) |>
  font(fontname = "Arial", part = "all")
save_tables(list(`eTable 5. Logistic recalibration of the checkup-based model in the temporal validation cohort (≈18 months)` = ft_e9),
            "eTable5", landscape = TRUE)

# =============================================================================
# eFigure 1. 健診と調査の時期
# =============================================================================
e1 <- read_derived("efig1_timeline")
tl_plot <- e1$timeline |>
  mutate(cohort = factor(cohort, levels = rev(unique(cohort))),
         row_y = 1.5 * as.numeric(cohort) + if_else(cohort == "Development (FY2020)", 0.35, 0),
         # 図中は時点の役割だけを示し、実測の間隔は脚注へ出す。
         lab = recode(survey, pre = "Pre-checkup\nSF-8", "6m" = "Outcome\n≈6 months",
                      "18m" = "Outcome\n≈18 months"),
         survey = factor(survey, levels = c("pre", "6m", "18m")))
exams <- distinct(tl_plot, cohort, row_y, exam_start, exam_end) |>
  mutate(origin = exam_start + (exam_end - exam_start) / 2,
         half_height = if_else(cohort == "Development (FY2020)", 0.19, 0.12))
# 矢印の共通起点を健診期間の内部に置く。期間の中央は図示用の位置で、
# 個人の起算日は各自の健診日。健診前 SF-8 から水平線を引かない。
tl_followup <- filter(tl_plot, survey != "pre") |>
  mutate(origin = exam_start + (exam_end - exam_start) / 2,
         # 開発コホートでは帯から出る 2 本の水平矢印を上下に離す。
         arrow_y = row_y +
           if_else(cohort == "Development (FY2020)", if_else(survey == "6m", 0.04, -0.04), 0),
         label_y = row_y -
           if_else(cohort == "Development (FY2020)", 0.34, 0.19),
         # 「after checkup」は脚注に書く (10 pt では開発の 2 つのラベルが重なるため 2 行にする)
         outcome_label = recode(as.character(survey),
                                "6m" = "Outcome\n≈6 months",
                                "18m" = "Outcome\n≈18 months")) |>
  # 開発の約半年後と約 1 年半後のラベルは 1 年しか離れておらず、10 pt では接するので、1 年半後を右に寄せる
  mutate(label_hjust = if_else(cohort == "Development (FY2020)" & survey == "18m", 0.2, 0.5)) |>
  arrange(cohort, desc(survey_date))
survey_breaks <- sort(unique(tl_plot$survey_date))
# 英語の月名は OS のロケールに依存させない
month_lab <- function(d) paste(month.abb[as.integer(format(d, "%m"))], format(d, "%Y"))
# 健診の期間は帯の上のラベルに書く
exams <- exams |>
  mutate(exam_label = paste0("Prediction time\n(checkup)\n", month_lab(exam_start), "–", month_lab(exam_end)))
# 横軸には調査の実施月だけを表示する (10 pt では健診の開始・終了月まで並べると重なるため。2026-10-11)。
# 同月内の 1 日差は 1 目盛りにまとめる。
axis_months <- tibble(date = survey_breaks) |>
  mutate(month = format(date, "%Y-%m")) |>
  group_by(month) |>
  summarise(date = min(date), .groups = "drop") |>
  arrange(date)
axis_breaks <- axis_months$date
cohort_labels <- c("Development\n(FY2020)", "Validation\n(FY2022)",
                   "Validation\n(FY2023)", "Validation, ≈6 months\n(FY2023)")

efig1 <- ggplot(tl_plot) +
  geom_vline(xintercept = axis_breaks, colour = "#E9EDF1", linewidth = 0.25) +
  geom_segment(data = tl_followup,
               aes(x = origin, xend = survey_date - 20, y = arrow_y, yend = arrow_y, colour = survey),
               linewidth = 0.45,
               arrow = grid::arrow(length = grid::unit(1.6, "mm"), type = "closed")) +
  geom_rect(data = exams,
            aes(xmin = exam_start, xmax = exam_end, ymin = row_y - half_height,
                ymax = row_y + half_height),
            fill = scales::alpha(JAMA_COLS[3], 0.30), colour = JAMA_COLS[1], linewidth = 0.4) +
  geom_text(data = exams,
            aes(x = exam_start + (exam_end - exam_start) / 2,
                y = row_y + half_height + 0.06, label = exam_label),
            vjust = 0, size = STYLE$efig_text / .pt,
            lineheight = 1.05, fontface = "bold", colour = JAMA_COLS[1], family = STYLE$font) +
  geom_point(data = filter(tl_plot, survey == "pre"),
             aes(survey_date, row_y, colour = survey, shape = survey), size = 2.7) +
  geom_point(data = tl_followup,
             aes(survey_date, arrow_y, colour = survey, shape = survey), size = 2.7) +
  geom_text(data = filter(tl_plot, survey == "pre"),
            aes(survey_date, row_y - 0.19, label = lab),
            vjust = 1, size = STYLE$efig_text / .pt, lineheight = 1.1, colour = "#555D66", family = STYLE$font) +
  geom_text(data = tl_followup,
            aes(survey_date, label_y, colour = survey, label = outcome_label, hjust = label_hjust),
            vjust = 1, size = STYLE$efig_text / .pt, lineheight = 1.1, fontface = "bold", family = STYLE$font) +
  scale_colour_manual(values = c(pre = JAMA_COLS[7], "6m" = JAMA_COLS[2], "18m" = JAMA_COLS[4])) +
  scale_shape_manual(values = c(pre = 16, "6m" = 17, "18m" = 18)) +
  # 調査の実施月だけを表示する (健診の期間は帯の上のラベル)。目盛りの間は 1 年以上あるのでラベルは水平に置く
  scale_x_date(breaks = axis_breaks, labels = month_lab(axis_breaks),
               expand = expansion(add = c(230, 230))) +   # 両端のラベルが切れないように
  scale_y_continuous(breaks = c(1.5, 3, 4.5, 6.35), labels = rev(cohort_labels),
                     limits = c(0.30, 7.25), expand = expansion(mult = 0)) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = STYLE$efig_text, base_family = STYLE$font) +
  theme(panel.grid = element_blank(),
        axis.text.y = element_text(colour = "#252B32", size = STYLE$efig_text, lineheight = 1.1, hjust = 1,
                                   margin = margin(r = 8)),
        axis.text.x = element_text(colour = "#333A42", size = STYLE$efig_text, margin = margin(t = 3)),
        axis.ticks.x = element_line(colour = "#89919A", linewidth = 0.3),
        axis.ticks.length = grid::unit(1.2, "mm"),
        axis.line.x = element_line(colour = "#A9B0B8", linewidth = 0.3),
        legend.position = "none",
        plot.margin = margin(5, 5, 4, 4))
# ragg は Windows の非 ASCII のパスで保存に失敗する場合があるため、
# 一時ファイルへ描画してから目的のフォルダへコピーする。
EFIG1_H <- 160
efig1 <- uk_plot(efig1)
efig1_png_tmp <- tempfile("eFigure1_", fileext = ".png")
ggsave(efig1_png_tmp, efig1, width = STYLE$efig_width, height = EFIG1_H,
       units = "mm", dpi = STYLE$dpi, bg = "white")
stopifnot(file.exists(efig1_png_tmp), file.info(efig1_png_tmp)$size > 0,
          file.copy(efig1_png_tmp, file.path(DIR_FIGURES, "eFigure1.png"), overwrite = TRUE))
unlink(efig1_png_tmp)
ggsave(file.path(DIR_FIGURES, "eFigure1.pdf"), efig1,
       width = STYLE$efig_width, height = EFIG1_H, units = "mm", device = cairo_pdf)
write_emf("eFigure1", STYLE$efig_width, EFIG1_H, \() print(efig1))

# 脚注は画像・PDF に埋め込まず、本文の figure legend 用に別ファイルへ保存する。
# 図のラベルで分かること (記号・色) は書かず、間隔は範囲と中央値を文にまとめる (2026-10-30 変更)
e1_tl <- e1$timeline
e1_rng <- \(sv, co) { x <- e1_tl[e1_tl$survey == sv & e1_tl$cohort %in% co, ]
  sprintf("%.1f to %.1f", min(x$min), max(x$max)) }
e1_med <- \(sv, co) vapply(co, \(c) sprintf("%.1f", e1_tl$median[e1_tl$survey == sv & e1_tl$cohort == c]), "")
e1_and <- \(x) if (length(unique(x)) == 1) x[1] else if (length(x) == 2) paste(x, collapse = " and ") else
  paste0(paste(head(x, -1), collapse = ", "), ", and ", tail(x, 1))   # 同じ値なら 1 つだけ書く
E1_DEV <- "Development (FY2020)"; E1_V22 <- "Validation (FY2022)"; E1_V23 <- "Validation (FY2023)"
E1_V6M <- "Validation, approximately 6 months (FY2023)"
stopifnot(e1_rng("6m", c(E1_DEV, E1_V6M)) == e1_rng("6m", E1_DEV),   # 文の書き方が成り立つことの確認
          e1_rng("pre", c(E1_DEV, E1_V22)) != e1_rng("pre", c(E1_V23, E1_V6M)),
          e1_med("pre", E1_V23) == e1_med("pre", E1_V6M))
writeLines(uk_text(c(
  "eFigure 1. Timing of prediction and outcome assessment.",
  paste0(
    "Each participant's prediction time was their own checkup date; bars span each cohort's checkup period. ",
    "Intervals were calculated from the checkup date to March 31 of the survey year, through which outcome events were assessed. ",
    "The approximately 6- and 18-month outcomes were assessed ", e1_rng("6m", c(E1_DEV, E1_V6M)), " and ",
    e1_rng("18m", c(E1_DEV, E1_V22, E1_V23)), " years after the checkup (medians: 6 months, ",
    e1_and(e1_med("6m", c(E1_DEV, E1_V6M))), " years in the development and FY2023 approximately 6-month validation cohorts; ",
    "18 months, ", e1_and(e1_med("18m", c(E1_DEV, E1_V22, E1_V23))), " years in the development, FY2022, and FY2023 cohorts). ",
    "The pre-checkup SF-8 was assessed ", e1_rng("pre", c(E1_DEV, E1_V22)), " years before the checkup in the development and FY2022 cohorts (",
    if (length(unique(e1_med("pre", c(E1_DEV, E1_V22)))) == 1) "median, " else "medians, ",
    e1_and(e1_med("pre", c(E1_DEV, E1_V22))), " years) and ", e1_rng("pre", c(E1_V23, E1_V6M)),
    " years before in both FY2023 cohorts (median, ", e1_med("pre", E1_V23), " years). ",
    "The FY2023 validation cohort and the FY2023 approximately 6-month validation cohort had different eligibility criteria and are shown separately."),
  "FY indicates fiscal year; SF-8, 8-item Short-Form Health Survey."
)), file.path(DIR_FIGURES, "eFigure1_footnote.txt"), useBytes = TRUE)

# =============================================================================
# eFigure 2. 対象者のフロー
# =============================================================================
# 年度ごとに consort で 対象者全体 → 組入基準を満たさない → 組入基準を満たす → 除外 → 解析コホート の図を作り
# (build_flow() は R/flow_helpers.R)、a–c として上下に並べる。図の中にタイトル・脚注は入れない (説明は Legend に書く)
efig2_g <- map(flow$diagrams, \(f) build_flow(f, fontsize = 8, wrap_width = 50, gap = 0.8))
efig2_geo <- map(efig2_g, flow_geometry)
EFIG2_LETTER_MM <- 5   # 各段の上に置く a–c の文字の高さ
# 1 列に並べると縦に長すぎるので、左の列に a (FY2020)・b (FY2022)、右の列に c (FY2023) を置く
efig2_pos <- local({
  w <- map_dbl(efig2_geo, "width_mm"); h <- map_dbl(efig2_geo, "height_mm") + EFIG2_LETTER_MM
  tibble(x = c(0, 0, max(w[1:2]) + 4), y = c(0, h[1], 0))   # 左上の位置 (mm)。左右の列の間は 4 mm
})
efig2_w <- max(efig2_pos$x + map_dbl(efig2_geo, "width_mm"))
efig2_h <- max(efig2_pos$y + map_dbl(efig2_geo, "height_mm") + EFIG2_LETTER_MM)
draw_efig2 <- function() {
  grid.newpage()
  for (i in seq_along(efig2_g)) {
    geo <- efig2_geo[[i]]; x0 <- efig2_pos$x[i]; y0 <- efig2_pos$y[i]
    grid.text(LETTERS[i], x = unit(x0 + 1, "mm"), y = unit(efig2_h - y0 - 1, "mm"), just = c("left", "top"),
              gp = gpar(fontsize = 9, fontface = "bold", fontfamily = "sans"))
    # draw_flow() と同じ置き方で、この段の範囲の中に描く
    pushViewport(viewport(x = unit(x0, "mm"), y = unit(efig2_h - y0 - EFIG2_LETTER_MM, "mm"), just = c("left", "top"),
                          width = unit(geo$width_mm, "mm"), height = unit(geo$height_mm, "mm")))
    pushViewport(viewport(y = unit(1, "npc") + unit(geo$vp_shift, "mm"), just = "top",
                          width = unit(geo$vp_w, "mm"), height = unit(geo$vp_h, "mm")))
    grid.draw(build_grid(efig2_g[[i]]))
    popViewport(2)
  }
}
# ragg は Windows の非 ASCII のパスで保存に失敗する場合があるため、一時ファイルに描いてからコピーする
save_efig2 <- function(ext, open_dev) {
  tmp <- tempfile("eFigure2_", fileext = ext)
  open_dev(tmp); draw_efig2(); dev.off()
  stopifnot(file.copy(tmp, file.path(DIR_FIGURES, paste0("eFigure2", ext)), overwrite = TRUE))
  unlink(tmp)
}
save_efig2(".png",  \(f) ragg::agg_png(f, width = efig2_w, height = efig2_h, units = "mm", res = STYLE$dpi, background = "white"))
save_efig2(".tiff", \(f) ragg::agg_tiff(f, width = efig2_w, height = efig2_h, units = "mm", res = 600,
                                        compression = "lzw", background = "white"))
save_efig2(".pdf",  \(f) grDevices::cairo_pdf(f, width = efig2_w / 25.4, height = efig2_h / 25.4))
message(sprintf("図: eFigure2 (%.0f x %.0f mm)", efig2_w, efig2_h))
# ↑ 3 つを 1 枚にまとめた図 (8 pt) は、もとは結果レポート (2026-10-14 に削除) 用。投稿には使わない。
# Supplement 用は、JAMA の規定 (図の中の文字は 10 pt) に合わせて 10 pt で作る。10 pt では 3 つが 1 ページに
# 収まらない (縦でも横でも) ので、a–c を別のファイルにして 1 ページずつ貼る (eFigure2a/b/c)
efig2p_g <- map(flow$diagrams, \(f) build_flow(f, fontsize = STYLE$efig_text, wrap_width = 60, gap = 0.8,
                                               fontfamily = STYLE$font))
efig2p_geo <- map(efig2p_g, flow_geometry)
stopifnot(map_dbl(efig2p_geo, "width_mm") <= STYLE$efig_width)
EFIG2P_LETTER_MM <- 6
for (i in seq_along(efig2p_g)) {
  geo <- efig2p_geo[[i]]
  h <- geo$height_mm + EFIG2P_LETTER_MM
  draw_panel <- function() {
    grid.newpage()
    grid.text(LETTERS[i], x = unit(1, "mm"), y = unit(h - 1, "mm"), just = c("left", "top"),
              gp = gpar(fontsize = STYLE$efig_text, fontface = "bold", fontfamily = STYLE$font))
    pushViewport(viewport(x = unit(0, "mm"), y = unit(geo$height_mm, "mm"), just = c("left", "top"),
                          width = unit(geo$width_mm, "mm"), height = unit(geo$height_mm, "mm")))
    pushViewport(viewport(y = unit(1, "npc") + unit(geo$vp_shift, "mm"), just = "top",
                          width = unit(geo$vp_w, "mm"), height = unit(geo$vp_h, "mm")))
    grid.draw(build_grid(efig2p_g[[i]]))
    popViewport(2)
  }
  name <- paste0("eFigure2", letters[i])
  # 幅は他の eFigure と同じ efig_width にそろえる (Word で 3 ページとも同じ倍率になる)
  for (ext in c(".png", ".pdf")) {
    tmp <- tempfile(name, fileext = ext)
    if (ext == ".png") ragg::agg_png(tmp, width = STYLE$efig_width, height = h, units = "mm", res = STYLE$dpi,
                                     background = "white")
    else grDevices::cairo_pdf(tmp, width = STYLE$efig_width / 25.4, height = h / 25.4)
    draw_panel(); dev.off()
    stopifnot(file.copy(tmp, file.path(DIR_FIGURES, paste0(name, ext)), overwrite = TRUE)); unlink(tmp)
  }
  write_emf(name, STYLE$efig_width, h, draw_panel)
  message(sprintf("図: %s (%.0f x %.0f mm)", name, STYLE$efig_width, h))
}

# =============================================================================
# eFigure 3. 感度分析
# =============================================================================
# S4 の行には評価した人数 (結果確定者) を添える (2026-10-10。eMethods の本文から移した)
s4_n <- perf_ext$perf |>
  filter(str_starts(set, "S4_"), outcome == "y_pcs_18m", model == "checkup", stat == "auc") |>
  transmute(fy = str_remove(set, "S4_"), n)
e3 <- sens$efig3 |>
  mutate(label = str_replace(label, "PCS < ", "PCS <"),   # 他の図表の "<40" と表記をそろえる
         fy = str_extract(label, "FY\\d{4}")) |> left_join(s4_n, by = "fy") |>
  mutate(label = if_else(analysis == "S4", sprintf("%s (n = %s)", label, jama_int(n)), label)) |>
  # 行の名前は 10 pt で収まるよう 26 文字で折り返す (eFigure の文字は 10 pt)
  mutate(row_lab = paste0(str_wrap(label, 26), "\n[", type, "]"), row = factor(row_lab, levels = rev(row_lab)))
# AUC と ΔAUC は横軸の範囲が違うので、別々の図を作って patchwork で左右に並べる。
# AUC の軸は他の AUC の図と同じ 0.5–1.0 に固定し、参照線 0.7・0.8 を引く (§7.13 (d))
#   左右とも「タイトル = モデル」「横軸 = 指標」の同じ形にそろえる。
#   favor: ΔAUC の 0 の左右に「どちらのモデルが良いか」を示すラベル (c(左, 右))。
#   目盛りの数字と軸の名前の間に置く。場所を空けるため、軸の名前の上の余白を左右の図で同じだけ広げる
forest_panel <- function(d, title, xlab, xlim, refs, show_y = TRUE, favor = NULL) {
  p <- ggplot(d, aes(est, row, shape = type)) +
    geom_vline(xintercept = refs, colour = "grey75", linewidth = 0.3) +
    geom_hline(yintercept = nrow(d) - 0.5, colour = "grey50", linewidth = 0.3) +   # primary の下に区切り線
    geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.2, orientation = "y",
                  colour = STYLE$model_colors[["checkup"]]) +     # 健診モデルの色は全図で共通
    geom_point(size = 1.8, colour = STYLE$model_colors[["checkup"]]) +
    scale_shape_manual(values = c("Optimism-corrected" = 16, "Apparent" = 1, "External (temporal)" = 17,
                                  "Later-year performance" = 2)) +
    # 縦軸の範囲を固定する (枠の外の注記で範囲が広がり、左右の行の位置がずれるのを防ぐ)。
    # expand = FALSE にするので、横軸の余白 (範囲の 5%) は自分で足す
    coord_cartesian(xlim = xlim + c(-0.05, 0.05) * diff(xlim), ylim = c(0.4, nrow(d) + 0.6),
                    expand = FALSE, clip = "off") +
    labs(x = xlab, y = NULL, title = title) + theme_efig() +
    theme(axis.title.x = element_text(margin = margin(t = 19, unit = "mm")),   # favor の 3 行分を空ける
          axis.text.y = if (show_y) element_text() else element_blank())
  if (!is.null(favor)) {
    # 下端 (y = 0.4) より下、目盛りの数字の下に置く (clip = "off" で枠の外に描く)
    span <- diff(xlim)
    p <- p + annotate("text", x = refs + c(-0.02, 0.02) * span, y = -0.25, label = favor,
                      hjust = c(1, 0), vjust = 1, lineheight = 0.9,
                      size = STYLE$efig_text / .pt, family = STYLE$font)
  }
  p
}
p_auc <- forest_panel(e3 |> transmute(row, type, est = auc, lo = auc_lo, hi = auc_hi),
                      "Checkup-based model", "AUC (95% CI)", STYLE$auc_limits, STYLE$auc_refs)
d_rng <- range(c(e3$d_e5_lo, e3$d_e5_hi, 0), na.rm = TRUE)
p_delta <- forest_panel(e3 |> transmute(row, type, est = d_e5, lo = d_e5_lo, hi = d_e5_hi),
                        "HRQOL-based −\ncheckup-based model", "ΔAUC (95% CI)",
                        d_rng + c(-0.01, 0.01), 0, show_y = FALSE,
                        favor = c("Favors\ncheckup-\nbased model", "Favors\nHRQOL-\nbased model"))
efig3 <- p_auc + p_delta + plot_layout(guides = "collect") &
  theme(legend.position = "bottom") & guides(shape = guide_legend(nrow = 2, byrow = TRUE))
save_efig(efig3, "eFigure3", height_mm = 180)   # 行の名前が 3 行になる行があるので、行の間を広く取る
# eFigure 3 に描いた値 (結果レポートが本文の数値を照合する。書式は図の元の推定値を小数 3 桁)
readr::write_excel_csv(e3 |> transmute(analysis, label, type,
                                      auc = sprintf("%.3f", auc), auc_lo = sprintf("%.3f", auc_lo), auc_hi = sprintf("%.3f", auc_hi),
                                      d_e5 = sprintf("%.3f", d_e5), d_e5_lo = sprintf("%.3f", d_e5_lo), d_e5_hi = sprintf("%.3f", d_e5_hi)),
                        file.path(DIR_FIGURES, "eFigure3_values.csv"))

# =============================================================================
# eFigure 4. 構成要素ごとの較正曲線 (E9、外部検証、健診ベースモデル)
# =============================================================================
# Gondrie らの方法で構成要素ごとのリスクに換算した後の曲線だけを描く (2026-10-17 変更)。
# 換算前 (複合アウトカムの予測リスクをそのまま) は構造上必ず過大予測になり、示す情報が少ない
# (eTable 11 も換算後の値だけを示す、2026-10-31)
EFIG4_ROWS <- c(low_hrqol = "(a) Poor HRQOL (score <40)",
                ltc3_death = "(b) Care-need level ≥3 or death")
efig4_d <- perf_ext$comp_calib |>
  filter(model == "checkup", version == "adapted") |>
  mutate(col = factor(paste0("Model for the ", OUTCOME_LABELS[DOMAIN_OF(outcome)]),
                      levels = paste0("Model for the ", OUTCOME_LABELS)),
         row = factor(EFIG4_ROWS[component], levels = EFIG4_ROWS))
efig4 <- ggplot(efig4_d, aes(p, observed)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_line(colour = STYLE$model_colors[["checkup"]], linewidth = 0.7, na.rm = TRUE) +
  facet_grid(row ~ col) +
  scale_x_continuous(labels = scales::percent) + scale_y_continuous(labels = scales::percent) +
  coord_cartesian(xlim = c(0, STYLE$calib_limit), ylim = c(0, STYLE$calib_limit)) +
  labs(x = "Predicted risk converted to the component", y = "Observed proportion") + theme_efig() +
  theme(strip.text.y = element_text(size = STYLE$efig_text))
save_efig(efig4, "eFigure4", height_mm = 160)
writeLines(uk_text(c(
  "eFigure 4. Calibration of the checkup-based model for each component of the composite outcome in the temporal validation cohort (≈18 months).",
  # 2026-10-30: 変換係数の一覧 (eTable 11 にある) と eMethods 13 と重なる説明を削った
  "Outcomes at approximately 18 months after the checkup. Predicted risks $p$ of the composite outcome are converted to component-specific risks, $1 - (1 - p)^{k}$, where $k$ is the incidence of the component divided by that of the composite outcome in the development cohort (eMethods 13; values of $k$ and calibration in eTable 11).",
  "Both components are evaluated among all participants with a known composite outcome (unlike Figure 3, in which component (a) is evaluated only among participants alive without care-need level ≥3); for component (a), participants who reached care-need level ≥3 or died without an SF-8 score <40 are nonevents. The diagonal line indicates perfect calibration; curves are loess smoothed.",
  "PCS composite: PCS score <40, care-need level ≥3, or death; MCS composite: MCS score <40, care-need level ≥3, or death.",
  "HRQOL indicates health-related quality of life; MCS, mental component summary; PCS, physical component summary; SF-8, 8-item Short-Form Health Survey."
)), file.path(DIR_FIGURES, "eFigure4_footnote.txt"), useBytes = TRUE)

# =============================================================================
# 内部診断の図 (非公表, output/checks/)
# =============================================================================
p_diag <- ggplot(boot_dist, aes(slope_test)) +
  geom_histogram(bins = 30, fill = "grey60") + geom_vline(xintercept = 1, colour = "red") +
  facet_grid(model ~ outcome) +
  labs(x = "Calibration slope of bootstrap models in the original data", y = "Count") + theme_paper()
ggsave(file.path(DIR_CHECKS, "diag_slope_distribution.png"), p_diag, width = 220, height = 160, units = "mm", dpi = 150)
p_lambda <- ggplot(boot_dist, aes(log10(lambda))) +
  geom_histogram(bins = 30, fill = "grey60") + facet_grid(model ~ outcome, scales = "free_y") +
  labs(x = "log10(selected lambda) in bootstrap samples", y = "Count") + theme_paper()
ggsave(file.path(DIR_CHECKS, "diag_lambda_distribution.png"), p_lambda, width = 220, height = 160, units = "mm", dpi = 150)

message("99 完了")
