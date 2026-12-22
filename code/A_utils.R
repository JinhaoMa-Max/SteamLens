# SteamLens · A 数据工程与市场分析：可复用函数
# 运行环境：R >= 4.2（开发与验证版本 R 4.6.1）；核心依赖 readr；冻结脚本另需 jsonlite
# 约定：从仓库根目录运行，读写使用相对路径 data/ 与 figures/
# 冻结版本：v1.0-20261222；随机种子：20261222

A_FREEZE_VERSION <- "v1.0-20261222"
A_SPLIT_SEED <- 20261222L
A_SPLIT_PROP <- 0.8
A_MIN_REVIEWS <- 96L
A_SIMILAR_MIN_N <- 10L

A_MAIN_PATH <- "data/Steam_enriched.csv"
A_REF_PATH <- "data/Steam_reference.csv"

A_CORE_REQUIRED <- c(
  "appid", "reviews", "total_positive", "total_negative",
  "positive_share", "high_rating_90", "fg_any_multi", "fg_lang_ge10",
  "release_year", "genre_cluster", "T_price_bin"
)

A_LEAKAGE_FIELDS <- c(
  "total_positive", "total_negative", "reviews", "positive_share",
  "high_rating_90", "log1p_reviews"
)

A_ALLOWED_GENRES <- c("action_arcade", "casual_puzzle", "other", "rpg_adventure", "strategy_sim")
A_ALLOWED_PRICE_BINS <- c("0_under_5", "1_5_to_10", "2_10_to_20", "3_20_to_30", "4_30_plus")

# ---------------------------------------------------------------------------
# 读取与派生
# ---------------------------------------------------------------------------

a_read_csv <- function(path) {
  as.data.frame(readr::read_csv(
    path,
    show_col_types = FALSE,
    na = c("", "NA"),
    locale = readr::locale(encoding = "UTF-8")
  ))
}

make_group4 <- function(data) {
  out <- rep(NA_character_, nrow(data))
  ok <- !is.na(data$fg_any_multi) & !is.na(data$fg_lang_ge10)
  out[ok & data$fg_any_multi == 0 & data$fg_lang_ge10 == 0] <- "nonmulti_lang_lt10"
  out[ok & data$fg_any_multi == 0 & data$fg_lang_ge10 == 1] <- "nonmulti_lang_ge10"
  out[ok & data$fg_any_multi == 1 & data$fg_lang_ge10 == 0] <- "multi_lang_lt10"
  out[ok & data$fg_any_multi == 1 & data$fg_lang_ge10 == 1] <- "multi_lang_ge10"
  factor(out, levels = c(
    "nonmulti_lang_lt10", "nonmulti_lang_ge10",
    "multi_lang_lt10", "multi_lang_ge10"
  ))
}

load_main_data <- function(path = A_MAIN_PATH) {
  data <- a_read_csv(path)
  data$appid <- as.integer(data$appid)
  data$log1p_reviews <- log1p(data$reviews)
  data$group4 <- make_group4(data)
  data$lang_group <- factor(
    ifelse(is.na(data$fg_lang_ge10), NA_character_, ifelse(data$fg_lang_ge10 == 1, "ge10", "lt10")),
    levels = c("lt10", "ge10")
  )
  data$multi_group <- factor(
    ifelse(is.na(data$fg_any_multi), NA_character_, ifelse(data$fg_any_multi == 1, "multi", "nonmulti")),
    levels = c("nonmulti", "multi")
  )
  data
}

load_reference_data <- function(path = A_REF_PATH) {
  ref <- a_read_csv(path)
  ref$appid <- as.integer(ref$appid)
  ref$spy_total <- ref$spy_positive + ref$spy_negative
  ref$spy_missing <- is.na(ref$spy_positive) & is.na(ref$spy_negative)
  ref$low_attention_lt96 <- ifelse(is.na(ref$spy_total), NA, ref$spy_total < A_MIN_REVIEWS)
  ref$recent_2022_2024 <- ref$year >= 2022
  ref
}

# ---------------------------------------------------------------------------
# 质量检查与清洗
# ---------------------------------------------------------------------------

skewness <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 3) return(NA_real_)
  m <- mean(x)
  s <- sqrt(mean((x - m)^2))
  if (s == 0) return(0)
  sum((x - m)^3) / (n * s^3)
}

kurtosis_excess <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 4) return(NA_real_)
  m <- mean(x)
  s <- sqrt(mean((x - m)^2))
  if (s == 0) return(0)
  sum((x - m)^4) / (n * s^4) - 3
}

iqr_bounds <- function(x) {
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
  iqr <- q[2] - q[1]
  c(lower = q[1] - 1.5 * iqr, upper = q[2] + 1.5 * iqr, q1 = q[1], q3 = q[2], iqr = iqr)
}

validate_main_data <- function(data) {
  required <- A_CORE_REQUIRED
  missing_required <- required[!required %in% names(data)]
  if (length(missing_required) > 0) {
    stop("主表缺少必需字段：", paste(missing_required, collapse = ", "))
  }
  missing_counts <- colSums(is.na(data))
  missing_table <- data.frame(
    field = names(missing_counts),
    n_missing = as.integer(missing_counts),
    pct_missing = round(100 * missing_counts / nrow(data), 3),
    stringsAsFactors = FALSE
  )
  missing_table <- missing_table[missing_table$n_missing > 0, , drop = FALSE]
  missing_table <- missing_table[order(-missing_table$n_missing, missing_table$field), , drop = FALSE]

  checks <- data.frame(
    check = c(
      "行数", "唯一 AppID 数", "重复 AppID 行数",
      "必需字段缺失数", "reviews <= 0 行数", "reviews != total_positive + total_negative 行数",
      "positive_share 越界行数", "high_rating_90 与 positive_share >= 0.9 不一致行数",
      "reviews 最小值", "reviews 最大值", "2015-2019 年发行占比(%)",
      "fg_lang_count > 30 行数", "release_date_match = 0 行数",
      "lang_flag_diff = 1 行数", "multi_flag_diff = 1 行数",
      "coop_flag_diff = 1 行数", "price_bin_diff = 1 行数"
    ),
    value = c(
      nrow(data),
      length(unique(data$appid)),
      sum(duplicated(data$appid)),
      sum(is.na(data[, required, drop = FALSE])),
      sum(data$reviews <= 0, na.rm = TRUE),
      sum(data$reviews != data$total_positive + data$total_negative, na.rm = TRUE),
      sum(data$positive_share < 0 | data$positive_share > 1, na.rm = TRUE),
      sum(data$high_rating_90 != as.integer(data$positive_share >= 0.9), na.rm = TRUE),
      min(data$reviews, na.rm = TRUE),
      max(data$reviews, na.rm = TRUE),
      round(100 * mean(data$release_year >= 2015 & data$release_year <= 2019, na.rm = TRUE), 1),
      sum(data$fg_lang_count > 30, na.rm = TRUE),
      sum(data$release_date_match == 0, na.rm = TRUE),
      sum(data$lang_flag_diff == 1, na.rm = TRUE),
      sum(data$multi_flag_diff == 1, na.rm = TRUE),
      sum(data$coop_flag_diff == 1, na.rm = TRUE),
      sum(data$price_bin_diff == 1, na.rm = TRUE)
    ),
    stringsAsFactors = FALSE
  )

  pass <- all(c(
    checks$value[checks$check == "重复 AppID 行数"] == 0,
    checks$value[checks$check == "必需字段缺失数"] == 0,
    checks$value[checks$check == "reviews <= 0 行数"] == 0,
    checks$value[checks$check == "reviews != total_positive + total_negative 行数"] == 0,
    checks$value[checks$check == "positive_share 越界行数"] == 0,
    checks$value[checks$check == "high_rating_90 与 positive_share >= 0.9 不一致行数"] == 0,
    checks$value[checks$check == "reviews 最小值"] >= A_MIN_REVIEWS
  ))

  list(
    checks = checks,
    missing_table = missing_table,
    pass = pass,
    n_rows = nrow(data),
    n_unique_appid = length(unique(data$appid))
  )
}

clean_main_data <- function(data = load_main_data(), drop_invalid = FALSE) {
  data <- data[order(data$appid), , drop = FALSE]
  n_before <- nrow(data)

  dup <- duplicated(data$appid)
  n_duplicate_appid <- sum(dup)
  if (n_duplicate_appid > 0) data <- data[!dup, , drop = FALSE]

  required <- A_CORE_REQUIRED
  invalid_core <- rep(FALSE, nrow(data))
  for (v in required) invalid_core <- invalid_core | is.na(data[[v]])
  invalid_core <- invalid_core |
    data$reviews <= 0 |
    data$reviews != data$total_positive + data$total_negative |
    data$positive_share < 0 | data$positive_share > 1 |
    data$high_rating_90 != as.integer(data$positive_share >= 0.9)
  below_min <- !invalid_core & data$reviews < A_MIN_REVIEWS
  invalid <- invalid_core | below_min
  n_invalid_core <- sum(invalid_core)
  n_below_min <- sum(below_min)
  n_invalid <- sum(invalid)
  if (n_invalid > 0 && !drop_invalid) {
    stop("发现 ", n_invalid, " 行未通过核心校验；如确需剔除请设置 drop_invalid = TRUE。")
  }
  if (n_invalid > 0) data <- data[!invalid, , drop = FALSE]

  data$log1p_reviews <- log1p(data$reviews)
  data$group4 <- make_group4(data)
  data$lang_group <- factor(
    ifelse(data$fg_lang_ge10 == 1, "ge10", "lt10"),
    levels = c("lt10", "ge10")
  )
  data$multi_group <- factor(
    ifelse(data$fg_any_multi == 1, "multi", "nonmulti"),
    levels = c("nonmulti", "multi")
  )

  raw_bounds <- iqr_bounds(data$reviews)
  log_bounds <- iqr_bounds(data$log1p_reviews)
  data$outlier_reviews_raw_iqr <- as.integer(
    data$reviews > raw_bounds["upper"] | data$reviews < raw_bounds["lower"]
  )
  data$outlier_reviews_log_iqr <- as.integer(
    data$log1p_reviews > log_bounds["upper"] | data$log1p_reviews < log_bounds["lower"]
  )
  data$flag_release_date_mismatch <- as.integer(data$release_date_match == 0)
  data$flag_lang_count_gt30 <- as.integer(!is.na(data$fg_lang_count) & data$fg_lang_count > 30)
  data$flag_missing_final_price <- as.integer(is.na(data$fg_final_usd))
  data$flag_missing_indie <- as.integer(is.na(data$fg_indie))
  data$flag_missing_early_access <- as.integer(is.na(data$fg_early_access))
  data$flag_missing_list_price <- as.integer(is.na(data$fg_list_usd))

  attr(data, "cleaning_log") <- list(
    n_before = n_before,
    n_duplicate_appid_removed = n_duplicate_appid,
    n_invalid_removed = n_invalid,
    n_invalid_core_removed = n_invalid_core,
    n_below_min_reviews_removed = n_below_min,
    n_after = nrow(data),
    raw_iqr_bounds = raw_bounds,
    log_iqr_bounds = log_bounds
  )
  data
}

# ---------------------------------------------------------------------------
# 训练/测试划分（按 group4 × high_rating_90 分层）
# ---------------------------------------------------------------------------

make_split <- function(data, seed = A_SPLIT_SEED, prop = A_SPLIT_PROP) {
  data <- data[order(data$appid), , drop = FALSE]
  strata <- paste(data$group4, data$high_rating_90, sep = "__")
  split <- rep(NA_character_, nrow(data))
  set.seed(seed)
  for (s in sort(unique(strata))) {
    idx <- which(strata == s)
    n_train <- floor(prop * length(idx))
    train_idx <- if (n_train > 0) sample(idx, size = n_train) else integer(0)
    split[idx] <- "test"
    split[train_idx] <- "train"
  }
  data$split <- factor(split, levels = c("train", "test"))
  data
}

build_split_table <- function(data) {
  out <- data.frame(
    appid = data$appid,
    split = as.character(data$split),
    group4 = as.character(data$group4),
    fg_any_multi = data$fg_any_multi,
    fg_lang_ge10 = data$fg_lang_ge10,
    release_year = data$release_year,
    genre_cluster = data$genre_cluster,
    T_price_bin = data$T_price_bin,
    reviews = data$reviews,
    positive_share = data$positive_share,
    high_rating_90 = data$high_rating_90,
    stringsAsFactors = FALSE
  )
  out[order(out$appid), , drop = FALSE]
}

summarize_split <- function(data) {
  tab <- as.data.frame(table(
    split = data$split,
    group4 = data$group4,
    high_rating_90 = data$high_rating_90,
    useNA = "ifany"
  ), stringsAsFactors = FALSE)
  names(tab)[ncol(tab)] <- "n"
  tab <- tab[tab$n > 0, , drop = FALSE]
  tab[order(tab$split, tab$group4, tab$high_rating_90), , drop = FALSE]
}

# ---------------------------------------------------------------------------
# 描述统计：市场概览、变换前后、参照表覆盖
# ---------------------------------------------------------------------------

summarize_by_group <- function(data, group_vars, min_n = 1L) {
  group_vars <- as.character(group_vars)
  key <- interaction(data[, group_vars, drop = FALSE], drop = TRUE, lex.order = TRUE)
  pieces <- split(data, key)
  rows <- lapply(pieces, function(d) {
    data.frame(
      n = nrow(d),
      share_pct = round(100 * nrow(d) / nrow(data), 2),
      median_reviews = median(d$reviews, na.rm = TRUE),
      mean_reviews = round(mean(d$reviews, na.rm = TRUE), 1),
      mean_log1p_reviews = round(mean(d$log1p_reviews, na.rm = TRUE), 3),
      sd_log1p_reviews = round(sd(d$log1p_reviews, na.rm = TRUE), 3),
      median_positive_share = round(median(d$positive_share, na.rm = TRUE), 4),
      mean_positive_share = round(mean(d$positive_share, na.rm = TRUE), 4),
      high_rating_90_rate = round(mean(d$high_rating_90, na.rm = TRUE), 4),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  keys <- do.call(rbind, lapply(pieces, function(d) d[1, group_vars, drop = FALSE]))
  rownames(keys) <- NULL
  out <- cbind(keys, out)
  rownames(out) <- NULL
  out <- out[out$n >= min_n, , drop = FALSE]
  out[order(-out$n), , drop = FALSE]
}

summarize_market <- function(data) {
  overview <- data.frame(
    metric = c(
      "游戏数", "发行年份范围", "评测量中位数", "评测量均值",
      "log1p(评测量)均值", "好评率中位数", "高口碑(>=90%)占比",
      "至少10种语言占比", "多人玩法占比", "支持简体中文占比",
      "有试玩版占比", "独立游戏标签占比", "展示价中位数(USD)"
    ),
    value = c(
      nrow(data),
      paste0(min(data$release_year, na.rm = TRUE), "-", max(data$release_year, na.rm = TRUE)),
      median(data$reviews, na.rm = TRUE),
      round(mean(data$reviews, na.rm = TRUE), 1),
      round(mean(data$log1p_reviews, na.rm = TRUE), 3),
      round(median(data$positive_share, na.rm = TRUE), 4),
      round(mean(data$high_rating_90, na.rm = TRUE), 4),
      round(mean(data$fg_lang_ge10, na.rm = TRUE), 4),
      round(mean(data$fg_any_multi, na.rm = TRUE), 4),
      round(mean(data$fg_zh_cn, na.rm = TRUE), 4),
      round(mean(data$T_has_demo, na.rm = TRUE), 4),
      round(mean(data$fg_indie, na.rm = TRUE), 4),
      median(data$fg_final_usd, na.rm = TRUE)
    ),
    stringsAsFactors = FALSE
  )

  by_year <- summarize_by_group(data, "release_year")
  by_year <- by_year[order(by_year$release_year), , drop = FALSE]
  by_genre <- summarize_by_group(data, "genre_cluster")
  by_price <- summarize_by_group(data, "T_price_bin")
  by_price$T_price_bin <- factor(by_price$T_price_bin, levels = A_ALLOWED_PRICE_BINS)
  by_price <- by_price[order(by_price$T_price_bin), , drop = FALSE]
  by_price$T_price_bin <- as.character(by_price$T_price_bin)
  by_group4 <- summarize_by_group(data, "group4")
  by_lang <- summarize_by_group(data, "fg_lang_ge10")
  by_multi <- summarize_by_group(data, "fg_any_multi")
  by_zh <- summarize_by_group(data, "fg_zh_cn")

  list(
    overview = overview,
    by_year = by_year,
    by_genre = by_genre,
    by_price_bin = by_price,
    by_group4 = by_group4,
    by_lang_ge10 = by_lang,
    by_any_multi = by_multi,
    by_zh_cn = by_zh
  )
}

summarize_transform <- function(data) {
  raw_b <- iqr_bounds(data$reviews)
  log_b <- iqr_bounds(data$log1p_reviews)
  compare <- data.frame(
    scale = c("原始评测量", "log1p(评测量)"),
    mean = c(mean(data$reviews), mean(data$log1p_reviews)),
    sd = c(sd(data$reviews), sd(data$log1p_reviews)),
    median = c(median(data$reviews), median(data$log1p_reviews)),
    skewness = c(skewness(data$reviews), skewness(data$log1p_reviews)),
    excess_kurtosis = c(kurtosis_excess(data$reviews), kurtosis_excess(data$log1p_reviews)),
    iqr_lower = c(raw_b["lower"], log_b["lower"]),
    iqr_upper = c(raw_b["upper"], log_b["upper"]),
    n_outlier_high = c(sum(data$reviews > raw_b["upper"]), sum(data$log1p_reviews > log_b["upper"])),
    n_outlier_low = c(sum(data$reviews < raw_b["lower"]), sum(data$log1p_reviews < log_b["lower"])),
    stringsAsFactors = FALSE
  )
  rownames(compare) <- NULL

  top_games <- data[order(-data$reviews), c(
    "appid", "name", "release_year", "genre_cluster", "reviews",
    "log1p_reviews", "positive_share", "fg_lang_count", "fg_any_multi"
  ), drop = FALSE]
  top_games <- head(top_games, 10)

  list(
    compare = compare,
    reviews_summary = summary(data$reviews),
    log1p_summary = summary(data$log1p_reviews),
    positive_share_summary = summary(data$positive_share),
    high_rating_table = as.data.frame(table(high_rating_90 = data$high_rating_90), stringsAsFactors = FALSE),
    top_games = top_games,
    quantiles = data.frame(
      scale = c("reviews", "log1p_reviews"),
      p50 = c(quantile(data$reviews, 0.5), quantile(data$log1p_reviews, 0.5)),
      p90 = c(quantile(data$reviews, 0.9), quantile(data$log1p_reviews, 0.9)),
      p95 = c(quantile(data$reviews, 0.95), quantile(data$log1p_reviews, 0.95)),
      p99 = c(quantile(data$reviews, 0.99), quantile(data$log1p_reviews, 0.99)),
      max = c(max(data$reviews), max(data$log1p_reviews)),
      stringsAsFactors = FALSE
    )
  )
}

summarize_quality <- function(raw, clean) {
  val <- validate_main_data(raw)
  clean_log <- attr(clean, "cleaning_log")
  cross_source <- data.frame(
    item = c(
      "Fronkon 匹配 fg_matched = 1",
      "名称不完全一致 fg_name_match = 0",
      "发行日期不一致 release_date_match = 0",
      "语言高支持标记不一致 lang_flag_diff = 1",
      "T_supports_coop 与 fg_multiplayer 不一致 multi_flag_diff = 1",
      "T_supports_coop 与 fg_coop 不一致 coop_flag_diff = 1",
      "T_price_bin 与折前价所在档不一致 price_bin_diff = 1（仅 1,631 款可算）",
      "有折前价 fg_list_usd 的样本数",
      "展示价 fg_final_usd 缺失行数"
    ),
    n = c(
      sum(raw$fg_matched == 1, na.rm = TRUE),
      sum(raw$fg_name_match == 0, na.rm = TRUE),
      sum(raw$release_date_match == 0, na.rm = TRUE),
      sum(raw$lang_flag_diff == 1, na.rm = TRUE),
      sum(raw$multi_flag_diff == 1, na.rm = TRUE),
      sum(raw$coop_flag_diff == 1, na.rm = TRUE),
      sum(raw$price_bin_diff == 1, na.rm = TRUE),
      sum(!is.na(raw$fg_list_usd)),
      sum(is.na(raw$fg_final_usd))
    ),
    note = c(
      "全部 6,614 款均匹配到 Fronkon 来源",
      "名称差异不剔除，按 AppID 关联",
      "均为 Classic/重制版名称差异，主表保留并打标",
      "采用 fg_lang_ge10 作为主口径",
      "采用 fg_any_multi 作为主口径，T_supports_coop 更接近 fg_coop",
      "仅 4 款差异，主口径仍为 fg_any_multi",
      "折前价仅 24.7% 有值，价格档主口径用 T_price_bin",
      "仅 24.7%，不用于全样本连续价格分析",
      "连续价格分析时排除或标记缺失"
    ),
    stringsAsFactors = FALSE
  )
  list(
    validation = val,
    missing_table = val$missing_table,
    cross_source = cross_source,
    cleaning_log = clean_log,
    excluded_rows = data.frame(
      rule = c("重复 AppID", "核心字段缺失/非法", "reviews < 96", "其他"),
      n_excluded = c(
        clean_log$n_duplicate_appid_removed,
        clean_log$n_invalid_core_removed,
        clean_log$n_below_min_reviews_removed,
        0L
      ),
      note = c(
        "按 appid 去重，保留首条",
        "核心字段缺失、reviews <= 0、正负评相加不符、好评率越界或标签不一致",
        "低于最低评测数阈值 96",
        "所有通过校验的行保留；异常值仅打标不删除"
      ),
      stringsAsFactors = FALSE
    )
  )
}

summarize_reference <- function(ref, main) {
  overlap <- data.frame(
    item = c(
      "主表行数", "参照表行数", "两表 AppID 交集", "主表有而参照表无",
      "参照表 in_main = 1", "参照表 in_main = 0",
      "参照表 in_main = 0 且主表存在（应为 0）",
      "参照表 spy_positive/spy_negative 同时缺失",
      "参照表 in_main = 1 中 spy 缺失", "参照表 in_main = 0 中 spy 缺失"
    ),
    n = c(
      nrow(main), nrow(ref), sum(main$appid %in% ref$appid),
      sum(!main$appid %in% ref$appid),
      sum(ref$in_main == 1), sum(ref$in_main == 0),
      sum(ref$appid[ref$in_main == 0] %in% main$appid),
      sum(ref$spy_missing),
      sum(ref$spy_missing & ref$in_main == 1),
      sum(ref$spy_missing & ref$in_main == 0)
    ),
    stringsAsFactors = FALSE
  )

  year_tab <- as.data.frame(table(year = ref$year, in_main = ref$in_main), stringsAsFactors = FALSE)
  names(year_tab)[3] <- "n"
  year_tab$share_within_in_main <- round(
    year_tab$n / ave(year_tab$n, year_tab$in_main, FUN = sum), 4
  )

  spy_by <- do.call(rbind, lapply(c(0, 1), function(g) {
    d <- ref[ref$in_main == g, , drop = FALSE]
    x <- d$spy_total
    data.frame(
      in_main = g,
      n_rows = nrow(d),
      n_nonmissing = sum(!is.na(x)),
      n_missing = sum(is.na(x)),
      missing_rate = round(mean(is.na(x)), 4),
      min = min(x, na.rm = TRUE),
      q25 = as.numeric(quantile(x, 0.25, na.rm = TRUE)),
      median = median(x, na.rm = TRUE),
      q75 = as.numeric(quantile(x, 0.75, na.rm = TRUE)),
      mean = round(mean(x, na.rm = TRUE), 1),
      max = max(x, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }))

  low_by <- do.call(rbind, lapply(c(0, 1), function(g) {
    d <- ref[ref$in_main == g & !is.na(ref$spy_total), , drop = FALSE]
    data.frame(
      in_main = g,
      n_nonmissing = nrow(d),
      n_lt10 = sum(d$spy_total < 10),
      pct_lt10 = round(100 * mean(d$spy_total < 10), 1),
      n_lt50 = sum(d$spy_total < 50),
      pct_lt50 = round(100 * mean(d$spy_total < 50), 1),
      n_lt96 = sum(d$spy_total < A_MIN_REVIEWS),
      pct_lt96 = round(100 * mean(d$spy_total < A_MIN_REVIEWS), 1),
      stringsAsFactors = FALSE
    )
  }))

  recent_by <- do.call(rbind, lapply(c(0, 1), function(g) {
    d <- ref[ref$in_main == g, , drop = FALSE]
    data.frame(
      in_main = g,
      n_rows = nrow(d),
      n_2022_2024 = sum(d$recent_2022_2024),
      pct_2022_2024 = round(100 * mean(d$recent_2022_2024), 1),
      stringsAsFactors = FALSE
    )
  }))

  indie_by <- do.call(rbind, lapply(c(0, 1), function(g) {
    d <- ref[ref$in_main == g, , drop = FALSE]
    data.frame(
      in_main = g,
      n_nonmissing = sum(!is.na(d$indie)),
      n_indie = sum(d$indie == 1, na.rm = TRUE),
      pct_indie = round(100 * mean(d$indie == 1, na.rm = TRUE), 1),
      stringsAsFactors = FALSE
    )
  }))

  indie_low_by <- do.call(rbind, lapply(c(0, 1), function(g) {
    do.call(rbind, lapply(c(FALSE, TRUE), function(low) {
      d <- ref[ref$in_main == g & !is.na(ref$low_attention_lt96) & ref$low_attention_lt96 == low, , drop = FALSE]
      data.frame(
        in_main = g,
        low_attention_lt96 = low,
        n_nonmissing_indie = sum(!is.na(d$indie)),
        n_indie = sum(d$indie == 1, na.rm = TRUE),
        pct_indie = round(100 * mean(d$indie == 1, na.rm = TRUE), 1),
        stringsAsFactors = FALSE
      )
    }))
  }))

  indie_recent_by <- do.call(rbind, lapply(c(0, 1), function(g) {
    do.call(rbind, lapply(c(FALSE, TRUE), function(rec) {
      d <- ref[ref$in_main == g & ref$recent_2022_2024 == rec, , drop = FALSE]
      data.frame(
        in_main = g,
        recent_2022_2024 = rec,
        n_nonmissing_indie = sum(!is.na(d$indie)),
        n_indie = sum(d$indie == 1, na.rm = TRUE),
        pct_indie = round(100 * mean(d$indie == 1, na.rm = TRUE), 1),
        stringsAsFactors = FALSE
      )
    }))
  }))

  structure_by <- do.call(rbind, lapply(c(0, 1), function(g) {
    d <- ref[ref$in_main == g, , drop = FALSE]
    data.frame(
      in_main = g,
      median_price = median(d$fg_final_usd, na.rm = TRUE),
      median_lang_count = median(d$lang_count, na.rm = TRUE),
      any_multi_share = round(mean(d$any_multi, na.rm = TRUE), 4),
      zh_cn_share = round(mean(d$zh_cn, na.rm = TRUE), 4),
      coop_share = round(mean(d$coop, na.rm = TRUE), 4),
      indie_share = round(mean(d$indie, na.rm = TRUE), 4),
      early_access_share = round(mean(d$early_access, na.rm = TRUE), 4),
      stringsAsFactors = FALSE
    )
  }))

  thresholds <- c(96, 500, 1000, 10000, 100000)
  high_attention <- do.call(rbind, lapply(thresholds, function(th) {
    data.frame(
      threshold = th,
      n_in_main_0 = sum(ref$spy_total >= th & ref$in_main == 0, na.rm = TRUE),
      n_in_main_1 = sum(ref$spy_total >= th & ref$in_main == 1, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }))

  not_main <- ref[ref$in_main == 0 & !is.na(ref$spy_total), , drop = FALSE]
  top_not_main <- head(not_main[order(-not_main$spy_total), , drop = FALSE], 10)

  list(
    overlap = overlap,
    year_tab = year_tab,
    spy_by = spy_by,
    low_by = low_by,
    recent_by = recent_by,
    indie_by = indie_by,
    indie_low_by = indie_low_by,
    indie_recent_by = indie_recent_by,
    structure_by = structure_by,
    high_attention = high_attention,
    top_not_main = top_not_main
  )
}

# ---------------------------------------------------------------------------
# 相似作品查询
# ---------------------------------------------------------------------------

.similar_empty_games <- function() {
  data.frame(
    rank = integer(0), appid = integer(0), name = character(0),
    release_year = integer(0), genre_cluster = character(0),
    T_price_bin = character(0), fg_any_multi = integer(0),
    fg_lang_ge10 = integer(0), fg_zh_cn = integer(0),
    fg_lang_count = integer(0), fg_final_usd = numeric(0),
    T_has_demo = integer(0), fg_indie = integer(0),
    reviews = numeric(0), log1p_reviews = numeric(0),
    positive_share = numeric(0), high_rating_90 = integer(0),
    stringsAsFactors = FALSE
  )
}

.similar_empty_result <- function(status, message, filters_requested = list()) {
  res <- list(
    status = status,
    ok = FALSE,
    message = message,
    n = 0L,
    min_n = A_SIMILAR_MIN_N,
    relaxed = FALSE,
    relaxations = character(0),
    filters_requested = filters_requested,
    filters_used = filters_requested,
    games = .similar_empty_games(),
    distribution = list(
      overall = NULL, by_lang_ge10 = NULL, by_zh_cn = NULL,
      by_group4 = NULL, by_any_multi = NULL
    ),
    language_comparison = NULL,
    zh_cn_comparison = NULL
  )
  class(res) <- c("steam_similar_games", "list")
  res
}

.apply_similar_filters <- function(data, f) {
  keep <- rep(TRUE, nrow(data))
  if (!is.null(f$genre_cluster)) keep <- keep & data$genre_cluster == f$genre_cluster
  if (!is.null(f$fg_any_multi)) keep <- keep & data$fg_any_multi == f$fg_any_multi
  if (!is.null(f$price_bin)) keep <- keep & data$T_price_bin %in% f$price_bin
  if (!is.null(f$lang_ge10)) keep <- keep & data$fg_lang_ge10 == f$lang_ge10
  if (!is.null(f$zh_cn)) keep <- keep & data$fg_zh_cn == f$zh_cn
  if (!is.null(f$has_demo)) keep <- keep & data$T_has_demo == f$has_demo
  if (!is.null(f$year_range)) {
    keep <- keep & data$release_year >= f$year_range[1] & data$release_year <= f$year_range[2]
  }
  if (!is.null(f$exclude_appid)) keep <- keep & data$appid != f$exclude_appid
  keep[is.na(keep)] <- FALSE
  data[keep, , drop = FALSE]
}

.summarize_similar_subset <- function(d, min_n = A_SIMILAR_MIN_N) {
  if (nrow(d) == 0) {
    return(data.frame(
      n = 0L, median_reviews = NA_real_, mean_log1p_reviews = NA_real_,
      median_positive_share = NA_real_, high_rating_90_rate = NA_real_,
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    n = nrow(d),
    median_reviews = median(d$reviews, na.rm = TRUE),
    mean_log1p_reviews = round(mean(d$log1p_reviews, na.rm = TRUE), 3),
    median_positive_share = round(median(d$positive_share, na.rm = TRUE), 4),
    high_rating_90_rate = round(mean(d$high_rating_90, na.rm = TRUE), 4),
    stringsAsFactors = FALSE
  )
}

.summarize_similar_binary <- function(d, var, min_n = A_SIMILAR_MIN_N) {
  levels_vals <- sort(unique(d[[var]][!is.na(d[[var]])]))
  if (length(levels_vals) == 0) levels_vals <- c(0, 1)
  rows <- lapply(levels_vals, function(v) {
    dd <- d[!is.na(d[[var]]) & d[[var]] == v, , drop = FALSE]
    cbind(
      data.frame(value = v, stringsAsFactors = FALSE),
      .summarize_similar_subset(dd, min_n = min_n)
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

.finalize_similar_result <- function(data, f_req, f_used, relaxations, min_n) {
  games <- data[order(-data$reviews), , drop = FALSE]
  cols <- intersect(c(
    "appid", "name", "release_year", "genre_cluster", "T_price_bin",
    "fg_any_multi", "fg_lang_ge10", "fg_zh_cn", "fg_lang_count",
    "fg_final_usd", "T_has_demo", "fg_indie", "reviews",
    "log1p_reviews", "positive_share", "high_rating_90"
  ), names(games))
  games_out <- games[, cols, drop = FALSE]
  games_out$rank <- seq_len(nrow(games_out))
  games_out <- games_out[, c("rank", setdiff(names(games_out), "rank")), drop = FALSE]
  rownames(games_out) <- NULL

  n <- nrow(games_out)
  relaxed <- length(relaxations) > 0
  if (n == 0) {
    status <- "no_match"
    ok <- FALSE
    message <- paste0(
      "没有符合条件的作品。",
      if (relaxed) paste0("已尝试放宽条件：", paste(relaxations, collapse = "；"), "。") else "",
      "请调整类型、玩法、价格档或语言条件。"
    )
  } else if (n < min_n) {
    status <- "insufficient"
    ok <- FALSE
    message <- paste0(
      "仅找到 ", n, " 款作品，低于最小样本阈值 ", min_n, "，样本不足，结果仅供参考。",
      if (relaxed) paste0("已放宽条件：", paste(relaxations, collapse = "；"), "。") else ""
    )
  } else {
    status <- "ok"
    ok <- TRUE
    message <- if (relaxed) {
      paste0(
        "精确条件下样本不足，已放宽 ", length(relaxations), " 项条件；当前找到 ",
        n, " 款相似作品。放宽说明：", paste(relaxations, collapse = "；"), "。"
      )
    } else {
      paste0("找到 ", n, " 款相似作品，满足全部筛选条件。")
    }
  }

  overall <- if (n > 0) {
    data.frame(
      n = n,
      reviews_min = min(games_out$reviews, na.rm = TRUE),
      reviews_q25 = as.numeric(quantile(games_out$reviews, 0.25, na.rm = TRUE)),
      reviews_median = median(games_out$reviews, na.rm = TRUE),
      reviews_q75 = as.numeric(quantile(games_out$reviews, 0.75, na.rm = TRUE)),
      reviews_max = max(games_out$reviews, na.rm = TRUE),
      mean_log1p_reviews = round(mean(games_out$log1p_reviews, na.rm = TRUE), 3),
      sd_log1p_reviews = round(sd(games_out$log1p_reviews, na.rm = TRUE), 3),
      median_positive_share = round(median(games_out$positive_share, na.rm = TRUE), 4),
      mean_positive_share = round(mean(games_out$positive_share, na.rm = TRUE), 4),
      high_rating_90_rate = round(mean(games_out$high_rating_90, na.rm = TRUE), 4),
      median_lang_count = median(games_out$fg_lang_count, na.rm = TRUE),
      any_multi_share = round(mean(games_out$fg_any_multi, na.rm = TRUE), 4),
      stringsAsFactors = FALSE
    )
  } else {
    NULL
  }

  by_lang <- .summarize_similar_binary(games_out, "fg_lang_ge10", min_n = min_n)
  by_zh <- .summarize_similar_binary(games_out, "fg_zh_cn", min_n = min_n)
  by_multi <- .summarize_similar_binary(games_out, "fg_any_multi", min_n = min_n)

  by_group4 <- if (n > 0) {
    tmp <- games_out
    tmp$group4 <- make_group4(tmp)
    rows <- lapply(levels(tmp$group4), function(g) {
      dd <- tmp[!is.na(tmp$group4) & tmp$group4 == g, , drop = FALSE]
      cbind(data.frame(group4 = g, stringsAsFactors = FALSE), .summarize_similar_subset(dd, min_n = min_n))
    })
    out <- do.call(rbind, rows)
    rownames(out) <- NULL
    out
  } else {
    NULL
  }

  make_comparison <- function(tab, var_label, level_labels) {
    if (is.null(tab) || nrow(tab) == 0) return(NULL)
    getv <- function(val, col) {
      idx <- which(tab$value == val)
      if (length(idx) == 0) return(NA_real_)
      tab[[col]][idx]
    }
    n0 <- getv(0, "n"); n1 <- getv(1, "n")
    m0 <- getv(0, "median_reviews"); m1 <- getv(1, "median_reviews")
    l0 <- getv(0, "mean_log1p_reviews"); l1 <- getv(1, "mean_log1p_reviews")
    sufficient <- !is.na(n0) && !is.na(n1) && n0 >= min_n && n1 >= min_n
    data.frame(
      comparison = var_label,
      level_0 = level_labels[1],
      level_1 = level_labels[2],
      n_0 = n0, n_1 = n1,
      median_reviews_0 = m0, median_reviews_1 = m1,
      median_reviews_diff_1_minus_0 = if (is.na(m0) || is.na(m1)) NA_real_ else m1 - m0,
      mean_log1p_0 = l0, mean_log1p_1 = l1,
      mean_log1p_diff_1_minus_0 = if (is.na(l0) || is.na(l1)) NA_real_ else round(l1 - l0, 3),
      sufficient = sufficient,
      note = if (sufficient) {
        "两组样本均达到最小样本阈值；差异为历史关联，不代表因果或预期销量增幅。"
      } else {
        paste0("至少一组样本不足（阈值 ", min_n, "），组间比较仅供参考。")
      },
      stringsAsFactors = FALSE
    )
  }

  language_comparison <- make_comparison(by_lang, "语言支持分组 fg_lang_ge10", c("少于10种语言", "至少10种语言"))
  zh_comparison <- make_comparison(by_zh, "简体中文支持 fg_zh_cn", c("不支持简体中文", "支持简体中文"))

  res <- list(
    status = status,
    ok = ok,
    message = message,
    n = n,
    min_n = min_n,
    relaxed = relaxed,
    relaxations = relaxations,
    filters_requested = f_req,
    filters_used = f_used,
    games = games_out,
    distribution = list(
      overall = overall,
      by_lang_ge10 = by_lang,
      by_zh_cn = by_zh,
      by_group4 = by_group4,
      by_any_multi = by_multi
    ),
    language_comparison = language_comparison,
    zh_cn_comparison = zh_comparison
  )
  class(res) <- c("steam_similar_games", "list")
  res
}

query_similar_games <- function(data = NULL,
                                genre_cluster = NULL,
                                fg_any_multi = NULL,
                                price_bin = NULL,
                                lang_ge10 = NULL,
                                zh_cn = NULL,
                                year_range = NULL,
                                has_demo = NULL,
                                exclude_appid = NULL,
                                min_n = A_SIMILAR_MIN_N,
                                relax = TRUE) {
  if (is.null(data)) {
    data <- clean_main_data(load_main_data())
  } else {
    if (!"log1p_reviews" %in% names(data)) data$log1p_reviews <- log1p(data$reviews)
    if (!"group4" %in% names(data)) data$group4 <- make_group4(data)
  }

  req <- list(
    genre_cluster = genre_cluster,
    fg_any_multi = fg_any_multi,
    price_bin = price_bin,
    lang_ge10 = lang_ge10,
    zh_cn = zh_cn,
    year_range = year_range,
    has_demo = has_demo,
    exclude_appid = exclude_appid
  )

  # 输入校验
  if (!is.null(genre_cluster) && !all(genre_cluster %in% A_ALLOWED_GENRES)) {
    return(.similar_empty_result("invalid_input", paste0(
      "未知的类型 genre_cluster：", paste(genre_cluster, collapse = ", "),
      "。可选值：", paste(A_ALLOWED_GENRES, collapse = ", "), "。"
    ), req))
  }
  if (!is.null(price_bin) && !all(price_bin %in% A_ALLOWED_PRICE_BINS)) {
    return(.similar_empty_result("invalid_input", paste0(
      "未知的价格档 price_bin：", paste(price_bin, collapse = ", "),
      "。可选值：", paste(A_ALLOWED_PRICE_BINS, collapse = ", "), "。"
    ), req))
  }
  check01 <- function(x, name) {
    if (is.null(x)) return(TRUE)
    all(x %in% c(0, 1)) && length(x) == 1
  }
  for (nm in c("fg_any_multi", "lang_ge10", "zh_cn", "has_demo")) {
    if (!check01(req[[nm]], nm)) {
      return(.similar_empty_result("invalid_input", paste0(nm, " 必须为 0 或 1。"), req))
    }
  }
  if (!is.null(year_range)) {
    if (!is.numeric(year_range) || length(year_range) != 2 || year_range[1] > year_range[2]) {
      return(.similar_empty_result("invalid_input", "year_range 必须是长度为 2 的数值向量，例如 c(2015, 2024)。", req))
    }
  }
  if (!is.numeric(min_n) || length(min_n) != 1 || min_n < 1) {
    return(.similar_empty_result("invalid_input", "min_n 必须是正整数。", req))
  }

  # 核心条件与可选条件
  f_used <- req
  f_used$price_bin <- price_bin
  relaxations <- character(0)
  current <- .apply_similar_filters(data, f_used)

  step_drop <- function(field, label) {
    if (!is.null(f_used[[field]])) {
      f_used[[field]] <<- NULL
      relaxations <<- c(relaxations, label)
      current <<- .apply_similar_filters(data, f_used)
    }
  }

  if (relax && nrow(current) < min_n) {
    # 1) 先放宽可选条件
    if (!is.null(f_used$year_range)) {
      old_year <- f_used$year_range
      step_drop("year_range", paste0(
        "放宽发行年份范围（原 ", old_year[1], "-", old_year[2], "，现不限制年份）"
      ))
    }
    if (relax && nrow(current) < min_n && !is.null(f_used$has_demo)) {
      step_drop("has_demo", paste0("放宽试玩版条件（原 T_has_demo = ", req$has_demo, "，现不限制）"))
    }
    if (relax && nrow(current) < min_n && !is.null(f_used$lang_ge10)) {
      step_drop("lang_ge10", paste0("放宽语言支持条件（原 fg_lang_ge10 = ", req$lang_ge10, "，现不限制）"))
    }
    if (relax && nrow(current) < min_n && !is.null(f_used$zh_cn)) {
      step_drop("zh_cn", paste0("放宽简体中文条件（原 fg_zh_cn = ", req$zh_cn, "，现不限制）"))
    }

    # 2) 价格档：先扩大到相邻档，再取消价格限制
    if (relax && nrow(current) < min_n && !is.null(f_used$price_bin)) {
      idx <- match(f_used$price_bin, A_ALLOWED_PRICE_BINS)
      lo <- max(1, min(idx) - 1)
      hi <- min(length(A_ALLOWED_PRICE_BINS), max(idx) + 1)
      expanded <- A_ALLOWED_PRICE_BINS[lo:hi]
      if (!setequal(expanded, f_used$price_bin)) {
        old <- paste(f_used$price_bin, collapse = "、")
        f_used$price_bin <- expanded
        relaxations <- c(relaxations, paste0(
          "放宽价格档（原 ", old, "，现包含 ", paste(expanded, collapse = "、"), "）"
        ))
        current <- .apply_similar_filters(data, f_used)
      }
    }
    if (relax && nrow(current) < min_n && !is.null(f_used$price_bin)) {
      step_drop("price_bin", "取消价格档限制（不再限制价格档）")
    }

    # 3) 放宽玩法，再放宽类型
    if (relax && nrow(current) < min_n && !is.null(f_used$fg_any_multi)) {
      step_drop("fg_any_multi", paste0(
        "放宽玩法条件（原 fg_any_multi = ", req$fg_any_multi, "，现不限制多人/合作玩法）"
      ))
    }
    if (relax && nrow(current) < min_n && !is.null(f_used$genre_cluster)) {
      step_drop("genre_cluster", paste0(
        "放宽类型条件（原 genre_cluster = ", req$genre_cluster, "，现不限制类型）"
      ))
    }
  }

  .finalize_similar_result(current, req, f_used, relaxations, min_n)
}

query_similar_games_by_appid <- function(appid, data = NULL, ...) {
  if (is.null(data)) data <- clean_main_data(load_main_data())
  appid <- as.integer(appid)
  idx <- which(data$appid == appid)
  if (length(idx) == 0) {
    res <- .similar_empty_result("not_found", paste0("未找到 AppID ", appid, "，请检查输入。"))
    return(res)
  }
  seed <- data[idx[1], , drop = FALSE]
  res <- query_similar_games(
    data = data,
    genre_cluster = seed$genre_cluster,
    fg_any_multi = seed$fg_any_multi,
    price_bin = seed$T_price_bin,
    exclude_appid = seed$appid,
    ...
  )
  res$seed_appid <- seed$appid
  res$seed_name <- seed$name
  res
}

print.steam_similar_games <- function(x, ...) {
  cat("SteamLens 相似作品查询结果\n")
  cat("状态：", x$status, "\n")
  cat("说明：", x$message, "\n")
  cat("样本数：", x$n, "（最小阈值 ", x$min_n, "）\n", sep = "")
  cat("是否放宽条件：", if (isTRUE(x$relaxed)) "是" else "否", "\n")
  if (length(x$relaxations) > 0) {
    cat("放宽记录：\n")
    cat(paste0(" - ", x$relaxations, collapse = "\n"), "\n")
  }
  cat("使用条件：\n")
  for (nm in names(x$filters_used)) {
    val <- x$filters_used[[nm]]
    if (!is.null(val)) cat(" - ", nm, " = ", paste(val, collapse = ", "), "\n", sep = "")
  }
  if (x$n > 0) {
    cat("语言组比较：\n")
    print(x$language_comparison, row.names = FALSE)
  }
  invisible(x)
}

# ---------------------------------------------------------------------------
# 表单选项 -> 模型输入映射
# ---------------------------------------------------------------------------

model_input_spec <- function() {
  data.frame(
    field = c(
      "genre_cluster", "T_price_bin", "fg_any_multi", "fg_lang_ge10",
      "fg_zh_cn", "release_year", "T_release_month", "T_has_demo",
      "platform_mac", "platform_linux", "fg_multiplayer", "fg_coop",
      "fg_online_coop", "fg_online_pvp", "fg_indie", "fg_early_access",
      "fg_lang_count", "fg_audio_count", "fg_final_usd"
    ),
    label_zh = c(
      "游戏类型", "价格档", "多人玩法（主口径）", "语言支持组（主口径）",
      "支持简体中文", "发行年份", "发行月份", "是否有试玩版",
      "支持 macOS", "支持 Linux", "Multi-player 标签（对照）", "Co-op 标签（对照）",
      "在线合作", "在线 PvP", "独立游戏标签", "抢先体验",
      "商店语言数（连续）", "音频语言数", "展示价 USD"
    ),
    type = c(
      "分类", "分类", "0/1", "0/1", "0/1", "整数", "整数", "0/1",
      "0/1", "0/1", "0/1", "0/1", "0/1", "0/1", "0/1/NA", "0/1/NA",
      "整数", "整数", "数值"
    ),
    allowed_values = c(
      paste(A_ALLOWED_GENRES, collapse = " | "),
      paste(A_ALLOWED_PRICE_BINS, collapse = " | "),
      "0 = 否；1 = 是", "0 = 少于10种；1 = 至少10种", "0 = 否；1 = 是",
      "2015-2024", "1-12", "0 = 否；1 = 是",
      "0 = 否；1 = 是", "0 = 否；1 = 是", "0 = 否；1 = 是", "0 = 否；1 = 是",
      "0 = 否；1 = 是", "0 = 否；1 = 是", "0 = 否；1 = 是；NA = 缺失（7款）",
      "0 = 否；1 = 是；NA = 缺失（7款）", "1-103", "0-103", "0.49-89.99（4款缺失）"
    ),
    form_mapping = c(
      "下拉选择，直接使用主表 genre_cluster 值",
      "下拉选择，直接使用主表 T_price_bin 值",
      "单选用 fg_any_multi；不要用 T_supports_coop 代替",
      "单选用 fg_lang_ge10；不要用 T_languages_high 代替",
      "单选映射 fg_zh_cn",
      "年份选择或输入",
      "月份选择",
      "是/否映射 1/0",
      "是/否映射 1/0",
      "是/否映射 1/0",
      "对照定义，不与 fg_any_multi 同时入模",
      "对照定义，不与 fg_any_multi 同时入模",
      "是/否映射 1/0",
      "是/否映射 1/0",
      "是/否/未知映射 1/0/NA",
      "是/否/未知映射 1/0/NA",
      "连续语言数，可替代 fg_lang_ge10 做敏感性分析",
      "音频语言数，可选",
      "展示价，不是首发价；连续价格分析时排除 4 个缺失"
    ),
    stringsAsFactors = FALSE
  )
}

map_form_to_model_input <- function(genre_cluster,
                                    price_bin,
                                    any_multi,
                                    lang_ge10,
                                    release_year = NA_integer_,
                                    release_month = NA_integer_,
                                    has_demo = 0L,
                                    platform_mac = 0L,
                                    platform_linux = 0L,
                                    indie = NA_integer_,
                                    early_access = NA_integer_,
                                    multiplayer = NULL,
                                    coop = NULL,
                                    zh_cn = NULL,
                                    online_coop = 0L,
                                    online_pvp = 0L,
                                    audio_count = 0L,
                                    final_usd = NA_real_,
                                    lang_count = NULL) {
  if (!genre_cluster %in% A_ALLOWED_GENRES) {
    stop("genre_cluster 必须是：", paste(A_ALLOWED_GENRES, collapse = ", "))
  }
  if (!price_bin %in% A_ALLOWED_PRICE_BINS) {
    stop("price_bin 必须是：", paste(A_ALLOWED_PRICE_BINS, collapse = ", "))
  }
  check01 <- function(x, name, allow_na = FALSE) {
    if (allow_na && is.na(x)) return(invisible(TRUE))
    if (is.null(x) || is.na(x) || !x %in% c(0, 1)) stop(name, " 必须是 0 或 1")
  }
  check01(any_multi, "any_multi")
  check01(lang_ge10, "lang_ge10")
  check01(has_demo, "has_demo")
  check01(platform_mac, "platform_mac")
  check01(platform_linux, "platform_linux")
  check01(indie, "indie", allow_na = TRUE)
  check01(early_access, "early_access", allow_na = TRUE)
  check01(online_coop, "online_coop")
  check01(online_pvp, "online_pvp")
  if (!is.na(release_year) && (release_year < 2015 || release_year > 2024)) {
    stop("release_year 必须在 2015-2024 之间")
  }
  if (!is.na(release_month) && (release_month < 1 || release_month > 12)) {
    stop("release_month 必须在 1-12 之间")
  }
  if (!is.null(multiplayer)) check01(multiplayer, "multiplayer")
  if (!is.null(coop)) check01(coop, "coop")
  if (!is.null(zh_cn)) check01(zh_cn, "zh_cn")

  data.frame(
    genre_cluster = genre_cluster,
    T_price_bin = price_bin,
    fg_any_multi = as.integer(any_multi),
    fg_lang_ge10 = as.integer(lang_ge10),
    fg_zh_cn = if (is.null(zh_cn)) NA_integer_ else as.integer(zh_cn),
    release_year = as.integer(release_year),
    T_release_month = as.integer(release_month),
    T_has_demo = as.integer(has_demo),
    platform_mac = as.integer(platform_mac),
    platform_linux = as.integer(platform_linux),
    fg_indie = if (is.na(indie)) NA_integer_ else as.integer(indie),
    fg_early_access = if (is.na(early_access)) NA_integer_ else as.integer(early_access),
    fg_multiplayer = if (is.null(multiplayer)) NA_integer_ else as.integer(multiplayer),
    fg_coop = if (is.null(coop)) NA_integer_ else as.integer(coop),
    fg_online_coop = as.integer(online_coop),
    fg_online_pvp = as.integer(online_pvp),
    fg_lang_count = if (is.null(lang_count)) NA_integer_ else as.integer(lang_count),
    fg_audio_count = as.integer(audio_count),
    fg_final_usd = as.numeric(final_usd),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------------
# 字段字典
# ---------------------------------------------------------------------------

build_field_dictionary <- function(main, ref) {
  main_na <- colSums(is.na(main))
  ref_na <- colSums(is.na(ref))
  m <- function(f) if (f %in% names(main_na)) as.integer(main_na[[f]]) else NA_integer_
  r <- function(f) if (f %in% names(ref_na)) as.integer(ref_na[[f]]) else NA_integer_

  main_defs <- list(
    appid = list("Steam AppID（主键）", "整数", "Steam 商店唯一标识，用于跨表关联与划分", "Census / 主表", "id", "唯一；不进入模型"),
    name = list("游戏名称", "文本", "商店显示名称", "主表", "auxiliary", "不进入模型"),
    release_date = list("发行日期", "日期", "主表发行日期（与 Census 口径一致）", "Census / 主表", "auxiliary", "用于派生 release_year、T_release_month"),
    release_year = list("发行年份", "整数", "发行日期所在年份，范围 2015-2024", "主表派生", "feature", "2015-2024；B/C 可作控制变量"),
    T_release_month = list("发行月份", "整数", "发行日期所在月份，1-12", "主表（T_* 口径）", "feature", "可作控制变量"),
    genre_cluster = list("类型聚类", "分类", "游戏类型聚类：action_arcade / casual_puzzle / other / rpg_adventure / strategy_sim", "主表（T_* 口径）", "feature", "表单下拉选项；也用于相似作品筛选"),
    num_genres = list("类型标签数量", "整数", "游戏类型标签个数，0-10", "主表（T_* 口径）", "feature", "可选控制变量"),
    T_has_demo = list("是否有试玩版", "0/1", "是否有 Demo（Census 口径）", "主表（T_* 口径）", "feature", "0/1"),
    T_supports_coop = list("是否支持合作（Census 口径）", "0/1", "Census 合作支持标记；与 fg_coop 仅差 4 款，与 fg_multiplayer 差 767 款", "主表（T_* 口径）", "feature", "对照字段；玩法主口径用 fg_any_multi"),
    T_languages_high = list("是否高语言支持（Census 口径）", "0/1", "Census 语言高支持标记；与 fg_lang_ge10 差 12 款", "主表（T_* 口径）", "feature", "对照字段；语言主口径用 fg_lang_ge10"),
    T_price_bin = list("价格档", "分类", "价格档：0_under_5 / 1_5_to_10 / 2_10_to_20 / 3_20_to_30 / 4_30_plus", "主表（T_* 口径）", "feature", "表单下拉选项；与 fg_list_usd 档位不一致 162/1,631 款"),
    platform_mac = list("支持 macOS", "0/1", "是否支持 macOS", "主表（T_* 口径）", "feature", "0/1"),
    platform_linux = list("支持 Linux", "0/1", "是否支持 Linux", "主表（T_* 口径）", "feature", "0/1"),
    total_positive = list("好评总数", "整数", "累计好评数（Census）", "The Game Census", "leakage_exclude", "目标/泄漏字段，禁止作为预测变量"),
    total_negative = list("差评总数", "整数", "累计差评数（Census）", "The Game Census", "leakage_exclude", "目标/泄漏字段，禁止作为预测变量"),
    reviews = list("累计评测量", "整数", "total_positive + total_negative，范围 96-1,425,252", "The Game Census", "target", "回归目标为 log1p(reviews)；分类中也不得作为输入"),
    positive_share = list("好评率", "数值", "total_positive / reviews，范围 0-1", "The Game Census 派生", "leakage_exclude", "目标/泄漏字段，禁止作为预测变量"),
    high_rating_90 = list("高口碑标签（好评率 >= 90%）", "0/1", "positive_share >= 0.9 记为 1，否则 0", "The Game Census 派生", "target", "C 的分类标签；不得作为输入"),
    fg_matched = list("Fronkon 匹配标记", "0/1", "是否匹配到 Fronkon 来源，主表全部为 1", "Fronkon Games 补入", "auxiliary", "仅作质量检查"),
    fg_name_match = list("名称一致标记", "0/1", "两来源游戏名称是否一致；37 款不一致", "Fronkon Games 补入", "auxiliary", "不一致不剔除，按 AppID 关联"),
    fg_updated_utc = list("Fronkon 快照时间", "时间", "Fronkon 字段更新时间（2026-12-06 至 2026-12-20 UTC），不是评测日期", "Fronkon Games 补入", "auxiliary", "不得当作评测时间或发行后表现"),
    fg_release_date = list("Fronkon 发行日期", "日期", "Fronkon 来源的发行日期", "Fronkon Games 补入", "auxiliary", "与主表日期比对"),
    release_date_match = list("发行日期一致标记", "0/1", "两来源发行日期是否一致；3 款为 0", "跨来源比对派生", "auxiliary", "3 款为 Classic/重制版名称差异，主表保留并打标"),
    fg_list_usd = list("折前价 USD", "数值", "Fronkon 折前价格；仅 1,631 款有值（24.7%）", "Fronkon Games 补入", "feature", "缺失多，不用于全样本连续价格分析；非首发价"),
    fg_final_usd = list("展示价 USD", "数值", "Fronkon 展示价格，可能包含折扣；4 款缺失", "Fronkon Games 补入", "feature", "不是首发价；连续价格分析时排除 4 个缺失"),
    fg_discount_pct = list("折扣百分比", "整数", "展示价相对折前价的折扣百分比；仅 1,631 款有值", "Fronkon Games 补入", "auxiliary", "缺失多，不建议入模"),
    fg_languages = list("语言列表", "文本", "竖线分隔的商店语言及地区变体列表", "Fronkon Games 补入", "auxiliary", "仅用于派生语言数"),
    fg_lang_count = list("商店语言数", "整数", "商店列出的语言及地区变体数，1-103；58 款超过 30", "Fronkon Games 补入", "feature", "连续语言数，可替代 fg_lang_ge10 做敏感性分析；不等于翻译质量"),
    fg_lang_ge10 = list("语言支持组（至少 10 种）", "0/1", "fg_lang_count >= 10 记为 1；主语言分组口径", "Fronkon Games 派生", "group", "B/C 四组分析的语言分组；D 表单语言选项映射到此字段"),
    fg_zh_cn = list("支持简体中文", "0/1", "商店语言列表是否包含简体中文", "Fronkon Games 派生", "feature", "可选表单条件"),
    fg_audio_count = list("音频语言数", "整数", "音频语言数量，0-103", "Fronkon Games 补入", "feature", "可选控制变量"),
    fg_zh_cn_audio = list("支持简体中文音频", "0/1", "是否支持简体中文音频", "Fronkon Games 补入", "feature", "可选控制变量"),
    fg_multiplayer = list("有 Multi-player 标签", "0/1", "独立 Multi-player 标签", "Fronkon Games 补入", "feature", "玩法对照定义"),
    fg_any_multi = list("有 Multi-player 或 Co-op 标签（主口径）", "0/1", "fg_multiplayer 或 fg_coop 任一为 1；主玩法分组口径", "Fronkon Games 派生", "group", "B/C 四组分析的玩法分组；D 表单玩法选项映射到此字段"),
    fg_coop = list("有 Co-op 标签", "0/1", "独立 Co-op 标签", "Fronkon Games 补入", "feature", "玩法对照定义"),
    fg_online_coop = list("在线合作标签", "0/1", "是否有在线合作标签", "Fronkon Games 补入", "feature", "可选控制变量"),
    fg_online_pvp = list("在线 PvP 标签", "0/1", "是否有在线 PvP 标签", "Fronkon Games 补入", "feature", "可选控制变量"),
    fg_indie = list("独立游戏标签", "0/1", "是否有 Indie 类型标签；7 款缺失", "Fronkon Games 补入", "feature", "不能据此判断开发人数或预算；缺失 7 款"),
    fg_early_access = list("抢先体验标签", "0/1", "是否有 Early Access 标签；7 款缺失", "Fronkon Games 补入", "feature", "缺失 7 款"),
    fg_developers = list("开发商", "文本", "开发商名称，逗号分隔；8 款缺失", "Fronkon Games 补入", "auxiliary", "仅作描述，不建议直接入模"),
    fg_publishers = list("发行商", "文本", "发行商名称，逗号分隔；31 款缺失", "Fronkon Games 补入", "auxiliary", "仅作描述，不建议直接入模"),
    fg_genres = list("类型标签列表", "文本", "Fronkon 类型标签，逗号分隔；7 款缺失", "Fronkon Games 补入", "auxiliary", "描述用；主类型用 genre_cluster"),
    fg_tags5 = list("前 5 个标签", "文本", "竖线分隔的前 5 个商店标签；63 款缺失", "Fronkon Games 补入", "auxiliary", "描述用，不建议直接入模"),
    lang_flag_diff = list("语言标记差异", "0/1", "T_languages_high 与 fg_lang_ge10 不一致；12 款", "跨来源比对派生", "auxiliary", "质量检查；主口径用 fg_lang_ge10"),
    multi_flag_diff = list("多人标记差异", "0/1", "T_supports_coop 与 fg_multiplayer 不一致；767 款", "跨来源比对派生", "auxiliary", "质量检查；主口径用 fg_any_multi"),
    coop_flag_diff = list("合作标记差异", "0/1", "T_supports_coop 与 fg_coop 不一致；4 款", "跨来源比对派生", "auxiliary", "质量检查；主口径用 fg_any_multi"),
    price_bin_diff = list("价格档差异", "0/1/NA", "T_price_bin 与 fg_list_usd 所在档不一致；仅 1,631 款可算，162 款为 1", "跨来源比对派生", "auxiliary", "质量检查；缺失 4,983 款")
  )

  ref_defs <- list(
    appid = list("Steam AppID", "整数", "参照表主键", "参照表", "id", "与主表按 AppID 关联；参照表 74,333 行唯一"),
    year = list("发行年份", "整数", "参照表发行年份，2015-2024", "参照表", "feature", "与主表 release_year 比对"),
    in_main = list("是否在主表", "0/1", "1 表示该 AppID 出现在主表，0 表示未入选主表", "参照表", "group", "参照表内部按 in_main 分组比较；不得直接与主表拼接"),
    fg_final_usd = list("展示价 USD", "数值", "参照表展示价格（>0），可能含折扣，最高 999.98", "Fronkon Games", "feature", "参照表筛选条件之一；与主表同口径但不能当首发价"),
    lang_count = list("商店语言数", "整数", "参照表商店语言数；82 款缺失", "参照表", "feature", "与主表 fg_lang_count 同口径"),
    zh_cn = list("支持简体中文", "0/1", "参照表是否支持简体中文；82 款缺失", "参照表", "feature", "与主表 fg_zh_cn 同口径"),
    multiplayer = list("有 Multi-player 标签", "0/1", "参照表 Multi-player 标签；562 款缺失", "参照表", "feature", "与主表 fg_multiplayer 同口径"),
    any_multi = list("有多人或合作标签", "0/1", "参照表 Multi-player 或 Co-op 任一标签；562 款缺失", "参照表", "feature", "与主表 fg_any_multi 同口径"),
    coop = list("有 Co-op 标签", "0/1", "参照表 Co-op 标签；562 款缺失", "参照表", "feature", "与主表 fg_coop 同口径"),
    indie = list("独立游戏标签", "0/1", "参照表 Indie 标签；89 款缺失", "参照表", "feature", "覆盖分析用"),
    early_access = list("抢先体验标签", "0/1", "参照表 Early Access 标签；89 款缺失", "参照表", "feature", "覆盖分析用"),
    spy_positive = list("SteamSpy 好评数", "整数", "SteamSpy 来源好评数；9,099 款与 spy_negative 同时缺失", "SteamSpy（经参照表）", "auxiliary", "与主表 Census 评测量来源不同，不能直接混用"),
    spy_negative = list("SteamSpy 差评数", "整数", "SteamSpy 来源差评数；9,099 款同时缺失", "SteamSpy（经参照表）", "auxiliary", "与主表 Census 评测量来源不同，不能直接混用")
  )

  rows <- list()
  for (f in names(main_defs)) {
    d <- main_defs[[f]]
    rows[[length(rows) + 1]] <- data.frame(
      table = "main", field = f, label_zh = d[[1]], type = d[[2]],
      definition = d[[3]], source = d[[4]], model_role = d[[5]],
      allowed_values_or_range = d[[6]], n_missing = m(f),
      stringsAsFactors = FALSE
    )
  }
  for (f in names(ref_defs)) {
    d <- ref_defs[[f]]
    rows[[length(rows) + 1]] <- data.frame(
      table = "reference", field = f, label_zh = d[[1]], type = d[[2]],
      definition = d[[3]], source = d[[4]], model_role = d[[5]],
      allowed_values_or_range = d[[6]], n_missing = r(f),
      stringsAsFactors = FALSE
    )
  }
  derived <- list(
    list("derived_main", "log1p_reviews", "对数评测量", "数值", "log1p(reviews)，回归目标", "主表派生", "target", "0-14.17（约）", 0L),
    list("derived_main", "group4", "四组分组", "分类", "fg_any_multi × fg_lang_ge10 组合：nonmulti_lang_lt10 / nonmulti_lang_ge10 / multi_lang_lt10 / multi_lang_ge10", "主表派生", "group", "4 个水平", 0L),
    list("derived_split", "split", "训练/测试划分", "分类", "按 group4 × high_rating_90 分层，80% 训练、20% 测试，种子 20261222", "A 划分清单", "auxiliary", "train / test", 0L),
    list("derived_reference", "spy_total", "SteamSpy 总评测量", "整数", "spy_positive + spy_negative；9,099 款缺失", "参照表派生", "auxiliary", "1-1,187,798（非缺失）", 9099L),
    list("derived_reference", "spy_missing", "SteamSpy 缺失标记", "逻辑", "spy_positive 与 spy_negative 同时缺失", "参照表派生", "auxiliary", "TRUE/FALSE", 0L),
    list("derived_reference", "low_attention_lt96", "低关注度标记", "逻辑", "spy_total < 96；缺失为 NA", "参照表派生", "auxiliary", "TRUE/FALSE/NA", 9099L),
    list("derived_reference", "recent_2022_2024", "近年标记", "逻辑", "year >= 2022", "参照表派生", "auxiliary", "TRUE/FALSE", 0L)
  )
  for (d in derived) {
    rows[[length(rows) + 1]] <- data.frame(
      table = d[[1]], field = d[[2]], label_zh = d[[3]], type = d[[4]],
      definition = d[[5]], source = d[[6]], model_role = d[[7]],
      allowed_values_or_range = d[[8]], n_missing = d[[9]],
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# ---------------------------------------------------------------------------
# 供 D 接入的分析页面数据（市场概览 / 数据探索 / 预处理）
# ---------------------------------------------------------------------------

build_dashboard_payload <- function(data, ref, raw = NULL, clean = NULL) {
  if (is.null(raw)) raw <- data
  if (is.null(clean)) clean <- data
  if (!"split" %in% names(data)) data <- make_split(data)
  if (!"spy_total" %in% names(ref)) {
    ref$spy_total <- ref$spy_positive + ref$spy_negative
    ref$spy_missing <- is.na(ref$spy_positive) & is.na(ref$spy_negative)
    ref$low_attention_lt96 <- ifelse(is.na(ref$spy_total), NA, ref$spy_total < A_MIN_REVIEWS)
    ref$recent_2022_2024 <- ref$year >= 2022
  }

  quality <- summarize_quality(raw, clean)
  market <- summarize_market(data)
  transform <- summarize_transform(data)
  reference <- summarize_reference(ref, data)
  split_summary <- summarize_split(data)
  field_dictionary <- build_field_dictionary(raw, ref)
  model_inputs <- model_input_spec()

  simplify_similar <- function(x) {
    list(
      status = x$status, ok = x$ok, message = x$message,
      n = x$n, min_n = x$min_n, relaxed = x$relaxed,
      relaxations = x$relaxations,
      filters_requested = x$filters_requested,
      filters_used = x$filters_used,
      games_top10 = utils::head(x$games, 10),
      distribution = x$distribution,
      language_comparison = x$language_comparison,
      zh_cn_comparison = x$zh_cn_comparison
    )
  }

  similar_examples <- list(
    exact_ok = simplify_similar(query_similar_games(
      data, genre_cluster = "strategy_sim", fg_any_multi = 1,
      price_bin = "4_30_plus"
    )),
    insufficient = simplify_similar(query_similar_games(
      data, genre_cluster = "other", fg_any_multi = 1,
      price_bin = "4_30_plus", lang_ge10 = 1, zh_cn = 1,
      year_range = c(2015, 2016), has_demo = 1, relax = FALSE
    )),
    relaxed = simplify_similar(query_similar_games(
      data, genre_cluster = "other", fg_any_multi = 1,
      price_bin = "4_30_plus", lang_ge10 = 1, zh_cn = 1,
      year_range = c(2015, 2016), has_demo = 1, relax = TRUE
    ))
  )

  list(
    meta = list(
      freeze_version = A_FREEZE_VERSION,
      split_seed = A_SPLIT_SEED,
      split_prop = A_SPLIT_PROP,
      min_reviews = A_MIN_REVIEWS,
      similar_min_n = A_SIMILAR_MIN_N,
      n_main = nrow(data),
      n_reference = nrow(ref),
      n_train = sum(data$split == "train"),
      n_test = sum(data$split == "test")
    ),
    pages = list(
      market = list(
        overview = market$overview,
        by_year = market$by_year,
        by_genre = market$by_genre,
        by_price_bin = market$by_price_bin,
        by_group4 = market$by_group4,
        by_lang_ge10 = market$by_lang_ge10,
        by_any_multi = market$by_any_multi,
        by_zh_cn = market$by_zh_cn,
        reference_overlap = reference$overlap,
        reference_year = reference$year_tab,
        reference_structure = reference$structure_by,
        reference_high_attention = reference$high_attention,
        reference_top_not_main = reference$top_not_main
      ),
      explore = list(
        quality_checks = quality$validation$checks,
        missing_table = quality$missing_table,
        cross_source = quality$cross_source,
        reference_spy = reference$spy_by,
        reference_low_attention = reference$low_by,
        reference_recent = reference$recent_by,
        reference_indie = reference$indie_by,
        reference_indie_low = reference$indie_low_by,
        reference_indie_recent = reference$indie_recent_by
      ),
      preprocess = list(
        cleaning_log = quality$cleaning_log,
        excluded_rows = quality$excluded_rows,
        transform_compare = transform$compare,
        transform_quantiles = transform$quantiles,
        top_games = transform$top_games,
        split_summary = split_summary
      )
    ),
    field_dictionary = field_dictionary,
    model_inputs = model_inputs,
    similar_examples = similar_examples
  )
}
