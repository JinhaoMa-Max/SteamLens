# SteamLens · B 统计推断与关注度回归：可复用核心函数
# 运行环境：R >= 4.2（开发与验证版本 R 4.5.2）
# 约定：从仓库根目录运行，读写使用相对路径 data/、code/、figures/B/
# 依赖冻结数据版本：v1.0-20261222（由 A 冻结，random seed = 20261222）

B_MODEL_VERSION <- "B-v1.0-20261223"
B_EXPECTED_FREEZE <- "v1.0-20261222"
B_MODEL_PATH <- "code/B_attention_model.rds"
B_PAYLOAD_PATH <- "data/B_dashboard_payload.json"
B_EXAMPLES_PATH <- "data/B_examples.json"

B_GENRE_LEVELS <- c("action_arcade", "casual_puzzle", "other", "rpg_adventure", "strategy_sim")
B_PRICE_LEVELS <- c("0_under_5", "1_5_to_10", "2_10_to_20", "3_20_to_30", "4_30_plus")
B_YEAR_LEVELS <- as.character(2015:2024)
B_MONTH_LEVELS <- as.character(1:12)

B_GROUP4_LABELS <- c(
  nonmulti_lang_lt10 = "非多人·<10语",
  nonmulti_lang_ge10 = "非多人·≥10语",
  multi_lang_lt10 = "多人·<10语",
  multi_lang_ge10 = "多人·≥10语"
)

B_PRICE_LABELS <- c(
  "0_under_5" = "<$5",
  "1_5_to_10" = "$5–10",
  "2_10_to_20" = "$10–20",
  "3_20_to_30" = "$20–30",
  "4_30_plus" = "$30+"
)

B_GENRE_LABELS <- c(
  action_arcade = "动作/街机",
  casual_puzzle = "休闲/解谜",
  other = "其他",
  rpg_adventure = "RPG/冒险",
  strategy_sim = "策略/模拟"
)

# ---------------------------------------------------------------------------
# 1. 数据读取与口径校验（严格遵循 Issue #2：仅从 A_split.csv 左连接 split）
# ---------------------------------------------------------------------------

load_frozen_data_b <- function(repo_root = ".") {
  utils_path <- file.path(repo_root, "code/A_utils.R")
  split_path <- file.path(repo_root, "data/A_split.csv")
  main_path <- file.path(repo_root, "data/Steam_enriched.csv")
  summary_path <- file.path(repo_root, "data/A_split_summary.csv")

  if (!file.exists(utils_path)) stop("找不到 A 工具脚本：", utils_path)
  if (!file.exists(split_path)) stop("找不到冻结划分文件：", split_path)

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(repo_root)

  source("code/A_utils.R", encoding = "UTF-8", local = FALSE)
  df <- clean_main_data(load_main_data(main_path))
  split_tab <- readr::read_csv(split_path, show_col_types = FALSE)

  df <- dplyr::left_join(
    df,
    dplyr::select(split_tab, appid, split),
    by = "appid"
  )

  # 强制完整性断言
  stopifnot(
    nrow(df) == 6614L,
    !anyDuplicated(df$appid),
    !anyNA(df$split),
    sum(df$split == "train") == 5289L,
    sum(df$split == "test") == 1325L,
    !any(grepl("\\.(x|y|frozen)$", names(df)))
  )

  # 核对四组样本量与分层计数
  if (file.exists(summary_path)) {
    expected <- readr::read_csv(summary_path, show_col_types = FALSE)
    actual <- df |>
      dplyr::mutate(group4 = as.character(group4), high_rating_90 = as.integer(high_rating_90)) |>
      dplyr::count(split, group4, high_rating_90, name = "n") |>
      dplyr::mutate(n = as.integer(n)) |>
      dplyr::arrange(split, group4, high_rating_90)
    expected_sorted <- expected |>
      dplyr::mutate(group4 = as.character(group4), high_rating_90 = as.integer(high_rating_90), n = as.integer(n)) |>
      dplyr::arrange(split, group4, high_rating_90)
    stopifnot(
      identical(actual$split, expected_sorted$split),
      identical(actual$group4, expected_sorted$group4),
      identical(actual$high_rating_90, expected_sorted$high_rating_90),
      identical(actual$n, expected_sorted$n)
    )
  }

  # 规范建模因子（明确参考基准组）
  df$year_f <- factor(as.character(df$release_year), levels = B_YEAR_LEVELS)
  df$month_f <- factor(as.character(df$T_release_month), levels = B_MONTH_LEVELS)
  df$genre_f <- factor(df$genre_cluster, levels = B_GENRE_LEVELS)
  df$price_f <- factor(df$T_price_bin, levels = B_PRICE_LEVELS)
  df$fg_any_multi <- as.integer(df$fg_any_multi)
  df$fg_lang_ge10 <- as.integer(df$fg_lang_ge10)
  df$fg_zh_cn <- as.integer(df$fg_zh_cn)
  df$T_has_demo <- as.integer(df$T_has_demo)
  df$platform_mac <- as.integer(df$platform_mac)
  df$platform_linux <- as.integer(df$platform_linux)
  df$fg_multiplayer <- as.integer(df$fg_multiplayer)
  df$fg_coop <- as.integer(df$fg_coop)
  df$T_supports_coop <- as.integer(df$T_supports_coop)
  df$T_languages_high <- as.integer(df$T_languages_high)
  df$fg_online_coop <- as.integer(df$fg_online_coop)
  df$fg_online_pvp <- as.integer(df$fg_online_pvp)
  df$log1p_lang_count <- log1p(df$fg_lang_count)

  df
}

# 防泄漏断言：确认公式右侧不含任何目标/泄漏字段
assert_no_leakage <- function(formula_obj, model_label = "") {
  rhs_vars <- all.vars(stats::delete.response(stats::terms(formula_obj)))
  forbidden <- c(
    "total_positive", "total_negative", "reviews",
    "positive_share", "high_rating_90", "log1p_reviews",
    "appid", "name", "fg_updated_utc", "outlier_reviews_raw_iqr",
    "outlier_reviews_log_iqr"
  )
  hits <- intersect(rhs_vars, forbidden)
  if (length(hits) > 0) {
    stop("模型 ", model_label, " 检测到禁止入模/泄漏字段：", paste(hits, collapse = ", "))
  }
  invisible(TRUE)
}

# ---------------------------------------------------------------------------
# 2. 四组描述统计与交互差中差（DID 风格）
# ---------------------------------------------------------------------------

summarize_group4 <- function(data, dataset_label = "全样本") {
  out <- data |>
    dplyr::group_by(fg_any_multi, fg_lang_ge10, group4) |>
    dplyr::summarise(
      n = dplyr::n(),
      mean_log1p = mean(log1p_reviews),
      sd_log1p = stats::sd(log1p_reviews),
      se_log1p = stats::sd(log1p_reviews) / sqrt(dplyr::n()),
      ci_low_log1p = mean_log1p - stats::qt(0.975, df = dplyr::n() - 1) * se_log1p,
      ci_high_log1p = mean_log1p + stats::qt(0.975, df = dplyr::n() - 1) * se_log1p,
      median_log1p = stats::median(log1p_reviews),
      iqr_log1p = stats::IQR(log1p_reviews),
      median_reviews = stats::median(reviews),
      mean_reviews = mean(reviews),
      q25_reviews = stats::quantile(reviews, 0.25, names = FALSE),
      q75_reviews = stats::quantile(reviews, 0.75, names = FALSE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      dataset = dataset_label,
      group4_label = unname(B_GROUP4_LABELS[as.character(group4)]),
      multi_label = ifelse(fg_any_multi == 1, "多人/合作", "非多人"),
      lang_label = ifelse(fg_lang_ge10 == 1, "≥10种语言", "<10种语言")
    ) |>
    dplyr::arrange(fg_any_multi, fg_lang_ge10)

  g <- out
  m00 <- g$mean_log1p[g$fg_any_multi == 0 & g$fg_lang_ge10 == 0]
  m01 <- g$mean_log1p[g$fg_any_multi == 0 & g$fg_lang_ge10 == 1]
  m10 <- g$mean_log1p[g$fg_any_multi == 1 & g$fg_lang_ge10 == 0]
  m11 <- g$mean_log1p[g$fg_any_multi == 1 & g$fg_lang_ge10 == 1]

  attr(out, "contrasts") <- data.frame(
    dataset = dataset_label,
    diff_nonmulti = m01 - m00,
    ratio_nonmulti = exp(m01 - m00),
    diff_multi = m11 - m10,
    ratio_multi = exp(m11 - m10),
    interaction_did = (m11 - m10) - (m01 - m00),
    interaction_ratio = exp((m11 - m10) - (m01 - m00)),
    stringsAsFactors = FALSE
  )
  out
}

# ---------------------------------------------------------------------------
# 3. 双因素方差分析（Two-way ANOVA）及前提检验
# ---------------------------------------------------------------------------

run_two_way_anova <- function(data, dataset_label = "训练集") {
  d <- data
  d$multi_f <- factor(d$fg_any_multi, levels = c(0, 1), labels = c("非多人", "多人/合作"))
  d$lang_f <- factor(d$fg_lang_ge10, levels = c(0, 1), labels = c("<10语", "≥10语"))

  # Type I（标准 aov，仅作对照）
  fit_t1 <- stats::aov(log1p_reviews ~ multi_f * lang_f, data = d)
  t1_raw <- summary(fit_t1)[[1]]
  t1_tbl <- data.frame(
    method = "Type I (aov)",
    term = trimws(rownames(t1_raw)),
    sum_sq = t1_raw[["Sum Sq"]],
    df = t1_raw[["Df"]],
    f_value = t1_raw[["F value"]],
    p_value = t1_raw[["Pr(>F)"]],
    stringsAsFactors = FALSE
  )

  # Type II（不平衡设计主效应检验）
  fit_lm_treat <- stats::lm(log1p_reviews ~ multi_f * lang_f, data = d)
  t2_raw <- car::Anova(fit_lm_treat, type = 2)
  t2_tbl <- data.frame(
    method = "Type II",
    term = rownames(t2_raw),
    sum_sq = t2_raw[["Sum Sq"]],
    df = t2_raw[["Df"]],
    f_value = t2_raw[["F value"]],
    p_value = t2_raw[["Pr(>F)"]],
    stringsAsFactors = FALSE
  )

  # Type III（使用 sum-to-zero 对比，严格规范）
  fit_lm_sum <- stats::lm(
    log1p_reviews ~ multi_f * lang_f,
    data = d,
    contrasts = list(multi_f = stats::contr.sum, lang_f = stats::contr.sum)
  )
  t3_raw <- car::Anova(fit_lm_sum, type = 3)
  t3_tbl <- data.frame(
    method = "Type III (contr.sum)",
    term = rownames(t3_raw),
    sum_sq = t3_raw[["Sum Sq"]],
    df = t3_raw[["Df"]],
    f_value = t3_raw[["F value"]],
    p_value = t3_raw[["Pr(>F)"]],
    stringsAsFactors = FALSE
  )

  # 效应量：基于 Type II 的 η² 与偏 η²
  ss_total <- sum((d$log1p_reviews - mean(d$log1p_reviews))^2)
  ss_res <- t2_tbl$sum_sq[t2_tbl$term == "Residuals"]
  eff_tbl <- t2_tbl |>
    dplyr::mutate(
      eta_sq = ifelse(term == "Residuals", NA_real_, sum_sq / ss_total),
      partial_eta_sq = ifelse(term == "Residuals", NA_real_, sum_sq / (sum_sq + ss_res))
    )

  # 前提检验：Levene (Brown-Forsythe) 方差齐性 + 残差正态性 + 组间 SD 比
  lev <- car::leveneTest(log1p_reviews ~ interaction(multi_f, lang_f), data = d, center = stats::median)
  res <- stats::residuals(fit_lm_treat)
  sd_by_g <- tapply(d$log1p_reviews, interaction(d$multi_f, d$lang_f), stats::sd)
  max_min_sd_ratio <- max(sd_by_g) / min(sd_by_g)

  # Shapiro-Wilk 上限 5000，训练集 5289 时固定种子抽样 5000 仅作参考，并配偏度/峰度说明
  set.seed(20261222)
  shapiro_idx <- if (length(res) > 5000) sample.int(length(res), 5000) else seq_along(res)
  sh <- stats::shapiro.test(res[shapiro_idx])

  # 异方差稳健对照：HC3 Wald 检验（Type III contr.sum）
  vc_hc3 <- sandwich::vcovHC(fit_lm_treat, type = "HC3")
  hc3_coef <- lmtest::coeftest(fit_lm_treat, vcov. = vc_hc3)
  hc3_ci <- lmtest::coefci(fit_lm_treat, vcov. = vc_hc3)
  hc3_tbl <- data.frame(
    term = rownames(hc3_coef),
    estimate = hc3_coef[, "Estimate"],
    se_hc3 = hc3_coef[, "Std. Error"],
    t_hc3 = hc3_coef[, "t value"],
    p_hc3 = hc3_coef[, "Pr(>|t|)"],
    ci_low_hc3 = hc3_ci[, 1],
    ci_high_hc3 = hc3_ci[, 2],
    stringsAsFactors = FALSE
  )

  # Welch 两两比较（不假设方差齐性）
  wt_nonmulti <- stats::t.test(
    log1p_reviews ~ lang_f,
    data = d[d$fg_any_multi == 0, ],
    var.equal = FALSE
  )
  wt_multi <- stats::t.test(
    log1p_reviews ~ lang_f,
    data = d[d$fg_any_multi == 1, ],
    var.equal = FALSE
  )
  welch_tbl <- data.frame(
    subgroup = c("非多人游戏（≥10语 − <10语）", "多人/合作游戏（≥10语 − <10语）"),
    diff_log1p = c(
      unname(diff(wt_nonmulti$estimate)),
      unname(diff(wt_multi$estimate))
    ),
    ci_low = c(-wt_nonmulti$conf.int[2], -wt_multi$conf.int[2]),
    ci_high = c(-wt_nonmulti$conf.int[1], -wt_multi$conf.int[1]),
    t_stat = c(-unname(wt_nonmulti$statistic), -unname(wt_multi$statistic)),
    df = c(unname(wt_nonmulti$parameter), unname(wt_multi$parameter)),
    p_value = c(wt_nonmulti$p.value, wt_multi$p.value),
    stringsAsFactors = FALSE
  )

  # 非参数对照：Kruskal-Wallis（四组整体差异）
  kw <- stats::kruskal.test(log1p_reviews ~ group4, data = d)

  # Bootstrap 稳健核对交互差值（2000次，固定种子）
  set.seed(20261222)
  B_boot <- 2000L
  g00 <- d$log1p_reviews[d$fg_any_multi == 0 & d$fg_lang_ge10 == 0]
  g01 <- d$log1p_reviews[d$fg_any_multi == 0 & d$fg_lang_ge10 == 1]
  g10 <- d$log1p_reviews[d$fg_any_multi == 1 & d$fg_lang_ge10 == 0]
  g11 <- d$log1p_reviews[d$fg_any_multi == 1 & d$fg_lang_ge10 == 1]
  boot_did <- replicate(B_boot, {
    (mean(sample(g11, replace = TRUE)) - mean(sample(g10, replace = TRUE))) -
      (mean(sample(g01, replace = TRUE)) - mean(sample(g00, replace = TRUE)))
  })
  boot_summary <- data.frame(
    dataset = dataset_label,
    n_boot = B_boot,
    did_obs = (mean(g11) - mean(g10)) - (mean(g01) - mean(g00)),
    boot_se = stats::sd(boot_did),
    boot_ci_low = unname(stats::quantile(boot_did, 0.025)),
    boot_ci_high = unname(stats::quantile(boot_did, 0.975)),
    stringsAsFactors = FALSE
  )

  assumptions <- data.frame(
    check = c(
      "Levene 检验 (Brown-Forsythe) F 值",
      "Levene 检验 p 值",
      "最大/最小组标准差比",
      "残差偏度 (Skewness)",
      "残差超额峰度 (Excess Kurtosis)",
      paste0("Shapiro-Wilk W (n=", length(shapiro_idx), ")"),
      "Shapiro-Wilk p 值",
      "Kruskal-Wallis 四组 chi2",
      "Kruskal-Wallis p 值"
    ),
    value = c(
      lev[["F value"]][1],
      lev[["Pr(>F)"]][1],
      max_min_sd_ratio,
      skewness(res),
      kurtosis_excess(res),
      unname(sh$statistic),
      sh$p.value,
      unname(kw$statistic),
      kw$p.value
    ),
    stringsAsFactors = FALSE
  )

  list(
    dataset = dataset_label,
    fit_aov = fit_t1,
    fit_lm = fit_lm_treat,
    type1 = t1_tbl,
    type2 = eff_tbl,
    type3 = t3_tbl,
    assumptions = assumptions,
    hc3_cell_means = hc3_tbl,
    welch_subgroups = welch_tbl,
    bootstrap_did = boot_summary
  )
}

# ---------------------------------------------------------------------------
# 4. 回归模型评估指标（同时给出 log1p 尺度与原始评测量尺度）
# ---------------------------------------------------------------------------

eval_regression_metrics <- function(model, data, split_label = "test", smearing = NULL) {
  y_log <- data$log1p_reviews
  y_raw <- data$reviews
  pred_log <- as.numeric(stats::predict(model, newdata = data))
  resid_log <- y_log - pred_log

  sst <- sum((y_log - mean(y_log))^2)
  sse <- sum(resid_log^2)
  r2_log <- 1 - sse / sst
  rmse_log <- sqrt(mean(resid_log^2))
  mae_log <- mean(abs(resid_log))
  medae_log <- stats::median(abs(resid_log))

  if (is.null(smearing)) {
    smearing <- mean(exp(stats::residuals(model)))
  }
  # 原始尺度（注意：expm1(pred_log) 近似条件中位数；乘以 smearing 后近似条件均值）
  pred_raw_med <- pmax(0, expm1(pred_log))
  pred_raw_mean <- pmax(0, smearing * exp(pred_log) - 1)

  rmse_raw_med <- sqrt(mean((y_raw - pred_raw_med)^2))
  mae_raw_med <- mean(abs(y_raw - pred_raw_med))
  medae_raw_med <- stats::median(abs(y_raw - pred_raw_med))
  smape_raw_med <- mean(2 * abs(y_raw - pred_raw_med) / (abs(y_raw) + abs(pred_raw_med)))
  # 对数还原后的中位数比值（预测/真实）
  median_ratio <- stats::median((pred_raw_med + 1) / (y_raw + 1))

  data.frame(
    split = split_label,
    n = nrow(data),
    r2_log = r2_log,
    rmse_log = rmse_log,
    mae_log = mae_log,
    medae_log = medae_log,
    rmse_raw_median_hat = rmse_raw_med,
    mae_raw_median_hat = mae_raw_med,
    medae_raw_median_hat = medae_raw_med,
    smape_raw_pct = 100 * smape_raw_med,
    median_pred_over_true = median_ratio,
    smearing_factor = smearing,
    bias_mean_raw_smearing = mean(pred_raw_mean - y_raw),
    stringsAsFactors = FALSE
  )
}

# 10折交叉验证（严格在训练集内完成）
cv_lm_rmse <- function(formula_obj, data, k = 10L, seed = 20261222L) {
  set.seed(seed)
  n <- nrow(data)
  folds <- sample(rep(seq_len(k), length.out = n))
  rmses <- numeric(k)
  maes <- numeric(k)
  r2s <- numeric(k)
  for (i in seq_len(k)) {
    tr <- data[folds != i, , drop = FALSE]
    va <- data[folds == i, , drop = FALSE]
    fit <- stats::lm(formula_obj, data = tr)
    pred <- as.numeric(stats::predict(fit, newdata = va))
    y <- va$log1p_reviews
    rmses[i] <- sqrt(mean((y - pred)^2))
    maes[i] <- mean(abs(y - pred))
    r2s[i] <- 1 - sum((y - pred)^2) / sum((y - mean(y))^2)
  }
  data.frame(cv_r2 = mean(r2s), cv_rmse = mean(rmses), cv_mae = mean(maes), stringsAsFactors = FALSE)
}

# 提取 OLS 与 HC3 稳健系数对比表
extract_coef_table <- function(fit, robust_type = "HC3") {
  s <- summary(fit)
  vc_hc <- sandwich::vcovHC(fit, type = robust_type)
  ct_hc <- lmtest::coeftest(fit, vcov. = vc_hc)
  ci_ols <- stats::confint(fit)
  ci_hc <- lmtest::coefci(fit, vcov. = vc_hc)

  keep <- rownames(s$coefficients)
  data.frame(
    term = keep,
    estimate = s$coefficients[keep, "Estimate"],
    se_ols = s$coefficients[keep, "Std. Error"],
    p_ols = s$coefficients[keep, "Pr(>|t|)"],
    ci_low_ols = ci_ols[keep, 1],
    ci_high_ols = ci_ols[keep, 2],
    se_hc3 = ct_hc[keep, "Std. Error"],
    t_hc3 = ct_hc[keep, "t value"],
    p_hc3 = ct_hc[keep, "Pr(>|t|)"],
    ci_low_hc3 = ci_hc[keep, 1],
    ci_high_hc3 = ci_hc[keep, 2],
    pct_diff_geom = 100 * (exp(s$coefficients[keep, "Estimate"]) - 1),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

# 计算关键简单斜率：非多人语言差、多人语言差、交互差（含 OLS 与 HC3 CI）
compute_simple_slopes <- function(fit,
                                  lang_var = "fg_lang_ge10",
                                  multi_var = "fg_any_multi",
                                  model_label = "主模型",
                                  vcov_hc = NULL) {
  b <- stats::coef(fit)
  if (is.null(vcov_hc)) vcov_hc <- sandwich::vcovHC(fit, type = "HC3")
  v_ols <- stats::vcov(fit)
  df_res <- fit$df.residual

  int_name_1 <- paste0(lang_var, ":", multi_var)
  int_name_2 <- paste0(multi_var, ":", lang_var)
  int_name <- if (int_name_1 %in% names(b)) int_name_1 else if (int_name_2 %in% names(b)) int_name_2 else NA_character_

  make_contrast <- function(label, weights) {
    w <- rep(0, length(b))
    names(w) <- names(b)
    for (nm in names(weights)) {
      if (!nm %in% names(w)) stop("找不到系数项：", nm)
      w[nm] <- weights[[nm]]
    }
    est <- sum(w * b)
    se_o <- sqrt(as.numeric(t(w) %*% v_ols %*% w))
    se_h <- sqrt(as.numeric(t(w) %*% vcov_hc %*% w))
    t_crit <- stats::qt(0.975, df = df_res)
    p_o <- 2 * stats::pt(-abs(est / se_o), df = df_res)
    p_h <- 2 * stats::pt(-abs(est / se_h), df = df_res)
    data.frame(
      model = model_label,
      contrast = label,
      est_log1p = est,
      se_ols = se_o,
      ci_low_ols = est - t_crit * se_o,
      ci_high_ols = est + t_crit * se_o,
      p_ols = p_o,
      se_hc3 = se_h,
      ci_low_hc3 = est - t_crit * se_h,
      ci_high_hc3 = est + t_crit * se_h,
      p_hc3 = p_h,
      ratio_hat = exp(est),
      pct_diff_hat = 100 * (exp(est) - 1),
      pct_ci_low_hc3 = 100 * (exp(est - t_crit * se_h) - 1),
      pct_ci_high_hc3 = 100 * (exp(est + t_crit * se_h) - 1),
      stringsAsFactors = FALSE
    )
  }

  w_nonmulti <- stats::setNames(1, lang_var)
  if (!is.na(int_name)) {
    w_multi <- stats::setNames(c(1, 1), c(lang_var, int_name))
    w_int <- stats::setNames(1, int_name)
    dplyr::bind_rows(
      make_contrast("非多人：语言≥10 vs <10", w_nonmulti),
      make_contrast("多人：语言≥10 vs <10", w_multi),
      make_contrast("交互项（多人差值 − 非多人差值）", w_int)
    )
  } else {
    make_contrast("总体：语言≥10 vs <10（无交互）", w_nonmulti)
  }
}

# ---------------------------------------------------------------------------
# 5. 回归模型集拟合与比较
# ---------------------------------------------------------------------------

fit_b_models <- function(train_df, test_df) {
  formulas <- list(
    M0_baseline = log1p_reviews ~ year_f + price_f + genre_f,
    M1_main = log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 + fg_any_multi,
    M2_interaction = log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 * fg_any_multi,
    M3_full = log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 * fg_any_multi +
      T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f
  )

  labels <- c(
    M0_baseline = "M0 控制变量基准",
    M1_main = "M1 + 语言与玩法主效应",
    M2_interaction = "M2 + 语言×玩法交互项",
    M3_full = "M3 + 发行与平台特征（推荐主模型）"
  )

  fits <- list()
  metrics_rows <- list()
  for (nm in names(formulas)) {
    assert_no_leakage(formulas[[nm]], nm)
    fit <- stats::lm(formulas[[nm]], data = train_df)
    fits[[nm]] <- fit

    sm <- mean(exp(stats::residuals(fit)))
    tr_m <- eval_regression_metrics(fit, train_df, "train", smearing = sm)
    te_m <- eval_regression_metrics(fit, test_df, "test", smearing = sm)
    cv_m <- cv_lm_rmse(formulas[[nm]], train_df, k = 10L, seed = 20261222L)
    s <- summary(fit)

    metrics_rows[[nm]] <- data.frame(
      model_id = nm,
      model_label = unname(labels[nm]),
      n_train = nrow(train_df),
      n_test = nrow(test_df),
      k_params = length(stats::coef(fit)),
      train_r2 = s$r.squared,
      train_adj_r2 = s$adj.r.squared,
      train_rmse_log = tr_m$rmse_log,
      train_mae_log = tr_m$mae_log,
      aic = stats::AIC(fit),
      bic = stats::BIC(fit),
      cv10_r2 = cv_m$cv_r2,
      cv10_rmse_log = cv_m$cv_rmse,
      cv10_mae_log = cv_m$cv_mae,
      test_r2_log = te_m$r2_log,
      test_rmse_log = te_m$rmse_log,
      test_mae_log = te_m$mae_log,
      test_medae_log = te_m$medae_log,
      test_rmse_raw = te_m$rmse_raw_median_hat,
      test_mae_raw = te_m$mae_raw_median_hat,
      test_medae_raw = te_m$medae_raw_median_hat,
      test_smape_pct = te_m$smape_raw_pct,
      smearing_factor = sm,
      stringsAsFactors = FALSE
    )
  }

  # M4 扩展完整案例对照（包含有 7 个缺失值的 fg_indie/fg_early_access 及细分标签）
  f_m4 <- log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 * fg_any_multi +
    T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f +
    fg_indie + fg_early_access + fg_online_coop + fg_online_pvp + num_genres + fg_audio_count
  assert_no_leakage(f_m4, "M4_extended")
  tr_cc <- train_df |>
    dplyr::filter(!is.na(fg_indie), !is.na(fg_early_access))
  te_cc <- test_df |>
    dplyr::filter(!is.na(fg_indie), !is.na(fg_early_access))
  fit_m4 <- stats::lm(f_m4, data = tr_cc)
  fits[["M4_extended"]] <- fit_m4
  sm4 <- mean(exp(stats::residuals(fit_m4)))
  tr_m4 <- eval_regression_metrics(fit_m4, tr_cc, "train", smearing = sm4)
  te_m4 <- eval_regression_metrics(fit_m4, te_cc, "test", smearing = sm4)
  cv_m4 <- cv_lm_rmse(f_m4, tr_cc, k = 10L, seed = 20261222L)
  s4 <- summary(fit_m4)

  metrics_rows[["M4_extended"]] <- data.frame(
    model_id = "M4_extended",
    model_label = "M4 扩展特征对照（完整案例，含缺失字段）",
    n_train = nrow(tr_cc),
    n_test = nrow(te_cc),
    k_params = length(stats::coef(fit_m4)),
    train_r2 = s4$r.squared,
    train_adj_r2 = s4$adj.r.squared,
    train_rmse_log = tr_m4$rmse_log,
    train_mae_log = tr_m4$mae_log,
    aic = stats::AIC(fit_m4),
    bic = stats::BIC(fit_m4),
    cv10_r2 = cv_m4$cv_r2,
    cv10_rmse_log = cv_m4$cv_rmse,
    cv10_mae_log = cv_m4$cv_mae,
    test_r2_log = te_m4$r2_log,
    test_rmse_log = te_m4$rmse_log,
    test_mae_log = te_m4$mae_log,
    test_medae_log = te_m4$medae_log,
    test_rmse_raw = te_m4$rmse_raw_median_hat,
    test_mae_raw = te_m4$mae_raw_median_hat,
    test_medae_raw = te_m4$medae_raw_median_hat,
    test_smape_pct = te_m4$smape_raw_pct,
    smearing_factor = sm4,
    stringsAsFactors = FALSE
  )

  # 嵌套模型 F 检验（M0 -> M1 -> M2 -> M3，全部在相同 n=5289 上比较）
  nested_raw <- stats::anova(
    fits$M0_baseline, fits$M1_main, fits$M2_interaction, fits$M3_full
  )
  nested_tbl <- data.frame(
    comparison = c("M0 基准", "M1 vs M0（加主效应）", "M2 vs M1（加交互项）", "M3 vs M2（加发行与平台）"),
    res_df = nested_raw$Res.Df,
    rss = nested_raw$RSS,
    df_diff = nested_raw$Df,
    sum_sq_diff = nested_raw$`Sum of Sq`,
    f_value = nested_raw$F,
    p_value = nested_raw$`Pr(>F)`,
    stringsAsFactors = FALSE
  )

  # 同时提供与 M3 同样本（完整案例）下 M4 vs M3 的 F 检验
  fit_m3_cc <- stats::lm(formulas$M3_full, data = tr_cc)
  m4_vs_m3_raw <- stats::anova(fit_m3_cc, fit_m4)
  m4_vs_m3 <- data.frame(
    comparison = "M4 vs M3（完整案例，加独立/EA/细标签/音轨）",
    n_train_cc = nrow(tr_cc),
    df_diff = m4_vs_m3_raw$Df[2],
    rss_m3 = m4_vs_m3_raw$RSS[1],
    rss_m4 = m4_vs_m3_raw$RSS[2],
    f_value = m4_vs_m3_raw$F[2],
    p_value = m4_vs_m3_raw$`Pr(>F)`[2],
    stringsAsFactors = FALSE
  )

  # M2 与 M3 均提取简单斜率
  slopes <- dplyr::bind_rows(
    compute_simple_slopes(fits$M2_interaction, model_label = "M2 控制年份/价格/类型"),
    compute_simple_slopes(fits$M3_full, model_label = "M3 完整主模型"),
    compute_simple_slopes(fits$M4_extended, model_label = "M4 扩展对照（完整案例）")
  )

  list(
    formulas = c(formulas, list(M4_extended = f_m4)),
    fits = fits,
    comparison = dplyr::bind_rows(metrics_rows),
    nested_f = nested_tbl,
    m4_vs_m3 = m4_vs_m3,
    simple_slopes = slopes,
    primary_id = "M3_full",
    primary_fit = fits$M3_full
  )
}

# ---------------------------------------------------------------------------
# 6. 模型诊断（异方差、共线性、正态性、杠杆与高影响点）
# ---------------------------------------------------------------------------

run_diagnostics <- function(fit, train_df) {
  bp <- lmtest::bptest(fit)
  bp_koenker <- lmtest::bptest(fit, studentize = TRUE)
  res <- stats::residuals(fit)
  std_res <- stats::rstandard(fit)
  stu_res <- stats::rstudent(fit)
  cooks <- stats::cooks.distance(fit)
  hat <- stats::hatvalues(fit)
  n <- nrow(train_df)
  p <- length(stats::coef(fit))

  cook_thresh <- 4 / n
  hat_thresh <- 2 * p / n

  # 多重共线性：使用 car::vif(type = "predictor") 检查各预测变量 GVIF
  vif_raw <- car::vif(fit, type = "predictor")
  vif_tbl <- data.frame(
    term = rownames(vif_raw),
    gvif = as.numeric(vif_raw[["GVIF"]]),
    df = as.numeric(vif_raw[["Df"]]),
    gvif_adj = as.numeric(vif_raw[["GVIF^(1/(2*Df))"]]),
    stringsAsFactors = FALSE
  )

  # 影响最大的前 10 款游戏
  diag_df <- data.frame(
    appid = train_df$appid,
    name = train_df$name,
    release_year = train_df$release_year,
    genre_cluster = train_df$genre_cluster,
    T_price_bin = train_df$T_price_bin,
    fg_any_multi = train_df$fg_any_multi,
    fg_lang_ge10 = train_df$fg_lang_ge10,
    reviews = train_df$reviews,
    log1p_reviews = train_df$log1p_reviews,
    fitted = stats::fitted(fit),
    residual = res,
    rstudent = stu_res,
    hat = hat,
    cooks_d = cooks,
    stringsAsFactors = FALSE
  )
  top_influence <- diag_df |>
    dplyr::arrange(dplyr::desc(cooks_d)) |>
    dplyr::slice_head(n = 10)

  # 残差正态性
  set.seed(20261222)
  sh_idx <- if (length(res) > 5000) sample.int(length(res), 5000) else seq_along(res)
  sh <- stats::shapiro.test(res[sh_idx])

  summary_tbl <- data.frame(
    check = c(
      "Breusch-Pagan (studentized/Koenker) LM",
      "Breusch-Pagan p 值",
      "Breusch-Pagan (非 studentized) p 值",
      "残差偏度",
      "残差超额峰度",
      paste0("Shapiro-Wilk W (n=", length(sh_idx), ")"),
      "Shapiro-Wilk p 值",
      "Cook's D > 4/n 样本数",
      "Cook's D > 4/n 占比(%)",
      "Cook's D 最大值",
      "Cook's D > 0.5 样本数",
      "|学生化残差| > 3 样本数",
      "高杠杆值 (hat > 2p/n) 样本数",
      "非交互项最大 GVIF^(1/(2*Df))"
    ),
    value = c(
      unname(bp_koenker$statistic),
      bp_koenker$p.value,
      lmtest::bptest(fit, studentize = FALSE)$p.value,
      skewness(res),
      kurtosis_excess(res),
      unname(sh$statistic),
      sh$p.value,
      sum(cooks > cook_thresh),
      100 * mean(cooks > cook_thresh),
      max(cooks),
      sum(cooks > 0.5),
      sum(abs(stu_res) > 3),
      sum(hat > hat_thresh),
      max(vif_tbl$gvif_adj[!grepl(":", vif_tbl$term)], na.rm = TRUE)
    ),
    stringsAsFactors = FALSE
  )

  list(
    summary = summary_tbl,
    vif = vif_tbl,
    top_influence = top_influence,
    diag_data = diag_df,
    bp_koenker = bp_koenker,
    cook_thresh = cook_thresh,
    hat_thresh = hat_thresh
  )
}

# ---------------------------------------------------------------------------
# 7. 稳健性复核（极端值、玩法定义、语言定义、时间子样本、日期不一致）
# ---------------------------------------------------------------------------

run_robustness_checks <- function(train_df, primary_fit) {
  base_f <- log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 * fg_any_multi +
    T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f

  run_one <- function(id, label, data, f, lang_var = "fg_lang_ge10", multi_var = "fg_any_multi") {
    assert_no_leakage(f, id)
    fit <- stats::lm(f, data = data)
    vc <- sandwich::vcovHC(fit, type = "HC3")
    sl <- compute_simple_slopes(fit, lang_var = lang_var, multi_var = multi_var, model_label = label, vcov_hc = vc)
    int_row <- sl[grepl("^交互项", sl$contrast), , drop = FALSE]
    nm_row <- sl[grepl("^非多人", sl$contrast), , drop = FALSE]
    mu_row <- sl[grepl("^多人", sl$contrast), , drop = FALSE]
    s <- summary(fit)

    data.frame(
      check_id = id,
      scenario = label,
      n = nrow(data),
      adj_r2 = s$adj.r.squared,
      nonmulti_est = if (nrow(nm_row) == 1) nm_row$est_log1p else NA_real_,
      multi_est = if (nrow(mu_row) == 1) mu_row$est_log1p else NA_real_,
      int_est = if (nrow(int_row) == 1) int_row$est_log1p else NA_real_,
      int_ci_low_hc3 = if (nrow(int_row) == 1) int_row$ci_low_hc3 else NA_real_,
      int_ci_high_hc3 = if (nrow(int_row) == 1) int_row$ci_high_hc3 else NA_real_,
      int_p_hc3 = if (nrow(int_row) == 1) int_row$p_hc3 else NA_real_,
      int_pct_hc3 = if (nrow(int_row) == 1) int_row$pct_diff_hat else NA_real_,
      stringsAsFactors = FALSE
    )
  }

  cooks <- stats::cooks.distance(primary_fit)
  q99_reviews <- stats::quantile(train_df$reviews, 0.99, names = FALSE)
  q99_cook <- stats::quantile(cooks, 0.99, names = FALSE)

  rows <- list(
    run_one("R0_base", "基准：主模型 M3（全部训练集）", train_df, base_f),
    run_one("R1_no_log_iqr_outlier", "剔除 log1p(reviews) IQR 异常值", train_df[train_df$outlier_reviews_log_iqr == 0, ], base_f),
    run_one("R2_no_top1pct_reviews", "剔除评测量前 1% 极端热门作品", train_df[train_df$reviews <= q99_reviews, ], base_f),
    run_one("R3_no_top1pct_cook", "剔除 Cook's D 前 1% 高影响点", train_df[cooks <= q99_cook, ], base_f),
    run_one("R4_alt_multiplayer", "玩法改用 fg_multiplayer", train_df,
      log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 * fg_multiplayer +
        T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f,
      multi_var = "fg_multiplayer"
    ),
    run_one("R5_alt_coop", "玩法改用 fg_coop", train_df,
      log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 * fg_coop +
        T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f,
      multi_var = "fg_coop"
    ),
    run_one("R6_alt_T_coop", "玩法改用原 T_supports_coop", train_df,
      log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 * T_supports_coop +
        T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f,
      multi_var = "T_supports_coop"
    ),
    run_one("R7_alt_T_lang", "语言改用原 T_languages_high", train_df,
      log1p_reviews ~ year_f + price_f + genre_f + T_languages_high * fg_any_multi +
        T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f,
      lang_var = "T_languages_high"
    ),
    run_one("R8_no_lang_gt30", "剔除语言数 > 30 的游戏", train_df[train_df$fg_lang_count <= 30, ], base_f),
    run_one("R9_date_match_only", "剔除跨源发行日期不一致的 3 款", train_df[train_df$release_date_match == 1, ], base_f),
    run_one("R10_2015_2019", "子样本：2015–2019 年发行", train_df[train_df$release_year <= 2019, ],
      log1p_reviews ~ droplevels(year_f) + price_f + genre_f + fg_lang_ge10 * fg_any_multi +
        T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f
    ),
    run_one("R11_2020_2024", "子样本：2020–2024 年发行", train_df[train_df$release_year >= 2020, ],
      log1p_reviews ~ droplevels(year_f) + price_f + genre_f + fg_lang_ge10 * fg_any_multi +
        T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f
    ),
    run_one("R12_no_zh_cn_control", "移除 fg_zh_cn 控制（避免简中与≥10语共变）", train_df,
      log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 * fg_any_multi +
        T_has_demo + platform_mac + platform_linux + month_f
    )
  )

  # 连续语言数敏感性（单独列出）
  f_cont <- log1p_reviews ~ year_f + price_f + genre_f + log1p_lang_count * fg_any_multi +
    T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f
  fit_cont <- stats::lm(f_cont, data = train_df)
  vc_cont <- sandwich::vcovHC(fit_cont, type = "HC3")
  sl_cont <- compute_simple_slopes(
    fit_cont, lang_var = "log1p_lang_count", multi_var = "fg_any_multi",
    model_label = "连续语言数 log1p(fg_lang_count)", vcov_hc = vc_cont
  )

  # 与全样本上重跑 M3 比较（仅做复核，不用于评估测试误差）
  list(
    table = dplyr::bind_rows(rows),
    continuous_lang_fit = fit_cont,
    continuous_lang_slopes = sl_cont
  )
}

# ---------------------------------------------------------------------------
# 8. 构建可独立保存、给 D 轻量调用的模型包（.rds）
# ---------------------------------------------------------------------------

build_b_model_bundle <- function(models_out, train_df, test_df) {
  fit <- models_out$primary_fit
  # 剥离冗长环境/多余副本，保留 predict()、vcovHC 预测标准误所需全部要素
  vc_hc3 <- sandwich::vcovHC(fit, type = "HC3")
  smearing <- mean(exp(stats::residuals(fit)))
  sigma_hat <- summary(fit)$sigma
  primary_metrics <- models_out$comparison[models_out$comparison$model_id == models_out$primary_id, , drop = FALSE]

  # 精简 lm 对象（去掉 5,289 行训练明细与 QR 大矩阵），使 .rds 从 ~7MB 瘦身到数十 KB，仍完整支持 model.matrix() 预测
  fit_clean <- list(
    coefficients = fit$coefficients,
    rank = fit$rank,
    assign = fit$assign,
    df.residual = fit$df.residual,
    xlevels = fit$xlevels,
    contrasts = fit$contrasts,
    terms = fit$terms
  )
  attr(fit_clean$terms, ".Environment") <- baseenv()
  class(fit_clean) <- "lm"

  bundle <- list(
    model_version = B_MODEL_VERSION,
    freeze_version = B_EXPECTED_FREEZE,
    model_id = models_out$primary_id,
    model_label = "M3 含交互项多元线性回归（HC3 稳健标准误）",
    formula_str = paste(deparse(stats::formula(fit)), collapse = " "),
    target_var = "log1p(reviews)",
    target_unit_note = "模型内部预测对数评测量 log1p(reviews)；expm1(log1p_reviews_hat) 为原始评测条数的条件中位数近似估计（含 95% 置信区间），并非销量或因果增幅。",
    fit = fit_clean,
    vcov_hc3 = vc_hc3,
    df_residual = fit$df.residual,
    sigma = sigma_hat,
    smearing_factor = smearing,
    n_train = nrow(train_df),
    n_test = nrow(test_df),
    levels = list(
      year_f = B_YEAR_LEVELS,
      month_f = B_MONTH_LEVELS,
      genre_f = B_GENRE_LEVELS,
      price_f = B_PRICE_LEVELS
    ),
    required_fields = c(
      "genre_cluster", "T_price_bin", "fg_any_multi", "fg_lang_ge10",
      "release_year", "T_release_month", "T_has_demo",
      "platform_mac", "platform_linux", "fg_zh_cn"
    ),
    optional_defaults = list(
      release_year = 2019L,
      T_release_month = 6L,
      T_has_demo = 0L,
      platform_mac = 0L,
      platform_linux = 0L,
      fg_zh_cn = 0L
    ),
    metrics = as.list(primary_metrics[1, ]),
    simple_slopes = models_out$simple_slopes[models_out$simple_slopes$model == "M3 完整主模型", , drop = FALSE],
    created_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )
  class(bundle) <- c("steamlens_b_model", "list")
  bundle
}

# ---------------------------------------------------------------------------
# 9. 中文字体自动探测（兼容 Linux / Windows / macOS）
# ---------------------------------------------------------------------------

detect_cjk_font <- function() {
  if (.Platform$OS.type == "windows") {
    return("Microsoft YaHei")
  }
  if (Sys.info()[["sysname"]] == "Darwin") {
    return("PingFang SC")
  }
  # Linux：优先 Noto Sans CJK SC，其次文泉驿/文鼎
  fc <- tryCatch(system2("fc-list", c(":lang=zh", "family"), stdout = TRUE, stderr = FALSE), error = function(e) character(0))
  if (length(fc) > 0) {
    fams <- unique(trimws(unlist(strsplit(fc, ","))))
    for (pref in c("Noto Sans CJK SC", "Source Han Sans SC", "WenQuanYi Micro Hei", "WenQuanYi Zen Hei", "Droid Sans Fallback")) {
      if (pref %in% fams) return(pref)
    }
    return(fams[1])
  }
  "sans"
}
