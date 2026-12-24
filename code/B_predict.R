#!/usr/bin/env Rscript
# SteamLens · B 关注度回归模型：面向 D 的轻量独立预测接口
# 特点：仅依赖 R 基础包（stats/utils），无需加载 car/dplyr/readr/rmarkdown，毫秒级响应
#
# R 内调用示例：
#   source("code/B_predict.R", encoding = "UTF-8")
#   res <- predict_attention(list(
#     genre_cluster = "strategy_sim", T_price_bin = "4_30_plus",
#     fg_any_multi = 1, fg_lang_ge10 = 1, fg_zh_cn = 1,
#     release_year = 2020, T_release_month = 8, T_has_demo = 1,
#     platform_mac = 1, platform_linux = 1
#   ))
#
# 命令行 JSON 调用示例（便于 Python/Node/Go/Web 前端调用）：
#   Rscript code/B_predict.R --json '{"genre_cluster":"strategy_sim","T_price_bin":"4_30_plus","fg_any_multi":1,"fg_lang_ge10":1}'

B_DEFAULT_MODEL_PATH <- "code/B_attention_model.rds"

load_b_model <- function(path = B_DEFAULT_MODEL_PATH) {
  if (!file.exists(path)) {
    stop("找不到 B 模型文件：", path, "。请先运行 Rscript code/B_train.R 生成。")
  }
  bundle <- readRDS(path)
  if (!inherits(bundle, "steamlens_b_model")) {
    stop("文件不是有效的 steamlens_b_model 对象：", path)
  }
  bundle
}

.b_coerce_input_df <- function(input, bundle) {
  warnings_out <- character(0)

  if (is.list(input) && !is.data.frame(input)) {
    df <- as.data.frame(input, stringsAsFactors = FALSE)
  } else if (is.data.frame(input)) {
    df <- input
  } else {
    stop("input 必须是 list 或 data.frame")
  }

  if (nrow(df) == 0) stop("input 不能为空")

  # 兼容 A 表单字段别名（如 any_multi -> fg_any_multi）
  aliases <- c(
    price_bin = "T_price_bin",
    any_multi = "fg_any_multi",
    lang_ge10 = "fg_lang_ge10",
    zh_cn = "fg_zh_cn",
    release_month = "T_release_month",
    has_demo = "T_has_demo"
  )
  for (old_nm in names(aliases)) {
    new_nm <- aliases[[old_nm]]
    if (old_nm %in% names(df) && !new_nm %in% names(df)) {
      df[[new_nm]] <- df[[old_nm]]
    }
  }

  # 必填校验
  must_have <- c("genre_cluster", "T_price_bin", "fg_any_multi", "fg_lang_ge10")
  missing_must <- setdiff(must_have, names(df))
  if (length(missing_must) > 0) {
    stop("缺少必填字段：", paste(missing_must, collapse = ", "))
  }

  # 可选字段默认值填充（并记录提示，方便前端展示）
  defaults <- bundle$optional_defaults
  for (nm in names(defaults)) {
    if (!nm %in% names(df) || all(is.na(df[[nm]]))) {
      df[[nm]] <- defaults[[nm]]
      warnings_out <- c(warnings_out, paste0("未提供 ", nm, "，已使用参考默认值 ", defaults[[nm]]))
    } else if (any(is.na(df[[nm]]))) {
      df[[nm]][is.na(df[[nm]])] <- defaults[[nm]]
      warnings_out <- c(warnings_out, paste0(nm, " 含缺失值，已使用参考默认值 ", defaults[[nm]]))
    }
  }

  # 枚举与范围校验
  bad_genre <- setdiff(unique(as.character(df$genre_cluster)), bundle$levels$genre_f)
  if (length(bad_genre) > 0) {
    stop("未知 genre_cluster：", paste(bad_genre, collapse = ", "),
         "。可选值：", paste(bundle$levels$genre_f, collapse = ", "))
  }
  bad_price <- setdiff(unique(as.character(df$T_price_bin)), bundle$levels$price_f)
  if (length(bad_price) > 0) {
    stop("未知 T_price_bin：", paste(bad_price, collapse = ", "),
         "。可选值：", paste(bundle$levels$price_f, collapse = ", "))
  }

  for (nm in c("fg_any_multi", "fg_lang_ge10", "T_has_demo", "platform_mac", "platform_linux", "fg_zh_cn")) {
    vals <- as.numeric(df[[nm]])
    if (any(is.na(vals)) || any(!vals %in% c(0, 1))) {
      stop(nm, " 必须为 0 或 1")
    }
    df[[nm]] <- as.integer(vals)
  }

  yrs <- as.integer(df$release_year)
  if (any(is.na(yrs))) stop("release_year 不能为空")
  if (any(yrs < 2015L | yrs > 2024L)) {
    warnings_out <- c(warnings_out, "release_year 超出模型训练范围 2015-2024，已截断至最近年份水平（仅供参考）")
    yrs <- pmin(2024L, pmax(2015L, yrs))
  }
  mths <- as.integer(df$T_release_month)
  if (any(is.na(mths)) || any(mths < 1L | mths > 12L)) {
    stop("T_release_month 必须在 1-12 之间")
  }

  newdata <- data.frame(
    year_f = factor(as.character(yrs), levels = bundle$levels$year_f),
    month_f = factor(as.character(mths), levels = bundle$levels$month_f),
    genre_f = factor(as.character(df$genre_cluster), levels = bundle$levels$genre_f),
    price_f = factor(as.character(df$T_price_bin), levels = bundle$levels$price_f),
    fg_lang_ge10 = df$fg_lang_ge10,
    fg_any_multi = df$fg_any_multi,
    T_has_demo = df$T_has_demo,
    platform_mac = df$platform_mac,
    platform_linux = df$platform_linux,
    fg_zh_cn = df$fg_zh_cn,
    stringsAsFactors = FALSE
  )

  list(newdata = newdata, warnings = warnings_out)
}

predict_attention <- function(input,
                              model = NULL,
                              model_path = B_DEFAULT_MODEL_PATH,
                              interval_level = 0.95) {
  if (is.null(model)) model <- load_b_model(model_path)
  if (!is.numeric(interval_level) || interval_level <= 0 || interval_level >= 1) {
    stop("interval_level 必须在 (0, 1) 之间")
  }

  prep <- .b_coerce_input_df(input, model)
  nd <- prep$newdata

  # 设计矩阵（去掉因变量）
  tt <- stats::delete.response(stats::terms(model$fit))
  X <- stats::model.matrix(tt, data = nd)
  b <- stats::coef(model$fit)
  # 对齐列顺序
  X <- X[, names(b), drop = FALSE]

  log_hat <- as.numeric(X %*% b)
  # 使用 HC3 稳健协方差矩阵计算均值估计置信区间（CI）
  se_mean_hc3 <- sqrt(pmax(0, diag(X %*% model$vcov_hc3 %*% t(X))))
  # 个体预测区间（PI）= sqrt(se_mean_hc3^2 + sigma^2)
  se_pred_hc3 <- sqrt(se_mean_hc3^2 + model$sigma^2)

  t_crit <- stats::qt(1 - (1 - interval_level) / 2, df = model$df_residual)
  ci_lo <- log_hat - t_crit * se_mean_hc3
  ci_hi <- log_hat + t_crit * se_mean_hc3
  pi_lo <- log_hat - t_crit * se_pred_hc3
  pi_hi <- log_hat + t_crit * se_pred_hc3

  out <- data.frame(
    model_id = model$model_id,
    model_version = model$model_version,
    freeze_version = model$freeze_version,
    interval_level = interval_level,
    # 对数尺度（模型原生输出单位：log1p(reviews)）
    log1p_reviews_hat = round(log_hat, 4),
    log1p_se_hc3 = round(se_mean_hc3, 4),
    log1p_ci_low = round(ci_lo, 4),
    log1p_ci_high = round(ci_hi, 4),
    log1p_pi_low = round(pi_lo, 4),
    log1p_pi_high = round(pi_hi, 4),
    # 原始评测量尺度（expm1 还原，含义：同类条件典型/中位数近似评测条数）
    reviews_median_hat = round(pmax(0, expm1(log_hat)), 1),
    reviews_ci_low = round(pmax(0, expm1(ci_lo)), 1),
    reviews_ci_high = round(pmax(0, expm1(ci_hi)), 1),
    reviews_pi_low = round(pmax(0, expm1(pi_lo)), 1),
    reviews_pi_high = round(pmax(0, expm1(pi_hi)), 1),
    # Smearing 均值近似（仅作参考，因长尾极偏易受极端爆款拉高）
    reviews_smearing_mean_hat = round(pmax(0, model$smearing_factor * exp(log_hat) - 1), 1),
    unit_note = model$target_unit_note,
    stringsAsFactors = FALSE
  )

  list(
    status = "ok",
    n = nrow(out),
    predictions = out,
    warnings = prep$warnings,
    se_method = "HC3 稳健标准误",
    interpretation_note = "返回值为历史条件下的关联估计，不是预期销量增幅；reviews_median_hat 为 log1p_reviews_hat 经 expm1() 还原后的评测条数参考值。"
  )
}

# 比较两套发行方案（例如固定类型/玩法/价格，仅切换语言组）
compare_attention_scenarios <- function(scenario_a,
                                        scenario_b,
                                        model = NULL,
                                        model_path = B_DEFAULT_MODEL_PATH,
                                        interval_level = 0.95) {
  if (is.null(model)) model <- load_b_model(model_path)

  pa <- .b_coerce_input_df(scenario_a, model)
  pb <- .b_coerce_input_df(scenario_b, model)
  if (nrow(pa$newdata) != 1 || nrow(pb$newdata) != 1) {
    stop("scenario_a 和 scenario_b 各自必须为单条方案")
  }

  ra <- predict_attention(scenario_a, model = model, interval_level = interval_level)
  rb <- predict_attention(scenario_b, model = model, interval_level = interval_level)

  tt <- stats::delete.response(stats::terms(model$fit))
  b <- stats::coef(model$fit)
  Xa <- stats::model.matrix(tt, data = pa$newdata)[, names(b), drop = FALSE]
  Xb <- stats::model.matrix(tt, data = pb$newdata)[, names(b), drop = FALSE]
  d <- Xb - Xa

  diff_log <- as.numeric(d %*% b)
  se_diff <- sqrt(max(0, as.numeric(d %*% model$vcov_hc3 %*% t(d))))
  t_crit <- stats::qt(1 - (1 - interval_level) / 2, df = model$df_residual)
  t_stat <- if (se_diff > 0) diff_log / se_diff else NA_real_
  p_val <- if (is.na(t_stat)) NA_real_ else 2 * stats::pt(-abs(t_stat), df = model$df_residual)

  diff_ci_lo <- diff_log - t_crit * se_diff
  diff_ci_hi <- diff_log + t_crit * se_diff

  ratio_hat <- exp(diff_log)
  pct_diff_hat <- 100 * (ratio_hat - 1)
  pct_ci_lo <- 100 * (exp(diff_ci_lo) - 1)
  pct_ci_hi <- 100 * (exp(diff_ci_hi) - 1)

  list(
    status = "ok",
    model_version = model$model_version,
    freeze_version = model$freeze_version,
    scenario_a = ra$predictions[1, ],
    scenario_b = rb$predictions[1, ],
    comparison_b_minus_a = data.frame(
      diff_log1p = round(diff_log, 4),
      se_hc3 = round(se_diff, 4),
      ci_low_log1p = round(diff_ci_lo, 4),
      ci_high_log1p = round(diff_ci_hi, 4),
      p_hc3 = p_val,
      ratio_hat = round(ratio_hat, 4),
      pct_diff_hat = round(pct_diff_hat, 2),
      pct_ci_low_hc3 = round(pct_ci_lo, 2),
      pct_ci_high_hc3 = round(pct_ci_hi, 2),
      stringsAsFactors = FALSE
    ),
    warnings = unique(c(ra$warnings, rb$warnings)),
    interpretation_note = sprintf(
      "在模型控制其他条件不变时，方案 B 相对方案 A 的 log1p(reviews) 估计差为 %.3f（HC3 95%% CI [%.3f, %.3f]），对应典型评测量相对差异约 %+.1f%%（历史关联，不代表因果增幅）。",
      diff_log, diff_ci_lo, diff_ci_hi, pct_diff_hat
    )
  )
}

# 命令行入口（仅在直接用 Rscript 执行时运行）
if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) >= 2 && args[1] == "--json") {
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      stop("命令行 --json 模式需要 jsonlite 包")
    }
    payload <- jsonlite::fromJSON(args[2], simplifyVector = TRUE)
    if (!is.null(payload$scenario_a) && !is.null(payload$scenario_b)) {
      res <- compare_attention_scenarios(payload$scenario_a, payload$scenario_b)
    } else {
      res <- predict_attention(payload)
    }
    cat(jsonlite::toJSON(res, auto_unbox = TRUE, pretty = TRUE, digits = NA), "\n")
  } else if (length(args) == 1 && args[1] == "--demo") {
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      stop("演示模式需要 jsonlite 包")
    }
    ex <- list(
      genre_cluster = "strategy_sim", T_price_bin = "4_30_plus",
      fg_any_multi = 1, fg_lang_ge10 = 1, fg_zh_cn = 1,
      release_year = 2020, T_release_month = 8, T_has_demo = 1,
      platform_mac = 1, platform_linux = 1
    )
    res <- predict_attention(ex)
    cat(jsonlite::toJSON(res, auto_unbox = TRUE, pretty = TRUE, digits = NA), "\n")
  } else {
    cat("用法：\n")
    cat("  Rscript code/B_predict.R --demo\n")
    cat("  Rscript code/B_predict.R --json '{\"genre_cluster\":\"strategy_sim\",\"T_price_bin\":\"4_30_plus\",\"fg_any_multi\":1,\"fg_lang_ge10\":1}'\n")
  }
}
