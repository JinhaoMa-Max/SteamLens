#!/usr/bin/env Rscript
# SteamLens · B 关注度回归三阶段迭代比较（Gen 1 基准 -> Gen 2 课内优化 -> Gen 3 课外进阶）
# 原则：
#   1. 完全保留第一代 M3（code/B_attention_model.rds 与 code/B_predict.R），不破坏 D 端现有接口；
#   2. 所有词频筛选、中位数填补、标准化、随机截距、交叉验证均严格只在训练集（n=5,289）内完成；
#   3. 测试集（n=1,325）只做留出评估，绝不把目标/泄漏字段放进任何模型；
#   4. 按发行商设随机截距（lme4::lmer）并单独对比“已见发行商 vs 未见发行商”测试误差，与 C 三阶段风格对齐。
#
# 运行方式：在仓库根目录执行 Rscript code/B_stages.R

options(scipen = 999)

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(ggplot2)
  library(scales)
  library(patchwork)
  library(MASS)
  library(lme4)
  library(mgcv)
  library(rpart)
  library(jsonlite)
})

source("code/B_utils.R", encoding = "UTF-8")

# ---------------------------------------------------------------------------
# 样式与路径
# ---------------------------------------------------------------------------

cjk_font <- detect_cjk_font()
message("使用中文字体：", cjk_font)

theme_set(
  theme_minimal(base_size = 11, base_family = cjk_font) +
    theme(
      plot.title = element_text(face = "bold", size = 12.2, hjust = 0),
      plot.subtitle = element_text(colour = "grey35", size = 9.3, hjust = 0),
      plot.caption = element_text(colour = "grey45", size = 8.3, hjust = 1),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      strip.text = element_text(face = "bold", size = 10)
    )
)

fig_dir <- "figures/B"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create("data", showWarnings = FALSE, recursive = TRUE)
dir.create("models", showWarnings = FALSE, recursive = TRUE)

save_stage_fig <- function(p, name, width = 9.2, height = 5.0, dpi = 150) {
  path <- file.path(fig_dir, name)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggplot2::ggsave(filename = path, plot = p, width = width, height = height,
                    dpi = dpi, device = ragg::agg_png, bg = "white")
  } else {
    ggplot2::ggsave(filename = path, plot = p, width = width, height = height,
                    dpi = dpi, bg = "white")
  }
  path
}

COL_GEN1 <- "#6C7A89"
COL_GEN2 <- "#2B7A78"
COL_GEN3 <- "#E07A5F"
COL_ACC  <- "#3D5A80"
COL_WARN <- "#C44536"

# ---------------------------------------------------------------------------
# 1. 读取冻结数据（严格按 Issue #2）
# ---------------------------------------------------------------------------

message("1) 读取冻结数据并校验划分...")
df <- load_frozen_data_b(".")
train_raw <- df[df$split == "train", , drop = FALSE]
test_raw  <- df[df$split == "test", , drop = FALSE]

stopifnot(nrow(train_raw) == 5289L, nrow(test_raw) == 1325L)

# 固定 5 折划分（严格在训练集内，所有模型共用同一套折号，便于公平比较）
set.seed(20261222L)
cv_folds <- sample(rep(1:5, length.out = nrow(train_raw)))

# ---------------------------------------------------------------------------
# 2. 特征工程函数（严格由训练集定义词表、中位数与发行商规范名）
# ---------------------------------------------------------------------------

normalize_publisher <- function(x) {
  s <- ifelse(is.na(x) | trimws(x) == "", "__UNKNOWN__", x)
  # 对齐主发行商第一项，统一大小写与多余空格（与 C 课外分组思路一致）
  s <- trimws(sub(",.*$", "", s))
  s <- tolower(gsub("\\s+", " ", s))
  s[s == ""] <- "__UNKNOWN__"
  s
}

split_tokens <- function(vec, sep_regex) {
  lapply(vec, function(s) {
    if (is.na(s) || trimws(s) == "") return(character(0))
    unique(trimws(unlist(strsplit(s, sep_regex))))
  })
}

safe_col <- function(prefix, tok) {
  paste0(prefix, gsub("[^a-z0-9]+", "_", tolower(tok)))
}

# 过滤容易直接暗示“口碑/评价好坏”或无意义的标签，确保尽量只留内容与题材属性
B_SKIP_TAGS <- c("masterpiece", "overwhelmingly positive", "great soundtrack")

build_stage_features <- function(train_d, test_d, min_tag_freq = 50L, min_genre_freq = 50L, min_lang_freq = 150L) {
  # 发行商规范名
  pub_tr <- normalize_publisher(train_d$fg_publishers)
  pub_te <- normalize_publisher(test_d$fg_publishers)

  # 训练集内统计词表（严格防测试集泄漏）
  lang_tok_tr <- split_tokens(train_d$fg_languages, "\\|")
  lang_tok_te <- split_tokens(test_d$fg_languages, "\\|")
  lang_freq <- sort(table(unlist(lang_tok_tr)), decreasing = TRUE)
  keep_langs <- setdiff(names(lang_freq[lang_freq >= min_lang_freq]), "English") # English 几乎全有(98%)

  gen_tok_tr <- split_tokens(train_d$fg_genres, ",")
  gen_tok_te <- split_tokens(test_d$fg_genres, ",")
  gen_freq <- sort(table(unlist(gen_tok_tr)), decreasing = TRUE)
  keep_genres <- setdiff(names(gen_freq[gen_freq >= min_genre_freq]), c("Indie", "Early Access"))

  tag_tok_tr <- split_tokens(train_d$fg_tags5, "\\|")
  tag_tok_te <- split_tokens(test_d$fg_tags5, "\\|")
  tag_freq <- sort(table(unlist(tag_tok_tr)), decreasing = TRUE)
  keep_tags <- names(tag_freq[tag_freq >= min_tag_freq])
  keep_tags <- keep_tags[!tolower(keep_tags) %in% B_SKIP_TAGS]

  # 展示价中位数（按价格档在训练集内填补 4 个缺失）
  bin_med <- tapply(train_d$fg_final_usd, train_d$T_price_bin, stats::median, na.rm = TRUE)
  global_usd_med <- stats::median(train_d$fg_final_usd, na.rm = TRUE)

  # 发行商在训练集内出现次数（仅计次，不使用任何目标值！）
  pub_cnt_tbl <- table(pub_tr[pub_tr != "__UNKNOWN__"])
  # 自发行标记：开发商与发行商规范名均非空且相同
  dev_tr <- normalize_publisher(train_d$fg_developers)
  dev_te <- normalize_publisher(test_d$fg_developers)

  add_common <- function(d, pub, dev, l_tok, g_tok, t_tok) {
    out <- d
    out$pub_norm <- pub
    out$pub_seen <- as.integer(pub %in% names(pub_cnt_tbl))
    out$pub_game_cnt <- ifelse(pub %in% names(pub_cnt_tbl), as.integer(pub_cnt_tbl[pub]), 0L)
    out$log_pub_cnt <- log1p(out$pub_game_cnt)
    out$self_publish <- as.integer(pub != "__UNKNOWN__" & dev != "__UNKNOWN__" & pub == dev)

    out$meta_missing <- as.integer(is.na(d$fg_indie) | is.na(d$fg_early_access) | is.na(d$fg_genres))
    out$indie_f <- factor(ifelse(is.na(d$fg_indie), "0", as.character(d$fg_indie)),
                          levels = c("0", "1"))
    out$ea_f <- factor(ifelse(is.na(d$fg_early_access), "0", as.character(d$fg_early_access)),
                       levels = c("0", "1"))
    out$price_missing <- as.integer(is.na(d$fg_final_usd))
    usd_imp <- d$fg_final_usd
    na_idx <- which(is.na(usd_imp))
    if (length(na_idx) > 0) {
      fill_vals <- bin_med[as.character(d$T_price_bin[na_idx])]
      fill_vals[is.na(fill_vals)] <- global_usd_med
      usd_imp[na_idx] <- as.numeric(fill_vals)
    }
    out$usd_imp <- usd_imp
    out$log_final_usd <- log1p(usd_imp)
    out$log_lang <- log1p(d$fg_lang_count)
    out$log_audio <- log1p(d$fg_audio_count)
    out$fg_zh_cn_audio <- as.integer(d$fg_zh_cn_audio)
    out$genre_missing <- as.integer(is.na(d$fg_genres))
    out$tags_missing <- as.integer(is.na(d$fg_tags5))

    # 语言哑变量
    lang_cols <- character(0)
    for (tok in keep_langs) {
      cn <- safe_col("lg_", tok)
      out[[cn]] <- as.integer(vapply(l_tok, function(v) tok %in% v, logical(1)))
      lang_cols <- c(lang_cols, cn)
    }
    # 细分类型哑变量
    genre_cols <- character(0)
    for (tok in keep_genres) {
      cn <- safe_col("gn_", tok)
      out[[cn]] <- as.integer(vapply(g_tok, function(v) tok %in% v, logical(1)))
      genre_cols <- c(genre_cols, cn)
    }
    # 商店标签哑变量
    tag_cols <- character(0)
    for (tok in keep_tags) {
      cn <- safe_col("tg_", tok)
      out[[cn]] <- as.integer(vapply(t_tok, function(v) tok %in% v, logical(1)))
      tag_cols <- c(tag_cols, cn)
    }
    attr(out, "lang_cols") <- lang_cols
    attr(out, "genre_cols") <- genre_cols
    attr(out, "tag_cols") <- tag_cols
    out
  }

  tr <- add_common(train_d, pub_tr, dev_tr, lang_tok_tr, gen_tok_tr, tag_tok_tr)
  te <- add_common(test_d,  pub_te, dev_te, lang_tok_te, gen_tok_te, tag_tok_te)

  # 确保列名无冲突且去重
  list(
    train = tr,
    test = te,
    keep_langs = keep_langs,
    keep_genres = keep_genres,
    keep_tags = keep_tags,
    lang_cols = unique(attr(tr, "lang_cols")),
    genre_cols = unique(attr(tr, "genre_cols")),
    tag_cols = unique(attr(tr, "tag_cols")),
    bin_med = bin_med,
    global_usd_med = global_usd_med
  )
}

feat <- build_stage_features(train_raw, test_raw, min_tag_freq = 50L, min_genre_freq = 50L, min_lang_freq = 150L)
tr <- feat$train
te <- feat$test

message(sprintf("   训练集特征词表：具体语种 %d 项、细分类型 %d 项、商店标签 %d 项",
                length(feat$lang_cols), length(feat$genre_cols), length(feat$tag_cols)))
message(sprintf("   测试集已见发行商 %d 款（%.1f%%），未见发行商 %d 款（%.1f%%）",
                sum(te$pub_seen == 1), 100 * mean(te$pub_seen == 1),
                sum(te$pub_seen == 0), 100 * mean(te$pub_seen == 0)))

# 统一指标函数
calc_metrics <- function(y_true, y_pred, stage, model_id, model_label, k_params = NA_integer_,
                         cv_r2 = NA_real_, cv_rmse = NA_real_, cv_mae = NA_real_, note = "") {
  res <- y_true - y_pred
  sst <- sum((y_true - mean(y_true))^2)
  r2 <- 1 - sum(res^2) / sst
  rmse <- sqrt(mean(res^2))
  mae <- mean(abs(res))
  medae_log <- stats::median(abs(res))
  raw_true <- pmax(0, expm1(y_true))
  raw_pred <- pmax(0, expm1(y_pred))
  medae_raw <- stats::median(abs(raw_true - raw_pred))
  data.frame(
    stage = stage,
    model_id = model_id,
    model_label = model_label,
    k_params = k_params,
    cv5_r2 = cv_r2,
    cv5_rmse_log = cv_rmse,
    cv5_mae_log = cv_mae,
    test_r2_log = r2,
    test_rmse_log = rmse,
    test_mae_log = mae,
    test_medae_log = medae_log,
    test_medae_raw = medae_raw,
    note = note,
    stringsAsFactors = FALSE
  )
}

# 5折 CV 通用器
run_cv5 <- function(fit_pred_fn, data, folds) {
  oof <- numeric(nrow(data))
  for (f in sort(unique(folds))) {
    idx_tr <- which(folds != f)
    idx_va <- which(folds == f)
    oof[idx_va] <- fit_pred_fn(data[idx_tr, , drop = FALSE], data[idx_va, , drop = FALSE])
  }
  y <- data$log1p_reviews
  res <- y - oof
  list(
    oof = oof,
    r2 = 1 - sum(res^2) / sum((y - mean(y))^2),
    rmse = sqrt(mean(res^2)),
    mae = mean(abs(res))
  )
}

# ---------------------------------------------------------------------------
# 3. 构造各阶段模型公式（全部通过 assert_no_leakage 检查）
# ---------------------------------------------------------------------------

# 第一阶段：保留原 M3 基准（与 code/B_attention_model.rds 完全一致）
f_g1 <- log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 * fg_any_multi +
  T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f

# 第二阶段（课内优化）：
# 2a 增补结构化商店属性（独立/EA/在线合作/PvP/类型数/音轨/中文配音/展示价）
f_g2a <- log1p_reviews ~ year_f + price_f + genre_f + fg_lang_ge10 * fg_any_multi +
  T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f +
  indie_f + ea_f + meta_missing + fg_online_coop + fg_online_pvp + num_genres + log_audio +
  fg_zh_cn_audio + log_final_usd + price_missing + self_publish

# 2b 细化具体语种 + 连续语言对数二次项 + 细分类型
f_g2b_vars <- c(
  "year_f", "price_f", "genre_f", "fg_lang_ge10 * fg_any_multi",
  "log_lang", "I(log_lang^2)",
  "T_has_demo", "platform_mac", "platform_linux", "fg_zh_cn", "month_f",
  "indie_f", "ea_f", "meta_missing", "fg_online_coop", "fg_online_pvp", "num_genres", "log_audio",
  "fg_zh_cn_audio", "log_final_usd", "I(log_final_usd^2)", "price_missing",
  "self_publish",
  feat$lang_cols, feat$genre_cols
)
f_g2b <- stats::as.formula(paste("log1p_reviews ~", paste(f_g2b_vars, collapse = " + ")))

# 2c 再加高频商店标签（内容/题材属性）
f_g2c_vars <- c(f_g2b_vars, "tags_missing", feat$tag_cols)
f_g2c <- stats::as.formula(paste("log1p_reviews ~", paste(f_g2c_vars, collapse = " + ")))

# 2e 课内关键模型（对标 C 的 broad 课内混合模型）：扩展标签 + 按发行商设随机截距 lme4::lmer
f_g2e_lmm <- stats::as.formula(paste(
  "log1p_reviews ~", paste(f_g2c_vars, collapse = " + "), "+ (1 | pub_norm)"
))

# 检查无泄漏
for (nm in c("f_g1", "f_g2a", "f_g2b", "f_g2c", "f_g2e_lmm")) {
  assert_no_leakage(get(nm), nm)
}

# ---------------------------------------------------------------------------
# 4. 逐代拟合、5折 CV 与留出测试集评估
# ---------------------------------------------------------------------------

message("2) 运行第一阶段（Gen 1：保留 M3 基准）...")
pred_store <- list()
metrics_list <- list()

m_g1 <- stats::lm(f_g1, data = tr)
cv_g1 <- run_cv5(function(dtr, dva) as.numeric(predict(stats::lm(f_g1, data = dtr), newdata = dva)), tr, cv_folds)
p_g1 <- as.numeric(predict(m_g1, newdata = te))
pred_store$G1_M3 <- p_g1
metrics_list$G1_M3 <- calc_metrics(
  te$log1p_reviews, p_g1, "第一代（初始基准）", "G1_M3", "Gen1: M3 基础线性回归（原版保留）",
  k_params = length(coef(m_g1)), cv_r2 = cv_g1$r2, cv_rmse = cv_g1$rmse, cv_mae = cv_g1$mae,
  note = "10项无缺失商店字段，D端默认兼容接口"
)

message("3) 运行第二阶段（Gen 2：课内特征细化 + 逐步回归 + 发行商随机截距混合模型）...")
# 2a
m_g2a <- stats::lm(f_g2a, data = tr)
cv_g2a <- run_cv5(function(dtr, dva) as.numeric(predict(stats::lm(f_g2a, data = dtr), newdata = dva)), tr, cv_folds)
p_g2a <- as.numeric(predict(m_g2a, newdata = te))
pred_store$G2a_struct <- p_g2a
metrics_list$G2a_struct <- calc_metrics(
  te$log1p_reviews, p_g2a, "第二代（课内优化）", "G2a_struct", "Gen2a: + 结构化属性/展示价/音轨",
  k_params = length(coef(m_g2a)), cv_r2 = cv_g2a$r2, cv_rmse = cv_g2a$rmse, cv_mae = cv_g2a$mae,
  note = "补入独立/EA/在线玩法/音轨/中文配音/展示价/自发行"
)

# 2b
m_g2b <- stats::lm(f_g2b, data = tr)
cv_g2b <- run_cv5(function(dtr, dva) as.numeric(predict(stats::lm(f_g2b, data = dtr), newdata = dva)), tr, cv_folds)
p_g2b <- as.numeric(predict(m_g2b, newdata = te))
pred_store$G2b_lang_genre <- p_g2b
metrics_list$G2b_lang_genre <- calc_metrics(
  te$log1p_reviews, p_g2b, "第二代（课内优化）", "G2b_lang_genre", "Gen2b: + 具体语种/细分类型/二次项",
  k_params = length(coef(m_g2b)), cv_r2 = cv_g2b$r2, cv_rmse = cv_g2b$rmse, cv_mae = cv_g2b$mae,
  note = "把仅看≥10语细化为具体语种+连续曲线项+细分类型"
)

# 2c（全标签 OLS）
m_g2c <- stats::lm(f_g2c, data = tr)
cv_g2c <- run_cv5(function(dtr, dva) as.numeric(predict(stats::lm(f_g2c, data = dtr), newdata = dva)), tr, cv_folds)
p_g2c <- as.numeric(predict(m_g2c, newdata = te))
pred_store$G2c_tags_ols <- p_g2c
metrics_list$G2c_tags_ols <- calc_metrics(
  te$log1p_reviews, p_g2c, "第二代（课内优化）", "G2c_tags_ols", "Gen2c: + 高频商店标签（OLS）",
  k_params = length(coef(m_g2c)), cv_r2 = cv_g2c$r2, cv_rmse = cv_g2c$rmse, cv_mae = cv_g2c$mae,
  note = sprintf("在训练集筛选频次≥50的 %d 个内容标签（注明动态性局限）", length(feat$tag_cols))
)

# 2d（课内逐步回归：从 G2a 前向逐步 AIC 筛选语种/细分类型/标签）
message("   正在运行前向逐步回归（AIC）...")
m_g2d_step <- MASS::stepAIC(
  m_g2a,
  scope = list(lower = f_g1, upper = f_g2c),
  direction = "forward",
  steps = 60,
  trace = FALSE
)
p_g2d <- as.numeric(predict(m_g2d_step, newdata = te))
f_g2d <- stats::formula(m_g2d_step)
cv_g2d <- run_cv5(function(dtr, dva) as.numeric(predict(stats::lm(f_g2d, data = dtr), newdata = dva)), tr, cv_folds)
pred_store$G2d_stepwise <- p_g2d
metrics_list$G2d_stepwise <- calc_metrics(
  te$log1p_reviews, p_g2d, "第二代（课内优化）", "G2d_stepwise", "Gen2d: 前向逐步回归（AIC）",
  k_params = length(coef(m_g2d_step)), cv_r2 = cv_g2d$r2, cv_rmse = cv_g2d$rmse, cv_mae = cv_g2d$mae,
  note = sprintf("从 G2a 前向筛选，参数从 %d 精简至 %d", length(coef(m_g2c)), length(coef(m_g2d_step)))
)

# 2e（课内线性混合模型：按发行商设随机截距，与 C 的课内优化版 broad 思路一致！）
message("   正在拟合发行商随机截距混合模型（lme4::lmer）...")
fit_lmm_safe <- function(dtr, dva) {
  fit <- suppressMessages(suppressWarnings(
    lme4::lmer(f_g2e_lmm, data = dtr, REML = FALSE,
               control = lme4::lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
  ))
  as.numeric(predict(fit, newdata = dva, allow.new.levels = TRUE))
}
m_g2e_lmm <- suppressMessages(suppressWarnings(
  lme4::lmer(f_g2e_lmm, data = tr, REML = TRUE,
             control = lme4::lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
))
cv_g2e <- run_cv5(fit_lmm_safe, tr, cv_folds)
p_g2e <- as.numeric(predict(m_g2e_lmm, newdata = te, allow.new.levels = TRUE))
pred_store$G2e_pub_lmm <- p_g2e
vc_lmm <- as.data.frame(lme4::VarCorr(m_g2e_lmm))
pub_sd <- vc_lmm$sdcor[vc_lmm$grp == "pub_norm"]
res_sd <- vc_lmm$sdcor[vc_lmm$grp == "Residual"]
icc_pub <- pub_sd^2 / (pub_sd^2 + res_sd^2)
metrics_list$G2e_pub_lmm <- calc_metrics(
  te$log1p_reviews, p_g2e, "第二代（课内优化）", "G2e_pub_lmm", "Gen2e: 扩展标签 + 发行商随机截距（LMM）",
  k_params = length(lme4::fixef(m_g2e_lmm)) + 2L, cv_r2 = cv_g2e$r2, cv_rmse = cv_g2e$rmse, cv_mae = cv_g2e$mae,
  note = sprintf("与 C 课内混合模型对齐；发行商组内相关 ICC=%.3f", icc_pub)
)

message("4) 运行第三阶段（Gen 3：课外进阶 —— GAM 平滑曲线 + 岭回归 + 回归树）...")

# 3a: GAM（广义可加模型，可解释非线性平滑曲线）
f_g3a_vars <- c(
  "s(log_lang, k=8)",
  "s(log_lang, by=factor(fg_any_multi), k=8)",
  "fg_any_multi",
  "s(log_audio, k=6)",
  "s(log_final_usd, k=8)",
  "year_f", "price_f", "genre_f", "T_has_demo", "platform_mac", "platform_linux",
  "fg_zh_cn", "month_f", "indie_f", "ea_f", "fg_online_coop", "fg_online_pvp",
  "num_genres", "fg_zh_cn_audio", "price_missing", "self_publish", "meta_missing",
  "tags_missing", feat$lang_cols, feat$genre_cols, feat$tag_cols
)
f_g3a <- stats::as.formula(paste("log1p_reviews ~", paste(f_g3a_vars, collapse = " + ")))
assert_no_leakage(f_g3a, "G3a_GAM")

# 3a & 3d 共享 5 折 GAM 拟合（使用 bam/REML 加速，避免重复跑两遍 5 折 GAM）
m_g3a <- mgcv::gam(f_g3a, data = tr, method = "REML")
p_g3a <- as.numeric(predict(m_g3a, newdata = te))
oof_gam <- numeric(nrow(tr))
oof_gam_pub <- numeric(nrow(tr))
for (f in 1:5) {
  i_tr <- which(cv_folds != f)
  i_va <- which(cv_folds == f)
  dtr <- tr[i_tr, , drop = FALSE]
  dva <- tr[i_va, , drop = FALSE]
  g <- mgcv::gam(f_g3a, data = dtr, method = "REML")
  pr_va <- as.numeric(predict(g, newdata = dva))
  oof_gam[i_va] <- pr_va
  r_tr <- dtr$log1p_reviews - as.numeric(predict(g, newdata = dtr))
  re_mod <- suppressMessages(lme4::lmer(r ~ 1 + (1 | pub_norm),
                                        data = data.frame(r = r_tr, pub_norm = dtr$pub_norm),
                                        REML = TRUE))
  re_tbl <- lme4::ranef(re_mod)$pub_norm
  re_fix <- unname(lme4::fixef(re_mod)[1])
  pub_eff <- re_tbl[match(dva$pub_norm, rownames(re_tbl)), "(Intercept)"]
  pub_eff[is.na(pub_eff)] <- 0
  oof_gam_pub[i_va] <- pr_va + re_fix + pub_eff
}
pred_store$G3a_GAM <- p_g3a
metrics_list$G3a_GAM <- calc_metrics(
  te$log1p_reviews, p_g3a, "第三代（课外进阶）", "G3a_GAM", "Gen3a: GAM 广义可加平滑曲线（不含发行商）",
  k_params = round(sum(m_g3a$edf)),
  cv_r2 = 1 - sum((tr$log1p_reviews - oof_gam)^2) / sum((tr$log1p_reviews - mean(tr$log1p_reviews))^2),
  cv_rmse = sqrt(mean((tr$log1p_reviews - oof_gam)^2)),
  cv_mae = mean(abs(tr$log1p_reviews - oof_gam)),
  note = "捕捉语言数/音轨/展示价非线性边际递减，可直接画曲线"
)

# 3b: 岭回归（纯矩阵闭式解 + 5折 CV 选惩罚参数 lambda，零额外依赖）
ridge_design <- function(d_tr, d_te) {
  f_rhs <- stats::delete.response(stats::terms(f_g2c))
  X_tr <- stats::model.matrix(f_rhs, data = d_tr)[, -1, drop = FALSE]
  X_te <- stats::model.matrix(f_rhs, data = d_te)[, -1, drop = FALSE]
  mu <- colMeans(X_tr)
  sdv <- apply(X_tr, 2, stats::sd)
  keep <- sdv > 1e-8
  X_tr_s <- scale(X_tr[, keep, drop = FALSE], center = mu[keep], scale = sdv[keep])
  X_te_s <- scale(X_te[, keep, drop = FALSE], center = mu[keep], scale = sdv[keep])
  list(X_tr = X_tr_s, X_te = X_te_s)
}

fit_ridge_closed <- function(X_tr, y_tr, X_te, lambda) {
  y_mu <- mean(y_tr)
  yc <- y_tr - y_mu
  p <- ncol(X_tr)
  beta <- solve(crossprod(X_tr) + diag(lambda, p), crossprod(X_tr, yc))
  as.numeric(y_mu + X_te %*% beta)
}

rd_all <- ridge_design(tr, te)
lambdas <- 10^seq(0.5, 3.5, length.out = 25)
lam_rmse <- sapply(lambdas, function(lam) {
  oof <- numeric(nrow(tr))
  for (f in 1:5) {
    i_tr <- which(cv_folds != f)
    i_va <- which(cv_folds == f)
    oof[i_va] <- fit_ridge_closed(rd_all$X_tr[i_tr, , drop = FALSE], tr$log1p_reviews[i_tr],
                                  rd_all$X_tr[i_va, , drop = FALSE], lam)
  }
  sqrt(mean((tr$log1p_reviews - oof)^2))
})
best_lam <- lambdas[which.min(lam_rmse)]
oof_ridge <- numeric(nrow(tr))
for (f in 1:5) {
  i_tr <- which(cv_folds != f)
  i_va <- which(cv_folds == f)
  oof_ridge[i_va] <- fit_ridge_closed(rd_all$X_tr[i_tr, , drop = FALSE], tr$log1p_reviews[i_tr],
                                      rd_all$X_tr[i_va, , drop = FALSE], best_lam)
}
p_g3b <- fit_ridge_closed(rd_all$X_tr, tr$log1p_reviews, rd_all$X_te, best_lam)
pred_store$G3b_Ridge <- p_g3b
metrics_list$G3b_Ridge <- calc_metrics(
  te$log1p_reviews, p_g3b, "第三代（课外进阶）", "G3b_Ridge",
  sprintf("Gen3b: 岭回归 L2 正则化（λ=%.1f）", best_lam),
  k_params = ncol(rd_all$X_tr),
  cv_r2 = 1 - sum((tr$log1p_reviews - oof_ridge)^2) / sum((tr$log1p_reviews - mean(tr$log1p_reviews))^2),
  cv_rmse = sqrt(mean((tr$log1p_reviews - oof_ridge)^2)),
  cv_mae = mean(abs(tr$log1p_reviews - oof_ridge)),
  note = "收缩高维稀疏标签系数，防止过拟合"
)

# 3c: 剪枝回归树 rpart（不含显式交互项与 I() 表达式，由树结构自动捕捉非线性和交互）
f_g3c_vars <- setdiff(f_g2c_vars, c("fg_lang_ge10 * fg_any_multi", "I(log_lang^2)", "I(log_final_usd^2)"))
f_g3c_vars <- c("fg_lang_ge10", "fg_any_multi", f_g3c_vars)
f_g3c <- stats::as.formula(paste("log1p_reviews ~", paste(f_g3c_vars, collapse = " + ")))
assert_no_leakage(f_g3c, "G3c_Tree")

fit_rpart_pred <- function(dtr, dva) {
  t0 <- rpart::rpart(f_g3c, data = dtr, method = "anova",
                     control = rpart::rpart.control(cp = 0.002, minbucket = 25, maxdepth = 8))
  best_cp <- t0$cptable[which.min(t0$cptable[, "xerror"]), "CP"]
  tp <- rpart::prune(t0, cp = best_cp)
  as.numeric(predict(tp, newdata = dva))
}
set.seed(20261222L)
m_g3c_full <- rpart::rpart(f_g3c, data = tr, method = "anova",
                           control = rpart::rpart.control(cp = 0.002, minbucket = 25, maxdepth = 8))
best_cp_c <- m_g3c_full$cptable[which.min(m_g3c_full$cptable[, "xerror"]), "CP"]
m_g3c <- rpart::prune(m_g3c_full, cp = best_cp_c)
cv_g3c <- run_cv5(fit_rpart_pred, tr, cv_folds)
p_g3c <- as.numeric(predict(m_g3c, newdata = te))
pred_store$G3c_Tree <- p_g3c
metrics_list$G3c_Tree <- calc_metrics(
  te$log1p_reviews, p_g3c, "第三代（课外进阶）", "G3c_Tree", "Gen3c: 剪枝回归树（rpart）",
  k_params = sum(m_g3c$frame$var == "<leaf>"),
  cv_r2 = cv_g3c$r2, cv_rmse = cv_g3c$rmse, cv_mae = cv_g3c$mae,
  note = "纯规则分段，可解释强但连续细节损失"
)

# 3d: GAM + 发行商随机效应（复用上方 5 折 oof_gam_pub，零重复拟合）
r_tr_gam <- tr$log1p_reviews - as.numeric(predict(m_g3a, newdata = tr))
re_gam_mod <- suppressMessages(lme4::lmer(r ~ 1 + (1 | pub_norm),
                                          data = data.frame(r = r_tr_gam, pub_norm = tr$pub_norm),
                                          REML = TRUE))
re_gam_tbl <- lme4::ranef(re_gam_mod)$pub_norm
re_gam_fix <- unname(lme4::fixef(re_gam_mod)[1])
pub_eff_te <- re_gam_tbl[match(te$pub_norm, rownames(re_gam_tbl)), "(Intercept)"]
pub_eff_te[is.na(pub_eff_te)] <- 0
p_g3d <- p_g3a + re_gam_fix + pub_eff_te
pred_store$G3d_GAM_pub <- p_g3d
metrics_list$G3d_GAM_pub <- calc_metrics(
  te$log1p_reviews, p_g3d, "第三代（课外进阶）", "G3d_GAM_pub", "Gen3d: GAM 平滑曲线 + 发行商随机截距",
  k_params = round(sum(m_g3a$edf)) + 2L,
  cv_r2 = 1 - sum((tr$log1p_reviews - oof_gam_pub)^2) / sum((tr$log1p_reviews - mean(tr$log1p_reviews))^2),
  cv_rmse = sqrt(mean((tr$log1p_reviews - oof_gam_pub)^2)),
  cv_mae = mean(abs(tr$log1p_reviews - oof_gam_pub)),
  note = "结合非线性曲线与发行商随机效应（仅作进阶对照）"
)

# 汇总对比表
cmp_tbl <- dplyr::bind_rows(metrics_list) |>
  dplyr::mutate(
    delta_r2_vs_g1 = test_r2_log - test_r2_log[model_id == "G1_M3"],
    delta_rmse_vs_g1 = test_rmse_log - test_rmse_log[model_id == "G1_M3"]
  )

# ---------------------------------------------------------------------------
# 5. 深入诊断“为什么 R² 偏低 / 提升来自哪里”
# ---------------------------------------------------------------------------

message("5) 分析已见 vs 未见发行商差异、核心交互项变化与最大残差案例...")

# 5.1 已见发行商 vs 未见发行商测试集对比（仿照 C 的精彩分析）
eval_by_seen <- function(model_id, label, pred) {
  rows <- lapply(c(1L, 0L), function(flag) {
    idx <- which(te$pub_seen == flag)
    y <- te$log1p_reviews[idx]
    pr <- pred[idx]
    res <- y - pr
    data.frame(
      model_id = model_id,
      model_label = label,
      pub_group = ifelse(flag == 1L, "已见发行商（训练集出现过）", "未见发行商（新/独立团队）"),
      n = length(idx),
      r2_log = 1 - sum(res^2) / sum((y - mean(y))^2),
      rmse_log = sqrt(mean(res^2)),
      mae_log = mean(abs(res)),
      stringsAsFactors = FALSE
    )
  })
  dplyr::bind_rows(rows)
}

seen_tbl <- dplyr::bind_rows(
  eval_by_seen("G1_M3", "Gen1: M3 基准", p_g1),
  eval_by_seen("G2c_tags_ols", "Gen2c: 扩展标签 OLS", p_g2c),
  eval_by_seen("G2e_pub_lmm", "Gen2e: 扩展标签+发行商 LMM", p_g2e),
  eval_by_seen("G3a_GAM", "Gen3a: GAM（无发行商）", p_g3a),
  eval_by_seen("G3d_GAM_pub", "Gen3d: GAM+发行商随机截距", p_g3d)
)

# 5.2 核心交互项（fg_lang_ge10:fg_any_multi）在不同模型中的稳定性复核
# 直接从 coeftest(..., vcovHC) 按名称提取交互项（自动忽略因共线性被置 NA 的无关列，如 indie_f 与 gn_indie）
get_int_hc3 <- function(fit, label, int_nm = "fg_lang_ge10:fg_any_multi") {
  vc <- sandwich::vcovHC(fit, type = "HC3")
  ct <- lmtest::coeftest(fit, vcov. = vc)
  est <- ct[int_nm, "Estimate"]
  se  <- ct[int_nm, "Std. Error"]
  pv  <- ct[int_nm, "Pr(>|t|)"]
  data.frame(model = label, int_est = est, int_se = se,
             ci_low = est - 1.96 * se, ci_high = est + 1.96 * se, p_value = pv,
             stringsAsFactors = FALSE)
}
cf_lmm <- summary(m_g2e_lmm)$coefficients
int_nm <- "fg_lang_ge10:fg_any_multi"

int_compare <- dplyr::bind_rows(
  get_int_hc3(m_g1,  "Gen1: M3 基础线性回归"),
  get_int_hc3(m_g2a, "Gen2a: + 结构化属性"),
  get_int_hc3(m_g2b, "Gen2b: + 具体语种/细分类型"),
  get_int_hc3(m_g2c, "Gen2c: + 高频商店标签 OLS"),
  data.frame(
    model = "Gen2e: + 发行商随机截距 LMM",
    int_est = cf_lmm[int_nm, "Estimate"],
    int_se  = cf_lmm[int_nm, "Std. Error"],
    ci_low  = cf_lmm[int_nm, "Estimate"] - 1.96 * cf_lmm[int_nm, "Std. Error"],
    ci_high = cf_lmm[int_nm, "Estimate"] + 1.96 * cf_lmm[int_nm, "Std. Error"],
    p_value = 2 * stats::pnorm(-abs(cf_lmm[int_nm, "t value"])),
    stringsAsFactors = FALSE
  )
)

# 5.3 最大残差案例（看即使是最强课内模型 Gen2e 依然猜不准哪些游戏！）
err_df <- data.frame(
  appid = te$appid,
  name = te$name,
  release_year = te$release_year,
  genre_cluster = te$genre_cluster,
  pub_norm = te$pub_norm,
  pub_seen = te$pub_seen,
  reviews_actual = te$reviews,
  log1p_actual = te$log1p_reviews,
  pred_g1 = p_g1,
  pred_g2e = p_g2e,
  pred_g3d = p_g3d,
  resid_g2e = te$log1p_reviews - p_g2e,
  abs_resid_g2e = abs(te$log1p_reviews - p_g2e),
  stringsAsFactors = FALSE
)
top_errors_under <- err_df |>
  dplyr::arrange(dplyr::desc(resid_g2e)) |>
  dplyr::slice_head(n = 8) |>
  dplyr::mutate(error_type = "严重低估（黑马/病毒传播爆款）")
top_errors_over <- err_df |>
  dplyr::arrange(resid_g2e) |>
  dplyr::slice_head(n = 8) |>
  dplyr::mutate(error_type = "严重高估（高配置但冷门/口碑扑街）")
top_errors <- dplyr::bind_rows(top_errors_under, top_errors_over)

# 5.4 按“游戏评测量档位”看误差大小（说明头部长尾与边缘特征的天花板）
te_err_band <- err_df |>
  dplyr::mutate(
    review_band = cut(
      reviews_actual,
      breaks = c(0, 300, 1000, 5000, 20000, Inf),
      labels = c("96–300", "301–1,000", "1,001–5,000", "5,001–20,000", ">20,000"),
      right = TRUE
    )
  ) |>
  dplyr::group_by(review_band) |>
  dplyr::summarise(
    n = dplyr::n(),
    mae_g1 = mean(abs(log1p_actual - pred_g1)),
    mae_g2e = mean(abs(log1p_actual - pred_g2e)),
    mae_g3d = mean(abs(log1p_actual - pred_g3d)),
    mean_resid_g2e = mean(log1p_actual - pred_g2e),
    .groups = "drop"
  )

# ---------------------------------------------------------------------------
# 6. 生成 5 张三阶段对比与误差拆解图到 figures/B/
# ---------------------------------------------------------------------------

message("6) 生成三阶段图表到 figures/B/ ...")

# 图 S1：三阶段 R² 与 RMSE 阶梯对比图
plot_cmp <- cmp_tbl |>
  dplyr::mutate(
    short = factor(c(
      "Gen1\nM3 基准", "Gen2a\n+结构属性", "Gen2b\n+语种/类型", "Gen2c\n+标签OLS",
      "Gen2d\n前向AIC", "Gen2e\n+发行商LMM", "Gen3a\nGAM曲线", "Gen3b\n岭回归",
      "Gen3c\n回归树", "Gen3d\nGAM+发行商"
    ), levels = c(
      "Gen1\nM3 基准", "Gen2a\n+结构属性", "Gen2b\n+语种/类型", "Gen2c\n+标签OLS",
      "Gen2d\n前向AIC", "Gen2e\n+发行商LMM", "Gen3a\nGAM曲线", "Gen3b\n岭回归",
      "Gen3c\n回归树", "Gen3d\nGAM+发行商"
    ))
  )

p_s1_r2 <- ggplot(plot_cmp, aes(x = short, y = test_r2_log, fill = stage)) +
  geom_col(width = 0.68, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.3f", test_r2_log)), vjust = -0.35, size = 2.9, family = cjk_font) +
  scale_fill_manual(values = c(
    "第一代（初始基准）" = COL_GEN1,
    "第二代（课内优化）" = COL_GEN2,
    "第三代（课外进阶）" = COL_GEN3
  ), name = "迭代阶段") +
  scale_y_continuous(limits = c(0, 0.57)) +
  labs(title = "A. 测试集 R² 对比（n=1,325，越高越好）", x = NULL, y = "测试集 R²（log1p 尺度）")

p_s1_rmse <- ggplot(plot_cmp, aes(x = short, y = test_rmse_log, fill = stage)) +
  geom_col(width = 0.68, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.3f", test_rmse_log)), vjust = -0.35, size = 2.9, family = cjk_font) +
  scale_fill_manual(values = c(
    "第一代（初始基准）" = COL_GEN1,
    "第二代（课内优化）" = COL_GEN2,
    "第三代（课外进阶）" = COL_GEN3
  ), name = "迭代阶段") +
  coord_cartesian(ylim = c(1.15, 1.52)) +
  labs(title = "B. 测试集 RMSE 对比（越低越好）",
       caption = "注：所有词表、中位数填补与发行商随机截距均仅在训练集（n=5,289）内拟合",
       x = NULL, y = "测试集 RMSE（log1p 尺度）")

save_stage_fig((p_s1_r2 / p_s1_rmse) + plot_layout(guides = "collect") & theme(legend.position = "bottom"),
               "stage1_model_evolution.png", width = 10.2, height = 6.8)

# 图 S2：已见发行商 vs 未见发行商测试集 R² 对比（直击组长问题！）
seen_plot <- seen_tbl |>
  dplyr::mutate(short_lbl = factor(model_label, levels = c(
    "Gen1: M3 基准", "Gen2c: 扩展标签 OLS", "Gen3a: GAM（无发行商）",
    "Gen2e: 扩展标签+发行商 LMM", "Gen3d: GAM+发行商随机截距"
  )))

p_s2 <- ggplot(seen_plot, aes(x = short_lbl, y = r2_log, fill = pub_group)) +
  geom_col(position = position_dodge(width = 0.68), width = 0.58, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.3f", r2_log)),
            position = position_dodge(width = 0.68), vjust = -0.35, size = 3.0, family = cjk_font) +
  scale_fill_manual(values = c(
    "已见发行商（训练集出现过）" = COL_GEN3,
    "未见发行商（新/独立团队）" = COL_ACC
  ), name = "测试集发行商状态") +
  scale_y_continuous(limits = c(0, 0.67)) +
  labs(
    title = "发行商记录能解释多少额外差异？",
    subtitle = sprintf("测试集共 1,325 款：已见发行商 %d 款 vs 未见发行商 %d 款；新团队退化为共同属性",
                       sum(te$pub_seen == 1), sum(te$pub_seen == 0)),
    x = NULL, y = "组内测试集 R²（log1p 尺度）"
  )
save_stage_fig(p_s2, "stage2_seen_vs_unseen_publisher.png", width = 9.4, height = 4.9)

# 图 S3：GAM 平滑曲线（语言数、音轨数、展示价的非线性边际效应）
grid_lang <- data.frame(
  log_lang = seq(log1p(1), log1p(35), length.out = 100),
  fg_any_multi = 0L,
  log_audio = median(tr$log_audio),
  log_final_usd = median(tr$log_final_usd)
)
grid_lang_full <- tr[rep(1, 100), ]
grid_lang_full$log_lang <- grid_lang$log_lang
grid_lang_full$fg_any_multi <- 0L
pr_l0 <- predict(m_g3a, newdata = grid_lang_full, type = "terms", se.fit = TRUE)
grid_lang_full$fg_any_multi <- 1L
pr_l1 <- predict(m_g3a, newdata = grid_lang_full, type = "terms", se.fit = TRUE)

# 提取平滑项贡献（同时覆盖 s(log_lang) 与 s(log_lang):factor(fg_any_multi)...）
s_idx0 <- grep("s\\(log_lang", colnames(pr_l0$fit))
eff0 <- rowSums(pr_l0$fit[, s_idx0, drop = FALSE])
se0  <- sqrt(rowSums(pr_l0$se.fit[, s_idx0, drop = FALSE]^2))
eff1 <- rowSums(pr_l1$fit[, s_idx0, drop = FALSE])
se1  <- sqrt(rowSums(pr_l1$se.fit[, s_idx0, drop = FALSE]^2))

df_gam_lang <- dplyr::bind_rows(
  data.frame(lang_cnt = expm1(grid_lang$log_lang), eff = eff0 - eff0[1], se = se0, group = "非多人"),
  data.frame(lang_cnt = expm1(grid_lang$log_lang), eff = eff1 - eff1[1], se = se1, group = "多人/合作")
)

p_gam_lang <- ggplot(df_gam_lang, aes(x = lang_cnt, y = eff, color = group, fill = group)) +
  geom_ribbon(aes(ymin = eff - 1.96 * se, ymax = eff + 1.96 * se), alpha = 0.16, color = NA) +
  geom_line(linewidth = 1.05) +
  geom_vline(xintercept = 10, linetype = "dashed", color = "grey45") +
  annotate("text", x = 10.6, y = -0.1, label = "10语阈值", hjust = 0, size = 2.9, family = cjk_font, color = "grey30") +
  scale_color_manual(values = c("非多人" = COL_ACC, "多人/合作" = COL_GEN3), name = "玩法") +
  scale_fill_manual(values = c("非多人" = COL_ACC, "多人/合作" = COL_GEN3), name = "玩法") +
  labs(title = "A. 语言数量平滑效应（相对 1 种语言）",
       subtitle = "已控制 27 个具体语种后，总语种数曲线波动温和且置信带较宽",
       x = "商店支持语言数（种）", y = "对数评测量相对贡献")

# 展示价平滑曲线
grid_usd_full <- tr[rep(1, 100), ]
grid_usd_full$log_final_usd <- seq(log1p(0.99), log1p(69.99), length.out = 100)
pr_u <- predict(m_g3a, newdata = grid_usd_full, type = "terms", se.fit = TRUE)
u_col <- "s(log_final_usd)"
df_gam_usd <- data.frame(
  usd = expm1(grid_usd_full$log_final_usd),
  eff = pr_u$fit[, u_col] - pr_u$fit[1, u_col],
  se = pr_u$se.fit[, u_col]
)

p_gam_usd <- ggplot(df_gam_usd, aes(x = usd, y = eff)) +
  geom_ribbon(aes(ymin = eff - 1.96 * se, ymax = eff + 1.96 * se), alpha = 0.18, fill = COL_GEN2) +
  geom_line(linewidth = 1.05, color = COL_GEN2) +
  labs(title = "B. 展示价平滑效应（相对 $0.99）",
       subtitle = "高价位与更高关注度关联更强，但区间变宽",
       x = "展示价 USD（可能含折扣）", y = "对数评测量相对贡献")

save_stage_fig(p_gam_lang + p_gam_usd, "stage3_gam_smooth_curves.png", width = 9.8, height = 4.6)

# 图 S4：按评测量档位看的剩余误差（直观解释“为什么边缘特征猜不准头部爆款”）
eb_long <- dplyr::bind_rows(
  data.frame(review_band = te_err_band$review_band, model = "Gen1: M3 基准", mae = te_err_band$mae_g1, stringsAsFactors = FALSE),
  data.frame(review_band = te_err_band$review_band, model = "Gen2e: 扩展标签+发行商 LMM", mae = te_err_band$mae_g2e, stringsAsFactors = FALSE),
  data.frame(review_band = te_err_band$review_band, model = "Gen3d: GAM+发行商", mae = te_err_band$mae_g3d, stringsAsFactors = FALSE)
)

p_s4_band <- ggplot(eb_long, aes(x = review_band, y = mae, color = model, group = model)) +
  geom_line(linewidth = 1.05) +
  geom_point(size = 2.8) +
  scale_color_manual(values = c(
    "Gen1: M3 基准" = COL_GEN1,
    "Gen2e: 扩展标签+发行商 LMM" = COL_GEN2,
    "Gen3d: GAM+发行商" = COL_GEN3
  ), name = "模型") +
  labs(title = "A. 不同评测量档位的平均绝对误差（MAE）",
       subtitle = "超级热门游戏（>20,000 条）误差远大于普通游戏",
       x = "真实累计评测量档位（条）", y = "测试集 MAE（log1p 尺度）")

p_s4_res <- ggplot(err_df, aes(x = pred_g2e, y = resid_g2e, color = factor(pub_seen, levels = c(0, 1), labels = c("未见发行商", "已见发行商")))) +
  geom_point(alpha = 0.35, size = 1.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey30") +
  scale_color_manual(values = c("未见发行商" = COL_ACC, "已见发行商" = COL_GEN3), name = "发行商状态") +
  labs(title = "B. Gen2e 测试集残差分布",
       subtitle = "仍存在大量 ±2（约 7 倍）以上波动，对应品质/宣发等未观测因素",
       x = "预测 log1p(reviews)", y = "残差（真实 − 预测）")

save_stage_fig(p_s4_band + p_s4_res, "stage4_error_diagnosis.png", width = 10.0, height = 4.7)

# 图 S5：各代模型中核心交互项的变化（回答“优化预测后，原本的研究结论变了吗？”）
int_plot <- int_compare |>
  dplyr::mutate(model = factor(model, levels = rev(model)))

p_s5 <- ggplot(int_plot, aes(x = int_est, y = model)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
  geom_errorbar(aes(xmin = ci_low, xmax = ci_high), width = 0.22,
                orientation = "y", linewidth = 0.9, color = COL_ACC) +
  geom_point(size = 3.0, color = COL_GEN3) +
  geom_text(aes(x = 0.78, label = sprintf("%+.3f (%s)", int_est,
                                          ifelse(p_value < 0.001, "p<0.001", sprintf("p=%.3f", p_value)))),
            hjust = 0, size = 3.0, family = cjk_font, color = "grey20") +
  scale_x_continuous(limits = c(-0.18, 1.16), breaks = c(-0.1, 0, 0.25, 0.5, 0.75)) +
  labs(
    title = "加入更多控制特征后，核心交互项（语言≥10 × 多人）还稳吗？",
    subtitle = "细化语种/标签后交互项显著收敛并跨过 0（原显著差距部分来自题材/语种构成混杂）",
    x = "交互项系数估计值（95% 置信区间）", y = NULL
  )
save_stage_fig(p_s5, "stage5_interaction_across_gens.png", width = 9.0, height = 4.5)

# ---------------------------------------------------------------------------
# 7. 保存轻量产物与汇总 JSON
# ---------------------------------------------------------------------------

message("7) 保存三阶段结果表、JSON 数据包与可选课内混合模型...")

readr::write_csv(cmp_tbl, "data/B_stages_comparison.csv")
readr::write_csv(seen_tbl, "data/B_stages_seen_vs_unseen.csv")
readr::write_csv(int_compare, "data/B_stages_interaction.csv")
readr::write_csv(top_errors, "data/B_stages_top_errors.csv")
readr::write_csv(te_err_band, "data/B_stages_error_by_band.csv")

# 同时把发行商随机截距的几个关键统计量保存下来
stages_payload <- list(
  meta = list(
    module = "B_stages",
    freeze_version = B_EXPECTED_FREEZE,
    n_train = nrow(tr),
    n_test = nrow(te),
    n_lang_cols = length(feat$lang_cols),
    n_genre_cols = length(feat$genre_cols),
    n_tag_cols = length(feat$tag_cols),
    best_ridge_lambda = best_lam,
    lmm_publisher_sd = pub_sd,
    lmm_residual_sd = res_sd,
    lmm_icc_publisher = icc_pub,
    gam_edf_total = sum(m_g3a$edf),
    baseline_r2 = cmp_tbl$test_r2_log[cmp_tbl$model_id == "G1_M3"],
    best_course_r2 = max(cmp_tbl$test_r2_log[cmp_tbl$stage == "第二代（课内优化）"]),
    best_extra_r2 = max(cmp_tbl$test_r2_log[cmp_tbl$stage == "第三代（课外进阶）"])
  ),
  comparison = cmp_tbl,
  seen_vs_unseen = seen_tbl,
  interaction_compare = int_compare,
  top_errors = top_errors,
  error_by_band = te_err_band,
  figures = c(
    "figures/B/stage1_model_evolution.png",
    "figures/B/stage2_seen_vs_unseen_publisher.png",
    "figures/B/stage3_gam_smooth_curves.png",
    "figures/B/stage4_error_diagnosis.png",
    "figures/B/stage5_interaction_across_gens.png"
  )
)
jsonlite::write_json(stages_payload, "data/B_stages_payload.json", auto_unbox = TRUE, pretty = TRUE, digits = NA)

# 打印摘要
message("============================================================")
message("三阶段实验完成！测试集（n=1,325）结果一览：")
for (i in seq_len(nrow(cmp_tbl))) {
  message(sprintf("  %-36s | CV5 R²=%.4f | Test R²=%.4f (%+.4f) | Test RMSE=%.4f",
                  cmp_tbl$model_label[i], cmp_tbl$cv5_r2[i],
                  cmp_tbl$test_r2_log[i], cmp_tbl$delta_r2_vs_g1[i],
                  cmp_tbl$test_rmse_log[i]))
}
message(sprintf("发行商随机截距 ICC = %.3f（组间 SD=%.3f，残差 SD=%.3f）", icc_pub, pub_sd, res_sd))
data_mb <- sum(file.info(list.files("data", full.names = TRUE, recursive = TRUE))$size, na.rm = TRUE) / 1024^2
message(sprintf("data/ 目录总大小：%.2f MB（上限 10 MB）", data_mb))
message("============================================================")
