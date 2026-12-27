# Gen2e 特征与推断，应用端只依赖基础 R。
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
  # 训练集内统计词表（严格防测试集泄漏）
  lang_tok_tr <- split_tokens(train_d$fg_languages, "\\|")
  lang_freq <- sort(table(unlist(lang_tok_tr)), decreasing = TRUE)
  keep_langs <- setdiff(names(lang_freq[lang_freq >= min_lang_freq]), "English") # English 几乎全有(98%)

  gen_tok_tr <- split_tokens(train_d$fg_genres, ",")
  gen_freq <- sort(table(unlist(gen_tok_tr)), decreasing = TRUE)
  keep_genres <- setdiff(names(gen_freq[gen_freq >= min_genre_freq]), c("Indie", "Early Access"))

  tag_tok_tr <- split_tokens(train_d$fg_tags5, "\\|")
  tag_freq <- sort(table(unlist(tag_tok_tr)), decreasing = TRUE)
  keep_tags <- names(tag_freq[tag_freq >= min_tag_freq])
  keep_tags <- keep_tags[!tolower(keep_tags) %in% B_SKIP_TAGS]

  # 展示价中位数（按价格档在训练集内填补 4 个缺失）
  bin_med <- tapply(train_d$fg_final_usd, train_d$T_price_bin, stats::median, na.rm = TRUE)
  global_usd_med <- stats::median(train_d$fg_final_usd, na.rm = TRUE)

  spec <- list(keep_langs=keep_langs, keep_genres=keep_genres, keep_tags=keep_tags,
               bin_med=bin_med, global_usd_med=global_usd_med)
  pubs <- normalize_publisher(train_d$fg_publishers)
  counts <- table(pubs[pubs != "__UNKNOWN__"])
  tr <- b_stage_rows(train_d, spec, counts)
  te <- b_stage_rows(test_d, spec, counts)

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

# 训练、留出评估与应用复用同一套词表和转换。发行商频数仅供阶段分析。
b_stage_rows <- function(d, spec, pub_cnt_tbl=integer()) {
  pub <- normalize_publisher(d$fg_publishers)
  dev <- normalize_publisher(d$fg_developers)
  l_tok <- split_tokens(d$fg_languages, "\\|")
  g_tok <- split_tokens(d$fg_genres, ",")
  t_tok <- split_tokens(d$fg_tags5, "\\|")
  keep_langs <- spec$keep_langs
  keep_genres <- spec$keep_genres
  keep_tags <- spec$keep_tags
  bin_med <- spec$bin_med
  global_usd_med <- spec$global_usd_med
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

b_gen2_formulas <- function(feat) {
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
  list(g2b=f_g2b, g2c=f_g2c, g2e=f_g2e_lmm, g2b_vars=f_g2b_vars, g2c_vars=f_g2c_vars)
}

# 输入为 D 已校验的方案或 B 的留出集。新方案从细分类型推导 Indie 和类型数。
predict_gen2e <- function(p, model, new_plans=TRUE) {
  stopifnot(identical(model$version,"Gen2e"))
  p$fg_genres[!nzchar(trimws(p$fg_genres))] <- NA_character_
  p$fg_tags5[!nzchar(trimws(p$fg_tags5))] <- NA_character_
  genres <- split_tokens(p$fg_genres,",")
  if (is.null(p$num_genres)) p$num_genres <- lengths(genres)
  if (any(p$num_genres>10)) stop("细分类型最多填写 10 项")
  if (is.null(p$fg_indie)) {
    p$fg_indie <- as.integer(vapply(genres, function(x) "Indie" %in% x, logical(1)))
    p$fg_indie[is.na(p$fg_genres)] <- NA_integer_
  }
  p$year_f <- factor(p$release_year, levels=model$levels$year_f)
  p$month_f <- factor(p$T_release_month, levels=model$levels$month_f)
  p$price_f <- factor(p$T_price_bin, levels=model$levels$price_f)
  p$genre_f <- factor(p$genre_cluster, levels=model$levels$genre_f)
  rows <- b_stage_rows(p, model$spec)
  if (new_plans) {
    # 表单空白表示新团队未提供信息，不套用历史缺失记录的组效应，也不能由两个空名推断自发行。
    missing_pub <- is.na(p$fg_publishers) | !nzchar(trimws(p$fg_publishers))
    missing_dev <- is.na(p$fg_developers) | !nzchar(trimws(p$fg_developers))
    rows$pub_norm[missing_pub] <- NA_character_
    rows$self_publish[missing_pub | missing_dev] <- 0L
  }
  X <- model.matrix(as.formula(paste("~", model$formula)), rows)[,names(model$beta),drop=FALSE]
  stopifnot(nrow(X)==nrow(p), all(is.finite(X)))
  idx <- match(rows$pub_norm,names(model$offset))
  known <- !is.na(idx)
  eta <- drop(X %*% model$beta)
  eta[known] <- eta[known] + model$offset[idx[known]]
  # 已见发行商计入随机截距估计的误差和它与固定效应的协方差。
  # 新发行商的典型值按总体估计，单款预测区间额外含发行商间变异。
  adj <- X
  adj[known,] <- X[known,,drop=FALSE] - model$adjustment[idx[known],,drop=FALSE]
  var_mean <- rowSums((adj %*% model$covariance)*adj)
  var_mean[known] <- var_mean[known] + model$conditional_var[idx[known]]
  ci <- qnorm(.975)*sqrt(var_mean)
  pi <- qnorm(.975)*sqrt(var_mean + model$resid_var + (!known)*model$pub_var)
  reviews <- function(x) round(pmax(0,expm1(x)),1)
  data.frame(model="Gen2e", known_publisher=known, log1p_reviews_hat=eta,
             reviews_median_hat=reviews(eta), reviews_ci_low=reviews(eta-ci),
             reviews_ci_high=reviews(eta+ci), reviews_pi_low=reviews(eta-pi),
             reviews_pi_high=reviews(eta+pi))
}
