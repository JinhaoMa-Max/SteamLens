#!/usr/bin/env Rscript
# SteamLens · B 统计推断与关注度回归：一键复现、建模、绘图与交接产物导出
# 运行方式：在仓库根目录执行 Rscript code/B_train.R
# 依赖冻结版本：v1.0-20261222（由 A 提供）

options(scipen = 999)

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(ggplot2)
  library(scales)
  library(patchwork)
  library(car)
  library(lmtest)
  library(sandwich)
  library(jsonlite)
})

source("code/B_utils.R", encoding = "UTF-8")
source("code/B_predict.R", encoding = "UTF-8")

# ---------------------------------------------------------------------------
# 绘图全局样式与保存函数（跨平台自动适配中文字体）
# ---------------------------------------------------------------------------

cjk_font <- detect_cjk_font()
message("使用中文字体：", cjk_font)

theme_set(
  theme_minimal(base_size = 11, base_family = cjk_font) +
    theme(
      plot.title = element_text(face = "bold", size = 12.5, hjust = 0),
      plot.subtitle = element_text(colour = "grey35", size = 9.5, hjust = 0),
      plot.caption = element_text(colour = "grey45", size = 8.5, hjust = 1),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      strip.text = element_text(face = "bold", size = 10)
    )
)

fig_dir <- "figures/B"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create("data", showWarnings = FALSE, recursive = TRUE)

save_b_fig <- function(p, name, width = 8.4, height = 4.8, dpi = 150) {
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

# 配色（低饱和、色盲友好）
COL_NONMULTI <- "#4C78A8"
COL_MULTI    <- "#E45756"
COL_LANG0    <- "#7F8C8D"
COL_LANG1    <- "#2A9D8F"
COL_ACCENT   <- "#F58518"

# ---------------------------------------------------------------------------
# 1. 读取冻结数据并校验划分
# ---------------------------------------------------------------------------

message("1) 读取冻结数据并核对划分...")
df <- load_frozen_data_b(".")
train_df <- df[df$split == "train", , drop = FALSE]
test_df <- df[df$split == "test", , drop = FALSE]
message(sprintf("   全样本 %d 行，训练集 %d 行，测试集 %d 行，列数 %d（无 .x/.y/.frozen 列）",
                nrow(df), nrow(train_df), nrow(test_df), ncol(df)))

# ---------------------------------------------------------------------------
# 2. 四组描述统计与交互作用
# ---------------------------------------------------------------------------

message("2) 计算四组统计与差中差...")
g4_all <- summarize_group4(df, "全样本 (n=6,614)")
g4_train <- summarize_group4(train_df, "训练集 (n=5,289)")
g4_contrasts <- dplyr::bind_rows(attr(g4_all, "contrasts"), attr(g4_train, "contrasts"))
g4_all_table <- dplyr::bind_rows(g4_all, g4_train)

# ---------------------------------------------------------------------------
# 3. 双因素方差分析（Type I/II/III + 前提检验 + HC3/Welch/Bootstrap 对照）
# ---------------------------------------------------------------------------

message("3) 运行双因素方差分析与前提检验...")
anova_train <- run_two_way_anova(train_df, "训练集 (n=5,289)")
anova_all <- run_two_way_anova(df, "全样本 (n=6,614)")

# ---------------------------------------------------------------------------
# 4. 多元线性回归分步建模（M0 -> M1 -> M2 -> M3 -> M4）
# ---------------------------------------------------------------------------

message("4) 拟合 M0–M4 回归模型并做 10 折交叉验证与测试集评估...")
models_out <- fit_b_models(train_df, test_df)
primary_fit <- models_out$primary_fit
primary_coefs <- extract_coef_table(primary_fit, "HC3")
m2_coefs <- extract_coef_table(models_out$fits$M2_interaction, "HC3")

# Duan smearing vs 朴素 expm1 在测试集上的偏差对照
sm_factor <- mean(exp(stats::residuals(primary_fit)))
test_pred_log <- as.numeric(stats::predict(primary_fit, newdata = test_df))
test_pred_med <- pmax(0, expm1(test_pred_log))
test_pred_smear <- pmax(0, sm_factor * exp(test_pred_log) - 1)
retrans_compare <- data.frame(
  method = c("直接还原 expm1(y_hat)（中位数近似）", "Duan Smearing 修正（均值近似）"),
  smearing_factor = c(1.0, sm_factor),
  mean_pred = c(mean(test_pred_med), mean(test_pred_smear)),
  mean_true = c(mean(test_df$reviews), mean(test_df$reviews)),
  median_pred = c(median(test_pred_med), median(test_pred_smear)),
  median_true = c(median(test_df$reviews), median(test_df$reviews)),
  mae_raw = c(mean(abs(test_df$reviews - test_pred_med)), mean(abs(test_df$reviews - test_pred_smear))),
  medae_raw = c(median(abs(test_df$reviews - test_pred_med)), median(abs(test_df$reviews - test_pred_smear))),
  rmse_raw = c(sqrt(mean((test_df$reviews - test_pred_med)^2)), sqrt(mean((test_df$reviews - test_pred_smear)^2))),
  stringsAsFactors = FALSE
)

# ---------------------------------------------------------------------------
# 5. 回归诊断（针对主模型 M3）
# ---------------------------------------------------------------------------

message("5) 运行主模型 M3 诊断...")
diag_out <- run_diagnostics(primary_fit, train_df)

# ---------------------------------------------------------------------------
# 6. 稳健性复核
# ---------------------------------------------------------------------------

message("6) 运行 13 项稳健性复核与连续语言数敏感性分析...")
robust_out <- run_robustness_checks(train_df, primary_fit)

# ---------------------------------------------------------------------------
# 7. 保存模型包 .rds 并验证独立调用接口 B_predict.R
# ---------------------------------------------------------------------------

message("7) 保存模型包 code/B_attention_model.rds 并校验示例预测...")
bundle <- build_b_model_bundle(models_out, train_df, test_df)
saveRDS(bundle, B_MODEL_PATH)

# 选取代表性示例（便于 B/C/D 三方共用同一组示例核对）：
# 示例 1：Factorio（appid 427520）—— 策略/模拟 + 多人/合作 + $30+ + ≥10语 + 简中 + 有试玩版 + 全平台
# 示例 2：Crown Trick（appid 1000010）—— 策略/模拟 + 非多人 + $10-20 + <10语(9语) + 简中 + 无试玩版
# 示例 3：合作解谜假设团队 —— casual_puzzle + 多人/合作 + $10-20 + 切换语言 <10 vs ≥10
pick_example_row <- function(target_appid) {
  row <- df[df$appid == target_appid, , drop = FALSE]
  stopifnot(nrow(row) == 1)
  list(
    appid = as.integer(row$appid),
    name = row$name,
    split = row$split,
    genre_cluster = row$genre_cluster,
    T_price_bin = row$T_price_bin,
    fg_any_multi = as.integer(row$fg_any_multi),
    fg_lang_ge10 = as.integer(row$fg_lang_ge10),
    fg_zh_cn = as.integer(row$fg_zh_cn),
    release_year = as.integer(row$release_year),
    T_release_month = as.integer(row$T_release_month),
    T_has_demo = as.integer(row$T_has_demo),
    platform_mac = as.integer(row$platform_mac),
    platform_linux = as.integer(row$platform_linux),
    actual_reviews = as.integer(row$reviews),
    actual_log1p_reviews = round(row$log1p_reviews, 4),
    actual_positive_share = round(row$positive_share, 4),
    actual_high_rating_90 = as.integer(row$high_rating_90)
  )
}

ex_factorio <- pick_example_row(427520L)
ex_crowntrick <- pick_example_row(1000010L)

# 独立重新读取 .rds 进行验证
reloaded <- load_b_model(B_MODEL_PATH)
pred_factorio <- predict_attention(ex_factorio, model = reloaded)
pred_crowntrick <- predict_attention(ex_crowntrick, model = reloaded)

# 方案对比 A/B：合作解谜假设团队（项目说明中的典型场景）
scen_puzzle_lt10 <- list(
  genre_cluster = "casual_puzzle", T_price_bin = "2_10_to_20",
  fg_any_multi = 1L, fg_lang_ge10 = 0L, fg_zh_cn = 1L,
  release_year = 2024L, T_release_month = 6L, T_has_demo = 1L,
  platform_mac = 0L, platform_linux = 0L
)
scen_puzzle_ge10 <- scen_puzzle_lt10
scen_puzzle_ge10$fg_lang_ge10 <- 1L
cmp_puzzle_multi <- compare_attention_scenarios(scen_puzzle_lt10, scen_puzzle_ge10, model = reloaded)

# 同条件非多人对比（直观展示交互差异）
scen_puzzle_nm_lt10 <- scen_puzzle_lt10
scen_puzzle_nm_lt10$fg_any_multi <- 0L
scen_puzzle_nm_ge10 <- scen_puzzle_nm_lt10
scen_puzzle_nm_ge10$fg_lang_ge10 <- 1L
cmp_puzzle_nonmulti <- compare_attention_scenarios(scen_puzzle_nm_lt10, scen_puzzle_nm_ge10, model = reloaded)

examples_payload <- list(
  model_version = B_MODEL_VERSION,
  freeze_version = B_EXPECTED_FREEZE,
  unit_note = bundle$target_unit_note,
  shared_example_factorio = list(
    input = ex_factorio,
    output = pred_factorio
  ),
  shared_example_crowntrick = list(
    input = ex_crowntrick,
    output = pred_crowntrick
  ),
  scenario_coop_puzzle_lang_toggle = list(
    label = "合作解谜新团队（2024年、$10-20、有简中、有Demo）：<10语 vs ≥10语",
    scenario_a = scen_puzzle_lt10,
    scenario_b = scen_puzzle_ge10,
    result = cmp_puzzle_multi
  ),
  scenario_nonmulti_puzzle_lang_toggle = list(
    label = "同条件非多人解谜对比（2024年、$10-20、有简中、有Demo）：<10语 vs ≥10语",
    scenario_a = scen_puzzle_nm_lt10,
    scenario_b = scen_puzzle_nm_ge10,
    result = cmp_puzzle_nonmulti
  )
)

# ---------------------------------------------------------------------------
# 8. 生成 8 张中文图表到 figures/B/
# ---------------------------------------------------------------------------

message("8) 生成分析图表到 figures/B/ ...")

# 图 1：四组分布箱线图 + 交互作用折线图（均值 ± 95% CI）
p1_box <- ggplot(train_df, aes(x = factor(fg_lang_ge10, levels = c(0, 1), labels = c("<10种语言", "≥10种语言")),
                               y = log1p_reviews,
                               fill = factor(fg_any_multi, levels = c(0, 1), labels = c("非多人", "多人/合作")))) +
  geom_boxplot(width = 0.62, alpha = 0.8, outlier.alpha = 0.18, outlier.size = 0.8) +
  scale_fill_manual(values = c("非多人" = COL_NONMULTI, "多人/合作" = COL_MULTI), name = "玩法类型") +
  labs(title = "A. 四组 log1p(评测量) 分布（训练集 n=5,289）",
       x = "语言支持组", y = "log1p(reviews)")

did_tr <- attr(g4_train, "contrasts")$interaction_did
p1_int <- ggplot(g4_train, aes(x = factor(fg_lang_ge10, levels = c(0, 1), labels = c("<10种语言", "≥10种语言")),
                               y = mean_log1p,
                               color = multi_label, group = multi_label)) +
  geom_line(linewidth = 1.15) +
  geom_point(size = 3.2) +
  geom_errorbar(aes(ymin = ci_low_log1p, ymax = ci_high_log1p), width = 0.08, linewidth = 0.8) +
  geom_text(
    aes(label = sprintf("%.2f\n(n=%s)", mean_log1p, scales::comma(n)),
        vjust = ifelse(fg_any_multi == 1, -0.75, 1.55)),
    size = 3.0, show.legend = FALSE, family = cjk_font
  ) +
  scale_color_manual(values = c("非多人" = COL_NONMULTI, "多人/合作" = COL_MULTI), name = "玩法类型") +
  scale_y_continuous(limits = c(5.7, 9.35)) +
  labs(title = "B. 交互作用图（均值 ± 95% CI）",
       subtitle = sprintf("未控制其他变量时，差中差 DID = %+.3f", did_tr),
       x = "语言支持组", y = "均值 log1p(reviews)")

save_b_fig(p1_box + theme(legend.position = "none") + p1_int + theme(legend.position = "bottom"),
           "fig1_group4_interaction.png", width = 9.4, height = 4.9)

# 图 2：ANOVA 前提检验（残差 Q-Q 图 + 四组标准差对比）
res_aov <- stats::residuals(anova_train$fit_lm)
p2_qq <- ggplot(data.frame(r = res_aov), aes(sample = r)) +
  stat_qq(alpha = 0.2, size = 0.8, color = COL_NONMULTI) +
  stat_qq_line(color = COL_MULTI, linewidth = 0.9) +
  labs(title = "A. 双因素 ANOVA 残差 Q-Q 图",
       subtitle = sprintf("偏度=%.2f，超额峰度=%.2f（右尾偏厚）",
                          skewness(res_aov), kurtosis_excess(res_aov)),
       x = "理论正态分位数", y = "残差样本分位数")

p2_sd <- ggplot(g4_train, aes(x = reorder(group4_label, sd_log1p), y = sd_log1p, fill = multi_label)) +
  geom_col(width = 0.6, alpha = 0.88) +
  geom_text(aes(label = sprintf("%.2f", sd_log1p)), vjust = -0.45, size = 3.4, family = cjk_font) +
  scale_fill_manual(values = c("非多人" = COL_NONMULTI, "多人/合作" = COL_MULTI), name = "玩法类型") +
  scale_y_continuous(limits = c(0, 2.5)) +
  labs(title = "B. 各组标准差对比（方差齐性检查）",
       subtitle = sprintf("Levene p = %.2e，最大/最小 SD 比 = %.2f",
                          anova_train$assumptions$value[anova_train$assumptions$check == "Levene 检验 p 值"],
                          anova_train$assumptions$value[anova_train$assumptions$check == "最大/最小组标准差比"]),
       x = "四组（按 SD 升序）", y = "log1p(reviews) 标准差")

save_b_fig(p2_qq + p2_sd, "fig2_anova_checks.png", width = 9.2, height = 4.5)

# 图 3：M0–M4 模型对比（调整 R² 与 测试集/10折CV RMSE）
cmp_df <- models_out$comparison |>
  dplyr::mutate(short_name = factor(
    c("M0 基准", "M1 +主效应", "M2 +交互", "M3 主模型", "M4 扩展*"),
    levels = c("M0 基准", "M1 +主效应", "M2 +交互", "M3 主模型", "M4 扩展*")
  ))

p3_r2 <- ggplot(cmp_df, aes(x = short_name)) +
  geom_col(aes(y = test_r2_log, fill = "测试集 R²"), width = 0.36, position = position_nudge(x = -0.19)) +
  geom_col(aes(y = train_adj_r2, fill = "训练集 Adj R²"), width = 0.36, position = position_nudge(x = 0.19)) +
  geom_text(aes(y = test_r2_log, label = sprintf("%.3f", test_r2_log)),
            position = position_nudge(x = -0.19), vjust = -0.4, size = 2.9, family = cjk_font) +
  geom_text(aes(y = train_adj_r2, label = sprintf("%.3f", train_adj_r2)),
            position = position_nudge(x = 0.19), vjust = -0.4, size = 2.9, family = cjk_font) +
  scale_fill_manual(values = c("测试集 R²" = COL_LANG1, "训练集 Adj R²" = COL_NONMULTI), name = NULL) +
  scale_y_continuous(limits = c(0, 0.50)) +
  labs(title = "A. 模型解释力对比（log1p 尺度）", x = NULL, y = "R² / Adjusted R²")

p3_rmse <- ggplot(cmp_df, aes(x = short_name)) +
  geom_col(aes(y = test_rmse_log, fill = "测试集 RMSE"), width = 0.36, position = position_nudge(x = -0.19)) +
  geom_col(aes(y = cv10_rmse_log, fill = "10折CV RMSE"), width = 0.36, position = position_nudge(x = 0.19)) +
  geom_text(aes(y = test_rmse_log, label = sprintf("%.3f", test_rmse_log)),
            position = position_nudge(x = -0.19), vjust = -0.4, size = 2.9, family = cjk_font) +
  geom_text(aes(y = cv10_rmse_log, label = sprintf("%.3f", cv10_rmse_log)),
            position = position_nudge(x = 0.19), vjust = -0.4, size = 2.9, family = cjk_font) +
  scale_fill_manual(values = c("测试集 RMSE" = COL_MULTI, "10折CV RMSE" = COL_ACCENT), name = NULL) +
  coord_cartesian(ylim = c(1.0, 1.65)) +
  labs(title = "B. 预测误差对比（越小越好）",
       caption = "* M4 含存在缺失值的字段，使用完整案例子集评估",
       x = NULL, y = "RMSE (log1p 尺度)")

save_b_fig(p3_r2 + p3_rmse, "fig3_model_comparison.png", width = 9.4, height = 4.6)

# 图 4：主模型 M3 四合一诊断图
dd <- diag_out$diag_data
dd$sqrt_abs_rstd <- sqrt(abs(stats::rstandard(primary_fit)))

p4_rvf <- ggplot(dd, aes(x = fitted, y = residual)) +
  geom_point(alpha = 0.16, size = 0.75, color = COL_NONMULTI) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey30") +
  geom_smooth(method = "loess", se = FALSE, color = COL_MULTI, linewidth = 0.85, formula = y ~ x) +
  labs(title = "残差 vs 拟合值", x = "拟合值", y = "残差")

p4_qq <- ggplot(dd, aes(sample = rstudent)) +
  stat_qq(alpha = 0.18, size = 0.75, color = COL_NONMULTI) +
  stat_qq_line(color = COL_MULTI, linewidth = 0.85) +
  labs(title = "学生化残差 Q-Q 图", x = "理论正态分位数", y = "学生化残差")

p4_sl <- ggplot(dd, aes(x = fitted, y = sqrt_abs_rstd)) +
  geom_point(alpha = 0.16, size = 0.75, color = COL_NONMULTI) +
  geom_smooth(method = "loess", se = FALSE, color = COL_MULTI, linewidth = 0.85, formula = y ~ x) +
  labs(title = "Scale-Location（异方差检查）",
       subtitle = sprintf("BP p = %.2e → 采用 HC3 稳健标准误", diag_out$bp_koenker$p.value),
       x = "拟合值", y = "√|标准化残差|")

p4_cook <- ggplot(dd, aes(x = hat, y = rstudent, size = cooks_d)) +
  geom_point(alpha = 0.22, color = COL_NONMULTI) +
  geom_hline(yintercept = c(-3, 3), linetype = "dotted", color = COL_MULTI) +
  geom_vline(xintercept = diag_out$hat_thresh, linetype = "dotted", color = COL_ACCENT) +
  scale_size_continuous(range = c(0.5, 5.5), name = "Cook's D") +
  labs(title = "杠杆值 vs 学生化残差",
       subtitle = sprintf("最大 Cook's D = %.4f（无 >0.5 极端支配点）", max(dd$cooks_d)),
       x = "杠杆值 (hat)", y = "学生化残差")

save_b_fig((p4_rvf + p4_qq) / (p4_sl + p4_cook), "fig4_diagnostics.png", width = 9.4, height = 7.2)

# 图 5：简单斜率与交互项森林图（M2 / M3 / M4，HC3 95% CI）
sl_plot <- models_out$simple_slopes |>
  dplyr::mutate(
    contrast = factor(contrast, levels = c(
      "交互项（多人差值 − 非多人差值）",
      "非多人：语言≥10 vs <10",
      "多人：语言≥10 vs <10"
    )),
    model = factor(model, levels = c("M4 扩展对照（完整案例）", "M3 完整主模型", "M2 控制年份/价格/类型"))
  )

p5 <- ggplot(sl_plot, aes(x = est_log1p, y = contrast, color = model)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
  geom_errorbar(aes(xmin = ci_low_hc3, xmax = ci_high_hc3), width = 0.22,
                orientation = "y",
                position = position_dodge(width = 0.55), linewidth = 0.9) +
  geom_point(position = position_dodge(width = 0.55), size = 2.8) +
  scale_color_manual(values = c(
    "M2 控制年份/价格/类型" = COL_NONMULTI,
    "M3 完整主模型" = COL_MULTI,
    "M4 扩展对照（完整案例）" = COL_LANG1
  ), name = "模型") +
  labs(
    title = "语言支持效应的简单斜率与交互项（HC3 95% 置信区间）",
    subtitle = "主模型 M3 控制年份、月份、价格档、类型、简中、Demo 与平台支持",
    x = "log1p(reviews) 估计差异（0 表示无差异）",
    y = NULL
  )
save_b_fig(p5, "fig5_simple_slopes.png", width = 8.8, height = 4.6)

# 图 6：稳健性复核森林图（13 种设定的交互项估计 ± HC3 95% CI）
fmt_p <- function(p) ifelse(p < 0.001, "p<0.001", sprintf("p=%.3f", p))
rob_plot <- robust_out$table |>
  dplyr::mutate(
    is_base = check_id == "R0_base",
    sig_hc3 = int_p_hc3 < 0.05,
    label_txt = sprintf("%+.3f (%s)", int_est, fmt_p(int_p_hc3)),
    scenario = factor(scenario, levels = rev(scenario))
  )

p6 <- ggplot(rob_plot, aes(x = int_est, y = scenario, color = is_base)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
  geom_vline(xintercept = rob_plot$int_est[rob_plot$is_base], linetype = "dotted", color = COL_MULTI, alpha = 0.7) +
  geom_errorbar(aes(xmin = int_ci_low_hc3, xmax = int_ci_high_hc3), width = 0.25,
                orientation = "y", linewidth = 0.85) +
  geom_point(size = 2.6) +
  geom_text(aes(x = 1.06, label = label_txt),
            hjust = 0, size = 2.85, show.legend = FALSE, family = cjk_font, color = "grey20") +
  scale_color_manual(values = c("FALSE" = COL_NONMULTI, "TRUE" = COL_MULTI),
                     labels = c("FALSE" = "对照设定", "TRUE" = "主模型基准"), name = NULL) +
  scale_x_continuous(limits = c(-0.08, 1.42), breaks = c(0, 0.25, 0.5, 0.75, 1.0)) +
  labs(
    title = "交互项稳健性复核（HC3 95% 置信区间）",
    subtitle = "检查极端热门作品、不同玩法/语言定义、发行年份子样本及简中控制的影响",
    x = "交互项系数估计值（多人语言差 − 非多人语言差）",
    y = NULL
  )
save_b_fig(p6, "fig6_robustness_forest.png", width = 9.6, height = 6.2)

# 图 7：测试集真实值 vs 预测值散点 + 残差分布
te_plot_df <- data.frame(
  actual = test_df$log1p_reviews,
  pred = test_pred_log,
  resid = test_df$log1p_reviews - test_pred_log,
  group4 = unname(B_GROUP4_LABELS[as.character(test_df$group4)])
)
m3_row <- models_out$comparison[models_out$comparison$model_id == "M3_full", ]

p7_sc <- ggplot(te_plot_df, aes(x = pred, y = actual, color = group4)) +
  geom_point(alpha = 0.35, size = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey25") +
  scale_color_manual(values = c(
    "非多人·<10语" = COL_NONMULTI,
    "非多人·≥10语" = COL_LANG1,
    "多人·<10语" = COL_ACCENT,
    "多人·≥10语" = COL_MULTI
  ), name = "四组") +
  labs(title = "A. 测试集预测值 vs 真实值（n=1,325）",
       subtitle = sprintf("R² = %.3f，RMSE = %.3f，MAE = %.3f",
                          m3_row$test_r2_log, m3_row$test_rmse_log, m3_row$test_mae_log),
       x = "预测 log1p(reviews)", y = "真实 log1p(reviews)")

p7_hist <- ggplot(te_plot_df, aes(x = resid)) +
  geom_histogram(bins = 36, fill = COL_NONMULTI, alpha = 0.8, color = "white") +
  geom_vline(xintercept = 0, linetype = "dashed", color = COL_MULTI) +
  labs(title = "B. 测试集预测残差分布",
       subtitle = sprintf("中位绝对误差 = %.3f（对应约 %.2f 倍）",
                          m3_row$test_medae_log, exp(m3_row$test_medae_log)),
       x = "残差（真实 − 预测，log1p 尺度）", y = "游戏数量")

save_b_fig(p7_sc + p7_hist + plot_layout(guides = "collect") & theme(legend.position = "bottom"),
           "fig7_test_predictions.png", width = 9.4, height = 4.7)

# 图 8：开发者方案对比示例（合作解谜 vs 同条件非多人解谜）
scen_df <- dplyr::bind_rows(
  cbind(玩法 = "多人/合作解谜", 语言组 = "<10种语言", cmp_puzzle_multi$scenario_a),
  cbind(玩法 = "多人/合作解谜", 语言组 = "≥10种语言", cmp_puzzle_multi$scenario_b),
  cbind(玩法 = "非多人解谜", 语言组 = "<10种语言", cmp_puzzle_nonmulti$scenario_a),
  cbind(玩法 = "非多人解谜", 语言组 = "≥10种语言", cmp_puzzle_nonmulti$scenario_b)
)

p8 <- ggplot(scen_df, aes(x = 语言组, y = reviews_median_hat, fill = 玩法)) +
  geom_col(position = position_dodge(width = 0.65), width = 0.56, alpha = 0.88) +
  geom_errorbar(aes(ymin = reviews_ci_low, ymax = reviews_ci_high),
                position = position_dodge(width = 0.65), width = 0.16, linewidth = 0.8) +
  geom_text(aes(y = reviews_ci_high, label = sprintf("%s\n[%s, %s]",
                                                     scales::comma(round(reviews_median_hat)),
                                                     scales::comma(round(reviews_ci_low)),
                                                     scales::comma(round(reviews_ci_high)))),
            position = position_dodge(width = 0.65), vjust = -0.35, size = 2.8, family = cjk_font) +
  scale_fill_manual(values = c("非多人解谜" = COL_NONMULTI, "多人/合作解谜" = COL_MULTI), name = "玩法设定") +
  scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.25))) +
  labs(
    title = "模型方案对比示例：休闲/解谜新团队（2024年、$10–20、简中、有Demo）",
    subtitle = "柱高为 expm1(log1p 估计) 条件中位数近似评测条数，误差棒为 HC3 95% 均值置信区间（历史关联，非销量承诺）",
    x = "语言支持方案", y = "估计典型评测量（条）"
  )
save_b_fig(p8, "fig8_scenario_demo.png", width = 8.6, height = 4.9)

# ---------------------------------------------------------------------------
# 9. 保存轻量汇总表 CSV、示例 JSON 与 D5 页面数据包 JSON
# ---------------------------------------------------------------------------

message("9) 写入 data/B_* 汇总表与 JSON 数据包...")

readr::write_csv(g4_all_table, "data/B_group4_summary.csv")
readr::write_csv(g4_contrasts, "data/B_group4_contrasts.csv")
readr::write_csv(dplyr::bind_rows(anova_train$type1, anova_train$type2, anova_train$type3), "data/B_anova_train.csv")
readr::write_csv(anova_train$assumptions, "data/B_anova_assumptions.csv")
readr::write_csv(anova_train$welch_subgroups, "data/B_anova_welch.csv")
readr::write_csv(models_out$comparison, "data/B_model_comparison.csv")
readr::write_csv(models_out$nested_f, "data/B_nested_f_tests.csv")
readr::write_csv(primary_coefs, "data/B_primary_coefficients.csv")
readr::write_csv(models_out$simple_slopes, "data/B_simple_slopes.csv")
readr::write_csv(diag_out$summary, "data/B_diagnostics_summary.csv")
readr::write_csv(diag_out$vif, "data/B_vif.csv")
readr::write_csv(diag_out$top_influence, "data/B_top_influence.csv")
readr::write_csv(robust_out$table, "data/B_robustness.csv")
readr::write_csv(retrans_compare, "data/B_retransformation_compare.csv")

jsonlite::write_json(examples_payload, B_EXAMPLES_PATH, auto_unbox = TRUE, pretty = TRUE, digits = NA)

dashboard_payload <- list(
  meta = list(
    module = "B_regression",
    model_version = B_MODEL_VERSION,
    freeze_version = B_EXPECTED_FREEZE,
    primary_model_id = models_out$primary_id,
    primary_model_label = bundle$model_label,
    target_var = "log1p(reviews)",
    unit_note = bundle$target_unit_note,
    n_train = nrow(train_df),
    n_test = nrow(test_df),
    se_method = "HC3 稳健标准误",
    created_at_utc = bundle$created_at_utc
  ),
  group4 = list(
    summary = g4_all_table,
    contrasts = g4_contrasts
  ),
  anova = list(
    type2_train = anova_train$type2,
    type3_train = anova_train$type3,
    assumptions_train = anova_train$assumptions,
    welch_subgroups_train = anova_train$welch_subgroups,
    bootstrap_did_train = anova_train$bootstrap_did,
    type2_all = anova_all$type2
  ),
  models = list(
    comparison = models_out$comparison,
    nested_f = models_out$nested_f,
    m4_vs_m3 = models_out$m4_vs_m3,
    primary_coefficients = primary_coefs,
    simple_slopes = models_out$simple_slopes,
    retransformation_compare = retrans_compare
  ),
  diagnostics = list(
    summary = diag_out$summary,
    vif = diag_out$vif,
    top_influence = diag_out$top_influence
  ),
  robustness = list(
    table = robust_out$table,
    continuous_lang_slopes = robust_out$continuous_lang_slopes
  ),
  examples = examples_payload,
  figures = list.files(fig_dir, pattern = "\\.png$", full.names = TRUE)
)
jsonlite::write_json(dashboard_payload, B_PAYLOAD_PATH, auto_unbox = TRUE, pretty = TRUE, digits = NA)

# 统计 data/ 与模型体积
data_files <- list.files("data", full.names = TRUE, recursive = TRUE)
data_mb <- sum(file.info(data_files)$size, na.rm = TRUE) / 1024^2
model_kb <- file.info(B_MODEL_PATH)$size / 1024

message("------------------------------------------------------------")
message("完成！核心结论摘要：")
m3_sl <- models_out$simple_slopes[models_out$simple_slopes$model == "M3 完整主模型", ]
for (i in seq_len(nrow(m3_sl))) {
  message(sprintf("  %s: est=%.4f, HC3 95%% CI [%.4f, %.4f], p=%.4g, 折算差异=%+.1f%%",
                  m3_sl$contrast[i], m3_sl$est_log1p[i],
                  m3_sl$ci_low_hc3[i], m3_sl$ci_high_hc3[i],
                  m3_sl$p_hc3[i], m3_sl$pct_diff_hat[i]))
}
message(sprintf("测试集表现 (M3): R²=%.4f, RMSE(log1p)=%.4f, MAE(log1p)=%.4f, MedAE(原始)=%.1f 条",
                m3_row$test_r2_log, m3_row$test_rmse_log, m3_row$test_mae_log, m3_row$test_medae_raw))
message(sprintf("模型文件: %s (%.1f KB)", B_MODEL_PATH, model_kb))
message(sprintf("data/ 目录当前合计: %.2f MB（课程上限 10 MB）", data_mb))
message("------------------------------------------------------------")
