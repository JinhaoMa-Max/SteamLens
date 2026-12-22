# SteamLens · A 数据冻结脚本
# 用法：在仓库根目录运行 Rscript code/A_freeze.R
# 作用：读取两张源表，执行校验/清洗/分层划分，生成 data/A_* 冻结产物与清单。
# 不修改源 CSV；不提交 Git。

if (.Platform$OS.type == "windows" &&
    !grepl("utf-8", Sys.getlocale("LC_CTYPE"), ignore.case = TRUE)) {
  suppressWarnings(Sys.setlocale("LC_CTYPE", "Chinese (Simplified)_China.utf8"))
}

if (!file.exists("code/A_utils.R")) {
  stop("请在仓库根目录运行：Rscript code/A_freeze.R")
}
sys.source("code/A_utils.R", envir = globalenv())

dir.create("data", showWarnings = FALSE, recursive = TRUE)
dir.create("figures/A", showWarnings = FALSE, recursive = TRUE)

write_csv_utf8 <- function(x, path) {
  readr::write_excel_csv(x, path, na = "")
}

write_utf8_lines <- function(lines, path) {
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  writeLines(lines, con)
}

message("读取源数据 ...")
raw <- load_main_data()
ref <- load_reference_data()

message("校验与清洗 ...")
val <- validate_main_data(raw)
if (!isTRUE(val$pass)) {
  stop("主表校验未通过，请检查 validate_main_data() 输出。")
}
clean <- clean_main_data(raw)
split_data <- make_split(clean)

split_tab <- build_split_table(split_data)
split_summary <- summarize_split(split_data)
quality <- summarize_quality(raw, clean)
market <- summarize_market(split_data)
transform <- summarize_transform(split_data)
reference <- summarize_reference(ref, split_data)
field_dictionary <- build_field_dictionary(raw, ref)
model_inputs <- model_input_spec()
payload <- build_dashboard_payload(split_data, ref, raw = raw, clean = clean)

message("写出冻结产物 ...")
write_csv_utf8(split_tab, "data/A_split.csv")
write_csv_utf8(split_summary, "data/A_split_summary.csv")
write_csv_utf8(field_dictionary, "data/A_field_dictionary.csv")
write_csv_utf8(model_inputs, "data/A_model_inputs.csv")

write_csv_utf8(quality$validation$checks, "data/A_quality_checks.csv")
write_csv_utf8(quality$missing_table, "data/A_missing_summary.csv")
write_csv_utf8(quality$cross_source, "data/A_cross_source_summary.csv")
write_csv_utf8(quality$excluded_rows, "data/A_excluded_rows.csv")

write_csv_utf8(market$overview, "data/A_market_overview.csv")
write_csv_utf8(market$by_year, "data/A_market_by_year.csv")
write_csv_utf8(market$by_genre, "data/A_market_by_genre.csv")
write_csv_utf8(market$by_price_bin, "data/A_market_by_price_bin.csv")
write_csv_utf8(market$by_group4, "data/A_market_by_group4.csv")

write_csv_utf8(transform$compare, "data/A_transform_compare.csv")
write_csv_utf8(transform$quantiles, "data/A_transform_quantiles.csv")

write_csv_utf8(reference$overlap, "data/A_reference_overlap.csv")
write_csv_utf8(reference$year_tab, "data/A_reference_year.csv")
write_csv_utf8(reference$spy_by, "data/A_reference_spy_by.csv")
write_csv_utf8(reference$low_by, "data/A_reference_low_attention.csv")
write_csv_utf8(reference$recent_by, "data/A_reference_recent.csv")
write_csv_utf8(reference$structure_by, "data/A_reference_structure.csv")
write_csv_utf8(reference$indie_by, "data/A_reference_indie.csv")
write_csv_utf8(reference$indie_low_by, "data/A_reference_indie_low.csv")
write_csv_utf8(reference$indie_recent_by, "data/A_reference_indie_recent.csv")
write_csv_utf8(reference$high_attention, "data/A_reference_high_attention.csv")
write_csv_utf8(reference$top_not_main, "data/A_reference_top_not_main.csv")

saveRDS(
  list(
    meta = payload$meta,
    quality = quality,
    market = market,
    transform = transform,
    reference = reference,
    split_summary = split_summary,
    field_dictionary = field_dictionary,
    model_inputs = model_inputs,
    similar_examples = payload$similar_examples
  ),
  "data/A_summary_tables.rds"
)
jsonlite::write_json(
  payload, "data/A_dashboard_payload.json",
  auto_unbox = TRUE, pretty = TRUE, na = "null", digits = 6
)

# ---------------------------------------------------------------------------
# 读回校验：任何一项不符即停止，避免冻结产物与说明不一致
# ---------------------------------------------------------------------------

message("读回校验冻结产物 ...")
split_back <- a_read_csv("data/A_split.csv")
split_summary_back <- a_read_csv("data/A_split_summary.csv")
dict_back <- a_read_csv("data/A_field_dictionary.csv")
inputs_back <- a_read_csv("data/A_model_inputs.csv")
payload_back <- jsonlite::read_json("data/A_dashboard_payload.json", simplifyVector = FALSE)

stopifnot(nrow(split_back) == 6614L)
stopifnot(length(unique(split_back$appid)) == 6614L)
stopifnot(sum(split_back$split == "train") == 5289L)
stopifnot(sum(split_back$split == "test") == 1325L)
stopifnot(sum(split_back$high_rating_90 == 1) == 1577L)
stopifnot(sum(split_back$high_rating_90 == 0) == 5037L)
stopifnot(nrow(split_summary_back) == 16L)
stopifnot(nrow(dict_back) == 67L)
stopifnot(sum(dict_back$table == "main") == 47L)
stopifnot(sum(dict_back$table == "reference") == 13L)
stopifnot(nrow(inputs_back) == 19L)
stopifnot(identical(
  as.integer(table(split_back$split)[c("train", "test")]),
  c(5289L, 1325L)
))
stopifnot(payload_back$meta$n_main == 6614L)

# 分层计数复核
expected_strata <- c(
  "nonmulti_lang_lt10__0" = 2309L, "nonmulti_lang_lt10__1" = 728L,
  "nonmulti_lang_ge10__0" = 577L, "nonmulti_lang_ge10__1" = 248L,
  "multi_lang_lt10__0" = 791L, "multi_lang_lt10__1" = 176L,
  "multi_lang_ge10__0" = 351L, "multi_lang_ge10__1" = 109L
)
train_tab <- table(paste(split_back$group4, split_back$high_rating_90, sep = "__"),
                   split_back$split)
for (nm in names(expected_strata)) {
  stopifnot(unname(train_tab[nm, "train"]) == expected_strata[[nm]])
}

# ---------------------------------------------------------------------------
# 冻结清单
# ---------------------------------------------------------------------------

input_md5 <- tools::md5sum(c("data/Steam_enriched.csv", "data/Steam_reference.csv"))
output_files <- sort(list.files("data", pattern = "^A_", full.names = TRUE))
output_md5 <- tools::md5sum(output_files)

clean_log <- attr(clean, "cleaning_log")
pkg_names <- c("readr", "dplyr", "ggplot2", "knitr", "rmarkdown", "ragg", "systemfonts", "jsonlite")
pkg_versions <- vapply(pkg_names, function(p) {
  if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else "未安装"
}, character(1))

manifest <- c(
  "# SteamLens A 数据冻结清单",
  "",
  paste0("- 冻结版本：`", A_FREEZE_VERSION, "`"),
  paste0("- 冻结基准日期：2026-12-22"),
  paste0("- 生成时间（UTC）：", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste0("- 随机种子：`", A_SPLIT_SEED, "`"),
  paste0("- 运行环境：", R.version.string),
  "- 运行方式：在仓库根目录执行 `Rscript code/A_freeze.R`（或 `source(\"code/A_freeze.R\")`）。",
  "- 脚本依赖：R 基础包 + `readr`、`dplyr`、`ggplot2`、`jsonlite`；图表另需 `ragg`、`systemfonts`。",
  "",
  "## 源数据与校验",
  "",
  paste0("- 主表 `data/Steam_enriched.csv`：", nrow(raw), " 行；源文件 47 列，载入后 ", ncol(raw), " 列（含 `log1p_reviews`、`group4`、`lang_group`、`multi_group` 4 个派生列）；唯一 AppID ", length(unique(raw$appid)), " 个，MD5 `", input_md5[[1]], "`。"),
  paste0("- 参照表 `data/Steam_reference.csv`：", nrow(ref), " 行；源文件 13 列，载入后 ", ncol(ref), " 列（含 `spy_total`、`spy_missing`、`low_attention_lt96`、`recent_2022_2024` 4 个派生列）；唯一 AppID ", length(unique(ref$appid)), " 个，MD5 `", input_md5[[2]], "`。"),
  paste0("- 主表校验结果：", if (isTRUE(val$pass)) "全部通过" else "未通过", "；必需建模字段无缺失，无重复 AppID。"),
  paste0("- 清洗前 ", clean_log$n_before, " 行；重复 AppID 剔除 ", clean_log$n_duplicate_appid_removed,
         " 行；核心字段缺失/非法剔除 ", clean_log$n_invalid_core_removed,
         " 行；低于最低评测数 96 剔除 ", clean_log$n_below_min_reviews_removed,
         " 行；清洗后 ", clean_log$n_after, " 行。"),
  "- 异常值处理：仅打标不删除。原始评测量 IQR 上界 5,191.6，上方 990 款；log1p 后 IQR 上界 10.93，上方 184 款。",
  "",
  "## 样本筛选规则",
  "",
  "1. 范围：2015—2024 年发行的 Steam 付费游戏，主表 6,614 款。",
  "2. 必需字段完整：`appid`、`reviews`、`total_positive`、`total_negative`、`positive_share`、`high_rating_90`、`fg_any_multi`、`fg_lang_ge10`、`release_year`、`genre_cluster`、`T_price_bin`。",
  "3. 逻辑校验：`reviews = total_positive + total_negative`，`reviews > 0` 且 `reviews >= 96`，`positive_share` 位于 [0,1]，`high_rating_90` 与 `positive_share >= 0.9` 一致。",
  "4. 唯一性：按 `appid` 去重，保留排序后的首条；当前数据无重复。",
  "5. 缺失值：建模必需字段不剔除；`fg_list_usd`、`fg_discount_pct`、`price_bin_diff` 各缺失 4,983（仅 1,631 有值），不作为全样本连续价格分析的主变量；`fg_final_usd` 缺失 4；`fg_indie`、`fg_early_access`、`fg_genres` 各缺失 7；`fg_publishers` 缺失 31；`fg_tags5` 缺失 63。",
  "6. 跨来源差异：按 AppID 关联；名称不一致 37 款、发行日期不一致 3 款、语言标记差异 12 款、多人标记差异 767 款、合作标记差异 4 款、价格档差异 162 款（仅 1,631 可算）。均保留并打标，不按差异剔除。",
  "7. 不直接拼接两张表：参照表 74,333 行含 6,610 个主表 AppID；`in_main = 1` 与主表重合，`in_main = 0` 为未入选作品，参照表内部按 `in_main` 分组比较。SteamSpy 评测量与主表 Census 评测量来源不同，不能混用。",
  "",
  "## 分组与目标变量",
  "",
  "- 玩法主口径：`fg_any_multi = 1` 表示有 Multi-player 或 Co-op 任一标签（1,785 款，27.0%）；对照 `fg_multiplayer`（1,780 款）、`fg_coop`（1,023 款）、`T_supports_coop`（1,023 款，更接近合作玩法）。",
  "- 语言主口径：`fg_lang_ge10 = 1` 表示商店语言数至少 10 种（1,608 款，24.3%）；对照 `T_languages_high` 差 12 款。",
  "- 四组 `group4 = fg_any_multi × fg_lang_ge10`：",
  paste0("  - `nonmulti_lang_lt10`：", sum(split_data$group4 == "nonmulti_lang_lt10"), " 款"),
  paste0("  - `nonmulti_lang_ge10`：", sum(split_data$group4 == "nonmulti_lang_ge10"), " 款"),
  paste0("  - `multi_lang_lt10`：", sum(split_data$group4 == "multi_lang_lt10"), " 款"),
  paste0("  - `multi_lang_ge10`：", sum(split_data$group4 == "multi_lang_ge10"), " 款"),
  "- 回归目标：`log1p_reviews = log1p(reviews)`；分类目标：`high_rating_90`（好评率 >= 90%，1,577 款，23.84%）。",
  "- 泄漏字段（不得入模）：`total_positive`、`total_negative`、`reviews`、`positive_share`、`high_rating_90`、`log1p_reviews`；`appid` 仅用于关联与划分。",
  "",
  "## 训练/测试划分",
  "",
  paste0("- 方法：按 `group4 × high_rating_90` 共 8 层分层抽样；按 `appid` 升序，层内 `set.seed(", A_SPLIT_SEED, ")` 后用 `sample()` 抽取 `floor(0.8 * n)` 为训练集，其余为测试集。"),
  paste0("- 结果：训练集 ", sum(split_data$split == "train"), " 款（", round(100 * mean(split_data$split == "train"), 1), "%），测试集 ", sum(split_data$split == "test"), " 款（", round(100 * mean(split_data$split == "test"), 1), "%）。"),
  "- 划分清单：`data/A_split.csv`，含 `appid`、`split`、`group4`、`fg_any_multi`、`fg_lang_ge10`、`release_year`、`genre_cluster`、`T_price_bin`、`reviews`、`positive_share`、`high_rating_90`。",
  "- 分层计数见 `data/A_split_summary.csv`；B、C 必须按 `appid` 合并 `split`，不要自行重新抽样。",
  "",
  "### 分层计数（训练/测试）",
  "",
  "| group4 | high_rating_90 | train | test | 合计 |",
  "| --- | --- | --- | --- | --- |"
)
for (g in levels(split_data$group4)) {
  for (h in c(0, 1)) {
    tr <- sum(split_data$group4 == g & split_data$high_rating_90 == h & split_data$split == "train")
    te <- sum(split_data$group4 == g & split_data$high_rating_90 == h & split_data$split == "test")
    manifest <- c(manifest, paste0("| ", g, " | ", h, " | ", tr, " | ", te, " | ", tr + te, " |"))
  }
}

manifest <- c(
  manifest,
  "",
  "## 参照表覆盖要点",
  "",
  paste0("- 两表 AppID 交集 ", sum(split_data$appid %in% ref$appid), "；主表有而参照表无 ", sum(!split_data$appid %in% ref$appid), " 款。"),
  paste0("- 参照表 `in_main = 1`：", sum(ref$in_main == 1), " 款；`in_main = 0`：", sum(ref$in_main == 0), " 款；两者无交叠。"),
  paste0("- SteamSpy 缺失：`in_main = 1` 缺 ", sum(ref$spy_missing & ref$in_main == 1), " 款（", round(100 * mean(ref$spy_missing[ref$in_main == 1]), 1), "%），`in_main = 0` 缺 ", sum(ref$spy_missing & ref$in_main == 0), " 款（", round(100 * mean(ref$spy_missing[ref$in_main == 0]), 1), "%）。"),
  paste0("- 低关注度（`spy_total < 96`，非缺失内）：`in_main = 0` 占 ", round(100 * mean(ref$spy_total[ref$in_main == 0] < 96, na.rm = TRUE), 1), "%，`in_main = 1` 占 ", round(100 * mean(ref$spy_total[ref$in_main == 1] < 96, na.rm = TRUE), 1), "%。"),
  paste0("- 近年（2022—2024）：`in_main = 0` 占 ", round(100 * mean(ref$year[ref$in_main == 0] >= 2022), 1), "%，`in_main = 1` 占 ", round(100 * mean(ref$year[ref$in_main == 1] >= 2022), 1), "%。"),
  "- `in_main = 0` 仍包含高关注度作品（如 2358720 Black Myth: Wukong、1245620 Elden Ring），未入选主表不等于低关注度。",
  "",
  "## 冻结产物",
  "",
  "| 文件 | 内容 |",
  "| --- | --- |",
  "| `data/A_split.csv` | 6,614 款 AppID 训练/测试划分清单（B、C 直接按 appid 合并） |",
  "| `data/A_split_summary.csv` | 8 个分层 × 训练/测试计数 |",
  "| `data/A_field_dictionary.csv` | 主表 47 字段 + 参照表 13 字段 + 7 个派生字段，共 67 行 |",
  "| `data/A_model_inputs.csv` | 表单选项到模型输入字段的 19 项映射（D 用） |",
  "| `data/A_quality_checks.csv` | 主表校验项目与取值 |",
  "| `data/A_missing_summary.csv` | 主表非零缺失字段统计 |",
  "| `data/A_cross_source_summary.csv` | 跨来源差异汇总 |",
  "| `data/A_excluded_rows.csv` | 样本剔除规则与数量 |",
  "| `data/A_market_overview.csv` 等 `A_market_by_*.csv` | 市场概览与分组统计 |",
  "| `data/A_transform_compare.csv`、`A_transform_quantiles.csv` | 原始与 log1p 变换前后对比 |",
  "| `data/A_reference_*.csv` | 参照表覆盖、SteamSpy 分布、低关注度、近年、独立游戏与高关注度统计 |",
  "| `data/A_summary_tables.rds` | 上述全部汇总表的 R 列表，便于 R 端直接读取 |",
  "| `data/A_dashboard_payload.json` | D5 页面接入用的 JSON 数据包（市场概览/数据探索/预处理/相似查询示例） |",
  "| `code/A_utils.R` | 全部可复用 R 函数（读取、清洗、划分、统计、相似查询、表单映射、字段字典、页面数据包） |",
  "| `code/A_data.Rmd` | 分析报告与图表 |",
  "| `figures/A/*.png` | 报告图表 |",
  "| `docs/A_交接说明.md` | 运行方法、接口说明与交接清单 |",
  "",
  "## 依赖与版本",
  "",
  paste0("- R：", R.version.string),
  paste0("- 包：", paste(paste0(pkg_names, " ", pkg_versions), collapse = "；")),
  "",
  "## 产物校验值（MD5）",
  "",
  "| 文件 | MD5 | 字节 |",
  "| --- | --- | --- |"
)
for (i in seq_along(output_files)) {
  f <- output_files[[i]]
  manifest <- c(manifest, paste0(
    "| `", f, "` | `", output_md5[[i]], "` | ", file.info(f)$size, " |"
  ))
}
manifest <- c(
  manifest,
  "",
  "> 冻结后如需改动样本、变量口径或划分，必须提升版本号（如 `v1.1-YYYYMMDD`）并通知 B、C、D 重跑受影响结果。"
)

write_utf8_lines(manifest, "data/A_freeze_manifest.md")

message("完成。冻结产物已写入 data/，清单：data/A_freeze_manifest.md")
cat("样本数：", nrow(split_back), "；训练集：", sum(split_back$split == "train"),
    "；测试集：", sum(split_back$split == "test"), "\n", sep = "")
cat("字段字典：", nrow(dict_back), " 行；表单映射：", nrow(inputs_back), " 项\n", sep = "")
cat("data/ 新增产物大小合计：",
    round(sum(file.info(output_files)$size) / 1024, 1), " KB\n", sep = "")
