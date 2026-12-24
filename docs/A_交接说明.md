# 成员 A 交接说明（数据工程与市场分析）

[返回首页](../README.md) · [分工与验收](分工与验收.md) · [数据字段](../data/README.md) · [分析报告](../code/A_data.Rmd)

- **冻结版本**：`v1.0-20261222`
- **随机种子**：`20261222`
- **主表**：`data/Steam_enriched.csv`（6,614 款 × 47 列，2015—2024 年 Steam 付费游戏）
- **参照表**：`data/Steam_reference.csv`（74,333 款 × 13 列，用于覆盖与关注度比较）
- **冻结清单**：`data/A_freeze_manifest.md`
- **报告**：`code/A_data.Rmd`（图表在 `figures/A/`，可按需用 `rmarkdown::render()` 渲染为 HTML）
- **核心函数库**：`code/A_utils.R`
- **冻结脚本**：`code/A_freeze.R`

## 1. 交付文件

| 文件 | 内容 | 主要使用方 |
| --- | --- | --- |
| `code/A_utils.R` | 读取、校验、清洗、划分、市场/变换/参照统计、相似查询、表单映射、字段字典、D5 payload 封装 | A、B、C、D |
| `code/A_freeze.R` | 从两张源表重建全部 `data/A_*` 冻结产物并做读回校验 | A、复现者 |
| `code/A_data.Rmd` | 数据筛选、清洗、缺失、跨来源差异、log1p 变换、市场概览、参照表覆盖、划分、相似查询、表单映射的完整报告 | 全组、验收 |
| `figures/A/fig1_*.png` … `fig8_*.png` | 报告中的 8 张图，单独保存便于幻灯片或文档引用 | 全组 |
| `data/A_freeze_manifest.md` | 冻结版本、校验结果、口径、划分计数、产物清单与复现方法 | 全组 |
| `data/A_split.csv` | 6,614 行 AppID 划分清单（含 `split`、`group4` 与目标变量） | B、C |
| `data/A_split_summary.csv` | 8 个分层的训练/测试计数 | B、C、验收 |
| `data/A_field_dictionary.csv` | 67 个字段的字典（主表 47 + 参照表 13 + 派生 7） | 全组 |
| `data/A_model_inputs.csv` | 19 个模型输入字段及表单映射说明 | D |
| `data/A_quality_checks.csv` | 主表校验项目与通过状态 | 全组 |
| `data/A_missing_summary.csv` | 主表非零缺失字段统计 | 全组 |
| `data/A_cross_source_summary.csv` | 主表内部与跨来源一致性统计 | 全组 |
| `data/A_excluded_rows.csv` | 清洗规则与实际剔除数量（本数据均为 0） | 全组 |
| `data/A_market_*.csv` | 市场概览、年份/类型/价格档/四组统计 | A、D |
| `data/A_transform_*.csv` | 原始与 log1p 评测量分布、分位数对比 | A、B、C |
| `data/A_reference_*.csv` | 参照表重合、年份、SteamSpy 关注度、低关注度、近年、独立游戏、结构与高关注未入选统计 | A、验收 |
| `data/A_dashboard_payload.json` | D5 市场概览、数据探索、预处理三个页面的数据包 | D |
| `data/A_summary_tables.rds` | 上述统计表的 R 列表，便于 R 内直接读取 | 全组 |

`data/` 目录当前合计约 5.8 MB，低于 10 MB 上限；未保存任何整表副本，只新增了 AppID 划分清单、字段字典、聚合统计与 JSON 页面数据包。

## 2. 运行环境与复现顺序

环境：Windows + R 4.6.1（2026-06-24 ucrt）。冻结与统计依赖 R 基础包及 `readr`、`dplyr`、`ggplot2`、`jsonlite`；报告与图表另需 `rmarkdown`、`knitr`、`ragg`、`systemfonts`、`scales`、`patchwork`。

在仓库根目录执行：

```powershell
# 1) 重建全部 data/A_* 产物并校验
& 'C:\Program Files\R\R-4.6.1\bin\Rscript.exe' code/A_freeze.R

# 2) 按需渲染分析报告（输出到 code/，渲染产物不纳入版本控制；pandoc 路径按本机 RStudio 安装位置调整）
$env:RSTUDIO_PANDOC = 'C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools'
& 'C:\Program Files\R\R-4.6.1\bin\Rscript.exe' -e "rmarkdown::render('code/A_data.Rmd', output_file = 'A_data.html', output_dir = 'code')"
```

脚本内部使用相对路径 `code/A_utils.R`、`data/Steam_enriched.csv`、`data/Steam_reference.csv`；若系统 locale 不是 UTF-8，脚本会自动尝试切换到 `Chinese (Simplified)_China.utf8`。冻结脚本成功运行后会打印样本数、划分、字段字典行数和产物大小，并做读回校验。

## 3. 冻结口径与校验结果

### 3.1 样本筛选与清洗

- 主表 6,614 行、唯一 AppID 6,614 个；参照表 74,333 行、唯一 AppID 74,333 个。
- 主表必需建模字段无缺失；`reviews = total_positive + total_negative` 全部成立；`reviews` 最小 96。
- 清洗顺序：按 `appid` 去重 → 核心字段缺失/非法 → `reviews < 96`。本数据每一步剔除均为 0 行，清洗后仍为 6,614 行。
- 非必需字段缺失不做整行删除：`fg_list_usd`、`fg_discount_pct`、`price_bin_diff` 各缺失 4,983（仅 1,631 款可算）；`fg_updated_utc` 缺失 4,981；`fg_tags5` 缺失 63；`fg_publishers` 缺失 31；`fg_developers` 缺失 8；`fg_indie`/`fg_early_access`/`fg_genres` 各缺失 7；`fg_final_usd` 缺失 4。
- 异常值只打标、不删除：原始 `reviews` 的 IQR 上界 5,191.6，上方 990 款；`log1p(reviews)` 的 IQR 上界 10.93，上方 184 款。
- 跨来源差异只记录、不剔除：名称不一致 37 款、发行日期不一致 3 款、语言标记差异 12 款、多人标记差异 767 款、合作标记差异 4 款、价格档差异 162 款（仅 1,631 可算）。主表有 4 款不在参照表：317620、502370、508170、975120。

### 3.2 变量与目标

- **玩法主口径**：`fg_any_multi = 1` 表示有 Multi-player 或 Co-op 任一标签（1,785 款，27.0%）。对照：`fg_multiplayer` 1,780 款、`fg_coop` 1,023 款、`T_supports_coop` 1,023 款（更接近合作玩法，不能替代主口径）。
- **语言主口径**：`fg_lang_ge10 = 1` 表示商店语言数至少 10 种（1,608 款，24.3%）；`T_languages_high` 与主口径差 12 款。
- **四组 `group4`**：`nonmulti_lang_lt10` 3,797、`nonmulti_lang_ge10` 1,032、`multi_lang_lt10` 1,209、`multi_lang_ge10` 576。
- **回归目标**：`log1p_reviews = log1p(reviews)`，均值 6.830，标准差 1.655。
- **分类目标**：`high_rating_90 = 1` 表示 `positive_share >= 0.9`，共 1,577 款（23.84%）；0 为 5,037 款（76.16%）。
- **泄漏字段（B、C 不得入模）**：`total_positive`、`total_negative`、`reviews`、`positive_share`、`high_rating_90`、`log1p_reviews`；`appid` 仅用于关联和划分。`name`、`fg_updated_utc`、`*_diff` 等审计字段也不建议入模。

### 3.3 训练/测试划分

- 按 `group4 × high_rating_90` 共 8 层分层抽样；每层按 `appid` 升序，层内 `set.seed(20261222)` 后用 `sample(idx, floor(0.8 * n))` 抽训练集，其余为测试集。
- 结果：训练集 5,289 款（80.0%），测试集 1,325 款（20.0%）。
- 分层计数（train/test）：`nonmulti_lang_lt10__0` 2309/578、`nonmulti_lang_lt10__1` 728/182、`nonmulti_lang_ge10__0` 577/145、`nonmulti_lang_ge10__1` 248/62、`multi_lang_lt10__0` 791/198、`multi_lang_lt10__1` 176/44、`multi_lang_ge10__0` 351/88、`multi_lang_ge10__1` 109/28。
- 冻结划分在 `data/A_split.csv`。B、C 不要自行重新抽样或按行号切分，应按下节按 `appid` 合并。

## 4. B、C 读取冻结划分

请在**全新的 R 会话**中、以**仓库根目录**为工作目录执行：

```r
source("code/A_utils.R", encoding = "UTF-8")
df <- clean_main_data(load_main_data())
split_tab <- readr::read_csv("data/A_split.csv", show_col_types = FALSE)
df <- dplyr::left_join(df, dplyr::select(split_tab, appid, split), by = "appid")
stopifnot(
  nrow(df) == 6614, !anyDuplicated(df$appid), !anyNA(df$split),
  sum(df$split == "train") == 5289, sum(df$split == "test") == 1325
)
```

`data/A_split.csv` 列：`appid`、`split`、`group4`、`fg_any_multi`、`fg_lang_ge10`、`release_year`、`genre_cluster`、`T_price_bin`、`reviews`、`positive_share`、`high_rating_90`。其中除 `appid` 外有 9 个字段与主表同名；若整张 `split_tab` 左连接，会因同名字段产生 `.x`/`.y` 后缀，若用 `suffix = c("", ".frozen")` 则会多出 `.frozen` 列。必须先用 `dplyr::select(split_tab, appid, split)` 只保留 `appid` 与 `split` 再连接：连接后主表从 59 列变为 60 列，仅新增 `split`，不出现 `.x`/`.y` 或 `.frozen` 列，行数仍为 6,614。

合并后应核对四组样本量、训练/测试量、`high_rating_90` 分布和 8 层计数与 `data/A_split_summary.csv` 一致。

## 5. D 接入说明

### 5.1 表单选项到模型输入

- `model_input_spec()` 返回 19 个规范输入字段（`field`、`label_zh`、`type`、`allowed_values`、`form_mapping`），并已冻结为 `data/A_model_inputs.csv`。
- `map_form_to_model_input()` 将前端表单值映射为规范模型输入，返回 1 行 19 列的数据框。参数名与前端字段对应关系：`genre_cluster`、`price_bin`、`any_multi`（→ `fg_any_multi`）、`lang_ge10`（→ `fg_lang_ge10`）、`zh_cn`（→ `fg_zh_cn`）、`release_year`、`release_month`（→ `T_release_month`）、`has_demo`（→ `T_has_demo`）、`platform_mac`、`platform_linux`、`indie`（→ `fg_indie`）、`early_access`（→ `fg_early_access`）、`multiplayer`（→ `fg_multiplayer`）、`coop`（→ `fg_coop`）、`online_coop`（→ `fg_online_coop`）、`online_pvp`（→ `fg_online_pvp`）、`audio_count`（→ `fg_audio_count`）、`final_usd`（→ `fg_final_usd`）、`lang_count`（→ `fg_lang_count`）。
- 选项值：类型用 `action_arcade | casual_puzzle | other | rpg_adventure | strategy_sim`；价格档用 `0_under_5 | 1_5_to_10 | 2_10_to_20 | 3_20_to_30 | 4_30_plus`；0/1 字段用 0 或 1。多人玩法主口径使用 `any_multi` / `fg_any_multi`，不要用 `T_supports_coop` 替代；语言主口径使用 `fg_lang_ge10`。

### 5.2 相似游戏查询

核心接口（均在 `code/A_utils.R`）：

```r
res <- query_similar_games(
  split_data,
  genre_cluster = "strategy_sim",
  fg_any_multi = 1,
  price_bin = "4_30_plus",
  lang_ge10 = NULL,
  zh_cn = NULL,
  year_range = NULL,
  has_demo = NULL,
  exclude_appid = NULL,
  min_n = 10,
  relax = TRUE
)

res2 <- query_similar_games_by_appid(252490, data = split_data)
```

- 返回 `steam_similar_games` 对象（13 个字段）：`status`、`ok`、`message`、`n`、`min_n`、`relaxed`、`relaxations`、`filters_requested`、`filters_used`、`games`、`distribution`、`language_comparison`、`zh_cn_comparison`；按 AppID 查询成功时额外带 `seed_appid`、`seed_name`。
- `games` 列：`rank`、`appid`、`name`、`release_year`、`genre_cluster`、`T_price_bin`、`fg_any_multi`、`fg_lang_ge10`、`fg_zh_cn`、`fg_lang_count`、`fg_final_usd`、`T_has_demo`、`fg_indie`、`reviews`、`log1p_reviews`、`positive_share`、`high_rating_90`，按 `reviews` 降序、`rank` 从 1 开始。
- `distribution` 包含 `overall`、`by_lang_ge10`、`by_zh_cn`、`by_group4`、`by_any_multi`；`language_comparison` 与 `zh_cn_comparison` 各给两组样本数、中位数/均值差与样本是否充足提示。
- `status`：`ok` 表示达到 `min_n`；`insufficient` 表示有命中但低于阈值；`no_match` 表示零命中；`invalid_input` 表示参数非法（如未知类型、非 0/1 的标记、非法年份范围）；`not_found` 表示按 AppID 查询未找到种子。所有非 `ok` 情况都在 `message` 给出中文原因和调整建议。
- 默认 `min_n = 10`。`relax = TRUE` 时，若精确条件不足，按以下顺序逐项放宽并记录到 `relaxations`：发行年份 → 试玩版 → 语言支持 → 简体中文 → 价格档先扩到相邻档、再取消 → 玩法 → 类型。`filters_requested` 保留用户原始条件，`filters_used` 是实际生效条件。
- 示例：`strategy_sim + fg_any_multi=1 + 4_30_plus` 返回 45 款（首条 Baldur's Gate 3）；`other + 多人 + 30 美元以上 + 语言>=10 + 简中 + 2015—2016 + 试玩版` 精确命中 1 款，`relax=FALSE` 返回 `insufficient`，`relax=TRUE` 放宽后返回 56 款并记录 6 条放宽说明；`query_similar_games_by_appid(252490)` 返回 Rust 的 469 款相似作品；未知 AppID 999999999 返回 `not_found`。

### 5.3 D5 页面数据包

`build_dashboard_payload()` 生成 `data/A_dashboard_payload.json`，顶层为 `meta`、`pages`、`field_dictionary`、`model_inputs`、`similar_examples`：

- `meta`：`freeze_version`、`split_seed`、`split_prop`、`min_reviews`、`similar_min_n`、`n_main`、`n_reference`、`n_train`、`n_test`。
- `pages.market`：`overview`、`by_year`、`by_genre`、`by_price_bin`、`by_group4`、`by_lang_ge10`、`by_any_multi`、`by_zh_cn`、`reference_overlap`、`reference_year`、`reference_structure`、`reference_high_attention`、`reference_top_not_main`。
- `pages.explore`：`quality_checks`、`missing_table`、`cross_source`、`reference_spy`、`reference_low_attention`、`reference_recent`、`reference_indie`、`reference_indie_low`、`reference_indie_recent`。
- `pages.preprocess`：`cleaning_log`、`excluded_rows`、`transform_compare`、`transform_quantiles`、`top_games`、`split_summary`。
- `similar_examples`：`exact_ok`、`insufficient`、`relaxed` 三组示例的精简结果，含筛选条件、样本数、前 10 作品与分布。

## 6. 关键口径与注意事项

- **两表不能直接纵向拼接**：参照表中 `in_main = 1` 的 6,610 款与主表 AppID 重合，直接拼接会重复计数；`in_main = 0` 的 67,723 款与主表无交集。两表评测来源也不同（主表 Census 的 `reviews` 与参照表 SteamSpy 的 `spy_total`，在 `in_main = 1` 中原始相关 0.9972、log1p 相关 0.9921），且缺失机制不同。正确做法是在参照表内部按 `in_main` 分组比较，需要与主表关联时按 `appid` 左连接并保留 `in_main` 标记。
- **参照表覆盖发现**：`in_main = 0` 中 83.5% 低于 96 条评测，但仍有 9,659 款达到 96 以上、459 款达到 10,000 以上（含 Black Myth: Wukong、Elden Ring 等），所以“未入选主表”不等于“低关注度”。`in_main = 0` 的 SteamSpy 缺失率 13.3%，`in_main = 1` 为 1.0%；近年（2022—2024）占比分别为 51.3% 与 6.0%。独立游戏占比两组接近（72.7% vs 72.1%），不能单独解释低关注度。
- **相似查询结果只表示历史关联**，不是因果或预期销量/好评率增幅；分布对比在任一组样本低于 `min_n` 时会标记“样本不足，仅供参考”。
- **价格字段**：`fg_final_usd` 是展示价，可能含折扣，不是首发价；`fg_list_usd` 仅 1,631 款有值，不用于全样本连续价格分析。主价格变量为 `T_price_bin`。
- **更新冻结**：若发现数据错误，由 A 更新 `A_FREEZE_VERSION`、重跑 `A_freeze.R` 并在 `A_freeze_manifest.md` 说明影响；B、C、D 按新版本重跑并同步页面，不覆盖旧基准。
