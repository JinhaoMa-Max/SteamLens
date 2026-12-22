# SteamLens A 数据冻结清单

- 冻结版本：`v1.0-20261222`
- 冻结基准日期：2026-12-22
- 生成时间（UTC）：2026-12-22 03:46:50 UTC
- 随机种子：`20261222`
- 运行环境：R version 4.6.1 (2026-06-24 ucrt)
- 运行方式：在仓库根目录执行 `Rscript code/A_freeze.R`（或 `source("code/A_freeze.R")`）。
- 脚本依赖：R 基础包 + `readr`、`dplyr`、`ggplot2`、`jsonlite`；图表另需 `ragg`、`systemfonts`。

## 源数据与校验

- 主表 `data/Steam_enriched.csv`：6614 行；源文件 47 列，载入后 51 列（含 `log1p_reviews`、`group4`、`lang_group`、`multi_group` 4 个派生列）；唯一 AppID 6614 个，MD5 `1dc2c2c3753e4536919815650abbd268`。
- 参照表 `data/Steam_reference.csv`：74333 行；源文件 13 列，载入后 17 列（含 `spy_total`、`spy_missing`、`low_attention_lt96`、`recent_2022_2024` 4 个派生列）；唯一 AppID 74333 个，MD5 `cc61c2d4079b77cada0e89059cf5a180`。
- 主表校验结果：全部通过；必需建模字段无缺失，无重复 AppID。
- 清洗前 6614 行；重复 AppID 剔除 0 行；核心字段缺失/非法剔除 0 行；低于最低评测数 96 剔除 0 行；清洗后 6614 行。
- 异常值处理：仅打标不删除。原始评测量 IQR 上界 5,191.6，上方 990 款；log1p 后 IQR 上界 10.93，上方 184 款。

## 样本筛选规则

1. 范围：2015—2024 年发行的 Steam 付费游戏，主表 6,614 款。
2. 必需字段完整：`appid`、`reviews`、`total_positive`、`total_negative`、`positive_share`、`high_rating_90`、`fg_any_multi`、`fg_lang_ge10`、`release_year`、`genre_cluster`、`T_price_bin`。
3. 逻辑校验：`reviews = total_positive + total_negative`，`reviews > 0` 且 `reviews >= 96`，`positive_share` 位于 [0,1]，`high_rating_90` 与 `positive_share >= 0.9` 一致。
4. 唯一性：按 `appid` 去重，保留排序后的首条；当前数据无重复。
5. 缺失值：建模必需字段不剔除；`fg_list_usd`、`fg_discount_pct`、`price_bin_diff` 各缺失 4,983（仅 1,631 有值），不作为全样本连续价格分析的主变量；`fg_final_usd` 缺失 4；`fg_indie`、`fg_early_access`、`fg_genres` 各缺失 7；`fg_publishers` 缺失 31；`fg_tags5` 缺失 63。
6. 跨来源差异：按 AppID 关联；名称不一致 37 款、发行日期不一致 3 款、语言标记差异 12 款、多人标记差异 767 款、合作标记差异 4 款、价格档差异 162 款（仅 1,631 可算）。均保留并打标，不按差异剔除。
7. 不直接拼接两张表：参照表 74,333 行含 6,610 个主表 AppID；`in_main = 1` 与主表重合，`in_main = 0` 为未入选作品，参照表内部按 `in_main` 分组比较。SteamSpy 评测量与主表 Census 评测量来源不同，不能混用。

## 分组与目标变量

- 玩法主口径：`fg_any_multi = 1` 表示有 Multi-player 或 Co-op 任一标签（1,785 款，27.0%）；对照 `fg_multiplayer`（1,780 款）、`fg_coop`（1,023 款）、`T_supports_coop`（1,023 款，更接近合作玩法）。
- 语言主口径：`fg_lang_ge10 = 1` 表示商店语言数至少 10 种（1,608 款，24.3%）；对照 `T_languages_high` 差 12 款。
- 四组 `group4 = fg_any_multi × fg_lang_ge10`：
  - `nonmulti_lang_lt10`：3797 款
  - `nonmulti_lang_ge10`：1032 款
  - `multi_lang_lt10`：1209 款
  - `multi_lang_ge10`：576 款
- 回归目标：`log1p_reviews = log1p(reviews)`；分类目标：`high_rating_90`（好评率 >= 90%，1,577 款，23.84%）。
- 泄漏字段（不得入模）：`total_positive`、`total_negative`、`reviews`、`positive_share`、`high_rating_90`、`log1p_reviews`；`appid` 仅用于关联与划分。

## 训练/测试划分

- 方法：按 `group4 × high_rating_90` 共 8 层分层抽样；按 `appid` 升序，层内 `set.seed(20261222)` 后用 `sample()` 抽取 `floor(0.8 * n)` 为训练集，其余为测试集。
- 结果：训练集 5289 款（80%），测试集 1325 款（20%）。
- 划分清单：`data/A_split.csv`，含 `appid`、`split`、`group4`、`fg_any_multi`、`fg_lang_ge10`、`release_year`、`genre_cluster`、`T_price_bin`、`reviews`、`positive_share`、`high_rating_90`。
- 分层计数见 `data/A_split_summary.csv`；B、C 必须按 `appid` 合并 `split`，不要自行重新抽样。

### 分层计数（训练/测试）

| group4 | high_rating_90 | train | test | 合计 |
| --- | --- | --- | --- | --- |
| nonmulti_lang_lt10 | 0 | 2309 | 578 | 2887 |
| nonmulti_lang_lt10 | 1 | 728 | 182 | 910 |
| nonmulti_lang_ge10 | 0 | 577 | 145 | 722 |
| nonmulti_lang_ge10 | 1 | 248 | 62 | 310 |
| multi_lang_lt10 | 0 | 791 | 198 | 989 |
| multi_lang_lt10 | 1 | 176 | 44 | 220 |
| multi_lang_ge10 | 0 | 351 | 88 | 439 |
| multi_lang_ge10 | 1 | 109 | 28 | 137 |

## 参照表覆盖要点

- 两表 AppID 交集 6610；主表有而参照表无 4 款。
- 参照表 `in_main = 1`：6610 款；`in_main = 0`：67723 款；两者无交叠。
- SteamSpy 缺失：`in_main = 1` 缺 63 款（1%），`in_main = 0` 缺 9036 款（13.3%）。
- 低关注度（`spy_total < 96`，非缺失内）：`in_main = 0` 占 83.5%，`in_main = 1` 占 0.4%。
- 近年（2022—2024）：`in_main = 0` 占 51.3%，`in_main = 1` 占 6%。
- `in_main = 0` 仍包含高关注度作品（如 2358720 Black Myth: Wukong、1245620 Elden Ring），未入选主表不等于低关注度。

## 冻结产物

| 文件 | 内容 |
| --- | --- |
| `data/A_split.csv` | 6,614 款 AppID 训练/测试划分清单（B、C 直接按 appid 合并） |
| `data/A_split_summary.csv` | 8 个分层 × 训练/测试计数 |
| `data/A_field_dictionary.csv` | 主表 47 字段 + 参照表 13 字段 + 7 个派生字段，共 67 行 |
| `data/A_model_inputs.csv` | 表单选项到模型输入字段的 19 项映射（D 用） |
| `data/A_quality_checks.csv` | 主表校验项目与取值 |
| `data/A_missing_summary.csv` | 主表非零缺失字段统计 |
| `data/A_cross_source_summary.csv` | 跨来源差异汇总 |
| `data/A_excluded_rows.csv` | 样本剔除规则与数量 |
| `data/A_market_overview.csv` 等 `A_market_by_*.csv` | 市场概览与分组统计 |
| `data/A_transform_compare.csv`、`A_transform_quantiles.csv` | 原始与 log1p 变换前后对比 |
| `data/A_reference_*.csv` | 参照表覆盖、SteamSpy 分布、低关注度、近年、独立游戏与高关注度统计 |
| `data/A_summary_tables.rds` | 上述全部汇总表的 R 列表，便于 R 端直接读取 |
| `data/A_dashboard_payload.json` | D5 页面接入用的 JSON 数据包（市场概览/数据探索/预处理/相似查询示例） |
| `code/A_utils.R` | 全部可复用 R 函数（读取、清洗、划分、统计、相似查询、表单映射、字段字典、页面数据包） |
| `code/A_data.Rmd` | 分析报告与图表 |
| `figures/A/*.png` | 报告图表 |
| `docs/A_交接说明.md` | 运行方法、接口说明与交接清单 |

## 依赖与版本

- R：R version 4.6.1 (2026-06-24 ucrt)
- 包：readr 2.2.0；dplyr 1.2.1；ggplot2 4.0.3；knitr 1.52；rmarkdown 2.32；ragg 1.5.2；systemfonts 1.3.2；jsonlite 2.0.0

## 产物校验值（MD5）

| 文件 | MD5 | 字节 |
| --- | --- | --- |
| `data/A_cross_source_summary.csv` | `d2dd3655720e3bdb52fb51e1fbf5ac30` | 990 |
| `data/A_dashboard_payload.json` | `a4ab8ffd3d3fa4fc17168f00ccdf359e` | 97137 |
| `data/A_excluded_rows.csv` | `aebc2638c1e0dfb0b4ed4369a14f8a57` | 331 |
| `data/A_field_dictionary.csv` | `64c35de1f37a9523d98d5cc135193772` | 11635 |
| `data/A_freeze_manifest.md` | `49dcef32ffa6ba2df40608a220f59f82` | 9388 |
| `data/A_market_by_genre.csv` | `c6e73b659fbfe063a2768d3de6ea04a4` | 520 |
| `data/A_market_by_group4.csv` | `cbb2d7d895bc47d065566ec72f26b9a7` | 459 |
| `data/A_market_by_price_bin.csv` | `dbec47e62a5a64a995d43c91ac74bf19` | 506 |
| `data/A_market_by_year.csv` | `f59bfaa4958b29d1b990b3e19eae034d` | 764 |
| `data/A_market_overview.csv` | `6914609cd2c356620442bb864c3a4e30` | 423 |
| `data/A_missing_summary.csv` | `6689c9ed181773d4f31ac69945b78cb1` | 303 |
| `data/A_model_inputs.csv` | `c1fd0ae916b45eb76199ddf14a67501b` | 2081 |
| `data/A_quality_checks.csv` | `8228bad51628c5713efcdeffd01f7567` | 556 |
| `data/A_reference_high_attention.csv` | `5cd98ecccbbc383b4070c8c1969a997e` | 112 |
| `data/A_reference_indie.csv` | `ecac752462a2f8ac3dd05d0226d1c5d6` | 86 |
| `data/A_reference_indie_low.csv` | `b52fb5315a4031e7031a7584d1f27792` | 165 |
| `data/A_reference_indie_recent.csv` | `4e2774d2d3894338adee4d844ab8a7ff` | 163 |
| `data/A_reference_low_attention.csv` | `eaa548d7c011293352219d2368b4632f` | 153 |
| `data/A_reference_overlap.csv` | `57416adabffbed5312b894b1fc1cc817` | 371 |
| `data/A_reference_recent.csv` | `5a429022a6c313d56cd47db784cd9a6d` | 84 |
| `data/A_reference_spy_by.csv` | `bfb1ea6eb3966755f3855db31c93dd3b` | 207 |
| `data/A_reference_structure.csv` | `ccd11eb99cda2ff0db91a16cb86aa9e6` | 216 |
| `data/A_reference_top_not_main.csv` | `5886721b6fad55ba14d3e6e701b35a8a` | 947 |
| `data/A_reference_year.csv` | `f808e057a9e80eaac850d808aa16fdfe` | 501 |
| `data/A_split.csv` | `e2ddf787f70ed902a0b66cd8f66eb816` | 583851 |
| `data/A_split_summary.csv` | `984c2f37f104ac68098c432b528d452c` | 598 |
| `data/A_summary_tables.rds` | `67021baaa6ef28a5e20e49ed05244dca` | 14294 |
| `data/A_transform_compare.csv` | `07790bd922d8f01f2668ab85d92642b9` | 398 |
| `data/A_transform_quantiles.csv` | `5c6c92b6d3586f983ebb02f014f9e446` | 229 |

> 冻结后如需改动样本、变量口径或划分，必须提升版本号（如 `v1.1-YYYYMMDD`）并通知 B、C、D 重跑受影响结果。
