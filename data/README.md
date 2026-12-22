# 数据使用说明

[返回首页](../README.md) · [分工与验收](../docs/分工与验收.md)

这里存放分析输入，**A 最晚于 12 月 23 日确认并共享冻结版本**。CSV 为 UTF-8 BOM，空白表示缺失，一行对应一个 AppID。两表合计约 5.23 MB，课程数据上限为 10 MB。若增加清洗结果，优先保存可复现脚本和划分清单，避免多个整表副本。

| 文件 | 内容 | 用途 |
| --- | --- | --- |
| [Steam_enriched.csv](Steam_enriched.csv) | 6,614 款，47 列。2015—2024 年发行的付费游戏 | 主分析、建模和相似游戏筛选 |
| [Steam_reference.csv](Steam_reference.csv) | 74,333 款，13 列。同期外源展示价格大于 0 的作品 | 研究样本覆盖和低关注度作品 |

**不要直接纵向拼接。** 参照表中 `in_main = 1` 的 6,610 款已在主表出现。参照表的 `spy_positive`、`spy_negative` 来自 SteamSpy，9,099 行的双零记录可能代表没取到数据，已同时留空。比较两组时在参照表内按 `in_main` 分组，使用同一套计数。

## 成员 A 冻结产物（`v1.0-20261222`）

A 在两张源表之外只新增 AppID 划分清单、字段字典、聚合统计和 D5 页面数据包，不保存整表副本；`data/` 合计约 5.8 MB。完整说明见 [成员 A 交接说明](../docs/A_交接说明.md)，版本、校验和复现记录见 [A_freeze_manifest.md](A_freeze_manifest.md)。

| 文件 | 内容 |
| --- | --- |
| [A_split.csv](A_split.csv) | 6,614 行 AppID 划分清单：`appid`、`split`（train 5,289 / test 1,325）、`group4`、`fg_any_multi`、`fg_lang_ge10`、`release_year`、`genre_cluster`、`T_price_bin`、`reviews`、`positive_share`、`high_rating_90`。B、C 必须按 `appid` 左连接，不要自行重新抽样 |
| [A_split_summary.csv](A_split_summary.csv) | `group4 × high_rating_90` 8 个分层的训练/测试计数 |
| [A_field_dictionary.csv](A_field_dictionary.csv) | 67 个字段的字典（主表 47、参照表 13、派生 7），含类型、来源与说明 |
| [A_model_inputs.csv](A_model_inputs.csv) | 19 个规范模型输入字段及 D 表单映射说明 |
| [A_quality_checks.csv](A_quality_checks.csv)、[A_missing_summary.csv](A_missing_summary.csv)、[A_cross_source_summary.csv](A_cross_source_summary.csv)、[A_excluded_rows.csv](A_excluded_rows.csv) | 主表校验、非零缺失、跨来源差异和清洗剔除统计 |
| `A_market_*.csv` | 市场概览及按年份、类型、价格档、四组统计 |
| `A_transform_*.csv` | 原始与 `log1p(reviews)` 分布、分位数和异常值对比 |
| `A_reference_*.csv` | 参照表重合、年份、SteamSpy 关注度、低关注度、近年、独立游戏、结构与高关注未入选统计 |
| [A_dashboard_payload.json](A_dashboard_payload.json) | D5 市场概览、数据探索、预处理页面的数据包（含 `meta`、`pages`、字段字典、模型输入、相似查询示例） |
| [A_summary_tables.rds](A_summary_tables.rds) | 上述统计表的 R 列表 |

冻结口径要点：玩法主口径 `fg_any_multi`（1,785 款），语言主口径 `fg_lang_ge10`（1,608 款），四组为 `nonmulti_lang_lt10` 3,797、`nonmulti_lang_ge10` 1,032、`multi_lang_lt10` 1,209、`multi_lang_ge10` 576；回归目标 `log1p_reviews`，分类目标 `high_rating_90`（1,577 款，23.84%）。清洗剔除 0 行，异常值只打标不删除。

## 建模前统一口径

- **玩法**　建议用 `fg_any_multi` 表示有 Multi-player 或 Co-op 任一标签，分别用 `fg_multiplayer`、`fg_coop` 做对照。原 `T_supports_coop` 与独立 Co-op 标签仅差 4 款，与独立 Multi-player 标签差 767 款。
- **语言**　`fg_lang_count` 是商店列出的游戏语言及地区变体数，`fg_lang_ge10` 为至少 10 种，`fg_zh_cn` 为支持简体中文。语种数不能说明翻译质量。58 款列出超过 30 种，建议单独检查。
- **其他条件**　优先检查 `release_year`、`T_release_month`、`genre_cluster`、`T_price_bin`、`T_has_demo`、平台支持等字段。`fg_indie` 是类型标签，不能据此判断开发人数或预算。折前价格 `fg_list_usd` 仅 1,631 款有值，展示价 `fg_final_usd` 可能包含折扣，二者都不能直接当作首发价。
- **结果和泄漏**　回归目标为 `log1p(reviews)`，分类标签为 `high_rating_90`。请从预测变量中排除 `total_positive`、`total_negative`、`reviews`、`positive_share`、`high_rating_90` 及其派生结果。AppID 仅用于关联与划分。
- **覆盖与时间**　主表中 84.7% 的游戏发行于 2015—2019 年，最少有 96 条评测。商店属性可能在走红后更新，`fg_updated_utc` 不是主表评测日期。3 款发行日期不一致，见 `release_date_match = 0`。不要把历史关联解释为首周销量、真实曝光或新增收益。

## 来源、许可和加工

1. [SteamForecast (2026), Steam Launch Lever Panel — 2026](https://huggingface.co/datasets/steamforecast/steam-launch-lever-panel-2026)，[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)。沿用商店特征，去除估算营收字段。源面板只收录可推算正收入的作品。
2. [The Game Census (thegamecensus.com)](https://thegamecensus.com/data)，[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)。按 AppID 与前一来源一对一关联，保留两者发行日期相同、2015—2024 年发行、在 Census 中非免费的游戏。累计正负评测相加得到评测量，并计算好评率及二分类标签。
3. [Fronkon Games / Martin Bustos, Steam Games Dataset，固定版本](https://huggingface.co/datasets/FronkonGames/steam-games-dataset/tree/3465405ac8e9d9761f886a9163c16d84973791f9)，[MIT 许可文本](FronkonGames-LICENSE.txt)。从 156,468 个唯一 AppID 中按键补入商店字段，整理语言列表、编码玩法和类型、标记跨源差异。另按年份及正展示价筛选参照表。

公开使用请保留来源、作者、许可和上述加工说明。仓库不含上游整库、采集程序和单独查询的实时价格快照。
