# 成员 B 交接说明（统计推断与关注度回归）

[返回首页](../README.md) · [分工与验收](分工与验收.md) · [A 交接说明](A_交接说明.md) · [分析报告](../code/B_regression.Rmd)

- **模型版本**：`B-v1.0-20261223`
- **依赖冻结数据版本**：`v1.0-20261222`（A 冻结，`data/A_split.csv`，训练集 5,289 / 测试集 1,325）
- **第一代基准模型**：`M3_full`（`log1p(reviews) ~ year_f + price_f + genre_f + fg_lang_ge10 * fg_any_multi + T_has_demo + platform_mac + platform_linux + fg_zh_cn + month_f`）
- **标准误方法**：HC3 异方差稳健标准误（因 Breusch-Pagan 检验显著拒绝方差齐性）
- **交付状态**：模型 `.rds`（仅 10.4 KB）、独立预测脚本、8 张图表、汇总表、D5 JSON 数据包与 Rmd 报告已全部就绪。

## 集成系统当前使用的 Gen2e

「应用」调用 [B_gen2e.R](../code/B_gen2e.R) 和 [B_gen2e.rds](../models/B_gen2e.rds)。下面的 M3 接口保留用于复现第一代结果。Gen2e 推断只需要基础 R，使用训练集词表、固定效应与发行商随机截距。空白或新发行商按总体估计，空白团队名称不视为自行发行。表单用细分类型数量近似原数据中的类型数，按 Indie 标记独立游戏。两类区间均使用对数尺度上的正态近似，固定方差分量后估算，再换算成评测条数。

如需重新导出，在根目录运行 `Rscript code/B_export_gen2e.R`，需安装 readr、dplyr、lme4 及其依赖。导出时会核对 1,325 条留出预测、原三阶段指标和误差案例。日常演示无需重新训练。

## 1. 交付文件清单

| 文件 | 内容 | 主要使用方 |
| --- | --- | --- |
| `code/B_attention_model.rds` | 精简后的主模型 M3 + HC3 协方差矩阵 + 因子水平 + smearing 系数（约 10 KB） | D |
| `code/B_predict.R` | 轻量独立预测与方案对比接口（**仅依赖基础 R**，支持 CLI `--json`） | D |
| `code/B_utils.R` | 数据读取、四组统计、Two-way ANOVA、M0–M4 建模、诊断与稳健性函数 | B、复现者 |
| `code/B_train.R` | 一键复现脚本：重新训练、导出图表、`data/B_*` 与 `.rds` | 全组、复现者 |
| `code/B_regression.Rmd` | 完整分析报告（含代码、表格、图表和中文解读） | 全组、验收 |
| `figures/B/fig1_*.png` … `fig8_*.png` | 8 张中文图表，可直接用于 PPT/报告/系统页面 | 全组 |
| `data/B_dashboard_payload.json` | D5「统计推断与回归」页面完整数据包 | D |
| `data/B_examples.json` | 共用示例游戏与方案对比参考输出（供 D 与 C 联调核对） | C、D |
| `data/B_*.csv` | 四组统计、ANOVA、模型对比、系数、简单斜率、诊断、稳健性等轻量汇总表 | 全组 |

## 2. 给 D 的调用方式（两种模式）

### 方式 A：R / R Shiny 内直接调用（推荐，毫秒级）

```r
source("code/B_predict.R", encoding = "UTF-8")
b_model <- load_b_model("code/B_attention_model.rds")

# 单条预测（兼容 A 表单字段别名，如 price_bin / any_multi / lang_ge10 / zh_cn / has_demo / release_month）
res <- predict_attention(list(
  genre_cluster = "strategy_sim",
  T_price_bin = "4_30_plus",
  fg_any_multi = 1,
  fg_lang_ge10 = 1,
  fg_zh_cn = 1,
  release_year = 2020,
  T_release_month = 8,
  T_has_demo = 1,
  platform_mac = 1,
  platform_linux = 1
), model = b_model)

res$predictions$log1p_reviews_hat   # 对数尺度估计（模型原生输出）
res$predictions$reviews_median_hat  # expm1() 还原后的典型评测量（条）

# 两套方案对比（例如固定类型/玩法/价格，只切换语言支持）
cmp <- compare_attention_scenarios(scenario_a, scenario_b, model = b_model)
cmp$comparison_b_minus_a
cmp$interpretation_note
```

### 方式 B：非 R 后端（Python / Node.js / Go）通过命令行 JSON 调用

```bash
# 单条预测
Rscript code/B_predict.R --json '{"genre_cluster":"strategy_sim","T_price_bin":"4_30_plus","fg_any_multi":1,"fg_lang_ge10":1,"fg_zh_cn":1,"release_year":2020,"T_release_month":8,"T_has_demo":1,"platform_mac":1,"platform_linux":1}'

# 方案对比
Rscript code/B_predict.R --json '{"scenario_a":{"genre_cluster":"casual_puzzle","T_price_bin":"2_10_to_20","fg_any_multi":1,"fg_lang_ge10":0,"fg_zh_cn":1,"release_year":2024,"T_release_month":6,"T_has_demo":1,"platform_mac":0,"platform_linux":0},"scenario_b":{"genre_cluster":"casual_puzzle","T_price_bin":"2_10_to_20","fg_any_multi":1,"fg_lang_ge10":1,"fg_zh_cn":1,"release_year":2024,"T_release_month":6,"T_has_demo":1,"platform_mac":0,"platform_linux":0}}'
```

## 3. 输出字段与单位说明（非常重要，请勿传错给 AI）

| 字段 | 单位与准确含义 | 页面 / AI 怎么展示 |
| --- | --- | --- |
| `log1p_reviews_hat` | `log1p(reviews)`（模型原生对数尺度） | 统计细节/依据页展示，注明“对数尺度” |
| `log1p_ci_low` / `log1p_ci_high` | 均值估计的 HC3 95% 置信区间（对数尺度） | 注明“均值估计置信区间” |
| `log1p_pi_low` / `log1p_pi_high` | 单款游戏预测区间（对数尺度，更宽） | 说明单个作品波动较大 |
| **`reviews_median_hat`** | **`expm1(log1p_reviews_hat)`（条）** | **主展示值**：“估计典型评测量约 X 条（同类条件中位数近似）” |
| `reviews_ci_low` / `reviews_ci_high` | 上述典型值的 HC3 95% 置信区间（条） | 与主值配套展示 |
| `reviews_pi_low` / `reviews_pi_high` | 单款游戏 95% 预测区间（条） | 用于提醒不确定性范围宽 |
| `reviews_smearing_mean_hat` | Duan smearing 修正后的均值近似（条） | **仅作统计附录参考**，因受头部爆款拉高显著大于中位数 |

> **禁止误导措辞**：不要把 `log1p_reviews_hat` 当成评测条数展示；不要把预测值说成“预计销量”或“增加语言一定能多获得多少玩家”。

## 4. 可选默认值与异常处理

- 必填 4 项：`genre_cluster`、`T_price_bin`、`fg_any_multi`、`fg_lang_ge10`。
- 其余 6 项若未传入，自动填入参考默认值并写入 `warnings` 数组提示：`release_year = 2019`、`T_release_month = 6`、`T_has_demo = 0`、`platform_mac = 0`、`platform_linux = 0`、`fg_zh_cn = 0`。
- 若 `release_year` 超出 2015–2024，自动截断到最近边界年份并在 `warnings` 中提示。
- 枚举值非法或 0/1 字段越界会直接报错退出，请 D 端在表单校验阶段限定合法值（见 `data/A_model_inputs.csv`）。

## 5. 与 C / D 联调用的候选共用示例

完整 JSON 见 `data/B_examples.json`（C 尚未交付，以下为候选示例，待与 C 确认同一批 AppID；D 端调用与页面联调待接入后核对）：

- **Factorio**（`appid = 427520`，策略/模拟 + 多人/合作 + `$30+` + `≥10`语 + 简中 + 2020年8月 + 有Demo + Mac/Linux，实际评测量 238,686，好评率 97.53%）
- **Crown Trick**（`appid = 1000010`，策略/模拟 + 非多人 + `$10–20` + `<10`语(9语) + 简中 + 2020年10月 + 无Demo，实际评测量 5,399，好评率 85.18%）
- **合作解谜新团队对比场景**（`casual_puzzle`、`2_10_to_20`、`fg_any_multi = 1`、简中、2024年6月、有Demo，仅切换 `fg_lang_ge10` 0→1）：`reviews_median_hat` 从 **719 条** 变为 **2,509 条**（`diff_log1p = +1.248`，HC3 95% CI `[1.036, 1.460]`，历史关联不代表因果增幅）。

## 6. 核心结论与稳健性边界（供 AI 顾问引用）

1. **主模型 M3（训练集 n=5,289，测试集 n=1,325）**：
   - 测试集 $R^2 = 0.279$，`RMSE(log1p) = 1.438`，`MAE(log1p) = 1.124`，原始尺度中位绝对误差 `577.4` 条。
   - 非多人游戏中，`≥10` 语相对 `<10` 语的 `log1p(reviews)` 差为 `+0.746`（HC3 95% CI `[0.609, 0.884]`，`p < 0.001`）。
   - 多人/合作游戏中，该差距为 `+1.248`（HC3 95% CI `[1.036, 1.460]`，`p < 0.001`）。
   - 交互项（两者之差）为 `+0.502`（HC3 95% CI `[0.267, 0.737]`，`p < 0.001`）。
2. **关键稳健性提醒**：从训练集单独剔除评测量前 1% 极端热门游戏（53 款）后交互项缩水至 `+0.301`（`p = 0.007`）；从训练集单独剔除 `log1p(reviews)` IQR 异常值（148 款极高热度游戏）后交互项降至 `+0.180`（95% CI `[-0.028, 0.388]`，`p = 0.089`）。说明**大幅交互差距很大程度由少数头部多人多语言爆款驱动**，请 AI 建议同时提醒开发者从小规模目标语言（如简中、日语等）试水验证需求。

## 7. 三阶段优化比较（Gen 1 → Gen 2 → Gen 3，响应组长复核建议）

**保留第一代模型接口用于复现**（`code/B_attention_model.rds` 与 `code/B_predict.R` 仍为第一代无缺失 `M3`），另行新增了完整的三阶段迭代实验与弱预测原因分析，供报告、答辩及 D 端「优化前后对比」展示使用：

- **分析报告**：`code/B_stages.Rmd`（运行 `Rscript code/B_stages.R` 一键复现）
- **汇总数据包**：`data/B_stages_payload.json` 及 `data/B_stages_*.csv`
- **新增图表**：`figures/B/stage1_model_evolution.png` … `stage5_interaction_across_gens.png`

核心结果（同一测试集 `n = 1,325`，词表/填补/随机截距均仅在训练集 `n = 5,289` 拟合）：

| 阶段 | 代表模型 | 测试集 R² | RMSE (log1p) | 说明 |
| --- | --- | :---: | :---: | --- |
| 第一代（保留基准） | `Gen1: M3` | **0.279** | 1.438 | 10 项无缺失商店字段，适合新开发者表单 |
| 第二代（课内优化） | `Gen2b: +语种/细分类型` | **0.354** | 1.361 | 具体语种信息明显优于只看 `≥10` 语 |
| 第二代（课内最佳） | `Gen2e: +102标签 + 发行商随机截距 LMM` | **0.503** | 1.194 | 对齐 C 课内混合模型；发行商 `ICC = 0.320` |
| 第三代（课外对照） | `Gen3a: GAM` / `Gen3d: GAM+发行商` | **0.439 / 0.490** | 1.268 / 1.209 | 非线性改善有限，未能超过课内 `Gen2e` |

**重要使用边界**：
1. 在测试集 **811 款已见发行商**上 `Gen2e` 的组内 R² 达 **0.584**，但在 **514 款未见发行商（新/独立团队）**上仅 **0.353**。
2. 随着细粒度标签与发行商随机截距加入，核心交互项从 `+0.502` 收敛至 `+0.089`（`p = 0.294`），与“剔除头部爆款后交互项减弱”一致；因 `fg_tags5` 属动态快照标签，建议将 Gen 1 与 Gen 2 并列展示。
3. 最大误差案例（如严重低估 *Hollow Knight* / *The Forest* / *Hades*，严重高估育碧发行的 *Champions of Anteria™*）直接说明游戏品质与口碑传播仍是边缘特征无法替代的决定因素。
