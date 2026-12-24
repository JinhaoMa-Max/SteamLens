# 初始模型 M2 历史说明

仅供复现第一次分析。D 的系统请使用[课内优化版](C_交接说明.md)。

**先试一遍。** 在仓库中直接打开 [口碑对比页](../code/C_M2_panel.html)，不需要安装 R 或联网。初始方案应显示 **18.04% 和 21.01%**。点“把方案一复制到方案二”，差值应归零，再点“恢复示例”。页面另有口碑分析和模型评价两个标签，可查看完整的 13 张图。

模型 `C-M2-v1` 使用 A 冻结的 `v1.0-20261222` 数据，训练 5,289 款，留出 1,325 款。预测的是**好评率达到 90% 的估计概率**。页面优先展示概率和匹配数。分类阈值 0.21 只决定是否进入复查名单。

## 选择接入方式

| 已有环境 | 需要的文件 | 怎么用 |
|---|---|---|
| R 或 Shiny 后端 | [C_predict.R](../code/C_predict.R)、[C_model.rds](../models/C_model.rds) | 启动时读一次模型，每次传一个数据框，可一次传两行 |
| 已有网页表单 | [C_payload.js](../models/C_payload.js)、[C_predict.js](../code/C_predict.js) | 按左栏文件顺序加载，调用 `SteamLensC.predict(row)`，无第三方依赖 |
| 需要完整口碑页面 | 上面两份 JS、[C_M2_panel.html](../code/C_M2_panel.html)、[figures/C](../figures/C/) | 保持仓库目录层次，可作为独立网页或 iframe 嵌入。若主表单要联动结果，优先直接调用函数 |

以上方案都不需要重新训练。R 和网页模型来自同一次 [C_classification.Rmd](../code/C_classification.Rmd) 渲染。更新时请将配套文件一起替换。

## R 最小示例

以下代码从 SteamLens 仓库根目录运行，仅需基础 R。`C_model.rds` 是包含系数、类别映射、阈值和训练样本匹配计数的列表，用专用函数读取。不要对列表直接调用 `predict.glm()`。

```r
source("code/C_predict.R", encoding = "UTF-8")
model_c <- load_c_model("models/C_model.rds")
plans <- data.frame(
  release_year = 2018L, genre_cluster = "action_arcade",
  T_price_bin = "2_10_to_20", fg_lang_ge10 = c(0L, 1L),
  fg_any_multi = 1L, T_has_demo = 0L, platform_mac = 0L, platform_linux = 0L
)
result <- predict_reputation(plans, model_c)
print(result)
stopifnot(max(abs(result$probability - c(0.180422361482, 0.210057757311))) < 1e-9,
          all(result$prediction == c(0L, 1L)),
          all(result$matched_n == c(32L, 8L)), all(result$sparse == c(FALSE, TRUE)))
```

如果已经用 A 的表单映射，直接传返回的 19 列数据框，函数只取必需的八列。以下接续上段。A 的映射接受 `price_bin`、`any_multi` 等参数，输出时会转成下表中的正式列名。请显式提供参照年份，检查原始输入后再转换，避免年份被取整或缺项被自动当成否。

```r
source("code/A_utils.R", encoding = "UTF-8")
form_a <- map_form_to_model_input(
  genre_cluster = "action_arcade", price_bin = "2_10_to_20",
  any_multi = 1, lang_ge10 = 0, release_year = 2018,
  has_demo = 0, platform_mac = 0, platform_linux = 0
)
one <- predict_reputation(form_a, model_c)
stopifnot(abs(one$probability - result$probability[1]) < 1e-12)
```

在 Shiny 中把 `model_c` 放在应用启动阶段。表单变动后调用 `predict_reputation()`，用 `tryCatch()` 将错误转成输入提示。先清空上一次结果，出错时停止本次建议生成。

## JavaScript 最小示例

下列路径相对于仓库根目录的网页。若页面在 `code/`，用 `../models/C_payload.js` 和 `C_predict.js`。网页需要这两个经典脚本依序执行，不要加 `async`。

```html
<script src="models/C_payload.js"></script>
<script src="code/C_predict.js"></script>
<script>
  const dataC = globalThis.SteamLensCData;
  const rows = dataC.examples;
  const predictions = rows.map(row => SteamLensC.predict(row));
  console.table(predictions);
  predictions.forEach((r, i) => {
    const ref = dataC.expected[i];
    if (Math.abs(r.probability - ref.probability) > 1e-9 ||
        r.prediction !== ref.prediction || r.matched_n !== ref.matched_n ||
        r.sparse !== ref.sparse) throw new Error("C 模型验算失败");
  });
</script>
```

接真实表单时，把 `rows` 替换为两行满足下表约定的对象。`SteamLensCData.evaluation` 提供测试集指标，`SteamLensCData.overview` 提供全样本口碑概览。计算两套方案的百分点差用 `100 * (p2 - p1)`，最后再格式化。不要用屏幕上已舍入的百分数相减。

## 输入字段与校验

每个方案都要传全八项。建议开关传整数 0 或 1，年份传整数。也支持对应字符串。仅改变语言组时，若主系统还维护 `fg_lang_count`，要同步改变，避免 A 和 C 使用的条件互相冲突。

| 字段 | 可用值 |
|---|---|
| `release_year` | 2015 到 2024 的历史参照年份，不能把当前年份静默替换为 2024 |
| `genre_cluster` | `action_arcade`、`casual_puzzle`、`other`、`rpg_adventure`、`strategy_sim` |
| `T_price_bin` | `0_under_5`、`1_5_to_10`、`2_10_to_20`、`3_20_to_30`、`4_30_plus` |
| `fg_lang_ge10` | 1 表示至少 10 种语言，0 表示少于 10 种 |
| `fg_any_multi` | 多人或合作玩法任一存在为 1，否则为 0 |
| `T_has_demo` | 有试玩版为 1，否则为 0 |
| `platform_mac`、`platform_linux` | 分别表示是否支持 Mac、Linux，支持为 1 |

R 返回与输入同序的数据框，JS 每次返回一个对象。缺列、空值、未知类型或超范围等都会报错。R 整批拒绝非法输入，JS 单行抛错。不要用 0、旧结果或模拟概率兜底。

## B、C、D 可共用的验算方案

两组均为 **2018 年、动作街机、10 至 20 美元、多人或合作、无试玩版、不支持 Mac 和 Linux**。唯一变化是语言组。示例是给联调使用的历史参照设定，尚未与 B 的实际接口核对。

| 语言组 | probability | threshold | prediction | matched_n | sparse |
|---|---:|---:|---:|---:|---|
| 少于 10 种 | 0.180422361482 | 0.21 | 0 | 32 | FALSE |
| 至少 10 种 | 0.210057757311 | 0.21 | 1 | 8 | TRUE |

- `probability` 在 0 到 1 之间。转成百分比显示，示例两组相差 **2.96 个百分点**。输出单位和概率含义要一起传给 AI。
- `prediction` 等于未舍入的 `probability >= threshold` 的 0/1 结果。第二组刚好略高于阈值，不能用“成为爆款”“肯定高口碑”等表述。
- `matched_n` 仅指训练集中八列完全匹配的行数，无放宽条件。与 A 的相似查询计数可能不同。`sparse` 在不足 10 款时为真，0 款也会返回模型估计。请标注“样本不足，仅供参考”，不要说这一组有足够同类案例支撑。
- 历史游戏可能在走红后才补充语言，模型不识别因果。示例可写成“两个方案达到 90% 好评率的估计概率分别为 18.04% 和 21.01%。第二组只有 8 款完全匹配的训练游戏，建议结合目标地区的试玩反馈核实需求。”

## 页面验收和更新

1. 用上表复算，未格式化的概率容差取 `1e-9`。测试非法年份 2026、遗漏玩法、语言组传 2，均应提示修正。将方案复制后，页面差值应为 0。
2. 对照测试集结果。AUC 为 0.6331，阈值 0.21 下精确率 30.10%、召回率 68.67%、F1 为 0.4185，TP / FP / FN / TN 为 217 / 504 / 99 / 505。区分能力有限，概率只供发行调研参考。
3. 需要重新生成时，在根目录执行 `rmarkdown::render("code/C_classification.Rmd", output_dir = "local")`，先以 `dir.create("local", showWarnings = FALSE)` 创建本地预览目录。Rmd 包含依赖清单和一致性检查。不要改动 A 的划分或单独改 JS 系数。若调整字段、阈值、模型结构或冻结版本，同步更新版本标识、页面和本说明，并重新验算。
