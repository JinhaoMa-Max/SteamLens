# C → D ｜ 课内优化版口碑模型

**解压整个文件夹后，双击 [code/C_panel.html](../code/C_panel.html)。** 无需联网、安装 R 或重新训练。示例应显示 **24.81% 和 26.82%**。点击“把方案一复制到方案二”，差值应变成 0.00 个百分点。点击“恢复示例”即可重置。

系统只接入 `C-course-broad-v1`。它使用课内扩展标签线性混合模型（`broad`），按发行商设随机截距。页面、R 和 JavaScript 共用同一组参数与换算规则。需要展示给用户的是 **好评率达到 90% 的估计概率**。

## 任选一种接入方式

| D 现有系统 | 使用方法 |
| --- | --- |
| 直接演示或嵌入页面 | 保留交接包的目录结构，打开或用 iframe 嵌入 [C_panel.html](../code/C_panel.html)。页面自带两套可改的方案、口碑分析和模型评价。 |
| 已有网页或前端表单 | 按顺序载入 [参数](../models/C_course_data.js) 和 [预测函数](../code/C_course.js)，每套方案调用一次 `SteamLensCourse.predict(row)`。 |
| R 或 Shiny | 用 [C_course.R](../code/C_course.R) 读取 [C_course.rds](../models/C_course.rds)。启动时只读一次，`predict_course(plans, m)` 可以一次计算多套方案。 |

### 网页调用

下列路径相对于交接包根目录。若网页放在 `code/`，参照对比页使用 `../models/C_course_data.js` 和 `C_course.js`。两个脚本按顺序载入。

```html
<script src="models/C_course_data.js"></script>
<script src="code/C_course.js"></script>
<script>
  const plans = SteamLensCourseData.examples;
  const results = plans.map(row => SteamLensCourse.predict(row));
  console.table(results);
  const difference = 100 * (results[1].probability - results[0].probability);
  console.log(difference.toFixed(2) + " 个百分点");
</script>
```

### R 或 Shiny 调用

从包含 `code/` 和 `models/` 的目录运行。仅需基础 R。

```r
source("code/C_course.R", encoding = "UTF-8")
m <- load_course_model("models/C_course.rds")
plans <- m$examples
result <- predict_course(plans, m)
print(result)
stopifnot(max(abs(result$probability - c(0.248112117607, 0.268191685171))) < 1e-8)
```

正式表单请用真实输入替换示例。每次计算前清空上次结果。字段缺失、语言数量冲突、月份或年份越界等会报错。网页用 `try/catch`，Shiny 用 `tryCatch()` 显示提示并暂停生成本次建议。不要以示例概率替代缺失结果。

## 和 A 的表单对接

A 的 19 列表单需要再提供 **4 项**，另有 2 个可选名称。直接用完整主表时这些字段已有。调用 A 的映射时要显式传入发行月份、合作开关、配音数等实际选项。只知道“至少 10 种语言”无法还原具体语种。

| 新增字段 | 填法 |
| --- | --- |
| `fg_languages` | 1 至 103 个不重复语种，用竖线分隔，例如 `English\|German\|French`。自动计算数量和语言组。 |
| `fg_genres` | 英文逗号分隔的细分类型，例如 `Action,Indie`。确实未知可传空字符串，保留缺失标记。 |
| `fg_tags5` | 至多 5 项商店标签，用竖线分隔。无标签传空字符串。 |
| `fg_zh_cn_audio` | 是否提供简体中文配音，0 或 1。选 1 时须包含 `Simplified Chinese` 且配音数至少为 1。 |
| `fg_publishers`、`fg_developers` | 可选。完整名称与商店记录一致，区分大小写和顺序。未见或空白发行商的随机截距为 0。两个非空名称完全相同才算自行发行。 |

以下示例接在 R 示例后，演示如何将 A 的表单补充为第一套方案。完整项目中的 `map_form_to_model_input()` 可替代下方的 `form_a`。

```r
form_a <- data.frame(
  release_year=2018, T_release_month=6, genre_cluster="action_arcade",
  T_price_bin="2_10_to_20", fg_final_usd=14.99, fg_lang_ge10=0,
  fg_any_multi=1, fg_coop=0, fg_online_coop=0, fg_online_pvp=1,
  T_has_demo=0, platform_mac=0, platform_linux=0, fg_early_access=0,
  fg_audio_count=1
)
plan <- transform(form_a, fg_languages="English|German|French",
  fg_genres="Action,Indie", fg_tags5="Action|Multiplayer|Arcade|2D|Shooter",
  fg_zh_cn_audio=0)
predict_course(plan, m)
```

- 参照年份为 2015 至 2024，月份为 1 至 12。类型组和价格档沿用 A 的取值，可从 `m$clusters`、`names(m$bin)` 或网页下拉框查看。类型组用于统计匹配数。预测使用细分类型。
- 玩法、平台、试玩版、抢先体验等开关传 0 或 1。`fg_early_access` 未知时显式传 NA 或空字符串，沿用训练时的无记录处理。非多人游戏不能勾选合作、在线合作或在线对战。
- 配音语言数在 0 和总语言数之间。展示价以美元为单位，支持 0.49 至 89.99。展示价缺失时使用相应价格档的训练集中位数，并返回 `price_imputed=true`。价格档和可能含折扣的展示价是两个字段。
- 语种、细分类型、标签按英文名称匹配。词表外的条目没有单独权重，语种仍计入总数。可以在 `SteamLensCourseData` 中查看 `language`、`genre`、`tag` 的键。若另传 `fg_lang_ge10`、`fg_lang_count`、`fg_zh_cn`，须与语言列表同步。
- 不使用评测数、好差评数、实际好评率或达标标签作预测输入。

## 验算和展示

示例固定 2018 年 6 月、动作街机、多人在线对战、展示价 14.99 美元、无试玩版、无 Mac 或 Linux 支持、无发行商记录。第二套方案在原有英、德、法之外增加西班牙语（西班牙）、俄语、简体中文、日语、意大利语、葡萄牙语（巴西）和韩语。其他条件相同。

| 方案 | 预测好评率 `score` | 达标概率 `probability` | 复查 `prediction` | 八项匹配数 |
| --- | ---: | ---: | ---: | ---: |
| 3 种语言 | 81.236784% | 0.248112117607 | 0 | 32 |
| 10 种语言 | 81.998707% | 0.268191685171 | 1 | 8 |

**推荐给页面和 AI 的表述**　这两套方案达到 90% 好评率的估计概率分别约为 24.81% 和 26.82%，相差 2.01 个百分点。第二套方案只有 8 款游戏在八项基础条件上匹配，且没有发行商历史记录。单凭这个差异无法判断本地化会提高好评率，建议结合目标地区的试玩反馈判断。

- `score` 是混合模型在百分制上的原始预测。达到 `score_cut=81.4` 分进入复查名单。线性模型可能越出 0 至 100，此时 `out_of_range=true`，不要把越界分数显示为有效好评率。
- `probability` 为 0 至 1 的达标概率。按 5,289 款训练游戏各自的五折折外分数，用一元 Logistic 回归换算。R 的公式为 `plogis(m$calibration[1] + m$calibration[2] * score)`。换算单调递增，81.4 分对应 `threshold` 约 0.25232746。按未舍入分数判断，入选只表示值得复查。
- `known_publisher` 表示训练集是否有同名发行商。`matched_n` 统计训练集内年份、类型组、价格档、语言组、多人、试玩版、Mac 和 Linux 完全匹配的数量。少于 10 款时 `sparse=true`，提示“样本不足，仅供参考”。它和 A 的相似游戏查询采用不同的匹配规则。
- 原有 1,325 款测试游戏中，226 款命中、297 款误报、90 款漏报、712 款正确排除。AUC 为 0.7611，F1 为 0.5387，精确率为 43.21%，召回率为 71.52%。换算后 Brier 分数为 0.1512，恒用训练达标率为 0.1816，分数越低越好。此方案在多次比较中选作演示，测试集已经查看过，指标仅供参考。
- 可选自检命令为 `Rscript --vanilla code/C_course_selftest.R` 或 `node code/C_course_test.js`。打开网页不需要这些工具。

数据版本为 v1.0-20261222。成员 A 冻结数据与划分，成员 C 训练口碑模型，AI 辅助编写交接材料及一致性检查。保留 [Fronkon Games 许可](../data/FronkonGames-LICENSE.txt)。

## 来源、许可和加工

1. [SteamForecast (2026), Steam Launch Lever Panel — 2026](https://huggingface.co/datasets/steamforecast/steam-launch-lever-panel-2026)，[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)。沿用商店特征，去除估算营收字段。源面板只收录可推算正收入的作品。
2. [The Game Census (thegamecensus.com)](https://thegamecensus.com/data)，[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)。按 AppID 与前一来源一对一关联，保留两者发行日期相同、2015—2024 年发行、在 Census 中非免费的游戏。累计正负评测相加得到评测量，并计算好评率及二分类标签。
3. [Fronkon Games / Martin Bustos, Steam Games Dataset，固定版本](https://huggingface.co/datasets/FronkonGames/steam-games-dataset/tree/3465405ac8e9d9761f886a9163c16d84973791f9)，[MIT 许可文本](../data/FronkonGames-LICENSE.txt)。从 156,468 个唯一 AppID 中按键补入商店字段，整理语言列表、编码玩法和类型、标记跨源差异。另按年份及正展示价筛选参照表。
