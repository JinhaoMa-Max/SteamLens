# 成员 C ｜ 高口碑游戏识别的三阶段比较

先看[三页报告](../../docs/C_三阶段分析.pdf)，或用浏览器打开[详细分析](../../docs/C_stages.html)。两份文件均可离线阅读。本文档与三阶段报告保留各次分析的原始结果。D 的系统只接入 [课内优化版](../../docs/C_交接说明.md)，原页面 M2 已移至历史存档。

| 部分 | 核心问题 | 复现入口 |
| --- | --- | --- |
| 一　初始结果 | 原始八项信息为何容易误报？语言组与多人玩法的关联如何解释？ | [原始 R Markdown](../C_classification.Rmd) · [原始模型和页面说明](../../docs/C_M2_历史说明.md) |
| 二　课内优化 | 增补属性、连续响应、发行商随机截距和阈值各有何作用？ | [第一轮回归](02_course/run_all.R) · [第二轮复核](02_course/F1复核/train.R) · [阈值验证](02_course/F1复核/阈值比较/01_select.R) |
| 三　课外优化 | 排序能否更好？换成未见发行商，效果如何？ | [岭 Logistic](03_extra/ridge/01_models.R) · [树模型等十个方案](03_extra/trees/train.py) · [测试与配对重抽](03_extra/trees/evaluate.py) |

## 快速复核

解压后从包含 `data/`、`code/`、`models/` 的根目录运行。只需要基础 R 即可逐款核对 14 列测试分数与冻结标签、相同名额的命中数、误判区间、分组结果及原始模型。第二行使用 rmarkdown、knitr 和 Pandoc 生成详细 HTML。

```r
source("code/C_stages/verify.R", encoding="UTF-8")
rmarkdown::render("code/C_stages.Rmd", output_dir="docs")
```

[逐款分数](results/extra/predictions.csv)和[测试结果](results/extra/test.csv)是同一批 1,325 款游戏。按 AppID 匹配，保留全精度阈值。仅在展示时四舍五入。主要字段如下。

- `M2` 是初始达标概率，入选门槛 0.21。原模型与配套网页保存在[历史对照页](../C_M2_panel.html)。
- `broad` 是课内扩展标签混合模型，按预测好评率 81.4 分入选。`odds` 是课内第二轮训练选出的分层模型，按变换后还原的分数 84.2 入选。两者应分别报告。
- `Studio` 是前期带正则化的 Logistic 对照。`gb_cont` 是后续按训练 F1 选出的 LightGBM 回归，输入在训练折内构造，分界为 1.7117089920041304。回归及融合分数不可解释为达标概率。
- `results/course/` 保留课内模型比较、AIC、阈值、实际好评率区间和稳定性结果。`results/ridge/` 保存前期课外对照。`results/extra/` 保存十个新增候选的训练排名、逐次分折、测试、分组和配对区间。合并三次五折的 TP 等计数含同一训练游戏的三次预测。
- `results/course/bands.csv` 对比的是两版课内模型。三阶段的统一分组和误报情况由 `verify.R` 从逐款分数重算。课外分组将厂商全名统一大小写、整理空格，缺失视为未见，因而与课内按原名匹配的分组相差一款。

## D 的系统接口

D 的[对比页](../C_panel.html)只使用课内扩展标签模型 `broad`。它先输出预测好评率，再用训练集五折折外分数和真实标签拟合一元 Logistic 回归，将分数换算为达标概率。这个换算是交接时新增的，保持原始排序和入选名单。历史报告中的系统建议记录了当时的安排，当前接入以[课内版交接说明](../../docs/C_交接说明.md)为准。

从仓库根目录运行 `Rscript --vanilla code/C_stages/build_course.R` 即可单独重建课内参数，需 R、nlme 和 jsonlite。脚本对照历史预测表中的 `broad` 列校验分数。运行 `Rscript --vanilla code/C_stages/check_course.R` 使用 R、jsonlite 和 Node.js 核对两种接口的 1,325 条测试结果、A 的表单映射及异常输入。已导出的网页和 R 函数无需训练依赖。

## 从头训练

输入见[数据说明](../../data/README.md)。原始分析与课内实验使用 R 4.6.1。完整 R 流程另需 nlme、Matrix、ggplot2、ragg、systemfonts，以及原始 Rmd 开头列出的依赖。课外树模型使用 Python 3.12，版本见[依赖清单](03_extra/trees/requirements.txt)。保留原流程的逐步筛选、重复五折与多进程计算。以下命令在项目根目录执行，生成物写回脚本所在目录，已有 `results/` 快照保持不变。

1. 初始结果可直接读取 `models/C_model.rds`，也可在 RStudio 渲染 `code/C_classification.Rmd`。重新渲染会更新初始模型文件、前端数据和原图。
2. 从根目录运行 `Rscript --vanilla code/C_stages/02_course/run_all.R`。接着在 `code/C_stages/02_course/F1复核/` 内依次用 `Rscript --vanilla` 运行 `train.R`、`test.R`、`repeat.R`、`review.R`。如需重建阈值对照，进入其子目录 `阈值比较/` 依次运行 `01_select.R`、`02_test.R`、`03_report.R`。
3. 在 `code/C_stages/03_extra/ridge/` 内运行 `Rscript --vanilla 01_models.R`。随后在同级的 `trees/` 内使用列出的依赖，依次运行 `python train.py` 和 `python evaluate.py`。这些脚本复用上一步的分折与对照预测。为控制并行开销，实验设定 OPENBLAS_NUM_THREADS=1、OMP_NUM_THREADS=4。训练产物包含新的模型文件和逐款预测。

**解释边界**　课内扩展标签方案在比较后受到关注。测试集已重复使用，不能视为新的外部验证。课外复杂模型保留作拓展，实际任务仍采用原课程模型解释口碑关系。原始数据许可及来源在 data 目录。三阶段报告与实验整理使用了 AI 辅助。
