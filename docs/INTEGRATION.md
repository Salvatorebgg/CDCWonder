# CDC WONDER 工作台集成与部署

## 结构

```text
CDCWonder/
  app.R                     Shiny UI 与 server，单文件应用
  DESCRIPTION               R 依赖与项目元信息
  R/
    data.R                  数据读取、字段标准化、演示数据、下载清单、变量模板
    analysis.R              清洗、分析、出图、报告和论文骨架
  scripts/
    run_shiny.R             启动 Shiny 服务
    run_pipeline.R          命令行批处理
    launch_shiny.ps1        Windows 快捷启动
  tests/
    smoke.R                 核心流程烟测
  outputs/                  默认输出目录
```

## 依赖

必需：

- shiny
- htmltools
- ggplot2
- scales

推荐：

- haven：读取 Stata/SPSS
- readxl：读取 Excel
- ragg：高质量 PNG 输出
- patchwork、viridis：扩展绘图支持

```r
install.packages(c("shiny", "htmltools", "ggplot2", "scales",
                   "haven", "readxl", "patchwork", "ragg", "viridis"))
```

## 启动方式

```powershell
powershell -ExecutionPolicy Bypass -File scripts/launch_shiny.ps1
```

或：

```powershell
Rscript scripts/run_shiny.R 3848 127.0.0.1
```

访问：

```text
http://127.0.0.1:3848
```

## 批处理

```powershell
# 演示数据
Rscript scripts/run_pipeline.R

# 自有 CDC WONDER 导出文件
Rscript scripts/run_pipeline.R path\to\ucd_export.txt outputs
```

## 输入文件规范

CDC WONDER 官网建议导出为 Tab-delimited (`.tsv`/`.txt`) 或 CSV，并保留列名。

最低字段：

| 字段 | 说明 |
|---|---|
| Year | 年份 |
| Deaths | 死亡数 |
| Population | 人口分母 |
| Crude Rate 或 Age-Adjusted Rate | 每 10 万人率 |

推荐字段：

| 字段 | 说明 |
|---|---|
| State / County | 地理单元 |
| Age Group | 年龄组 |
| Gender / Sex | 性别 |
| Race / Ethnicity | 种族/族裔 |
| Cause of Death / ICD-10 | 死因或编码 |
| Standard Error | 率标准误 |
| 95% CI Lower / Upper | 置信区间 |
| Notes | 抑制或不稳定标记 |

支持格式：CSV、TSV、TXT、DTA、SAV、RDS、XLSX/XLS。

## 分析模块

| 模块 | 输出 |
|---|---|
| 数据流程 | 导出文件到分析集的流程图 |
| Table 1 | 数据单元、年份、地理单元、死因和死亡数概览 |
| 趋势分析 | 总体趋势和死因别趋势 |
| 差异分析 | 种族/族裔、性别和地区率比 |
| 扩展图表 | 死因排序、地区分布、年龄梯度、年份×死因热图、完整性图 |
| 写作导出 | 清洗报告、分析报告、论文骨架和投稿核对表 |

## 批处理输出

```text
outputs/
  cdc_clean_analysis_ready.csv
  cdc_table1.csv
  cdc_trend_table.csv
  cdc_disparity_race.csv
  cdc_disparity_sex.csv
  cdc_disparity_state.csv
  cdc_cleaning_report.txt
  cdc_analysis_report.txt
  cdc_manuscript_draft.txt
  figure_cohort_flow.png
  figure_trend.png
  figure_multicause_trend.png
  figure_cause_ranking.png
  figure_disparity_race.png
  figure_disparity_sex.png
  figure_geographic_heatmap.png
  figure_age_gradient.png
  figure_year_cause_heatmap.png
  figure_data_completeness.png
```

## 查询建议

1. 根本死因分析优先用 UCD；多重死因问题再考虑 MCD。
2. 分组维度不要一次放太多，避免大量抑制单元。
3. 必须导出 Deaths、Population 和至少一个率指标。
4. 保留 Notes 字段，便于识别 Suppressed/Unreliable 单元。
5. 原始导出文件、查询截图和分析脚本应一起归档。

## 常见问题

| 问题 | 处理 |
|---|---|
| 分析集为空 | 检查是否有 Deaths、Population 和可用率指标。 |
| 抑制单元过多 | 减少分组维度，扩大年龄组或地理层级。 |
| 字段未识别 | 保留 CDC WONDER 默认列名，避免上传前改名。 |
| 图形无法生成 | 安装 ggplot2 和 scales。 |
| 结果难以解释 | 先回到研究设计页确认是否属于人口层面问题。 |
