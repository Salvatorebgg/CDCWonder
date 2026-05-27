# CDC WONDER 数据挖掘工作台

面向 CDC WONDER 公开聚合数据的临床与公共卫生研究型 Shiny 项目。系统围绕一个完整工作流组织：研究设计确认、官网数据包配置、本地文件上传、字段清洗与质控、趋势/差异/地理图表分析，以及报告和论文初稿导出。

本项目不分发 CDC WONDER 数据。用户需自行从 [wonder.cdc.gov](https://wonder.cdc.gov/) 查询、导出并在本地上传分析。

## 工作流

1. **研究设计**  
   确认 CDC WONDER 是否适合当前问题，明确人群、时间、地理单元、结局指标和生态学解释边界。

2. **数据包配置**  
   生成官网查询核对清单：数据库、分组变量、Deaths/Population/Rate 指标、导出格式、结果页图片/表格下载方案和投稿记录项。

3. **上传清洗**  
   支持 CDC WONDER CSV/TSV/TXT 导出文件，自动识别年份、地区、年龄、性别、种族/族裔、结局类别、Deaths/Births/Cases、人口数和率指标。内置两套演示数据：主要死因死亡率、肿瘤死亡趋势。

4. **图表分析**  
   输出 Table 1、总体趋势、类别趋势、指标排序、种族/性别差异森林图、地区分布、年龄梯度、年份×类别热图和完整性图；缺少年份时自动保留汇总与地区比较。

5. **写作导出**  
   生成清洗报告、分析报告、结果解释、Methods/Results/Discussion 草稿和投稿前核对表。

## 适用数据

- Underlying Cause of Death (UCD ICD-10)
- Multiple Cause of Death (MCD ICD-10)
- Natality 出生数据
- Bridged-Race Population Estimates
- Cancer Statistics

最少字段：

```text
至少包含一个分组字段，加上 Deaths / Births / Cases / Population / Crude Rate / Age-Adjusted Rate 中任一指标。
```

推荐字段：

```text
Year, State, Age Group, Gender/Sex, Race, Cause of Death,
Deaths, Population, Crude Rate, Age-Adjusted Rate,
Standard Error, 95% CI Lower, 95% CI Upper, Notes
```

出生数据如只导出 `Census Region of Residence` + `Births`，系统会自动转为计数分析，不再强制要求年龄调整率或年份字段。

请保留 CDC WONDER 原始列名和 Notes 字段，不要在上传前手动改列名。

## CDC WONDER 官网结果页下载

在 STEP 02 中可查看并下载完整“结果页下载方案”。建议每次正式查询后至少保存：

- Results 表格：CSV/TSV/TXT 原始导出文件，用于上传本项目。
- Chart 与 Map：官网原图或 PDF，作为原始结果核对和补充材料。
- Notes / Citation：用于 Methods、图注和数据来源引用。
- Query Criteria：记录行列布局、筛选条件、指标和排序方式。
- Request Form 截图：保存复杂 ICD、年龄组、地区筛选等人工配置。
- API Options：需要批量复现时保存请求参数。

## 启动

```powershell
powershell -ExecutionPolicy Bypass -File scripts/launch_shiny.ps1
```

或：

```powershell
Rscript scripts/run_shiny.R 3848 127.0.0.1
```

打开：

```text
http://127.0.0.1:3848
```

## 命令行批处理

使用内置演示数据：

```powershell
Rscript scripts/run_pipeline.R
```

Shiny 界面中可在“STEP 03 上传清洗”选择：

- 演示数据 A：主要死因死亡率
- 演示数据 B：肿瘤死亡趋势

使用自己的 CDC WONDER 导出文件：

```powershell
Rscript scripts/run_pipeline.R path\to\ucd_export.txt outputs
```

## 项目结构

```text
CDCWonder/
  app.R                     Shiny 主界面与交互
  DESCRIPTION               项目依赖与元信息
  R/
    data.R                  数据读取、字段标准化、下载清单、模板
    analysis.R              清洗、统计分析、绘图、报告与论文骨架
  scripts/
    run_shiny.R             启动 Shiny
    run_pipeline.R          命令行批处理
    launch_shiny.ps1        Windows 快捷启动脚本
  tests/
    smoke.R                 核心流程烟测
  docs/
    INTEGRATION.md          集成与部署说明
  outputs/                  示例输出目录
```

## 质量检查

```powershell
Rscript tests/smoke.R
```

烟测覆盖演示数据生成、字段标准化、清单模板、清洗分析、表格、报告和核心绘图函数。

## 数据治理

- CDC WONDER 是公开、去标识化的聚合数据，通常不涉及个体级 IRB/DUA。
- 本工具只处理本地上传文件，数据不离开本机。
- 投稿时需引用 CDC WONDER 数据库名称、查询日期和官网地址。
- 结果只能解释为人口层面趋势、地理差异或生态学关联，不能写成个体因果效应。
- CDC WONDER 可能抑制小单元，本项目会排除 Suppressed/Unreliable/Missing 或指标不可用单元；仅有计数字段的数据会按计数口径分析。
