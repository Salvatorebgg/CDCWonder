# CDC WONDER 官方网站教学工作台

这个项目已经从“上传数据后本地挖掘/绘图”改为“教学用户使用 CDC WONDER 官方网站完成查询、制图、下载、引用和复现”。

核心原则：CDC WONDER 本身提供 Results、Chart、Map、Export、Save、Citation、Query Criteria 和 API Options。本项目不上传数据、不重算、不重绘官方输出，只做中文导航、参数记录、下载清单、方法模板和复现检查。

## 界面结构

界面参考 GCO 项目的五段式 Teaching Navigator：

- `01 网站地图`：集中展示 CDC WONDER 官方入口、帮助页和本项目边界。
- `02 选择问题`：按死亡率趋势、出生统计、地理地图、排序表、API 复现等研究目标生成参数记录。
- `03 官网操作`：根据当前问题推荐 Request、Results、Chart、Map、Save 或 API Options 的官方操作路径。
- `04 下载引用`：说明 Results、Chart、Map、Citation、Query Criteria、Saved URL、API XML 应从哪里下载。
- `05 复现检查`：提供复现核对表、常见错误、术语表、查询记录模板和报告框架。

## 官方依据

项目内容围绕 CDC WONDER 官方页面组织：

- CDC WONDER 首页：https://wonder.cdc.gov/
- Quick Start Guide：https://wonder.cdc.gov/wonder/help/quickstart.html
- General Help：https://wonder.cdc.gov/wonder/help/main.html
- Results / Table Help：https://wonder.cdc.gov/wonder/help/table_response.html
- Charting Service：https://wonder.cdc.gov/wonder/help/chart_response.html
- Mapping Service：https://wonder.cdc.gov/wonder/help/map_response.html
- API Help：https://wonder.cdc.gov/wonder/help/wonder-api.html
- FAQ：https://wonder.cdc.gov/wonder/help/faq.html

## 运行

```r
shiny::runApp("app.R")
```

或：

```powershell
Rscript scripts\run_shiny.R 3856 127.0.0.1 FALSE
```

## 测试

```powershell
Rscript tests\smoke.R
```

## 建议交付包

正式项目建议从 CDC WONDER 官方页面保存：

- Results 表格导出文件
- Chart 图像或网页备份
- Map 图像、图例和网页备份
- Notes / Caveats
- Citation
- Query Criteria
- Request Form 截图
- Saved URL
- API Options XML
- 查询记录模板和复核人信息
