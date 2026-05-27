# ============================================================
# CDC WONDER Teaching Navigator - guide content and templates
# ============================================================

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

write_csv_excel <- function(x, file) {
  x <- as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
  lines <- utils::capture.output(utils::write.csv(x, row.names = FALSE, na = ""))
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(charToRaw(paste(enc2utf8(lines), collapse = "\r\n")), con)
  writeBin(charToRaw("\r\n"), con)
}

cdc_wonder_home_url <- function() "https://wonder.cdc.gov/"
cdc_wonder_quickstart_url <- function() "https://wonder.cdc.gov/wonder/help/quickstart.html"
cdc_wonder_main_help_url <- function() "https://wonder.cdc.gov/wonder/help/main.html"
cdc_wonder_table_help_url <- function() "https://wonder.cdc.gov/wonder/help/table_response.html"
cdc_wonder_chart_help_url <- function() "https://wonder.cdc.gov/wonder/help/chart_response.html"
cdc_wonder_map_help_url <- function() "https://wonder.cdc.gov/wonder/help/map_response.html"
cdc_wonder_api_help_url <- function() "https://wonder.cdc.gov/wonder/help/wonder-api.html"
cdc_wonder_faq_url <- function() "https://wonder.cdc.gov/wonder/help/faq.html"
cdc_wonder_ucd_url <- function() "https://wonder.cdc.gov/ucd-icd10.html"
cdc_wonder_natality_url <- function() "https://wonder.cdc.gov/natality.html"

cdc_wonder_official_sources <- function() {
  data.frame(
    subsite = c(
      "CDC WONDER Home", "Quick Start", "General Help", "Results / Table",
      "Charting Service", "Mapping Service", "API Help", "FAQ",
      "Underlying Cause of Death", "Natality"
    ),
    url = c(
      cdc_wonder_home_url(), cdc_wonder_quickstart_url(),
      cdc_wonder_main_help_url(), cdc_wonder_table_help_url(),
      cdc_wonder_chart_help_url(), cdc_wonder_map_help_url(),
      cdc_wonder_api_help_url(), cdc_wonder_faq_url(),
      cdc_wonder_ucd_url(), cdc_wonder_natality_url()
    ),
    official_scope = c(
      "CDC WONDER 官方入口和数据库列表。",
      "Request、Results、Chart、Map、Export、Save 和 Citation 的快速说明。",
      "WONDER 通用帮助、页面导航和功能边界。",
      "Results 表格、Table Options、Export、Notes、Citation、Query Criteria。",
      "Chart Options、图表类型、by-variable、measure、尺寸、标签和精度。",
      "Map Options、地理 by-variable、地图对象、颜色、断点、标签和图例。",
      "XML request、POST 查询和自动化复现；API 不直接输出 Chart/Map 图片。",
      "保存网页、下载数据、引用和常见问题。",
      "ICD-10 根本死因数据库入口。",
      "出生与 Natality 相关数据库入口。"
    ),
    use_when = c(
      "开始选库或给用户展示 WONDER 数据库全貌。",
      "培训新用户从 Request Form 走到 Results、Chart/Map 和 Save。",
      "需要解释 WONDER 是在线聚合查询系统，而不是本地原始个案数据库。",
      "教学表格下载、结果选项、底部说明和引用归档。",
      "教学如何在官网生成趋势图、比较图和报告图。",
      "教学如何在包含地理分组时生成官方地图。",
      "需要可审计的表格查询复现或批量请求时使用。",
      "回答下载、保存、引用、网页备份等常见问题。",
      "示例：死亡率、死因、趋势、地理差异。",
      "示例：出生、母婴、地区与年份统计。"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_source_notes <- function() {
  c(
    "CDC WONDER 是官方在线查询与结果展示系统，核心输出来自网页端 Results、Chart、Map 和 Export。",
    "本项目的职责是中文教学、路径选择、参数记录、下载清单和复现检查，不上传数据、不重算、不重绘官方结果。",
    "正式交付时应保存 Results 表格、图表/地图、Notes、Citation、Query Criteria、Saved URL 和 API Options XML。",
    "涉及出生、死亡、地理分组或抑制值时，解释必须回到官方页面底部 Notes 和 Caveats。"
  )
}

cdc_wonder_research_goals <- function() {
  data.frame(
    goal = c(
      "mortality_trend", "natality_summary", "geographic_map",
      "ranking_table", "chart_report", "api_repro", "citation_archive"
    ),
    title = c(
      "死亡率趋势", "出生/Natality 统计", "地理地图",
      "排序表与比较", "官方图表报告", "API 复现", "引用归档"
    ),
    best_area = c("Chart", "Results", "Map", "Results", "Chart", "API Options", "Results footer"),
    recommended_tool = c(
      "Line Chart", "Results Table", "Map", "Table Export",
      "Bar/Line Chart", "XML Request", "Citation + Query Criteria"
    ),
    good_question = c(
      "某死因在不同年份、地区或人群中的死亡率是否变化？",
      "出生数或出生相关指标在年份、地区、母亲年龄之间如何分布？",
      "州、县、Census Region 之间的率或计数差异如何呈现？",
      "某指标在地区、人群或死因类别之间如何排序？",
      "如何直接使用 WONDER 官方图表作为报告素材？",
      "如何把一次网页查询保存成 XML 请求并复现表格？",
      "如何把 Citation、Notes、Query Criteria 和 Save URL 交付给审稿或团队？"
    ),
    not_for = c(
      "不适合个体预测、治疗效果估计或未在 WONDER 提供的模型分析。",
      "不适合把出生记录当作本地个体数据再次上传分析。",
      "没有选择地理 by-variable 时无法生成有效地图。",
      "复杂模型或因果推断应在其他统计软件完成，并说明 WONDER 只是数据来源。",
      "不要把本地重绘图冒充为 WONDER 官方图。",
      "API 响应用于表格查询，不直接返回 Chart/Map 图片。",
      "不能只保存截图而不保存底部 Citation 和 Query Criteria。"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_tool_catalog <- function() {
  data.frame(
    key = c(
      "request_form", "results_table", "table_export", "chart_line", "chart_bar",
      "map_state", "save_url", "api_options", "notes_citation", "query_criteria"
    ),
    area = c(
      "Request", "Results", "Results", "Chart", "Chart",
      "Map", "Save", "API Options", "Results footer", "Results footer"
    ),
    official_tool = c(
      "Request Form", "Results Table", "Export / Download", "Line Chart", "Bar Chart",
      "Map", "Save URL", "XML Request", "Notes + Citation", "Query Criteria"
    ),
    official_url = c(
      cdc_wonder_quickstart_url(), cdc_wonder_table_help_url(), cdc_wonder_table_help_url(),
      cdc_wonder_chart_help_url(), cdc_wonder_chart_help_url(), cdc_wonder_map_help_url(),
      cdc_wonder_quickstart_url(), cdc_wonder_api_help_url(), cdc_wonder_table_help_url(),
      cdc_wonder_table_help_url()
    ),
    use_when = c(
      "设计数据库、by-variables、measures 和 filters。",
      "检查官方计算结果、Notes、Caveats 和表格组织。",
      "下载 Results 数值表，用于 Excel、Epi Info 或统计软件。",
      "按 Year 等时间变量生成趋势图。",
      "按类别、地区或人群生成比较图。",
      "按 State、County、Region 等地理 by-variable 生成地图。",
      "保存 Request、Results、Chart 或 Map 的可复用 URL。",
      "下载 XML 请求，用于自动化复现 Results 表格。",
      "复制官方引用、技术说明和限制。",
      "保存完整查询条件，保证团队或审稿人可复现。"
    ),
    main_parameters = c(
      "Database, Group Results By, And By, Measures, filters",
      "By-variables, measures, table options, totals, precision",
      "Export format, table options, labels, decimal precision",
      "By-variable, measure, chart type, size, labels, combined measures",
      "Category by-variable, measure, order, labels, precision",
      "Geographic by-variable, measure, colors, quantiles/breakpoints, labels",
      "Page type, URL, database version, date saved",
      "XML request, database endpoint, parameters, response file",
      "Dataset notes, caveats, suggested citation, access date",
      "All selected variables, filters, values, grouping and measures"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_goal_default_tool <- function(goal) {
  switch(goal %||% "mortality_trend",
    mortality_trend = "chart_line",
    natality_summary = "results_table",
    geographic_map = "map_state",
    ranking_table = "table_export",
    chart_report = "chart_bar",
    api_repro = "api_options",
    citation_archive = "notes_citation",
    "results_table"
  )
}

cdc_wonder_tool_choices <- function(goal = NULL) {
  catalog <- cdc_wonder_tool_catalog()
  if (!is.null(goal) && nzchar(goal)) {
    wanted <- switch(goal,
      mortality_trend = c("request_form", "results_table", "chart_line", "table_export", "notes_citation"),
      natality_summary = c("request_form", "results_table", "chart_bar", "table_export", "notes_citation"),
      geographic_map = c("request_form", "results_table", "map_state", "save_url", "query_criteria"),
      ranking_table = c("results_table", "table_export", "chart_bar", "query_criteria"),
      chart_report = c("chart_line", "chart_bar", "save_url", "notes_citation"),
      api_repro = c("api_options", "request_form", "table_export", "query_criteria"),
      citation_archive = c("notes_citation", "query_criteria", "save_url", "request_form"),
      catalog$key
    )
    catalog <- catalog[catalog$key %in% wanted, , drop = FALSE]
  }
  stats::setNames(catalog$key, paste(catalog$area, catalog$official_tool, sep = " - "))
}

cdc_wonder_database_choices <- function() {
  c(
    "Underlying Cause of Death, ICD-10", "Natality", "Provisional Natality",
    "Multiple Cause of Death", "Bridged-Race Population", "Cancer Statistics",
    "Other CDC WONDER database"
  )
}

cdc_wonder_measure_choices <- function() {
  c(
    "Deaths", "Births", "Population", "Crude Rate", "Age-Adjusted Rate",
    "Cases", "Percentage", "Standard Error / 95% CI"
  )
}

cdc_wonder_group_choices <- function() {
  c(
    "Year", "State", "County", "Census Region", "Cause of Death",
    "Age Group", "Sex", "Race", "Hispanic Origin", "Mother's Age"
  )
}

cdc_wonder_make_plan <- function(goal = "mortality_trend", tool_key = NULL,
                                 database = "Underlying Cause of Death, ICD-10",
                                 group_by = "Year", and_by = "Cause of Death",
                                 measure = "Age-Adjusted Rate",
                                 geography = "United States / State",
                                 year_range = "1999-2020",
                                 note = "") {
  goal <- goal %||% "mortality_trend"
  tool_key <- tool_key %||% cdc_wonder_goal_default_tool(goal)
  goals <- cdc_wonder_research_goals()
  goal_row <- goals[goals$goal == goal, , drop = FALSE]
  if (nrow(goal_row) == 0) goal_row <- goals[1, , drop = FALSE]
  catalog <- cdc_wonder_tool_catalog()
  tool_row <- catalog[catalog$key == tool_key, , drop = FALSE]
  if (nrow(tool_row) == 0) {
    tool_row <- catalog[catalog$key == cdc_wonder_goal_default_tool(goal), , drop = FALSE]
  }
  list(
    goal = goal_row,
    tool = tool_row,
    database = database,
    group_by = group_by,
    and_by = and_by,
    measure = measure,
    geography = geography,
    year_range = year_range,
    note = note,
    generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )
}

cdc_wonder_parameter_log <- function(plan) {
  data.frame(
    field = c(
      "CDC WONDER 区域", "官方工具", "官方帮助链接", "研究目标",
      "数据库", "Group Results By", "And By", "Measure",
      "地理/人群范围", "年份范围", "记录时间", "备注"
    ),
    value = c(
      plan$tool$area[[1]], plan$tool$official_tool[[1]], plan$tool$official_url[[1]],
      plan$goal$title[[1]], plan$database, plan$group_by, plan$and_by, plan$measure,
      plan$geography, plan$year_range, plan$generated_at, plan$note %||% ""
    ),
    why_record = c(
      "判断使用 Request、Results、Chart、Map、Save 还是 API。",
      "复现同一类 WONDER 官方页面操作。",
      "团队培训和方法说明引用。",
      "限定解释范围。",
      "决定可用变量、指标和 Caveats。",
      "决定 Results 表结构和 Chart/Map 能否生成。",
      "决定分层维度和图表复杂度。",
      "决定表格、图表或地图的主要指标。",
      "防止地理层级、全美/州/县混淆。",
      "避免 Saved URL 因新增年份而改变解释。",
      "记录版本和操作时间。",
      "记录排序、图表尺寸、断点、截图文件名等。"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_plan_summary <- function(plan) {
  data.frame(
    项目 = c("研究问题", "推荐区域", "官方工具", "官方帮助", "解释边界"),
    内容 = c(
      plan$goal$good_question[[1]], plan$tool$area[[1]],
      plan$tool$official_tool[[1]], plan$tool$official_url[[1]],
      plan$goal$not_for[[1]]
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_teaching_cards <- function(plan) {
  data.frame(
    card = c("组织表格", "打开官网", "归档交付", "解释边界"),
    title = c(plan$group_by, plan$tool$official_tool[[1]], "下载 + 引用 + 复现", "不本地重绘"),
    body = c(
      paste0("By-Variables 决定 Results 表格，也决定 Chart/Map 可用性；当前主分组：", plan$group_by, "。"),
      plan$tool$use_when[[1]],
      "所有图像、地图、表格、Citation、Query Criteria 和 API Options 都从 CDC WONDER 官方页面保存。",
      "本地项目只负责教学、参数记录和复现检查，正式图表以官网输出为准。"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_workflow_steps <- function(plan) {
  data.frame(
    step = sprintf("%02d", 1:8),
    action = c(
      "打开数据库", "设置 By-Variables", "选择 Measures", "设置 Filters",
      "发送查询", "整理 Results", "生成 Chart/Map", "归档复现材料"
    ),
    official_page = c(
      "Request", "Request", "Request", "Request",
      "Results", "Results", plan$tool$area[[1]], "Results footer / Save / API"
    ),
    instruction = c(
      paste0("进入 ", plan$database, "；核对数据库年份和 Caveats。"),
      paste0("Group Results By 选择 ", plan$group_by, "；And By 选择 ", plan$and_by, "。"),
      paste0("选择 ", plan$measure, " 以及研究需要的计数、人口、率、SE/CI。"),
      paste0("限定地理/人群：", plan$geography, "；年份：", plan$year_range, "。"),
      "点击 Send 生成 Results 表。",
      "在 Results/Table Options 中调整 totals、zero rows、labels、precision，再导出表格。",
      paste0("进入 ", plan$tool$area[[1]], "，按官方选项生成 ", plan$tool$official_tool[[1]], "。"),
      "保存 Results/Chart/Map、Citation、Notes、Query Criteria、Save URL 和 API Options XML。"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_output_decision_table <- function() {
  data.frame(
    output = c(
      "Results 表格", "Chart 图像", "Map 图像", "Citation / Notes",
      "Query Criteria", "Save URL", "API Options XML", "Request Form 截图"
    ),
    where_to_get = c(
      "Results 页顶部 Export / Download 控件。",
      "Chart 页生成后右键保存图片，或浏览器保存整页。",
      "Map 页保存地图、图例和必要附图，或浏览器保存整页。",
      "Results、Chart、Map 页面底部。",
      "Results 页面底部 Query Criteria 区域。",
      "Request、Results、Chart 或 Map 页面 Save。",
      "Results 页面 API Options。",
      "Request Form 页面，保留 Group Results By、Measures、Filters。"
    ),
    caution = c(
      "保留原始列名、Notes 和 Total 行；不要手工覆盖原件。",
      "图表选项也要记录，避免只剩一张无来源图片。",
      "图例和外岛可能是独立图片，需一起保存。",
      "以页面底部官方文字为准。",
      "这是复现筛选和分组的核心证据。",
      "Saved URL 可能随数据库更新而重新运行当前数据。",
      "API 响应不包含 Chart/Map 图片。",
      "截图要能看清分组、指标和筛选。"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_reproducibility_checklist <- function() {
  data.frame(
    item = c(
      "数据库和版本", "查询日期", "By-Variables", "Measures", "Filters",
      "Results 导出", "Chart/Map 选项", "Citation", "Query Criteria",
      "Saved URL", "API Options", "Caveats"
    ),
    check = c(
      "记录具体数据库、数据年份和页面说明。",
      "记录导出或截图日期。",
      "记录 Group Results By 和 And By 顺序。",
      "记录计数、人口、粗率、调整率、SE/CI 等。",
      "记录 ICD、年龄、性别、种族、地区、年份筛选。",
      "保存官方导出的 CSV/TSV/TXT。",
      "保存图表/地图类型、尺寸、颜色、断点、标签。",
      "复制页面底部官方 Citation。",
      "复制或截图 Query Criteria。",
      "保存 Save 生成的 URL。",
      "下载 request XML，并保存 response 文件名。",
      "复制 Notes、Caveats、抑制值和限制。"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_common_mistakes <- function() {
  data.frame(
    mistake = c(
      "把 WONDER 当成原始个体数据库", "没有选择地理 by-variable 却想做地图",
      "选择过多 by-variable 后图表不可读", "只保存图不保存 Citation",
      "混淆粗率和年龄调整率", "Saved URL 后续数据变化未说明",
      "API 期望直接下载 Chart/Map", "删掉导出文件底部说明"
    ),
    fix = c(
      "写明 WONDER 是聚合查询和在线报告系统。",
      "Request 中加入 State、County、Region 等地理分组。",
      "减少分组维度，或先用 Results 表导出。",
      "同时保存 Notes、Citation、Query Criteria。",
      "在图注和方法中明确 measure。",
      "限定明确年份范围，并在复现说明中记录保存日期。",
      "API 用于表格查询；图和地图从网页保存。",
      "原始导出文件只读保存，另建清洗副本。"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_glossary <- function() {
  data.frame(
    term = c(
      "By-Variable", "Results", "Chart", "Map", "Save",
      "Query Criteria", "API Options", "Suppressed", "Age-Adjusted Rate"
    ),
    meaning = c(
      "用于组织 Results 表格行列的分组变量。",
      "WONDER 查询后的官方结果表页面。",
      "根据 Results 和 by-variables 生成的官方图表页面。",
      "需要地理 by-variable 的官方地图页面。",
      "保存 Request、Results、Chart 或 Map 参数并生成 URL。",
      "页面记录的完整查询条件。",
      "用于自动化复现表格查询的 XML 请求入口。",
      "小单元或不稳定结果被 WONDER 隐藏或标记。",
      "按标准人口调整后的率，用于跨人群比较。"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_citation_note <- function(plan) {
  c(
    "引用提醒",
    "========",
    "",
    "正式报告和论文应复制 CDC WONDER Results/Chart/Map 页面底部给出的 Citation。",
    paste0("本次计划使用数据库：", plan$database),
    paste0("官方页面/功能：", plan$tool$area[[1]], " - ", plan$tool$official_tool[[1]]),
    paste0("访问日期：", format(Sys.Date(), "%Y-%m-%d")),
    "",
    "同时保存 Notes、Caveats、Query Criteria 和 Saved URL。不要只保存图片。"
  )
}

cdc_wonder_methods_template <- function(plan) {
  c(
    "Methods 模板",
    "============",
    "",
    "本项目使用 CDC WONDER 官方在线查询系统获取聚合公共卫生统计结果。",
    paste0("数据库选择为 ", plan$database, "；年份范围为 ", plan$year_range, "。"),
    paste0(
      "Request Form 中 Group Results By 设置为 ", plan$group_by,
      "，And By 设置为 ", plan$and_by, "；主要指标为 ", plan$measure, "。"
    ),
    "Results、Chart 或 Map 由 CDC WONDER 官方页面生成；本地项目仅用于教学、参数记录、下载清单和复现核对。",
    "所有图表、地图、结果表、Citation、Notes 和 Query Criteria 均从 CDC WONDER 官方页面保存。"
  )
}

cdc_wonder_figure_caption_template <- function(plan) {
  c(
    "图注模板",
    "========",
    "",
    paste0(
      "图 X. ", plan$database, " 中 ", plan$measure,
      " 按 ", plan$group_by,
      if (nzchar(plan$and_by)) paste0(" 和 ", plan$and_by) else "",
      " 分组的 CDC WONDER 官方输出。年份范围：", plan$year_range,
      "；地理/人群范围：", plan$geography,
      "；官方页面：", plan$tool$area[[1]], " - ", plan$tool$official_tool[[1]],
      "；访问日期：", format(Sys.Date(), "%Y-%m-%d"), "。"
    ),
    "",
    "脚注：请补入页面底部 Citation、Notes、Caveats 和 Query Criteria。"
  )
}

cdc_wonder_project_summary <- function(plan) {
  c(
    "CDC WONDER 官方网站教学项目摘要",
    "================================",
    "",
    paste0("生成时间：", plan$generated_at),
    paste0("研究目标：", plan$goal$title[[1]]),
    paste0("数据库：", plan$database),
    paste0("官方工具：", plan$tool$area[[1]], " - ", plan$tool$official_tool[[1]]),
    paste0("Group Results By：", plan$group_by),
    paste0("And By：", plan$and_by),
    paste0("Measure：", plan$measure),
    paste0("年份范围：", plan$year_range),
    paste0("地理/人群范围：", plan$geography),
    "",
    "定位：",
    "- 使用 CDC WONDER 官方网站完成查询、表格、图表、地图、引用和复现归档。",
    "- 本地项目不上传数据、不重算、不重绘官方输出。",
    "- 本地项目负责中文教学、参数记录、下载清单、方法模板和复现检查。"
  )
}

cdc_wonder_beginner_manual <- function(plan) {
  c(
    "CDC WONDER 中文操作手册",
    "======================",
    "",
    "1. 打开 CDC WONDER 官方网站，选择目标数据库。",
    "2. 在 Request Form 中设置 Group Results By、And By、Measures 和 Filters。",
    "3. 点击 Send，检查 Results 表格、Notes 和 Caveats。",
    "4. 如需图表，进入 Chart 页，按官方 Chart Options 设置图型、尺寸、标签和指标。",
    "5. 如需地图，Request 必须包含地理 by-variable，再进入 Map 页设置颜色、断点和标签。",
    "6. 下载 Results 表格、保存 Chart/Map 图片或整页。",
    "7. 保存 Citation、Query Criteria、Saved URL、Request Form 截图和 API Options XML。",
    "",
    "当前计划：",
    paste0("- 数据库：", plan$database),
    paste0("- 目标：", plan$goal$title[[1]]),
    paste0("- 官方工具：", plan$tool$official_tool[[1]])
  )
}

cdc_wonder_links <- function() {
  src <- cdc_wonder_official_sources()
  data.frame(
    title = src$subsite,
    url = src$url,
    use = src$official_scope,
    stringsAsFactors = FALSE
  )
}

cdc_wonder_workflow <- function() {
  data.frame(
    step = sprintf("%02d", 1:7),
    title = c(
      "选库与问题定义", "Request Form 布局", "Results 表格整理",
      "Chart 生成与保存", "Map 生成与保存", "Citation / Query 归档",
      "复现与交付"
    ),
    goal = c(
      "把研究问题翻译成 WONDER 数据库、时间、人群、地理层级和指标。",
      "用 Group Results By / And By 设计结果表结构，选择必要 Measures。",
      "用 Table Options 调整标签、总计、零值、抑制值、排序和精度。",
      "在 Chart 页选择 by-variable、measure、图型、尺寸、标签和精度。",
      "在 Map 页选择地理对象、measure、颜色、标签、分类方法和地图尺寸。",
      "保存 Notes、Citation、Query Criteria、Caveats、查询日期和数据版本。",
      "保存 URL、网页、图像、表格和 API Options XML，形成可审计交付包。"
    ),
    official_basis = c(
      "General Help: WONDER 是菜单驱动的数据查询系统，结果可在线查看、生成图/地图并导出。",
      "Quick Start: By-Variables 决定 Results 表格行列，也决定 Chart/Map 能否生成。",
      "Results Help: Results 页提供表格、导出、Quick/More Options、Notes/Citation/Query Criteria。",
      "Chart Help: Chart 页按 by-variables 和 measures 生成图，可控制类型、尺寸、标签、精度。",
      "Map Help: 地图需要地理 by-variable，可控制地点、指标、颜色、标签和分类断点。",
      "Results Help / FAQ: Results、Chart、Map 页面底部应保留 Notes、Citation、Query Criteria。",
      "Quick Start / API Help: Save 生成可复用 URL；API Options 可下载 XML 请求。"
    ),
    deliverable = c(
      "数据库选择记录", "查询布局截图或记录", "Results 表格导出文件",
      "Chart 图像或网页", "Map 图像或网页", "引用与查询条件文本",
      "完整项目交付清单"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_database_routes <- function() {
  data.frame(
    scenario = c(
      "死亡率趋势", "出生/Natality 统计", "地理差异地图",
      "疾病或死因排序", "API 自动化复现"
    ),
    request_design = c(
      "Group Results By: Year；And By: Cause/Sex/Race；Measures: Deaths、Population、Crude Rate、Age-Adjusted Rate。",
      "Group Results By: Year、Mother's Age、Census Region/State；Measures: Births 或可用率/百分比。",
      "Group Results By 必须包含 State、County、Region 等地理变量，否则 Map 页无法生成有效地图。",
      "Group Results By: Cause/Disease/Site；用 Results 表头排序或 Table Options 分组。",
      "先用网页完成一次查询，再在 Results 页点击 API Options 下载 request XML。"
    ),
    chart_map_tip = c(
      "Chart 建议 Year 作为横轴；分组变量控制在 1-2 个，避免图表难读。",
      "出生数据常用 Results 表格和趋势图；地图取决于是否选择地理 by-variable。",
      "Map 页设置颜色、标签、quantile/equal interval 或手动断点；图例可能是独立图片。",
      "排序后的 Results 表可直接导出；Chart 可用横向条形图提升可读性。",
      "API 响应用于表格和回填请求，不直接包含 Chart/Map 图片。"
    ),
    archive = c(
      "Results CSV/TSV、Chart PNG/网页、Citation、Query Criteria。",
      "Results 表、Notes/Caveats、数据年份说明、查询截图。",
      "Map 图片、图例、地图选项截图、Query Criteria。",
      "排序表导出、表格选项、Notes/Citation。",
      "request XML、response 文件、导出表、Saved URL。"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_asset_checklist <- function() {
  out <- cdc_wonder_output_decision_table()
  data.frame(
    artifact = out$output,
    where_to_get = out$where_to_get,
    why_it_matters = out$caution,
    stringsAsFactors = FALSE
  )
}

cdc_wonder_query_log_template <- function() {
  data.frame(
    field = c(
      "project_title", "database", "query_date", "saved_url",
      "group_results_by", "and_by", "measures", "filters",
      "chart_settings", "map_settings", "exported_files",
      "citation", "notes_caveats", "reviewer"
    ),
    value = "",
    example = c(
      "1999-2020 年美国心脏病死亡率趋势",
      "Underlying Cause of Death, ICD-10",
      format(Sys.Date(), "%Y-%m-%d"),
      "粘贴 Save 生成的 WONDER URL",
      "Year",
      "Sex; Race; State",
      "Deaths; Population; Crude Rate; Age-Adjusted Rate",
      "Years 1999-2020; ICD-10 I00-I09,I11,I13,I20-I51",
      "Line chart; Year on x-axis; Rate measure; width/height recorded",
      "State map; quantile breaks; color scheme; labels",
      "results.csv; chart.png; map.png; citation.txt",
      "粘贴 WONDER Citation",
      "粘贴 Notes / Caveats",
      "姓名和复核日期"
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_report_outline <- function() {
  c(
    "CDC WONDER 项目交付包",
    "",
    "1. 研究问题",
    "- 人群、时间范围、地理层级、指标和比较对象。",
    "",
    "2. WONDER 查询记录",
    "- 数据库、Request Form 布局、Group Results By、Measures、Filters。",
    "",
    "3. 下载资产",
    "- Results 表格、Chart 图像、Map 图像、Notes、Citation、Query Criteria、Saved URL、API Options XML。",
    "",
    "4. 结果解释",
    "- 只解释 WONDER 官方输出；说明抑制值、Caveats、年龄调整标准、地理层级限制。",
    "",
    "5. 复现说明",
    "- 保存 URL、查询截图、导出文件名、导出日期和复核人。"
  )
}
