# CDC WONDER Teaching Navigator
# Chinese full-width guide for using the official CDC WONDER website.

library(shiny)
library(htmltools)

source(file.path("R", "guide.R"), encoding = "UTF-8")

CSS_VERSION <- "?v=20260527-cdcwonder-gco-2"

metric_card <- function(label, value, sub = NULL) {
  tags$div(class = "metric-card",
    tags$div(class = "metric-label", label),
    tags$div(class = "metric-value", value),
    if (!is.null(sub)) tags$div(class = "metric-sub", sub)
  )
}

panel_head <- function(step, title, desc = NULL) {
  tags$div(class = "panel-head",
    tags$div(class = "step", step),
    tags$div(
      tags$div(class = "panel-title", title),
      if (!is.null(desc)) tags$div(class = "panel-desc", desc)
    )
  )
}

compact_table <- function(df, max_rows = 18) {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  if (nrow(df) == 0) return(tags$div(class = "status-msg warning", "暂无内容。"))
  if (nrow(df) > max_rows) df <- utils::head(df, max_rows)
  tags$div(class = "table-scroll",
    tags$table(class = "table",
      tags$thead(tags$tr(lapply(names(df), tags$th))),
      tags$tbody(lapply(seq_len(nrow(df)), function(i) {
        tags$tr(lapply(df[i, , drop = FALSE], function(x) tags$td(as.character(x))))
      }))
    )
  )
}

resource_button <- function(output_id, label) {
  downloadButton(output_id, label, class = "download-btn")
}

external_link <- function(label, url, class = "mini-link") {
  tags$a(
    label,
    class = paste(class, "external-official-link"),
    href = url,
    `data-external-url` = url,
    target = "_blank",
    rel = "noopener noreferrer"
  )
}

hero_action <- function(id, title, sub, cls = "secondary") {
  actionButton(
    id,
    label = tagList(
      span(class = "hero-action-title", title),
      span(class = "hero-action-sub", sub)
    ),
    class = paste("hero-action", cls)
  )
}

template_card <- function(title, tag = NULL, body = "") {
  tags$div(class = "template-card",
    tags$div(class = "template-card-head",
      tags$strong(title),
      if (!is.null(tag)) tags$span(class = "template-tag", tag)
    ),
    tags$div(class = "template-card-body", paste(body, collapse = "\n"))
  )
}

official_source_cards <- function() {
  rows <- cdc_wonder_official_sources()
  tags$div(class = "source-board",
    lapply(seq_len(nrow(rows)), function(i) {
      tags$div(class = "source-card",
        tags$span(class = "source-tag", rows$subsite[[i]]),
        tags$h4(rows$subsite[[i]]),
        tags$p(rows$official_scope[[i]]),
        tags$p(class = "source-hint", rows$use_when[[i]]),
        external_link("打开官方页面", rows$url[[i]], "source-link-btn")
      )
    })
  )
}

ui <- fluidPage(
  tags$head(
    tags$meta(charset = "UTF-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0"),
    tags$title("CDC WONDER 官方网站教学与下载助手"),
    tags$link(rel = "icon", href = "data:,"),
    tags$link(rel = "stylesheet", type = "text/css", href = paste0("css/theme.css", CSS_VERSION)),
    tags$link(rel = "stylesheet", type = "text/css", href = paste0("css/layout.css", CSS_VERSION)),
    tags$link(rel = "stylesheet", type = "text/css", href = paste0("css/components.css", CSS_VERSION)),
    tags$link(rel = "stylesheet", type = "text/css", href = paste0("css/tables.css", CSS_VERSION)),
    tags$script(src = paste0("js/app.js", CSS_VERSION))
  ),

  tags$div(class = "app-shell",
    tags$div(class = "topbar",
      tags$div(class = "topbar-left",
        tags$span(class = "topbar-brand", "CDC WONDER 教学助手"),
        tags$span(class = "topbar-sub", "官网查询 / 图表地图 / 下载引用 / 复现")
      ),
      tags$div(class = "flow-line",
        tags$span("01 网站地图"),
        tags$span("02 选择问题"),
        tags$span("03 官网操作"),
        tags$span("04 下载引用"),
        tags$span("05 复现检查")
      )
    ),

    tags$section(class = "command-hero",
      tags$div(class = "hero-copy",
        tags$div(class = "hero-kicker", "CDC WONDER OFFICIAL WEBSITE GUIDE"),
        tags$div(class = "hero-title", "教学用户在 CDC WONDER 官网完成数据查询、制图与下载"),
        tags$div(
          class = "hero-subtitle",
          "CDC WONDER 已经提供 Results、Chart、Map、Export、Save、Citation 和 API Options。本项目不做本地上传分析，而是帮助用户按官网流程选库、记录参数、下载官方输出并完成复现归档。"
        ),
        tags$div(class = "hero-actions",
          hero_action("hero_map", "认识官网", "官方页面与功能边界", "primary"),
          hero_action("hero_plan", "生成路径", "研究问题与参数", "secondary"),
          hero_action("hero_export", "导出清单", "引用与复现材料", "secondary")
        )
      ),
      tags$div(class = "hero-stats",
        tags$div(class = "hero-stat", tags$div(class = "stat-num", "5"), tags$div(class = "stat-label", "教学步骤")),
        tags$div(class = "hero-stat", tags$div(class = "stat-num", "10"), tags$div(class = "stat-label", "官方工具")),
        tags$div(class = "hero-stat", tags$div(class = "stat-num", "0"), tags$div(class = "stat-label", "本地重绘"))
      )
    ),

    tags$div(class = "governance-strip",
      tags$span(class = "gov-icon", "!"),
      tags$span("定位修正：CDC WONDER 是官方在线查询与输出网站。本助手只做中文教学、导航、参数记录、下载引用和复现检查，不上传数据、不重算、不替代官方图表。")
    ),

    tabsetPanel(id = "main_tab", type = "pills", selected = "map",
      tabPanel("01 网站地图", value = "map",
        tags$div(class = "workbench-grid",
          tags$div(class = "workbench-sidebar",
            tags$div(class = "panel-section",
              panel_head("01", "官方入口", "真实页面优先"),
              external_link("打开 CDC WONDER 主页", cdc_wonder_home_url(), "primary-link"),
              tags$br(), tags$br(),
              external_link("Quick Start", cdc_wonder_quickstart_url(), "mini-link"),
              tags$br(),
              external_link("Results / Table Help", cdc_wonder_table_help_url(), "mini-link"),
              tags$br(),
              external_link("Charting Service", cdc_wonder_chart_help_url(), "mini-link"),
              tags$br(),
              external_link("Mapping Service", cdc_wonder_map_help_url(), "mini-link")
            ),
            tags$div(class = "panel-section",
              panel_head("边界", "本项目现在做什么"),
              tags$div(class = "keyword-strip",
                tags$span(class = "keyword-pill", "教学"),
                tags$span(class = "keyword-pill", "导航"),
                tags$span(class = "keyword-pill", "参数记录"),
                tags$span(class = "keyword-pill", "下载清单"),
                tags$span(class = "keyword-pill", "复现")
              )
            ),
            actionButton("go_plan_map", "开始选择研究问题", class = "btn-generate")
          ),
          tags$div(class = "workbench-main",
            tags$div(class = "metric-grid",
              metric_card("网站性质", "在线平台", "官方聚合查询"),
              metric_card("本地职责", "教学辅助", "不替代官网"),
              metric_card("输出形式", "清单/模板", "参数、图注、引用"),
              metric_card("核心边界", "不上传", "不本地重绘")
            ),
            tags$div(class = "soft-card",
              tags$strong("CDC WONDER 官方定位摘要", style = "font-size:13px;display:block;margin-bottom:8px;"),
              tags$ul(lapply(cdc_wonder_source_notes(), tags$li))
            ),
            official_source_cards()
          )
        )
      ),

      tabPanel("02 选择问题", value = "plan",
        tags$div(class = "workbench-grid",
          tags$div(class = "workbench-sidebar",
            tags$div(class = "panel-section",
              panel_head("02", "研究问题", "先确定官方页面"),
              selectInput(
                "goal", "我想做",
                choices = stats::setNames(cdc_wonder_research_goals()$goal, cdc_wonder_research_goals()$title),
                selected = "mortality_trend",
                selectize = FALSE
              ),
              selectInput("database", "数据库", choices = cdc_wonder_database_choices(), selected = "Underlying Cause of Death, ICD-10", selectize = FALSE),
              selectInput("group_by", "Group Results By", choices = cdc_wonder_group_choices(), selected = "Year", selectize = FALSE),
              selectInput("and_by", "And By", choices = c("", cdc_wonder_group_choices()), selected = "Cause of Death", selectize = FALSE)
            ),
            tags$div(class = "panel-section",
              panel_head("参数", "官网控件记录"),
              selectInput("measure", "Measure", choices = cdc_wonder_measure_choices(), selected = "Age-Adjusted Rate", selectize = FALSE),
              textInput("geography", "地理/人群范围", value = "United States / State"),
              textInput("year_range", "年份范围", value = "1999-2020"),
              textAreaInput("note", "备注", value = "", height = "70px", placeholder = "例如：排序方式、图表尺寸、地图断点、截图文件名")
            ),
            actionButton("go_chart_plan", "进入官网操作步骤", class = "btn-generate")
          ),
          tags$div(class = "workbench-main",
            uiOutput("plan_summary_ui"),
            tags$div(class = "soft-card",
              tags$strong("研究问题目录", style = "font-size:13px;display:block;margin-bottom:8px;"),
              compact_table(cdc_wonder_research_goals(), max_rows = 8)
            ),
            tags$div(class = "soft-card",
              tags$strong("当前参数记录", style = "font-size:13px;display:block;margin-bottom:8px;"),
              uiOutput("parameter_log_ui")
            )
          )
        )
      ),

      tabPanel("03 官网操作", value = "chart",
        tags$div(class = "workbench-grid",
          tags$div(class = "workbench-sidebar",
            tags$div(class = "panel-section",
              panel_head("03", "官方工具", "选择 WONDER 页面"),
              uiOutput("tool_selector_ui"),
              uiOutput("open_current_tool_ui")
            ),
            tags$div(class = "panel-section",
              panel_head("导出", "教学材料"),
              resource_button("download_workflow", "操作步骤 CSV"),
              resource_button("download_parameter_log", "参数记录 CSV"),
              resource_button("download_manual", "中文操作手册 TXT")
            ),
            actionButton("go_export_chart", "进入下载引用", class = "btn-generate")
          ),
          tags$div(class = "workbench-main",
            uiOutput("teaching_cards_ui"),
            tags$div(class = "soft-card",
              tags$strong("按官网控件操作", style = "font-size:13px;display:block;margin-bottom:8px;"),
              uiOutput("workflow_ui")
            ),
            tags$div(class = "soft-card",
              tags$strong("官方工具目录", style = "font-size:13px;display:block;margin-bottom:8px;"),
              compact_table(cdc_wonder_tool_catalog()[, c("area", "official_tool", "use_when", "main_parameters")], max_rows = 12)
            )
          )
        )
      ),

      tabPanel("04 下载引用", value = "export",
        tags$div(class = "workbench-grid",
          tags$div(class = "workbench-sidebar",
            tags$div(class = "panel-section",
              panel_head("04", "下载文件", "本地只导出记录材料"),
              resource_button("download_sources", "官方链接目录 CSV"),
              resource_button("download_catalog", "官方工具目录 CSV"),
              resource_button("download_assets", "下载资产清单 CSV"),
              resource_button("download_checklist", "复现核对表 CSV"),
              resource_button("download_citation", "引用提醒 TXT"),
              resource_button("download_methods", "方法与图注模板 TXT")
            ),
            tags$div(class = "panel-section",
              external_link("CDC WONDER 主页", cdc_wonder_home_url(), "primary-link"),
              tags$br(), tags$br(),
              external_link("API Help", cdc_wonder_api_help_url(), "mini-link"),
              tags$br(),
              external_link("FAQ", cdc_wonder_faq_url(), "mini-link")
            ),
            actionButton("go_check_export", "进入复现检查", class = "btn-generate")
          ),
          tags$div(class = "workbench-main",
            tags$div(class = "result-dock",
              tags$span(class = "dock-title", "官方结果下载顺序："),
              tags$span(class = "dock-seq",
                tags$span("Results"), tags$span(">"), tags$span("Chart/Map"),
                tags$span(">"), tags$span("Export/Save"), tags$span(">"), tags$span("Citation/Query")
              )
            ),
            tags$div(class = "soft-card",
              tags$strong("什么时候下载什么", style = "font-size:13px;display:block;margin-bottom:8px;"),
              compact_table(cdc_wonder_output_decision_table(), max_rows = 10)
            ),
            uiOutput("citation_ui"),
            uiOutput("methods_ui"),
            uiOutput("caption_ui")
          )
        )
      ),

      tabPanel("05 复现检查", value = "check",
        tags$div(class = "workbench-grid",
          tags$div(class = "workbench-sidebar",
            tags$div(class = "panel-section",
              panel_head("05", "核对", "投稿前逐项检查"),
              resource_button("download_project_summary", "项目摘要 TXT"),
              resource_button("download_query_log", "查询记录模板 CSV"),
              resource_button("download_report_outline", "报告框架 TXT"),
              resource_button("download_mistakes", "常见误区 CSV"),
              resource_button("download_glossary", "术语表 CSV")
            ),
            tags$div(class = "panel-section",
              panel_head("快速返回", "官方入口"),
              external_link("CDC WONDER 主页", cdc_wonder_home_url(), "primary-link")
            )
          ),
          tags$div(class = "workbench-main",
            tags$div(class = "soft-card",
              tags$strong("复现核对表", style = "font-size:13px;display:block;margin-bottom:8px;"),
              compact_table(cdc_wonder_reproducibility_checklist(), max_rows = 20)
            ),
            tags$div(class = "soft-card",
              tags$strong("常见错误与修正", style = "font-size:13px;display:block;margin-bottom:8px;"),
              compact_table(cdc_wonder_common_mistakes(), max_rows = 12)
            ),
            tags$div(class = "soft-card",
              tags$strong("术语表", style = "font-size:13px;display:block;margin-bottom:8px;"),
              compact_table(cdc_wonder_glossary(), max_rows = 12)
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  observeEvent(input$hero_map, updateTabsetPanel(session, "main_tab", selected = "map"), ignoreInit = TRUE)
  observeEvent(input$hero_plan, updateTabsetPanel(session, "main_tab", selected = "plan"), ignoreInit = TRUE)
  observeEvent(input$hero_export, updateTabsetPanel(session, "main_tab", selected = "export"), ignoreInit = TRUE)
  observeEvent(input$go_plan_map, updateTabsetPanel(session, "main_tab", selected = "plan"), ignoreInit = TRUE)
  observeEvent(input$go_chart_plan, updateTabsetPanel(session, "main_tab", selected = "chart"), ignoreInit = TRUE)
  observeEvent(input$go_export_chart, updateTabsetPanel(session, "main_tab", selected = "export"), ignoreInit = TRUE)
  observeEvent(input$go_check_export, updateTabsetPanel(session, "main_tab", selected = "check"), ignoreInit = TRUE)

  current_plan <- reactive({
    cdc_wonder_make_plan(
      goal = input$goal %||% "mortality_trend",
      tool_key = input$tool_key %||% cdc_wonder_goal_default_tool(input$goal %||% "mortality_trend"),
      database = input$database %||% "Underlying Cause of Death, ICD-10",
      group_by = input$group_by %||% "Year",
      and_by = input$and_by %||% "Cause of Death",
      measure = input$measure %||% "Age-Adjusted Rate",
      geography = input$geography %||% "United States / State",
      year_range = input$year_range %||% "1999-2020",
      note = input$note %||% ""
    )
  })

  output$tool_selector_ui <- renderUI({
    selectInput(
      "tool_key", "官方工具类型",
      choices = cdc_wonder_tool_choices(input$goal %||% "mortality_trend"),
      selected = cdc_wonder_goal_default_tool(input$goal %||% "mortality_trend"),
      selectize = FALSE
    )
  })

  output$open_current_tool_ui <- renderUI({
    plan <- current_plan()
    tags$div(class = "official-open-box",
      external_link("打开当前官方帮助页", plan$tool$official_url[[1]], "primary-link"),
      tags$div(class = "panel-desc", plan$tool$official_url[[1]])
    )
  })

  output$plan_summary_ui <- renderUI({
    plan <- current_plan()
    tags$div(class = "soft-card",
      tags$div(class = "metric-grid",
        metric_card("推荐区域", plan$tool$area[[1]], plan$goal$title[[1]]),
        metric_card("官方工具", plan$tool$official_tool[[1]], "在 CDC WONDER 官网操作"),
        metric_card("本地输出", "记录材料", "不重算不重绘"),
        metric_card("解释边界", "聚合查询", "按官网 Notes/Caveats 引用")
      ),
      tags$br(),
      compact_table(cdc_wonder_plan_summary(plan), max_rows = 6)
    )
  })

  output$parameter_log_ui <- renderUI({
    compact_table(cdc_wonder_parameter_log(current_plan()), max_rows = 16)
  })

  output$teaching_cards_ui <- renderUI({
    cards <- cdc_wonder_teaching_cards(current_plan())
    tags$div(class = "metric-grid",
      lapply(seq_len(nrow(cards)), function(i) {
        metric_card(cards$title[[i]], cards$card[[i]], cards$body[[i]])
      })
    )
  })

  output$workflow_ui <- renderUI({
    compact_table(cdc_wonder_workflow_steps(current_plan()), max_rows = 10)
  })

  output$citation_ui <- renderUI({
    template_card("引用提醒", "按官网页面底部为准", cdc_wonder_citation_note(current_plan()))
  })
  output$methods_ui <- renderUI({
    template_card("Methods 模板", "中文草稿", cdc_wonder_methods_template(current_plan()))
  })
  output$caption_ui <- renderUI({
    template_card("图注模板", "官方图表/地图", cdc_wonder_figure_caption_template(current_plan()))
  })

  output$download_workflow <- downloadHandler(
    filename = function() paste0("cdc_wonder_official_workflow_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write_csv_excel(cdc_wonder_workflow_steps(current_plan()), file)
  )
  output$download_parameter_log <- downloadHandler(
    filename = function() paste0("cdc_wonder_parameter_log_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write_csv_excel(cdc_wonder_parameter_log(current_plan()), file)
  )
  output$download_manual <- downloadHandler(
    filename = function() paste0("cdc_wonder_teaching_manual_", format(Sys.Date(), "%Y%m%d"), ".txt"),
    content = function(file) writeLines(cdc_wonder_beginner_manual(current_plan()), file, useBytes = TRUE)
  )
  output$download_sources <- downloadHandler(
    filename = function() paste0("cdc_wonder_official_sources_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write_csv_excel(cdc_wonder_official_sources(), file)
  )
  output$download_catalog <- downloadHandler(
    filename = function() paste0("cdc_wonder_tool_catalog_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write_csv_excel(cdc_wonder_tool_catalog(), file)
  )
  output$download_assets <- downloadHandler(
    filename = function() paste0("cdc_wonder_asset_checklist_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write_csv_excel(cdc_wonder_asset_checklist(), file)
  )
  output$download_checklist <- downloadHandler(
    filename = function() paste0("cdc_wonder_reproducibility_checklist_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write_csv_excel(cdc_wonder_reproducibility_checklist(), file)
  )
  output$download_citation <- downloadHandler(
    filename = function() paste0("cdc_wonder_citation_note_", format(Sys.Date(), "%Y%m%d"), ".txt"),
    content = function(file) writeLines(cdc_wonder_citation_note(current_plan()), file, useBytes = TRUE)
  )
  output$download_methods <- downloadHandler(
    filename = function() paste0("cdc_wonder_methods_caption_template_", format(Sys.Date(), "%Y%m%d"), ".txt"),
    content = function(file) writeLines(c(cdc_wonder_methods_template(current_plan()), "", cdc_wonder_figure_caption_template(current_plan())), file, useBytes = TRUE)
  )
  output$download_project_summary <- downloadHandler(
    filename = function() paste0("cdc_wonder_project_summary_", format(Sys.Date(), "%Y%m%d"), ".txt"),
    content = function(file) writeLines(cdc_wonder_project_summary(current_plan()), file, useBytes = TRUE)
  )
  output$download_query_log <- downloadHandler(
    filename = function() paste0("cdc_wonder_query_log_template_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write_csv_excel(cdc_wonder_query_log_template(), file)
  )
  output$download_report_outline <- downloadHandler(
    filename = function() paste0("cdc_wonder_report_outline_", format(Sys.Date(), "%Y%m%d"), ".txt"),
    content = function(file) writeLines(cdc_wonder_report_outline(), file, useBytes = TRUE)
  )
  output$download_mistakes <- downloadHandler(
    filename = function() paste0("cdc_wonder_common_mistakes_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write_csv_excel(cdc_wonder_common_mistakes(), file)
  )
  output$download_glossary <- downloadHandler(
    filename = function() paste0("cdc_wonder_glossary_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write_csv_excel(cdc_wonder_glossary(), file)
  )
}

shinyApp(ui, server)
