library(shiny)
library(htmltools)
requireNamespace("jsonlite", quietly = TRUE)

options(sass.cache = FALSE, shiny.maxRequestSize = 300 * 1024^2)

source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

# ---------- UI helpers ----------
metric_card <- function(label, value, sub = NULL) {
  div(class = "metric-card",
      div(class = "label", label),
      div(class = "value", value),
      if (!is.null(sub)) div(class = "sub", sub))
}

section_head <- function(title, desc = NULL) {
  div(class = "section-header",
      div(class = "section-title", title),
      if (!is.null(desc)) div(class = "section-desc", desc))
}

status_box <- function(text, type = "info") {
  div(class = paste("status-msg", type), text)
}

template_card <- function(title, tag, body) {
  div(class = "template-card",
      div(class = "template-card-head",
          h4(title), span(class = "tag", tag)),
      div(class = "template-body", body))
}

empty_state <- function(title, text) {
  div(class = "empty-state", h4(title), p(text))
}

plotly_div <- function(id, height = "480px") {
  div(class = "chart-container",
      div(id = id, style = paste0("width:100%;height:", height, ";")))
}

# ---------- Variable choices ----------
rate_choices <- c(
  "年龄调整率 (Age-Adjusted Rate)" = "adj_rate",
  "粗率 (Crude Rate)" = "crude_rate",
  "每10万人口率" = "rate_per_100k"
)

# ---------- UI ----------
ui <- fluidPage(
  tags$head(
    tags$meta(charset = "UTF-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", href = "css/theme.css?v=20260526-fullscreen"),
    tags$link(rel = "stylesheet", href = "css/layout.css?v=20260526-fullscreen"),
    tags$link(rel = "stylesheet", href = "css/components.css?v=20260526-fullscreen"),
    tags$link(rel = "stylesheet", href = "css/tables.css?v=20260526-fullscreen"),
    tags$script(src = "vendor/plotly.min.js"),
    tags$script(src = "js/charts.js"),
    tags$script(src = "js/app.js"),
    tags$style(HTML("
      html, body { margin: 0 !important; padding: 0 !important; width: 100% !important; max-width: none !important; overflow-x: hidden; }
      body > .container-fluid { padding: 0 !important; margin: 0 !important; max-width: none !important; width: 100% !important; }
      .container-fluid > .row { margin-left: 0 !important; margin-right: 0 !important; }
      .tab-content, .tabbable > .tab-content { padding: 0 !important; width: 100% !important; max-width: none !important; }
      .tab-pane, .tab-pane.active { padding: 0 !important; width: 100% !important; max-width: none !important; }
      .tabbable { margin: 0 !important; padding: 0 !important; width: 100% !important; max-width: none !important; }
      .nav-pills { margin-bottom: 0 !important; padding-left: 0 !important; padding-right: 0 !important; }
      .nav { margin: 0 !important; }
      .shiny-input-container { width: 100% !important; }
      .form-group { margin-left: 0 !important; margin-right: 0 !important; }
    "))
  ),

  # Top navigation
  div(class = "top-nav",
    div(class = "top-nav-brand",
        span(class = "brand-text", "CDC WONDER Workbench")),
    div(class = "top-nav-links", id = "main_nav")
  ),

  # Main content
  div(class = "app-container",

    # Hero (compact)
    div(class = "hero",
      div(class = "hero-content",
          div(class = "hero-title", "CDC WONDER 数据工作台"),
          div(class = "hero-subtitle",
              "CDC WONDER 导出数据 → 出版级图表 → 论文初稿。支持死亡率、出生结局和肿瘤统计。")),
    ),

    # Main tabs
    tabsetPanel(
      id = "main_tab",
      type = "pills",

      # ---- Design ----
      tabPanel("研究设计",
        div(class = "workspace-layout",
          div(class = "workspace-sidebar",
            div(class = "sidebar-section",
              div(class = "sidebar-section-title", "适用性判断"),
              div(class = "status-msg info",
                  "CDC WONDER 提供美国人口层面聚合数据。适合趋势分析、地区比较和健康差异研究。不适合个体预测或因果推断。"),
              tags$ul(style = "font-size:12px;color:#36454a;line-height:1.8;padding-left:16px;",
                tags$li(tags$strong("适合："), "死亡率趋势、地理差异、种族健康公平性"),
                tags$li(tags$strong("谨慎："), "空间回归、APC 分解、小区域估计"),
                tags$li(tags$strong("不适合："), "个体风险预测、治疗效果、临床因果"))
            )
          ),
          div(class = "workspace-main",
            section_head("研究设计", "确认数据库选择和分析边界"),
            div(class = "source-grid",
              div(class = "source-card recommended",
                  span(class = "tag", "UCD"),
                  h4("根本死因数据库"),
                  p("ICD-10 编码，州/县级死亡率，1999-至今。最常用。"),
                  tags$a("打开", href = "https://wonder.cdc.gov/ucd-icd10.html",
                         target = "_blank", class = "link-btn")),
              div(class = "source-card",
                  span(class = "tag", "NATALITY"),
                  h4("出生数据"),
                  p("孕产妇特征、出生结局、产前照护指标。"),
                  tags$a("打开", href = "https://wonder.cdc.gov/natality.html",
                         target = "_blank", class = "link-btn outline")),
              div(class = "source-card",
                  span(class = "tag", "POPULATION"),
                  h4("桥接种族人口"),
                  p("死亡率分母来源，按州/县/年龄/种族/性别。"),
                  tags$a("打开", href = "https://wonder.cdc.gov/bridged-race-population.html",
                         target = "_blank", class = "link-btn outline"))
            ),
            div(class = "card", style = "margin-top:14px;",
              div(class = "sidebar-section-title", "查询导出要点"),
              tags$ol(style = "font-size:13px;color:#36454a;line-height:2;padding-left:18px;",
                tags$li("选择数据库后，把年份放入行、死因/地区放入列"),
                tags$li("必选指标：Deaths + Population + Crude Rate + Age-Adjusted Rate"),
                tags$li("导出 Tab-delimited 或 CSV，保留原始列名和 Notes"),
                tags$li("上传到本工具后自动识别字段并进入分析"))
            )
          )
        )
      ),

      # ---- Upload ----
      tabPanel("数据上传",
        div(class = "workspace-layout",
          div(class = "workspace-sidebar",
            div(class = "sidebar-section card-input",
              div(class = "sidebar-section-title", "数据源"),
              radioButtons("data_source", NULL,
                choices = c("演示数据" = "demo", "上传文件" = "upload"),
                selected = "demo"),
              conditionalPanel(
                "input.data_source == 'demo'",
                selectInput("demo_dataset", "数据集",
                  choices = setNames(cdc_wonder_demo_catalog()$id,
                                     cdc_wonder_demo_catalog()$title),
                  selected = "mortality_core"),
                downloadButton("download_example_csv", "下载演示 CSV", class = "btn-download")
              ),
              conditionalPanel(
                "input.data_source == 'upload'",
                fileInput("cdc_file", "CDC WONDER 导出文件",
                          accept = c(".csv", ".tsv", ".txt", ".dta", ".sav", ".rds", ".xlsx", ".xls"))
              ),
              hr(style = "border-color:var(--border-soft);margin:12px 0;"),
              div(class = "sidebar-section-title", "分析配置"),
              selectInput("rate_var", "率指标", choices = rate_choices, selected = "adj_rate"),
              numericInput("min_year", "起始年份", value = 1999, min = 1968, max = 2026, step = 1),
              numericInput("max_year", "结束年份", value = 2020, min = 1968, max = 2026, step = 1),
              actionButton("run_analysis", "运行分析", class = "btn-generate")
            )
          ),
          div(class = "workspace-main",
            section_head("数据预览", "字段自动识别结果"),
            uiOutput("upload_status_ui"),
            uiOutput("auto_mapping_ui"),
            div(class = "card",
                div(class = "table-wrap", uiOutput("file_inventory_ui"))),
            div(class = "card",
                div(class = "sidebar-section-title", "前 12 行预览"),
                div(class = "table-wrap", tableOutput("data_preview"))),
            uiOutput("cleaning_report_ui")
          )
        )
      ),

      # ---- Analysis ----
      tabPanel("图表分析",
        div(class = "card", uiOutput("analysis_workspace_ui"))
      ),

      # ---- Export ----
      tabPanel("写作导出",
        div(class = "workspace-layout",
          div(class = "workspace-sidebar",
            div(class = "sidebar-section card-input",
              div(class = "sidebar-section-title", "导出"),
              downloadButton("download_manuscript", "论文模板", class = "btn-download"),
              downloadButton("download_checklist", "投稿核对表", class = "btn-download"),
              downloadButton("download_analysis_report", "分析报告", class = "btn-download"),
              downloadButton("download_resources", "资源清单", class = "btn-download")
            )
          ),
          div(class = "workspace-main",
            section_head("论文写作材料", "基于分析结果自动生成，投稿前需逐项复核"),
            uiOutput("abstract_template_ui"),
            uiOutput("methods_template_ui"),
            uiOutput("results_template_ui"),
            uiOutput("discussion_template_ui"),
            div(class = "card",
                div(class = "sidebar-section-title", "投稿核对表"),
                div(class = "table-wrap", tableOutput("checklist_table")))
          )
        )
      )
    )
  )
)

# ---------- Server ----------
server <- function(input, output, session) {
  analysis_error <- reactiveVal(NULL)

  # Raw data
  raw_data <- reactive({
    if (identical(input$data_source, "upload")) {
      req(input$cdc_file)
      read_cdc_wonder_file(input$cdc_file$datapath, input$cdc_file$name)
    } else {
      demo_id <- input$demo_dataset %||% "mortality_core"
      standardize_cdc_wonder_data(make_demo_cdc_wonder(demo_id))
    }
  })

  observe({
    d <- raw_data()
    yrs <- sort(unique(d$year[is.finite(d$year)]))
    if (length(yrs) > 0) {
      updateNumericInput(session, "min_year", value = min(yrs))
      updateNumericInput(session, "max_year", value = max(yrs))
    }
  })

  # Analysis result
  result <- reactive({
    d <- raw_data()
    if (!is.null(input$min_year) && is.finite(input$min_year))
      d <- d[is.na(d$year) | d$year >= input$min_year, , drop = FALSE]
    if (!is.null(input$max_year) && is.finite(input$max_year))
      d <- d[is.na(d$year) | d$year <= input$max_year, , drop = FALSE]
    tryCatch({
      analysis_error(NULL)
      analyze_cdc_wonder(d, topic = "mortality_trend", rate_var = input$rate_var %||% "adj_rate")
    }, error = function(err) {
      analysis_error(conditionMessage(err))
      NULL
    })
  })

  observeEvent(input$run_analysis, {
    r <- result()
    if (is.null(r)) {
      showNotification("分析失败，请检查数据格式。", type = "error", duration = 4)
    } else {
      showNotification(paste0("完成：", r$clean$records_n, " 个分析单元"), type = "message", duration = 3)
      send_plotly_data(session, r)
    }
  }, ignoreInit = TRUE)

  # Send Plotly data to frontend
  send_plotly_data <- function(session, r) {
    d <- r$clean$analysis
    # Trend
    if (any(is.finite(d$year))) {
      d_yr <- metric_by(d[is.finite(d$year), , drop = FALSE], "year")
      d_yr$year <- as.numeric(d_yr$year)
      d_yr <- d_yr[order(d_yr$year), , drop = FALSE]
      if (nrow(d_yr) >= 2) {
        session$sendCustomMessage("cdc_trend", list(
          years = d_yr$year,
          values = d_yr$metric_value,
          title = paste0(r$clean$metric_kind_label, " Annual Trend, ", cdc_wonder_year_label(r$clean)),
          y_label = metric_axis_title(r$clean),
          metric_label = r$clean$metric_label
        ))
      }
      # Multi-trend
      causes <- names(sort(table(d$cause), decreasing = TRUE))
      causes <- causes[!causes %in% c("Unknown", "Other")]
      causes <- head(causes, 6)
      if (length(causes) >= 2) {
        series <- lapply(causes, function(cc) {
          one <- d[as.character(d$cause) == cc & is.finite(d$year), , drop = FALSE]
          yr <- metric_by(one, "year")
          yr$year <- as.numeric(yr$year)
          yr <- yr[order(yr$year), , drop = FALSE]
          list(name = cc, years = yr$year, values = yr$metric_value)
        })
        session$sendCustomMessage("cdc_multi_trend", list(
          series = series,
          title = "Cause-Specific Trends",
          y_label = metric_axis_title(r$clean)
        ))
      }
    }
    # Ranking
    rank_var <- if (r$clean$n_causes > 1) "cause" else "state"
    agg <- metric_by(d, rank_var)
    names(agg)[names(agg) == rank_var] <- "label_group"
    agg <- agg[is.finite(agg$metric_value), , drop = FALSE]
    agg <- agg[order(agg$metric_value, decreasing = TRUE), , drop = FALSE]
    agg <- head(agg, 15)
    if (nrow(agg) > 0) {
      session$sendCustomMessage("cdc_ranking", list(
        labels = agg$label_group,
        values = agg$metric_value,
        title = paste0(r$clean$metric_kind_label, " Ranking"),
        x_label = metric_axis_title(r$clean)
      ))
    }
    # Forest (race)
    send_forest_data(session, r, "race", "cdc_forest_race")
    send_forest_data(session, r, "sex", "cdc_forest_sex")
    # Heatmap
    if (any(is.finite(d$year)) && r$clean$n_causes > 1) {
      causes_h <- names(sort(table(d$cause), decreasing = TRUE))
      causes_h <- causes_h[!causes_h %in% c("Unknown", "Other")]
      causes_h <- head(causes_h, 10)
      if (length(causes_h) >= 2) {
        years_all <- sort(unique(d$year[is.finite(d$year)]))
        z_matrix <- lapply(causes_h, function(cc) {
          one <- d[as.character(d$cause) == cc & is.finite(d$year), , drop = FALSE]
          yr <- metric_by(one, "year")
          yr$year <- as.numeric(yr$year)
          vals <- rep(NA_real_, length(years_all))
          for (i in seq_along(years_all)) {
            hit <- yr$metric_value[yr$year == years_all[i]]
            if (length(hit) > 0) vals[i] <- hit[1]
          }
          vals
        })
        session$sendCustomMessage("cdc_heatmap", list(
          z = z_matrix, x = as.character(years_all), y = causes_h,
          title = "Year x Cause Heatmap"
        ))
      }
    }
    # Age gradient
    if ("age_group" %in% names(d) && any(!is.na(d$age_group))) {
      has_sex <- "sex" %in% names(d) && any(!is.na(d$sex))
      if (has_sex) {
        by_sex <- lapply(c("Male", "Female"), function(sx) {
          one <- d[!is.na(d$age_group) & as.character(d$sex) == sx, , drop = FALSE]
          agg <- metric_by(one, "age_group")
          list(name = sx, values = agg$metric_value)
        })
        age_groups <- levels(d$age_group)
        age_groups <- age_groups[age_groups %in% unique(as.character(d$age_group[!is.na(d$age_group)]))]
        session$sendCustomMessage("cdc_age", list(
          age_groups = age_groups, by_sex = by_sex,
          title = "Age-Specific Rates by Sex", y_label = metric_axis_title(r$clean)
        ))
      } else {
        agg <- metric_by(d[!is.na(d$age_group), , drop = FALSE], "age_group")
        session$sendCustomMessage("cdc_age", list(
          age_groups = as.character(agg$age_group), values = agg$metric_value,
          title = "Age-Specific Rates", y_label = metric_axis_title(r$clean)
        ))
      }
    }
  }

  send_forest_data <- function(session, r, group_var, msg_type) {
    d <- r$clean$analysis
    if (!group_var %in% names(d)) return()
    d$group <- as.character(d[[group_var]])
    groups <- names(sort(table(d$group), decreasing = TRUE))
    groups <- groups[!groups %in% c("Unknown", "Other")]
    groups <- head(groups, 10)
    if (length(groups) < 2) return()
    ref <- groups[[1]]
    ref_data <- d[d$group == ref, , drop = FALSE]
    ref_metric <- metric_value_for(ref_data)
    ref_events <- max(metric_total(ref_data), 1, na.rm = TRUE)
    rows <- lapply(groups, function(g) {
      one <- d[d$group == g, , drop = FALSE]
      metric <- metric_value_for(one)
      events <- max(metric_total(one), 1, na.rm = TRUE)
      ratio <- if (is.finite(ref_metric) && ref_metric > 0) metric / ref_metric else NA_real_
      se <- if (is.finite(ratio) && ratio > 0) sqrt(1 / events + 1 / ref_events) else NA_real_
      low <- if (is.finite(se)) exp(log(ratio) - 1.96 * se) else ratio
      high <- if (is.finite(se)) exp(log(ratio) + 1.96 * se) else ratio
      list(group = g, ratio = ratio, low = max(0.1, low), high = high)
    })
    valid <- Filter(function(x) is.finite(x$ratio) && x$low > 0, rows)
    if (length(valid) < 2) return()
    session$sendCustomMessage(msg_type, list(
      groups = vapply(valid, function(x) x$group, character(1)),
      ratios = vapply(valid, function(x) x$ratio, numeric(1)),
      lows = vapply(valid, function(x) x$low, numeric(1)),
      highs = vapply(valid, function(x) x$high, numeric(1)),
      title = paste0("Rate Ratio by ", cdc_wonder_field_label(group_var), " (ref: ", ref, ")")
    ))
  }

  # ---- Upload tab outputs ----
  output$upload_status_ui <- renderUI({
    err <- analysis_error()
    if (!is.null(err)) return(status_box(paste("Error:", err), "error"))
    NULL
  })

  output$auto_mapping_ui <- renderUI({
    d <- raw_data()
    status_box(
      paste0(format(nrow(d), big.mark = ","), " records | ",
             cdc_year_range_label(d$year), " | ",
             length(unique(d$state)), " regions | ",
             length(unique(d$cause)), " causes"),
      "success")
  })

  output$file_inventory_ui <- renderUI({
    tags$table(class = "table",
      tags$thead(tags$tr(
        tags$th("Field"), tags$th("Label"), tags$th("Unique"), tags$th("Missing"), tags$th("Range/Examples"))),
      tags$tbody(
        lapply(seq_len(nrow(cdc_wonder_field_summary(raw_data()))), function(i) {
          row <- cdc_wonder_field_summary(raw_data())[i, ]
          tags$tr(tags$td(row[[1]]), tags$td(row[[2]]), tags$td(row[[3]]),
                  tags$td(row[[4]]), tags$td(row[[5]]))
        })
      )
    )
  })

  output$cleaning_report_ui <- renderUI({
    r <- result()
    if (is.null(r)) return(NULL)
    div(class = "card", style = "margin-top:14px;",
      div(class = "metric-grid",
        metric_card("导出单元", format(r$clean$raw_n, big.mark = ",")),
        metric_card("分析单元", format(r$clean$records_n, big.mark = ",")),
        metric_card("年份", cdc_wonder_year_label(r$clean)),
        metric_card(r$clean$event_label, format(round(r$clean$total_events), big.mark = ","))
      ),
      div(class = "download-row",
        downloadButton("download_clean_data", "清洗数据 CSV", class = "btn-download"),
        downloadButton("download_clean_report", "清洗报告", class = "btn-download"),
        actionButton("go_results", "查看图表", class = "btn-primary", style = "width:100%;min-height:40px;")
      )
    )
  })

  output$data_preview <- renderTable({
    r <- result()
    if (is.null(r)) return(head(raw_data(), 12))
    head(r$clean$analysis, 12)
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")

  observeEvent(input$go_results, {
    updateTabsetPanel(session, "main_tab", selected = "图表分析")
    r <- result()
    if (!is.null(r)) send_plotly_data(session, r)
  }, ignoreInit = TRUE)

  # ---- Analysis workspace ----
  output$analysis_workspace_ui <- renderUI({
    r <- result()
    if (is.null(r))
      return(empty_state("等待数据", "上传文件或使用演示数据后点击「运行分析」"))
    tagList(
      div(class = "metric-grid",
        metric_card("分析单元", format(r$clean$records_n, big.mark = ","), "有效记录"),
        metric_card("年份", cdc_wonder_year_label(r$clean), r$clean$metric_label),
        metric_card(r$clean$event_label, format(round(r$clean$total_events), big.mark = ","),
                    paste0(r$clean$n_states, " regions")),
        metric_card("排除", format(r$clean$suppressed_n, big.mark = ","), "抑制/缺失")
      ),
      div(class = "download-row", style = "margin-bottom:14px;",
        downloadButton("download_clean_data_main", "数据 CSV", class = "btn-download"),
        downloadButton("download_analysis_report_main", "分析报告", class = "btn-download"),
        downloadButton("download_all_figures", "全部图表 PNG", class = "btn-download")
      ),
      tabsetPanel(
        id = "analysis_tab", type = "pills",

        tabPanel("趋势",
          section_head("Annual Trend"),
          div(class = "plot-wrap",
              plotOutput("trend_plot_gg", height = "440px")),
          downloadButton("download_trend", "下载趋势图 PNG", class = "btn-download"),
          hr(style = "border-color:var(--border-soft);margin:16px 0;"),
          section_head("Cause-Specific Trends"),
          div(class = "plot-wrap",
              plotOutput("multicause_plot_gg", height = "440px")),
          downloadButton("download_multicause", "下载分组趋势图 PNG", class = "btn-download"),
          hr(style = "border-color:var(--border-soft);margin:16px 0;"),
          section_head("Trend Table"),
          div(class = "table-wrap", tableOutput("trend_table")),
          downloadButton("download_trend_table", "下载趋势表 CSV", class = "btn-download")
        ),

        tabPanel("排序",
          section_head("Rate Ranking"),
          div(class = "plot-wrap",
              plotOutput("ranking_plot_gg", height = "520px")),
          downloadButton("download_ranking", "下载排序图 PNG", class = "btn-download")
        ),

        tabPanel("差异",
          section_head("Disparity by Race/Ethnicity"),
          div(class = "plot-wrap",
              plotOutput("disparity_race_plot_gg", height = "460px")),
          div(class = "table-wrap", style = "margin-top:12px;", tableOutput("disparity_race_table")),
          downloadButton("download_disparity_race", "下载种族差异图 PNG", class = "btn-download"),
          hr(style = "border-color:var(--border-soft);margin:16px 0;"),
          section_head("Disparity by Sex"),
          div(class = "plot-wrap",
              plotOutput("disparity_sex_plot_gg", height = "360px")),
          div(class = "table-wrap", style = "margin-top:12px;", tableOutput("disparity_sex_table")),
          downloadButton("download_disparity_sex", "下载性别差异图 PNG", class = "btn-download")
        ),

        tabPanel("热图",
          section_head("Year x Cause Heatmap"),
          div(class = "plot-wrap",
              plotOutput("heatmap_plot_gg", height = "480px")),
          downloadButton("download_heatmap", "下载热图 PNG", class = "btn-download")
        ),

        tabPanel("年龄",
          section_head("Age-Specific Distribution"),
          div(class = "plot-wrap",
              plotOutput("age_plot_gg", height = "440px")),
          downloadButton("download_age", "下载年龄图 PNG", class = "btn-download")
        ),

        tabPanel("地区",
          section_head("Geographic Distribution"),
          div(class = "plot-wrap",
              plotOutput("geo_plot_gg", height = "720px")),
          downloadButton("download_geo", "下载地区图 PNG", class = "btn-download")
        ),

        tabPanel("APC",
          section_head("Annual Percent Change"),
          div(class = "plot-wrap",
              plotOutput("apc_plot_gg", height = "480px")),
          downloadButton("download_apc", "下载 APC 图 PNG", class = "btn-download"),
          hr(style = "border-color:var(--border-soft);margin:16px 0;"),
          section_head("Lollipop Ranking"),
          div(class = "plot-wrap",
              plotOutput("lollipop_plot_gg", height = "480px")),
          downloadButton("download_lollipop", "下载 Lollipop 图 PNG", class = "btn-download"),
          hr(style = "border-color:var(--border-soft);margin:16px 0;"),
          section_head("State-Level Distribution"),
          div(class = "plot-wrap",
              plotOutput("state_dist_plot_gg", height = "420px")),
          downloadButton("download_state_dist", "下载分布图 PNG", class = "btn-download")
        ),

        tabPanel("质控",
          section_head("Data Flow"),
          div(class = "plot-wrap", plotOutput("flow_plot_gg", height = "560px")),
          downloadButton("download_flow", "下载流程图 PNG", class = "btn-download"),
          hr(style = "border-color:var(--border-soft);margin:16px 0;"),
          section_head("Variable Completeness"),
          div(class = "plot-wrap", plotOutput("completeness_plot_gg", height = "420px")),
          downloadButton("download_completeness", "下载完整性图 PNG", class = "btn-download"),
          hr(style = "border-color:var(--border-soft);margin:16px 0;"),
          section_head("Table 1"),
          div(class = "table-wrap", tableOutput("table1")),
          downloadButton("download_table1", "下载 Table 1 CSV", class = "btn-download")
        )
      )
    )
  })

  # ---- ggplot2 renders (publication-grade) ----
  output$trend_plot_gg <- renderPlot(draw_trend_plot(result(), preview = TRUE), res = 110)
  output$multicause_plot_gg <- renderPlot(draw_multicause_trend_plot(result(), preview = TRUE), res = 110)
  output$ranking_plot_gg <- renderPlot(draw_cause_ranking_plot(result(), preview = TRUE), res = 110)
  output$disparity_race_plot_gg <- renderPlot(draw_disparity_forest_plot(result(), "race", preview = TRUE), res = 110)
  output$disparity_sex_plot_gg <- renderPlot(draw_disparity_forest_plot(result(), "sex", preview = TRUE), res = 110)
  output$heatmap_plot_gg <- renderPlot(draw_heatmap_plot(result(), preview = TRUE), res = 110)
  output$age_plot_gg <- renderPlot(draw_age_gradient_plot(result(), preview = TRUE), res = 110)
  output$geo_plot_gg <- renderPlot(draw_geographic_heatmap(result(), preview = TRUE), res = 100)
  output$flow_plot_gg <- renderPlot(draw_cdc_flow_plot(result()), res = 110)
  output$completeness_plot_gg <- renderPlot(draw_completeness_plot(result(), preview = TRUE), res = 110)
  output$lollipop_plot_gg <- renderPlot(draw_lollipop_plot(result(), preview = TRUE), res = 110)
  output$apc_plot_gg <- renderPlot(draw_apc_slope_plot(result(), preview = TRUE), res = 110)
  output$state_dist_plot_gg <- renderPlot(draw_state_distribution_plot(result(), preview = TRUE), res = 110)

  # Tables
  compact_tbl <- function(expr) renderTable(expr, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")
  output$table1 <- compact_tbl(result()$table1)
  output$trend_table <- compact_tbl(result()$trend_table)
  output$disparity_race_table <- compact_tbl(result()$disparity_race)
  output$disparity_sex_table <- compact_tbl(result()$disparity_sex)

  # ---- Writing tab ----
  output$abstract_template_ui <- renderUI({
    paper <- result()$paper
    tagList(
      template_card("Title", "标题", paper$title),
      template_card("Abstract", "结构式摘要", paste(paper$abstract, collapse = "\n\n"))
    )
  })
  output$methods_template_ui <- renderUI(
    template_card("Methods", "CDC WONDER 生态学研究", paste(result()$paper$methods, collapse = "\n\n")))
  output$results_template_ui <- renderUI(
    template_card("Results", "数据驱动", paste(result()$paper$results, collapse = "\n\n")))
  output$discussion_template_ui <- renderUI(
    template_card("Discussion", "需人工润色", paste(result()$paper$discussion, collapse = "\n\n")))
  output$checklist_table <- compact_tbl(cdc_wonder_submission_checklist())

  # ---- Downloads ----
  output$download_example_csv <- downloadHandler(
    filename = function() "cdc_wonder_demo.csv",
    content = function(file) write_csv_excel(make_demo_cdc_wonder(input$demo_dataset %||% "mortality_core"), file))

  output$download_clean_data <- downloadHandler(
    filename = function() "cdc_wonder_analysis.csv",
    content = function(file) write_csv_excel(result()$clean$analysis, file))
  output$download_clean_data_main <- downloadHandler(
    filename = function() "cdc_wonder_analysis.csv",
    content = function(file) write_csv_excel(result()$clean$analysis, file))

  output$download_clean_report <- downloadHandler(
    filename = function() "cdc_wonder_cleaning_report.txt",
    content = function(file) writeLines(cleaning_report_lines(result()), file, useBytes = TRUE))

  output$download_analysis_report <- downloadHandler(
    filename = function() "cdc_wonder_analysis_report.txt",
    content = function(file) writeLines(analysis_report_lines(result()), file, useBytes = TRUE))
  output$download_analysis_report_main <- downloadHandler(
    filename = function() "cdc_wonder_analysis_report.txt",
    content = function(file) writeLines(analysis_report_lines(result()), file, useBytes = TRUE))

  output$download_table1 <- downloadHandler(
    filename = function() "cdc_wonder_table1.csv",
    content = function(file) write_csv_excel(result()$table1, file))

  output$download_trend_table <- downloadHandler(
    filename = function() "cdc_wonder_trend_table.csv",
    content = function(file) write_csv_excel(result()$trend_table, file))

  output$download_manuscript <- downloadHandler(
    filename = function() "cdc_wonder_manuscript.txt",
    content = function(file) writeLines(manuscript_text_lines(result()), file, useBytes = TRUE))

  output$download_checklist <- downloadHandler(
    filename = function() "cdc_wonder_checklist.csv",
    content = function(file) write_csv_excel(cdc_wonder_submission_checklist(), file))

  output$download_resources <- downloadHandler(
    filename = function() "cdc_wonder_resources.csv",
    content = function(file) write_csv_excel(cdc_wonder_resource_catalog(), file))

  # Figure downloads
  make_fig_handler <- function(draw_fn, w = 3600, h = 2400, ...) {
    downloadHandler(
      filename = function() paste0("cdc_wonder_figure_", format(Sys.time(), "%H%M%S"), ".png"),
      content = function(file) {
        open_plot_device(file, width = w, height = h, res = 400)
        draw_fn(result(), ...)
        dev.off()
      })
  }
  output$download_trend <- make_fig_handler(draw_trend_plot, 3900, 2500)
  output$download_multicause <- make_fig_handler(draw_multicause_trend_plot, 4200, 2500)
  output$download_ranking <- make_fig_handler(draw_cause_ranking_plot, 4200, 2500)
  output$download_disparity_race <- make_fig_handler(function(r, ...) draw_disparity_forest_plot(r, "race"), 3700, 2500)
  output$download_disparity_sex <- make_fig_handler(function(r, ...) draw_disparity_forest_plot(r, "sex"), 3700, 1800)
  output$download_heatmap <- make_fig_handler(draw_heatmap_plot, 4200, 2500)
  output$download_age <- make_fig_handler(draw_age_gradient_plot, 3700, 2300)
  output$download_geo <- make_fig_handler(draw_geographic_heatmap, 3700, 3600)
  output$download_flow <- make_fig_handler(draw_cdc_flow_plot, 3600, 2500)
  output$download_completeness <- make_fig_handler(draw_completeness_plot, 3600, 2000)
  output$download_lollipop <- make_fig_handler(draw_lollipop_plot, 3600, 2400)
  output$download_apc <- make_fig_handler(draw_apc_slope_plot, 3600, 2400)
  output$download_state_dist <- make_fig_handler(draw_state_distribution_plot, 3000, 2400)

  output$download_all_figures <- downloadHandler(
    filename = function() "cdc_wonder_figures.zip",
    content = function(file) {
      tmpdir <- tempdir()
      figs <- list(
        list("trend.png", draw_trend_plot, 3900, 2500),
        list("multicause_trend.png", draw_multicause_trend_plot, 4200, 2500),
        list("ranking.png", draw_cause_ranking_plot, 4200, 2500),
        list("disparity_race.png", function(r, ...) draw_disparity_forest_plot(r, "race"), 3700, 2500),
        list("disparity_sex.png", function(r, ...) draw_disparity_forest_plot(r, "sex"), 3700, 1800),
        list("heatmap.png", draw_heatmap_plot, 4200, 2500),
        list("age_gradient.png", draw_age_gradient_plot, 3700, 2300),
        list("geographic.png", draw_geographic_heatmap, 3700, 3600),
        list("flow.png", draw_cdc_flow_plot, 3600, 2500),
        list("completeness.png", draw_completeness_plot, 3600, 2000),
        list("lollipop.png", draw_lollipop_plot, 3600, 2400),
        list("apc_slope.png", draw_apc_slope_plot, 3600, 2400),
        list("state_distribution.png", draw_state_distribution_plot, 3000, 2400)
      )
      paths <- vapply(figs, function(f) {
        p <- file.path(tmpdir, f[[1]])
        tryCatch({
          open_plot_device(p, width = f[[3]], height = f[[4]], res = 400)
          f[[2]](result())
          dev.off()
          p
        }, error = function(e) "")
      }, character(1))
      paths <- paths[nzchar(paths)]
      zip(file, paths, flags = "-j")
    })

  # Auto-send plotly data on first load
  observe({
    r <- result()
    if (!is.null(r)) send_plotly_data(session, r)
  })
}

shinyApp(ui, server)
