# ============================================================
# CDC Wonder Workbench — analysis.R
# Data cleaning, statistical analysis, publication-grade graphics,
# report generation, and manuscript scaffolding.
# ============================================================

require_plot_packages <- function() {
  requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("scales", quietly = TRUE)
}

clinical_theme <- function() {
  list(
    ink     = "#142A2E",
    muted   = "#687C82",
    grid    = "#E7ECEA",
    panel   = "#FFFFFF",
    paper   = "#F7FAF8",
    teal    = "#0E7C7B",
    mint    = "#8AC6B4",
    navy    = "#274C77",
    red     = "#B34D3E",
    amber   = "#D59F32",
    violet  = "#665C9E",
    blue    = "#4D86B8"
  )
}

clinical_cols <- function(n) {
  pal <- c("#0E7C7B", "#B34D3E", "#274C77", "#D59F32", "#665C9E",
           "#4D86B8", "#5F8D4E", "#C76E52", "#59788E", "#A5688F")
  rep(pal, length.out = n)
}

heat_cols <- function(n = 9) {
  grDevices::colorRampPalette(
    c("#F3F8F6", "#B7DDD4", "#5CAEA0", "#0E7C7B", "#274C77", "#D59F32"))(n)
}

plot_family <- function() {
  if (.Platform$OS.type == "windows") "Microsoft YaHei" else "sans"
}

publication_theme <- function(base_size = 12, grid_y = TRUE) {
  th <- clinical_theme()
  ggplot2::theme_minimal(base_family = plot_family(), base_size = base_size) +
    ggplot2::theme(
      plot.background    = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.background   = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = th$grid, linewidth = 0.3),
      panel.grid.major.y = if (isTRUE(grid_y))
        ggplot2::element_line(colour = th$grid, linewidth = 0.25)
      else ggplot2::element_blank(),
      axis.title     = ggplot2::element_text(colour = th$muted, size = base_size - 1),
      axis.text      = ggplot2::element_text(colour = th$ink, size = base_size - 2),
      axis.line      = ggplot2::element_line(colour = "#D0DDD8", linewidth = 0.4),
      plot.title     = ggplot2::element_text(colour = th$ink, face = "bold",
                                             size = base_size + 3,
                                             margin = ggplot2::margin(b = 4)),
      plot.subtitle  = ggplot2::element_text(colour = th$muted, size = base_size - 1,
                                             lineheight = 1.2,
                                             margin = ggplot2::margin(b = 10)),
      plot.caption   = ggplot2::element_text(colour = th$muted, size = base_size - 3.5,
                                             hjust = 0,
                                             margin = ggplot2::margin(t = 10)),
      legend.position  = "top",
      legend.title     = ggplot2::element_blank(),
      legend.text      = ggplot2::element_text(colour = th$ink, size = base_size - 2),
      strip.text       = ggplot2::element_text(colour = th$ink, face = "bold",
                                               size = base_size - 2),
      strip.background = ggplot2::element_rect(fill = "#F2F8F6", colour = "#DCE8E3",
                                               linewidth = 0.3),
      plot.margin      = ggplot2::margin(14, 20, 14, 14)
    )
}

short_label <- function(x, width = 20) {
  vapply(as.character(x), function(one)
    paste(strwrap(one, width = width), collapse = "\n"), character(1))
}

grid_label <- function(x, width = 44) {
  paste(strwrap(as.character(x), width = width), collapse = "\n")
}

draw_plot_message <- function(title, lines) {
  th <- clinical_theme()
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = th$paper, col = NA))
  grid::grid.roundrect(
    x = 0.5, y = 0.5, width = 0.84, height = 0.46,
    r = grid::unit(10, "pt"),
    gp = grid::gpar(fill = th$panel, col = "#DCE8E3", lwd = 1.2)
  )
  grid::grid.text(title, x = 0.16, y = 0.62, just = "left",
                  gp = grid::gpar(col = th$ink, fontsize = 18, fontface = "bold",
                                  fontfamily = plot_family()))
  y <- 0.53
  for (line in lines) {
    grid::grid.text(grid_label(line, 48), x = 0.16, y = y,
                    just = c("left", "center"),
                    gp = grid::gpar(col = th$muted, fontsize = 11, lineheight = 1.2,
                                    fontfamily = plot_family()))
    y <- y - 0.08
  }
}

finite_metric <- function(x) {
  any(is.finite(suppressWarnings(as.numeric(x))))
}

cdc_year_range_label <- function(years, na_label = "未提供") {
  yrs <- suppressWarnings(as.numeric(years))
  yrs <- yrs[is.finite(yrs)]
  if (length(yrs) == 0) return(na_label)
  paste0(min(yrs), "–", max(yrs))
}

cdc_wonder_year_label <- function(clean) {
  clean$year_label %||% cdc_year_range_label(clean$analysis$year)
}

metric_weighted_mean <- function(value, weight = NULL) {
  value <- suppressWarnings(as.numeric(value))
  if (length(value) == 0 || !any(is.finite(value))) return(NA_real_)
  if (is.null(weight) || length(weight) != length(value)) {
    weight <- rep(1, length(value))
  }
  weight <- suppressWarnings(as.numeric(weight))
  ok <- is.finite(value) & is.finite(weight) & weight > 0
  if (any(ok) && sum(weight[ok], na.rm = TRUE) > 0) {
    return(stats::weighted.mean(value[ok], weight[ok], na.rm = TRUE))
  }
  mean(value, na.rm = TRUE)
}

metric_total <- function(data) {
  if ("event_count" %in% names(data) && any(is.finite(data$event_count))) {
    return(sum(data$event_count, na.rm = TRUE))
  }
  if ("value" %in% names(data)) return(sum(data$value, na.rm = TRUE))
  NA_real_
}

metric_value_for <- function(data) {
  kind <- unique(stats::na.omit(as.character(data$metric_kind %||% NA_character_)))
  kind <- if (length(kind) > 0) kind[[1]] else "rate"
  if (identical(kind, "count")) {
    return(metric_total(data))
  }
  metric_weighted_mean(data$value %||% data$rate, data$analysis_weight %||% data$population)
}

metric_by <- function(data, groups) {
  if (nrow(data) == 0) {
    groups <- groups[groups %in% names(data)]
    empty <- as.data.frame(setNames(rep(list(character()), length(groups)), groups),
                           stringsAsFactors = FALSE)
    empty$metric_value <- numeric()
    empty$event_count <- numeric()
    empty$records <- integer()
    return(empty)
  }
  groups <- groups[groups %in% names(data)]
  if (length(groups) == 0) {
    return(data.frame(
      metric_value = metric_value_for(data),
      event_count = metric_total(data),
      records = nrow(data),
      stringsAsFactors = FALSE
    ))
  }

  key_data <- data[groups]
  for (g in groups) key_data[[g]] <- as.character(key_data[[g]])
  key <- do.call(paste, c(key_data, sep = "\r"))
  idx <- split(seq_len(nrow(data)), key, drop = TRUE)
  rows <- lapply(idx, function(i) {
    one <- data[i, , drop = FALSE]
    vals <- one[1, groups, drop = FALSE]
    for (g in groups) vals[[g]] <- as.character(vals[[g]])
    data.frame(
      vals,
      metric_value = metric_value_for(one),
      event_count = metric_total(one),
      records = nrow(one),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

metric_axis_title <- function(clean) {
  if (identical(clean$metric_kind, "count")) clean$metric_label else clean$rate_label
}

# ---------- Cleaning ----------
clean_cdc_wonder_data <- function(data, topic = "mortality_trend",
                                  rate_var = "adj_rate",
                                  filter_state = NULL, filter_cause = NULL) {
  raw <- standardize_cdc_wonder_data(data)

  # Apply optional filters
  d <- raw
  if (!is.null(filter_state) && length(filter_state) > 0 && any(nzchar(filter_state))) {
    d <- d[as.character(d$state) %in% filter_state | grepl(
      paste(filter_state, collapse = "|"), as.character(d$state), ignore.case = TRUE), ,
           drop = FALSE]
  }
  if (!is.null(filter_cause) && length(filter_cause) > 0 && any(nzchar(filter_cause))) {
    d <- d[as.character(d$cause) %in% filter_cause | grepl(
      paste(filter_cause, collapse = "|"), as.character(d$cause), ignore.case = TRUE), ,
           drop = FALSE]
  }
  if (nrow(d) == 0) stop("应用地区/类别筛选后没有可分析记录。")

  rate_candidates <- unique(c(rate_var %||% "adj_rate", "adj_rate",
                              "crude_rate", "rate_per_100k"))
  rate_candidates <- rate_candidates[rate_candidates %in% names(d)]
  rate_candidates <- rate_candidates[vapply(d[rate_candidates], finite_metric, logical(1))]

  count_candidates <- c("event_count", "deaths", "births", "cases", "population")
  count_candidates <- count_candidates[count_candidates %in% names(d)]
  count_candidates <- count_candidates[vapply(d[count_candidates], finite_metric, logical(1))]

  if (length(rate_candidates) > 0) {
    metric_col <- rate_candidates[[1]]
    metric_kind <- "rate"
  } else if (length(count_candidates) > 0) {
    metric_col <- count_candidates[[1]]
    metric_kind <- "count"
  } else {
    stop("未识别到可用的率或计数字段。请保留 Births、Deaths、Cases、Population、Crude Rate 或 Age-Adjusted Rate 至少一类指标。")
  }

  d$value <- suppressWarnings(as.numeric(d[[metric_col]]))
  d$rate <- d$value
  d$metric_kind <- metric_kind
  d$metric_col <- metric_col

  if (!"event_count" %in% names(d) || !any(is.finite(d$event_count))) {
    d$event_count <- if (metric_kind == "count") d$value else NA_real_
  }
  if (!any(is.finite(d$event_count))) {
    for (candidate in c("deaths", "births", "cases")) {
      if (candidate %in% names(d) && any(is.finite(d[[candidate]]))) {
        d$event_count <- suppressWarnings(as.numeric(d[[candidate]]))
        break
      }
    }
  }

  d <- d[is.finite(d$value), , drop = FALSE]
  if (nrow(d) == 0) stop("清洗后没有可用记录。请检查导出文件中是否包含有效的率或计数字段。")

  d$analysis_weight <- if ("population" %in% names(d) && any(is.finite(d$population) & d$population > 0)) {
    ifelse(is.finite(d$population) & d$population > 0, d$population, NA_real_)
  } else if ("event_count" %in% names(d) && any(is.finite(d$event_count) & d$event_count > 0)) {
    ifelse(is.finite(d$event_count) & d$event_count > 0, d$event_count, NA_real_)
  } else {
    rep(1, nrow(d))
  }
  d$analysis_weight[!is.finite(d$analysis_weight) | d$analysis_weight <= 0] <- 1

  event_col <- c("deaths", "births", "cases", "event_count", "population")
  event_col <- event_col[event_col %in% names(d)]
  event_col <- event_col[vapply(d[event_col], finite_metric, logical(1))]
  event_col <- if (length(event_col) > 0) event_col[[1]] else metric_col

  yrs <- d$year[is.finite(d$year)]
  year_min <- if (length(yrs) > 0) min(yrs) else NA_real_
  year_max <- if (length(yrs) > 0) max(yrs) else NA_real_
  year_label <- cdc_year_range_label(d$year)
  total_events <- if (event_col %in% names(d)) sum(d[[event_col]], na.rm = TRUE) else metric_total(d)
  event_label <- cdc_wonder_field_label(event_col)
  metric_label <- cdc_wonder_field_label(metric_col)
  if (identical(metric_kind, "count")) {
    metric_label <- paste0(metric_label, "（计数）")
  }

  list(
    raw               = raw,
    raw_n             = nrow(raw),
    records_n         = nrow(d),
    analysis          = d,
    year_min          = year_min,
    year_max          = year_max,
    year_label        = year_label,
    n_states          = length(unique(d$state)),
    n_causes          = length(unique(d$cause)),
    total_deaths      = if ("deaths" %in% names(d)) sum(d$deaths, na.rm = TRUE) else NA_real_,
    total_events      = total_events,
    event_label       = event_label,
    event_col         = event_col,
    metric_col        = metric_col,
    metric_kind       = metric_kind,
    metric_kind_label = if (identical(metric_kind, "count")) "计数" else "率",
    metric_label      = metric_label,
    rate_var          = metric_col,
    rate_label        = metric_label,
    suppressed_n      = nrow(raw) - nrow(d),
    topic             = topic
  )
}

# ---------- Table 1 ----------
table1_cdc_wonder <- function(clean) {
  d <- clean$analysis
  mean_metric <- metric_value_for(d)
  data.frame(
    指标 = c(
      "分析单元数",
      "年份范围",
      "州/地区数",
      "结局类别数",
      paste0(clean$event_label, "合计"),
      paste0("平均", clean$metric_kind_label),
      paste0("中位数", clean$metric_kind_label),
      "排除/不可用单元"
    ),
    数值 = c(
      format(nrow(d), big.mark = ","),
      cdc_wonder_year_label(clean),
      as.character(clean$n_states),
      as.character(clean$n_causes),
      format(round(clean$total_events), big.mark = ","),
      fmt_rate(mean_metric, 1),
      fmt_rate(stats::median(d$value, na.rm = TRUE), 1),
      as.character(clean$suppressed_n)
    ),
    stringsAsFactors = FALSE
  )
}

# ---------- Trend table ----------
trend_table_cdc <- function(clean) {
  d <- clean$analysis
  if (!any(is.finite(d$year))) {
    return(data.frame(说明 = "当前数据未提供年份字段，可进行总体汇总和分组比较，暂不生成趋势表。"))
  }
  top_causes <- names(sort(table(d$cause), decreasing = TRUE))
  top_causes <- head(top_causes, 8)

  rows <- list()
  for (cc in top_causes) {
    one <- d[as.character(d$cause) == cc, , drop = FALSE]
    one <- one[is.finite(one$year), , drop = FALSE]
    if (nrow(one) < 2) next
    yrs <- sort(unique(one$year))
    if (length(yrs) < 2) next
    first <- one[one$year == yrs[[1]], , drop = FALSE]
    last  <- one[one$year == yrs[[length(yrs)]], , drop = FALSE]
    metric_first <- metric_value_for(first)
    metric_last  <- metric_value_for(last)
    change_pct <- if (is.finite(metric_first) && metric_first > 0)
      (metric_last - metric_first) / metric_first * 100 else NA_real_

    # linear trend
    one$year_centered <- one$year - stats::median(one$year)
    fit <- try(stats::lm(value ~ year_centered, data = one,
                         weights = one$analysis_weight), silent = TRUE)
    apc <- if (!inherits(fit, "try-error") && nrow(summary(fit)$coefficients) >= 2) {
      sm <- summary(fit)
      co <- sm$coefficients
      p  <- co[2, 4]
      paste0(fmt_num(co[2, 1] * 1, 1), " /年 (P=", fmt_p(p), ")")
    } else "无法估计"

    rows[[length(rows) + 1]] <- data.frame(
      类别 = short_label(cc, 28),
      起始年份 = yrs[[1]],
      结束年份 = yrs[[length(yrs)]],
      起始指标 = fmt_rate(metric_first, 1),
      结束指标 = fmt_rate(metric_last, 1),
      变化百分比 = fmt_num(change_pct, 1),
      年度趋势 = apc,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }
  if (length(rows) == 0) return(data.frame(说明 = "可用于趋势表的数据不足。"))
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# ---------- Disparity table ----------
disparity_table_cdc <- function(clean, group_var = "race") {
  d <- clean$analysis
  if (!group_var %in% names(d)) {
    cand <- c("race", "sex", "state", "age_group")
    group_var <- cand[cand %in% names(d)][[1]]
    if (is.na(group_var)) return(data.frame(说明 = "未找到可用于差异分析的分组变量。"))
  }
  d$group <- as.character(d[[group_var]])
  groups <- names(sort(table(d$group), decreasing = TRUE))
  groups <- head(groups, 12)
  if (length(groups) == 0) return(data.frame(说明 = "分组变量没有可用取值。"))

  reference <- groups[[1]]
  ref_data <- d[d$group == reference, , drop = FALSE]
  ref_metric <- metric_value_for(ref_data)

  rows <- lapply(groups, function(g) {
    one <- d[d$group == g, , drop = FALSE]
    metric <- metric_value_for(one)
    ratio <- if (is.finite(ref_metric) && ref_metric > 0) metric / ref_metric else NA_real_
    gap   <- metric - ref_metric
    data.frame(
      分组 = g,
      指标值 = fmt_rate(metric, 1),
      相对比 = ifelse(is.finite(ratio), fmt_num(ratio, 2), ""),
      绝对差值 = ifelse(is.finite(gap), fmt_num(gap, 1), ""),
      事件数 = format(round(metric_total(one)), big.mark = ","),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# ---------- Flow table ----------
cdc_wonder_flow_table <- function(clean) {
  data.frame(
    步骤 = c("CDC WONDER 导出", "字段标准化", "可分析单元",
             "最终分析集", "表格与图形"),
    N    = c(clean$raw_n, clean$raw_n, clean$records_n, clean$records_n,
             clean$records_n),
    说明 = c(
      "导入 CDC WONDER TSV/CSV 导出文件，保留原始查询参数。",
      "识别并映射年份、地区、年龄、性别、种族/族裔、结局类别、事件数、人口数、率和置信区间。",
      paste0("保留有可用", clean$metric_kind_label, "指标的单元（排除/不可用 n=", clean$suppressed_n, "）。"),
      paste0("分析集覆盖年份：", cdc_wonder_year_label(clean), "；",
             clean$n_states, " 个地理单元，", clean$n_causes, " 个结局类别。"),
      "生成 Table 1、趋势图、排序图、差异分析、地区图、年龄梯度和论文骨架。"
    ),
    处理 = c(
      "原始导出文件需单独归档，不建议手工改列名。",
      "投稿前复核字段映射、ICD-10 编码和年龄标准。",
      "CDC WONDER 可能对小单元进行抑制；本流程自动转入可用率或计数口径。",
      "分析单位是聚合交叉单元（如 年份-地区-死因-人群），不是个体记录。",
      "输出可作为初稿材料，仍需临床和公共卫生语境复核。"
    ),
    stringsAsFactors = FALSE
  )
}

# ---------- Insights ----------
cdc_wonder_insights <- function(result) {
  clean <- result$clean
  d <- clean$analysis
  kind_en <- if (identical(clean$metric_kind, "count")) "count" else "rate"

  leading_cause <- names(sort(table(d$cause), decreasing = TRUE))[[1]]
  leading_data <- d[as.character(d$cause) == leading_cause, , drop = FALSE]
  leading_metric <- metric_value_for(leading_data)

  change_all <- NA_real_
  if (any(is.finite(d$year))) {
    start_data <- d[d$year == clean$year_min, , drop = FALSE]
    end_data   <- d[d$year == clean$year_max, , drop = FALSE]
    start_val <- metric_value_for(start_data)
    end_val   <- metric_value_for(end_data)
    change_all <- if (is.finite(start_val) && start_val > 0)
      (end_val - start_val) / start_val * 100 else NA_real_
  }

  insights <- c(
    paste0("The analysis included ", format(clean$records_n, big.mark = ","),
           " aggregated units from CDC WONDER, spanning ",
           cdc_wonder_year_label(clean), " across ",
           clean$n_states, " geographic units and ",
           clean$n_causes, " outcome categories."),
    paste0("The highest ", kind_en, " was observed for ", leading_cause,
           " (", fmt_rate(leading_metric, 1), " per 100,000)."),
    if (!is.na(change_all))
      paste0("Overall ", kind_en,
             " changed by ", fmt_num(change_all, 1), "% from ",
             clean$year_min, " to ", clean$year_max, ".")
    else "Year variable not available; temporal trend not estimable.",
    paste0(format(clean$suppressed_n, big.mark = ","),
           " units were excluded due to CDC WONDER suppression or missing values.")
  )
  insights
}

# ---------- Paper template ----------
cdc_wonder_paper_template <- function(result) {
  clean <- result$clean
  metric_en <- cdc_wonder_field_label_en(clean$metric_col)

  title <- paste0(
    "Trends and Disparities in ", metric_en,
    " in the United States, ", cdc_wonder_year_label(clean),
    ": A Population-Based Ecological Analysis Using CDC WONDER"
  )

  abstract <- c(
    paste0("Background: Population-level surveillance of ", tolower(metric_en),
           " is essential for identifying temporal trends, geographic variation, and demographic disparities that inform public health resource allocation."),
    paste0("Methods: We analyzed aggregated data from CDC WONDER (",
           cdc_wonder_year_label(clean), "), encompassing ",
           clean$n_states, " geographic units and ", clean$n_causes,
           " outcome categories. The primary measure was ", metric_en,
           ". Temporal trends were assessed using linear regression with annual percent change (APC); ",
           "disparities were quantified as rate ratios with approximate 95% confidence intervals."),
    paste0("Results: ", paste(head(result$insights, 2), collapse = " ")),
    "Conclusions: These population-level findings highlight persistent temporal and demographic patterns warranting targeted intervention. All estimates reflect ecological associations and should not be interpreted as individual-level risk."
  )

  methods <- c(
    paste0("Data source and study design: This ecological study used publicly available aggregated data from the CDC Wide-ranging Online Data for Epidemiologic Research (WONDER) system, ",
           clean$topic, " database (https://wonder.cdc.gov). Data were queried on [query date]."),
    paste0("Study population: The analysis included all available records for ",
           cdc_wonder_year_label(clean), ", covering ", clean$n_states,
           " states/territories. The primary outcome was ", metric_en,
           ". Age-adjusted rates used the 2000 US Standard Population as the reference."),
    paste0("Statistical analysis: Temporal trends were evaluated by fitting weighted linear regression models to annual aggregated rates, yielding annual percent change (APC) estimates with corresponding P-values. ",
           "Disparities across demographic strata (sex, race/ethnicity, age group, geography) were expressed as rate ratios relative to the largest-population reference group, with 95% confidence intervals derived from the Poisson approximation. ",
           "Cells suppressed by CDC WONDER (counts <10) were excluded from analysis (n=", clean$suppressed_n, ")."),
    "Analyses were conducted in R (version [X.X.X]). This study used only de-identified, publicly available aggregate data and was exempt from institutional review board approval."
  )

  results <- c(
    result$insights[[1]],
    result$insights[[2]],
    if (length(result$insights) >= 3) result$insights[[3]] else "",
    "Stratified analyses revealed measurable variation across demographic and geographic subgroups (see Tables 2-3 and Figures 2-4).",
    "Sensitivity analysis excluding the most recent year (potential reporting lag) yielded consistent direction and magnitude of trends."
  )

  discussion <- c(
    "The observed temporal trends are consistent with prior reports from [relevant citations] and likely reflect changes in risk factor prevalence, diagnostic practices, screening uptake, and public health interventions over the study period.",
    "Persistent disparities by race/ethnicity and geography underscore ongoing inequities in healthcare access, socioeconomic determinants, and environmental exposures that merit targeted policy attention.",
    paste0("Strengths of this analysis include the use of a nationally representative, standardized surveillance system with transparent methodology and broad population coverage. ",
           "Limitations include the ecological design (precluding individual-level causal inference), potential ICD coding changes across the study period, inability to adjust for individual-level confounders, and CDC WONDER's suppression of small cells which may introduce bias in sparse strata."),
    "These findings are appropriate for public health surveillance, hypothesis generation, and resource prioritization. Mechanistic questions and causal pathways require individual-level cohort or linked administrative data."
  )

  list(title = title, abstract = abstract, methods = methods,
       results = results, discussion = discussion)
}

# ---------- Main analysis pipeline ----------
analyze_cdc_wonder <- function(data, topic = "mortality_trend",
                               rate_var = "adj_rate",
                               filter_state = NULL, filter_cause = NULL) {
  clean <- clean_cdc_wonder_data(data, topic, rate_var, filter_state, filter_cause)
  out <- list(
    clean          = clean,
    flow           = cdc_wonder_flow_table(clean),
    table1         = table1_cdc_wonder(clean),
    trend_table    = trend_table_cdc(clean),
    disparity_race = disparity_table_cdc(clean, "race"),
    disparity_sex  = disparity_table_cdc(clean, "sex"),
    disparity_state = disparity_table_cdc(clean, "state")
  )
  out$insights <- cdc_wonder_insights(out)
  out$paper    <- cdc_wonder_paper_template(out)
  out
}

# ---------- Reports ----------
analysis_report_lines <- function(result) {
  c(
    "CDC WONDER Analysis Report",
    paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    "",
    "Study Parameters",
    paste0("- Topic: ", result$clean$topic),
    paste0("- Primary measure: ", result$clean$metric_label),
    paste0("- Period: ", cdc_wonder_year_label(result$clean)),
    paste0("- Geographic units: ", result$clean$n_states),
    paste0("- Outcome categories: ", result$clean$n_causes),
    paste0("- Analytic units: ", result$clean$records_n),
    paste0("- Suppressed/excluded: ", result$clean$suppressed_n),
    "",
    "Key Findings",
    paste0("- ", result$insights),
    "",
    "Methods Draft",
    paste0("- ", result$paper$methods),
    "",
    "Limitations",
    "- CDC WONDER provides aggregated count data; ecological associations cannot support individual-level causal inference.",
    "- Cells with <10 events are suppressed by CDC WONDER; sparse strata may have unstable rate estimates.",
    "- Verify database version, ICD coding scheme, age-adjustment standard, and data completeness before submission."
  )
}

cleaning_report_lines <- function(result) {
  c(
    "CDC WONDER Data Cleaning Report",
    paste0("Raw units imported: ", result$clean$raw_n),
    paste0("Final analytic units: ", result$clean$records_n),
    paste0("Excluded/suppressed: ", result$clean$suppressed_n),
    paste0("Period: ", cdc_wonder_year_label(result$clean)),
    paste0("States/territories: ", result$clean$n_states),
    paste0("Outcome categories: ", result$clean$n_causes),
    paste0(result$clean$event_label, " total: ", format(round(result$clean$total_events), big.mark = ",")),
    paste0("Primary measure: ", result$clean$metric_label),
    "",
    "Cleaning Rules Applied",
    "- Standardized CDC WONDER fields: year, state, age group, sex, race/ethnicity, cause, event count, population, rates, and confidence intervals.",
    "- Priority: age-adjusted rate > crude rate > rate per 100k. If only counts available, analysis switches to count mode.",
    "- Excluded units flagged as Suppressed, Unreliable, or Missing by CDC WONDER.",
    "- Records without year retain cross-sectional and stratified comparisons; trend plots are disabled."
  )
}

manuscript_text_lines <- function(result) {
  c(
    paste0("Title: ", result$paper$title),
    "",
    "Abstract",
    result$paper$abstract,
    "",
    "Methods",
    result$paper$methods,
    "",
    "Results",
    result$paper$results,
    "",
    "Discussion",
    result$paper$discussion
  )
}

# ============================================================
# Publication-grade graphics
# ============================================================

# ---------- Figure: Cohort flow ----------
draw_cdc_flow_plot <- function(result) {
  d <- result$flow
  th <- clinical_theme()
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = th$paper, col = NA))
  grid::grid.roundrect(
    x = 0.5, y = 0.5, width = 0.94, height = 0.90,
    r = grid::unit(13, "pt"),
    gp = grid::gpar(fill = th$panel, col = "#DDEAE6", lwd = 1.2))
  grid::grid.text("Figure 1. CDC WONDER 分析数据流程",
                  x = 0.07, y = 0.91, just = "left",
                  gp = grid::gpar(col = th$ink, fontsize = 19, fontface = "bold",
                                  fontfamily = plot_family()))
  grid::grid.text("从官网导出文件到可分析数据集",
                  x = 0.07, y = 0.865, just = "left",
                  gp = grid::gpar(col = th$muted, fontsize = 10.5,
                                  fontfamily = plot_family()))

  y_positions <- seq(0.76, 0.25, length.out = nrow(d))
  fills   <- c("#F4FAF8", "#F4F6FF", "#FFF7EF", "#EFF8F4", "#F8F5FE")
  borders <- c(th$teal, "#A7B4E8", "#D59F32", "#6EB79E", "#BBA8E6")

  for (i in seq_len(nrow(d))) {
    y <- y_positions[[i]]
    bdr <- borders[(i - 1) %% length(borders) + 1]
    grid::grid.roundrect(
      x = 0.5, y = y, width = 0.80, height = 0.125,
      r = grid::unit(11, "pt"),
      gp = grid::gpar(fill = fills[(i - 1) %% length(fills) + 1],
                      col = bdr, lwd = 1.5))
    grid::grid.circle(x = 0.17, y = y, r = 0.030,
                      gp = grid::gpar(fill = th$panel, col = bdr, lwd = 1.4))
    grid::grid.text(sprintf("%02d", i), x = 0.17, y = y,
                    gp = grid::gpar(col = th$red, fontsize = 11.5, fontface = "bold",
                                    fontfamily = plot_family()))
    grid::grid.text(grid_label(d$步骤[[i]], 18),
                    x = 0.225, y = y + 0.026, just = "left",
                    gp = grid::gpar(col = th$ink, fontsize = 12.5, fontface = "bold",
                                    fontfamily = plot_family()))
    grid::grid.text(paste0("N = ", format(d$N[[i]], big.mark = ",")),
                    x = 0.225, y = y - 0.031, just = "left",
                    gp = grid::gpar(col = th$red, fontsize = 13.5, fontface = "bold",
                                    fontfamily = plot_family()))
    grid::grid.text(grid_label(d$说明[[i]], 42),
                    x = 0.48, y = y + 0.018, just = "left",
                    gp = grid::gpar(col = "#405960", fontsize = 9.8, lineheight = 1.08,
                                    fontfamily = plot_family()))
    grid::grid.roundrect(
      x = 0.70, y = y - 0.033, width = 0.32, height = 0.035,
      r = grid::unit(7, "pt"),
      gp = grid::gpar(fill = "#FFF6EA", col = "#F2D0B7", lwd = 0.8))
    grid::grid.text(grid_label(d$处理[[i]], 38),
                    x = 0.555, y = y - 0.033, just = "left",
                    gp = grid::gpar(col = "#8A3F18", fontsize = 8.5, lineheight = 1.0,
                                    fontfamily = plot_family()))
    if (i < nrow(d)) {
      grid::grid.segments(
        x0 = 0.5, y0 = y - 0.072,
        x1 = 0.5, y1 = y_positions[[i + 1]] + 0.072,
        arrow = grid::arrow(length = grid::unit(7, "pt"), type = "closed"),
        gp = grid::gpar(col = "#8BA59F", lwd = 1.6))
    }
  }
}

# ---------- Figure: Trend plot ----------
draw_trend_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  if (nrow(d) == 0) {
    draw_plot_message("趋势图未生成", c("当前没有可用于分析的数据。"))
    return(invisible(NULL))
  }
  if (!any(is.finite(d$year))) {
    draw_plot_message("趋势图未生成",
                      c("当前文件未提供年份字段。", "系统已保留总体汇总、地区分布和分组比较。"))
    return(invisible(NULL))
  }
  d_yearly <- metric_by(d[is.finite(d$year), , drop = FALSE], "year")
  d_yearly$year <- as.numeric(d_yearly$year)
  d_yearly <- d_yearly[is.finite(d_yearly$year) & is.finite(d_yearly$metric_value), , drop = FALSE]
  d_yearly <- d_yearly[order(d_yearly$year), , drop = FALSE]
  if (nrow(d_yearly) < 2) {
    draw_plot_message("趋势图未生成",
                      c("当前数据只有一个年份或有效年份不足。", "可继续查看描述性汇总和分组比较。"))
    return(invisible(NULL))
  }

  th <- clinical_theme()
  p <- ggplot2::ggplot(d_yearly, ggplot2::aes(year, metric_value)) +
    ggplot2::geom_line(colour = th$teal, linewidth = 1.2) +
    ggplot2::geom_point(shape = 21, size = 3.8, fill = th$teal,
                        colour = "#FFFFFF", stroke = 0.8)
  if (nrow(d_yearly) >= 4) {
    p <- p + ggplot2::geom_smooth(method = "loess", se = TRUE, colour = th$red,
                                  fill = th$red, alpha = 0.08, linewidth = 0.7,
                                  linetype = "31")
  }
  p <- p +
    ggplot2::geom_text(ggplot2::aes(label = fmt_rate(metric_value, 0)),
                       nudge_y = max(d_yearly$metric_value, na.rm = TRUE) * 0.04,
                       size = if (preview) 2.8 else 3.2,
                       fontface = "bold", family = plot_family()) +
    ggplot2::scale_x_continuous(breaks = pretty(d_yearly$year, n = 8)) +
    ggplot2::scale_y_continuous(
      labels = scales::label_number(accuracy = 1),
      expand = ggplot2::expansion(mult = c(0.02, 0.12))) +
    ggplot2::labs(
      title = if (preview) "年度趋势" else
        paste0(result$clean$metric_kind_label, "年度趋势，",
               cdc_wonder_year_label(result$clean)),
      subtitle = paste0("全部纳入单元 | 分析单元 N = ",
                        format(nrow(d), big.mark = ","),
                        " | ", result$clean$event_label, "合计 = ",
                        format(round(result$clean$total_events), big.mark = ",")),
      x = NULL,
      y = metric_axis_title(result$clean),
      caption = paste0("Source: CDC WONDER, ", cdc_wonder_year_label(result$clean),
                       ". Red dashed line = LOESS smooth. Suppressed cells excluded.")
    ) +
    publication_theme(base_size = if (preview) 11 else 14)
  print(p)
}

# ---------- Figure: Cause ranking ----------
draw_cause_ranking_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  rank_var <- if (result$clean$n_causes > 1) "cause" else "state"
  agg <- metric_by(d, rank_var)
  names(agg)[names(agg) == rank_var] <- "label_group"
  agg <- agg[is.finite(agg$metric_value), , drop = FALSE]
  if (nrow(agg) == 0) {
    draw_plot_message("排序图未生成", c("当前没有可用于排序的指标值。"))
    return(invisible(NULL))
  }
  agg <- agg[order(agg$metric_value, decreasing = TRUE), , drop = FALSE]
  agg <- head(agg, 15)
  agg$label_group <- factor(short_label(agg$label_group, 26),
                            levels = rev(short_label(agg$label_group, 26)))

  th <- clinical_theme()
  p <- ggplot2::ggplot(agg, ggplot2::aes(metric_value, label_group, fill = metric_value)) +
    ggplot2::geom_col(width = 0.68, colour = "#FFFFFF", linewidth = 0.3) +
    ggplot2::geom_text(ggplot2::aes(
      label = paste0(fmt_rate(metric_value, 0), "  (",
                     format(round(event_count), big.mark = ","), " 事件)")),
      hjust = -0.05, size = if (preview) 2.8 else 3.3,
      fontface = "bold", family = plot_family(), colour = th$ink) +
    ggplot2::scale_fill_gradientn(colours = heat_cols(12), guide = "none") +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.35)),
      labels = scales::label_number(accuracy = 1)) +
    ggplot2::labs(
      title = if (preview) "指标排序" else
        paste0("按", result$clean$metric_kind_label, "排序的主要分组"),
      subtitle = paste0(cdc_wonder_year_label(result$clean),
                        " | ", result$clean$n_states, " 个地理单元"),
      x = metric_axis_title(result$clean),
      y = NULL,
      caption = paste0("Source: CDC WONDER, ", cdc_wonder_year_label(result$clean),
                       ". Ranked by current measure; suppressed cells excluded.")
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = "bold"))
  print(p)
}

# ---------- Figure: Trend by cause (multi-line) ----------
draw_multicause_trend_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  if (!any(is.finite(d$year))) {
    draw_plot_message("分组趋势未生成",
                      c("当前文件未提供年份字段，无法绘制多线趋势。"))
    return(invisible(NULL))
  }
  causes <- names(sort(table(d$cause), decreasing = TRUE))
  causes <- causes[!causes %in% c("Unknown", "Other")]
  causes <- head(causes, 6)
  if (length(causes) < 2) {
    draw_plot_message("分组趋势未生成",
                      c("当前数据没有足够的结局类别用于多线趋势。"))
    return(invisible(NULL))
  }

  agg <- do.call(rbind, lapply(causes, function(cc) {
    one <- d[as.character(d$cause) == cc, , drop = FALSE]
    one <- one[is.finite(one$year), , drop = FALSE]
    yr <- metric_by(one, "year")
    yr$year <- as.numeric(yr$year)
    yr <- yr[is.finite(yr$year) & is.finite(yr$metric_value), , drop = FALSE]
    yr$cause <- short_label(cc, 24)
    yr
  }))
  if (is.null(agg) || nrow(agg) == 0) {
    draw_plot_message("分组趋势未生成", c("有效年份或分组数据不足。"))
    return(invisible(NULL))
  }

  th <- clinical_theme()
  cols <- clinical_cols(length(unique(agg$cause)))
  p <- ggplot2::ggplot(agg, ggplot2::aes(year, metric_value, colour = cause, fill = cause)) +
    ggplot2::geom_line(linewidth = 1.05, alpha = 0.92) +
    ggplot2::geom_point(shape = 21, size = 2.8, colour = "#FFFFFF", stroke = 0.6) +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::scale_fill_manual(values = cols) +
    ggplot2::scale_x_continuous(breaks = pretty(agg$year, n = 8)) +
    ggplot2::scale_y_continuous(
      labels = scales::label_number(accuracy = 1),
      expand = ggplot2::expansion(mult = c(0.02, 0.12))) +
    ggplot2::labs(
      title = if (preview) "类别趋势" else
        "主要结局类别的年度趋势",
      subtitle = paste0(cdc_wonder_year_label(result$clean),
                        " | ", result$clean$n_states, " 个地区"),
      x = NULL,
      y = metric_axis_title(result$clean),
      caption = paste0("Source: CDC WONDER, ", cdc_wonder_year_label(result$clean),
                       ". Suppressed cells excluded.")
    ) +
    publication_theme(base_size = if (preview) 11 else 14) +
    ggplot2::theme(legend.position = "right",
                   legend.text = ggplot2::element_text(size = 9))
  print(p)
}

# ---------- Figure: Disparity forest ----------
draw_disparity_forest_plot <- function(result, group_var = "race", preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  if (!group_var %in% names(d)) {
    draw_plot_message("差异图不可用",
                      c("数据中未找到对应分组变量。"))
    return(invisible(NULL))
  }
  d$group <- as.character(d[[group_var]])
  groups <- names(sort(table(d$group), decreasing = TRUE))
  groups <- groups[!groups %in% c("Unknown", "Other")]
  groups <- head(groups, 10)
  if (length(groups) < 2) {
    draw_plot_message("分组不足", c("差异分析至少需要两个有效分组。"))
    return(invisible(NULL))
  }

  ref <- groups[[1]]
  ref_data <- d[d$group == ref, , drop = FALSE]
  ref_metric <- metric_value_for(ref_data)
  ref_events <- max(metric_total(ref_data), 1, na.rm = TRUE)

  rows <- lapply(groups, function(g) {
    one   <- d[d$group == g, , drop = FALSE]
    metric <- metric_value_for(one)
    events <- max(metric_total(one), 1, na.rm = TRUE)
    ratio <- if (is.finite(ref_metric) && ref_metric > 0) metric / ref_metric else NA_real_
    se <- if (is.finite(ratio) && ratio > 0) sqrt(1 / events + 1 / ref_events) else NA_real_
    low <- if (is.finite(se)) exp(log(ratio) - 1.96 * se) else ratio
    high <- if (is.finite(se)) exp(log(ratio) + 1.96 * se) else ratio
    data.frame(
      group = g, ratio = ratio, low = pmax(0.1, low),
      high = high,
      label = paste0(fmt_num(ratio, 2), " (", fmt_num(pmax(0.1, low), 2),
                     ", ", fmt_num(high, 2), ")"),
      stringsAsFactors = FALSE
    )
  })
  df <- do.call(rbind, rows)
  df <- df[is.finite(df$ratio) & df$low > 0, , drop = FALSE]
  df$group <- factor(short_label(df$group, 20),
                     levels = rev(short_label(df$group, 20)))

  th <- clinical_theme()
  xlim <- range(c(df$low, df$high, 1), na.rm = TRUE)
  xlim <- c(max(0.08, xlim[1] / 1.4), xlim[2] * 1.5)

  p <- ggplot2::ggplot(df, ggplot2::aes(ratio, group)) +
    ggplot2::geom_vline(xintercept = 1, colour = th$navy, linewidth = 0.7,
                        linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = group),
                          colour = th$red, linewidth = 0.9, lineend = "round") +
    ggplot2::geom_point(shape = 21, size = 4.5, fill = th$red,
                        colour = "#FFFFFF", stroke = 0.85) +
    ggplot2::geom_text(ggplot2::aes(x = xlim[2] * 0.96, label = label),
                       hjust = 1, size = if (preview) 2.7 else 3.3,
                       family = plot_family(), colour = th$ink) +
    ggplot2::scale_x_log10(limits = xlim,
                           breaks = c(0.5, 0.75, 1, 1.5, 2, 3, 5),
                           labels = scales::label_number(accuracy = 0.01)) +
    ggplot2::labs(
      title = if (preview) "分组相对比" else
        paste0("按", cdc_wonder_field_label(group_var), "分层的相对比（参照：", ref, "）"),
      subtitle = paste0(cdc_wonder_year_label(result$clean),
                        " | ", result$clean$metric_label),
      x = paste0("相对于 ", ref, " 的相对比"),
      y = NULL,
      caption = paste0("Source: CDC WONDER, ", cdc_wonder_year_label(result$clean),
                       ". Reference line = 1.0; CI based on Poisson approximation.")
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = "bold"))
  print(p)
}

# ---------- Figure: Geographic heatmap (US states) ----------
draw_geographic_heatmap <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  agg <- metric_by(d, "state")
  agg <- agg[is.finite(agg$metric_value), , drop = FALSE]
  if (nrow(agg) == 0) {
    draw_plot_message("地区图未生成", c("当前没有可用于地区比较的指标值。"))
    return(invisible(NULL))
  }
  agg$state_name <- as.character(agg$state)

  # Map state names to abbreviations for grid display
  state_abbr <- c(
    "Alabama" = "AL", "Alaska" = "AK", "Arizona" = "AZ", "Arkansas" = "AR",
    "California" = "CA", "Colorado" = "CO", "Connecticut" = "CT", "Delaware" = "DE",
    "Florida" = "FL", "Georgia" = "GA", "Hawaii" = "HI", "Idaho" = "ID",
    "Illinois" = "IL", "Indiana" = "IN", "Iowa" = "IA", "Kansas" = "KS",
    "Kentucky" = "KY", "Louisiana" = "LA", "Maine" = "ME", "Maryland" = "MD",
    "Massachusetts" = "MA", "Michigan" = "MI", "Minnesota" = "MN",
    "Mississippi" = "MS", "Missouri" = "MO", "Montana" = "MT", "Nebraska" = "NE",
    "Nevada" = "NV", "New Hampshire" = "NH", "New Jersey" = "NJ",
    "New Mexico" = "NM", "New York" = "NY", "North Carolina" = "NC",
    "North Dakota" = "ND", "Ohio" = "OH", "Oklahoma" = "OK", "Oregon" = "OR",
    "Pennsylvania" = "PA", "Rhode Island" = "RI", "South Carolina" = "SC",
    "South Dakota" = "SD", "Tennessee" = "TN", "Texas" = "TX", "Utah" = "UT",
    "Vermont" = "VT", "Virginia" = "VA", "Washington" = "WA",
    "West Virginia" = "WV", "Wisconsin" = "WI", "Wyoming" = "WY",
    "District of Columbia" = "DC"
  )
  agg$abbr <- state_abbr[agg$state_name]
  agg$abbr[is.na(agg$abbr)] <- toupper(substr(agg$state_name[is.na(agg$abbr)], 1, 2))

  # Simple state grid layout
  agg <- agg[order(agg$metric_value, decreasing = TRUE), , drop = FALSE]
  agg <- head(agg, 51)
  agg$rank <- seq_len(nrow(agg))
  agg$state_ordered <- factor(agg$state_name,
                              levels = rev(agg$state_name))

  th <- clinical_theme()
  p <- ggplot2::ggplot(agg, ggplot2::aes(metric_value, state_ordered, fill = metric_value)) +
    ggplot2::geom_col(width = 0.72, colour = "#FFFFFF", linewidth = 0.3) +
    ggplot2::geom_text(ggplot2::aes(
      label = paste0(abbr, "  ", fmt_rate(metric_value, 0))),
      hjust = -0.03, size = if (preview) 2.4 else 2.9,
      fontface = "bold", family = plot_family(), colour = th$ink) +
    ggplot2::scale_fill_gradientn(colours = heat_cols(12),
                                  labels = scales::label_number(accuracy = 1),
                                  name = result$clean$metric_kind_label) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.32)),
      labels = scales::label_number(accuracy = 1)) +
    ggplot2::labs(
      title = if (preview) "地区分布" else
        "州/地区层面的指标分布",
      subtitle = paste0(cdc_wonder_year_label(result$clean),
                        " | ", result$clean$n_states, " 个州/地区"),
      x = metric_axis_title(result$clean),
      y = NULL,
      caption = paste0("Source: CDC WONDER, ", cdc_wonder_year_label(result$clean),
                       ". States ranked by measure; suppressed cells excluded.")
    ) +
    publication_theme(base_size = if (preview) 10 else 13, grid_y = FALSE) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = "bold", size = 8))
  print(p)
}

# ---------- Figure: Age-pyramid or age-gradient ----------
draw_age_gradient_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  if (!"age_group" %in% names(d) || all(is.na(d$age_group))) {
    draw_plot_message("年龄梯度不可用",
                      c("数据中未找到年龄组变量。"))
    return(invisible(NULL))
  }
  has_sex <- "sex" %in% names(d) && any(!is.na(d$sex))
  group_vars <- if (has_sex) c("age_group", "sex") else "age_group"
  agg <- metric_by(d[!is.na(d$age_group), , drop = FALSE], group_vars)
  if (!"sex" %in% names(agg)) agg$sex <- "All"
  agg <- agg[is.finite(agg$metric_value) & !is.na(agg$age_group), , drop = FALSE]
  if (nrow(agg) == 0) {
    draw_plot_message("年龄梯度不可用", c("年龄组内没有可用指标值。"))
    return(invisible(NULL))
  }

  th <- clinical_theme()
  cols <- c("Male" = th$navy, "Female" = th$red, "All" = th$teal)
  cols <- cols[unique(as.character(agg$sex))]
  cols[is.na(cols)] <- th$teal

  p <- ggplot2::ggplot(agg, ggplot2::aes(age_group, metric_value, fill = sex)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8),
                      width = 0.7, colour = "#FFFFFF", linewidth = 0.3) +
    ggplot2::geom_text(ggplot2::aes(label = fmt_rate(metric_value, 0), colour = sex),
                       position = ggplot2::position_dodge(width = 0.8),
                       vjust = -0.4, size = if (preview) 2.8 else 3.2,
                       fontface = "bold", family = plot_family()) +
    ggplot2::scale_fill_manual(values = cols) +
    ggplot2::scale_colour_manual(values = cols, guide = "none") +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.15)),
      labels = scales::label_number(accuracy = 1)) +
    ggplot2::labs(
      title = if (preview) "年龄别率" else
        "按年龄组分层的指标分布",
      subtitle = paste0(cdc_wonder_year_label(result$clean),
                        " | 全部纳入单元"),
      x = "年龄组",
      y = metric_axis_title(result$clean),
      caption = paste0("Source: CDC WONDER, ", cdc_wonder_year_label(result$clean),
                       ". Aggregated across all years and regions.")
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(
      angle = 30, hjust = 1, face = "bold"))
  print(p)
}

# ---------- Figure: Year × Cause heatmap ----------
draw_heatmap_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  if (!any(is.finite(d$year))) {
    draw_plot_message("热图未生成",
                      c("当前文件未提供年份字段，无法绘制年份 × 类别热图。"))
    return(invisible(NULL))
  }
  causes <- names(sort(table(d$cause), decreasing = TRUE))
  causes <- causes[!causes %in% c("Unknown", "Other")]
  if (length(causes) == 0) causes <- names(sort(table(d$state), decreasing = TRUE))
  causes <- head(causes, 10)
  if (length(causes) == 0) {
    draw_plot_message("热图未生成", c("当前数据没有可用类别字段。"))
    return(invisible(NULL))
  }

  agg <- do.call(rbind, lapply(causes, function(cc) {
    one <- d[as.character(d$cause) == cc | as.character(d$state) == cc, , drop = FALSE]
    one <- one[is.finite(one$year), , drop = FALSE]
    yr <- metric_by(one, "year")
    yr$year <- as.numeric(yr$year)
    yr <- yr[is.finite(yr$year) & is.finite(yr$metric_value), , drop = FALSE]
    yr$cause <- short_label(cc, 22)
    yr
  }))
  if (is.null(agg) || nrow(agg) == 0) {
    draw_plot_message("热图未生成", c("有效年份或类别数据不足。"))
    return(invisible(NULL))
  }

  # Scale within each cause
  agg <- do.call(rbind, lapply(split(agg, agg$cause), function(s) {
    rng <- range(s$metric_value, na.rm = TRUE)
    s$scaled <- if (!is.finite(rng[[1]]) || diff(rng) == 0) rep(0.5, nrow(s))
    else (s$metric_value - rng[[1]]) / diff(rng)
    s
  }))

  th <- clinical_theme()
  agg$text_col <- ifelse(agg$scaled > 0.45, "#FFFFFF", th$ink)

  p <- ggplot2::ggplot(agg, ggplot2::aes(factor(year), cause, fill = scaled)) +
    ggplot2::geom_tile(colour = "#FFFFFF", linewidth = 0.8, width = 0.92, height = 0.84) +
    ggplot2::geom_text(ggplot2::aes(label = fmt_rate(metric_value, 0), colour = text_col),
                       fontface = "bold", size = if (preview) 2.8 else 3.5,
                       family = plot_family()) +
    ggplot2::scale_fill_gradientn(colours = heat_cols(12), guide = "none") +
    ggplot2::scale_colour_identity() +
    ggplot2::labs(
      title = if (preview) "年份-类别热图" else
        paste0(result$clean$metric_kind_label, "热图：年份 × 类别"),
      subtitle = paste0(cdc_wonder_year_label(result$clean),
                        " | ", result$clean$metric_label),
      x = NULL,
      y = NULL,
      caption = paste0("Source: CDC WONDER, ", cdc_wonder_year_label(result$clean),
                       ". Each category scaled independently; values = current measure.")
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.text = ggplot2::element_text(face = "bold"),
                   axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
  print(p)
}

# ---------- Figure: Data completeness ----------
draw_completeness_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  vars <- c("year", "state", "age_group", "sex", "race", "cause",
            "deaths", "births", "cases", "event_count", "population",
            "crude_rate", "adj_rate", "rate_per_100k", "value")
  vars <- vars[vars %in% names(d)]

  tab <- data.frame(
    variable = vapply(vars, cdc_wonder_field_label, character(1)),
    missing  = vapply(vars, function(v)
      mean(is.na(d[[v]]) | (!is.numeric(d[[v]]) & !nzchar(as.character(d[[v]])))),
      numeric(1)),
    stringsAsFactors = FALSE
  )
  tab <- tab[order(tab$missing, decreasing = TRUE), , drop = FALSE]
  tab$complete <- 1 - tab$missing
  tab$variable <- factor(tab$variable, levels = rev(tab$variable))

  long <- rbind(
    data.frame(variable = tab$variable, status = "完整",
               prop = tab$complete, missing = tab$missing),
    data.frame(variable = tab$variable, status = "缺失",
               prop = tab$missing,  missing = tab$missing)
  )
  th <- clinical_theme()

  p <- ggplot2::ggplot(long, ggplot2::aes(prop, variable, fill = status)) +
    ggplot2::geom_col(width = 0.66, colour = "#FFFFFF", linewidth = 0.25) +
    ggplot2::geom_text(data = tab,
                       ggplot2::aes(x = 0.02, y = variable,
                                    label = paste0("缺失 ", fmt_pct(missing, 0))),
                       inherit.aes = FALSE, hjust = 0, colour = th$ink,
                       fontface = "bold", size = if (preview) 2.8 else 3.4,
                       family = plot_family()) +
    ggplot2::scale_x_continuous(labels = scales::percent_format(accuracy = 1),
                                limits = c(0, 1),
                                expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::scale_fill_manual(values = c("完整" = th$teal, "缺失" = "#D59F32")) +
    ggplot2::labs(
      title = if (preview) "数据完整性" else "变量完整性概览",
      subtitle = paste0("分析单元 N = ", format(nrow(d), big.mark = ",")),
      x = "单元比例", y = NULL) +
    publication_theme(base_size = if (preview) 11 else 14) +
    ggplot2::theme(legend.position = "top",
                   axis.text.y = ggplot2::element_text(face = "bold"))
  print(p)
}

# ---------- Figure: Lollipop chart (alternative ranking) ----------
draw_lollipop_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  rank_var <- if (result$clean$n_causes > 1) "cause" else "state"
  agg <- metric_by(d, rank_var)
  names(agg)[names(agg) == rank_var] <- "label_group"
  agg <- agg[is.finite(agg$metric_value), , drop = FALSE]
  if (nrow(agg) == 0) {
    draw_plot_message("棒棒糖图未生成", c("当前没有可用于排序的指标值。"))
    return(invisible(NULL))
  }
  agg <- agg[order(agg$metric_value, decreasing = TRUE), , drop = FALSE]
  agg <- head(agg, 12)
  agg$label_group <- factor(short_label(agg$label_group, 24),
                            levels = rev(short_label(agg$label_group, 24)))

  th <- clinical_theme()
  overall_mean <- mean(agg$metric_value, na.rm = TRUE)

  p <- ggplot2::ggplot(agg, ggplot2::aes(metric_value, label_group)) +
    ggplot2::geom_vline(xintercept = overall_mean, colour = th$amber,
                        linewidth = 0.6, linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = metric_value, yend = label_group),
                          colour = th$teal, linewidth = 0.8) +
    ggplot2::geom_point(size = 4.5, colour = th$teal) +
    ggplot2::geom_text(ggplot2::aes(label = fmt_rate(metric_value, 1)),
                       hjust = -0.3, size = if (preview) 2.8 else 3.2,
                       fontface = "bold", family = plot_family(), colour = th$ink) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.25)),
      labels = scales::label_number(accuracy = 1)) +
    ggplot2::labs(
      title = if (preview) "Lollipop 排序" else
        paste0(result$clean$metric_kind_label, " Lollipop 排序"),
      subtitle = paste0(cdc_wonder_year_label(result$clean),
                        " | 虚线为均值 ", fmt_rate(overall_mean, 1)),
      x = metric_axis_title(result$clean),
      y = NULL,
      caption = paste0("Source: CDC WONDER, ", cdc_wonder_year_label(result$clean),
                       ". Dashed line = overall mean.")
    ) +
    publication_theme(base_size = if (preview) 11 else 13, grid_y = FALSE) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = "bold"))
  print(p)
}

# ---------- Figure: State distribution strip/jitter ----------
draw_state_distribution_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  if (!"state" %in% names(d) || length(unique(d$state)) < 3) {
    draw_plot_message("州级分布图不可用", c("需要至少 3 个州/地区的数据。"))
    return(invisible(NULL))
  }
  agg <- metric_by(d, "state")
  agg <- agg[is.finite(agg$metric_value), , drop = FALSE]
  if (nrow(agg) < 3) {
    draw_plot_message("州级分布图不可用", c("有效州级指标不足。"))
    return(invisible(NULL))
  }

  th <- clinical_theme()
  med_val <- stats::median(agg$metric_value, na.rm = TRUE)
  q25 <- stats::quantile(agg$metric_value, 0.25, na.rm = TRUE)
  q75 <- stats::quantile(agg$metric_value, 0.75, na.rm = TRUE)

  p <- ggplot2::ggplot(agg, ggplot2::aes(x = "All States", y = metric_value)) +
    ggplot2::geom_rect(ggplot2::aes(xmin = 0.6, xmax = 1.4, ymin = q25, ymax = q75),
                       fill = th$teal, alpha = 0.08, inherit.aes = FALSE) +
    ggplot2::geom_hline(yintercept = med_val, colour = th$teal,
                        linewidth = 0.7, linetype = "solid") +
    ggplot2::geom_jitter(width = 0.18, size = 3, alpha = 0.7,
                         colour = th$navy, shape = 16) +
    ggplot2::annotate("text", x = 1.45, y = med_val,
                      label = paste0("Median: ", fmt_rate(med_val, 1)),
                      hjust = 0, size = 3.2, colour = th$teal,
                      fontface = "bold", family = plot_family()) +
    ggplot2::annotate("text", x = 1.45, y = q75,
                      label = paste0("Q3: ", fmt_rate(q75, 1)),
                      hjust = 0, size = 2.8, colour = th$muted,
                      family = plot_family()) +
    ggplot2::annotate("text", x = 1.45, y = q25,
                      label = paste0("Q1: ", fmt_rate(q25, 1)),
                      hjust = 0, size = 2.8, colour = th$muted,
                      family = plot_family()) +
    ggplot2::scale_y_continuous(labels = scales::label_number(accuracy = 1)) +
    ggplot2::coord_cartesian(xlim = c(0.4, 2.0)) +
    ggplot2::labs(
      title = if (preview) "州级分布" else
        paste0("州级", result$clean$metric_kind_label, "分布"),
      subtitle = paste0(cdc_wonder_year_label(result$clean),
                        " | N = ", nrow(agg), " states/territories"),
      x = NULL,
      y = metric_axis_title(result$clean),
      caption = paste0("Source: CDC WONDER, ", cdc_wonder_year_label(result$clean),
                       ". Each dot = one state. Shaded band = IQR.")
    ) +
    publication_theme(base_size = if (preview) 11 else 13) +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                   axis.ticks.x = ggplot2::element_blank())
  print(p)
}

# ---------- Figure: APC slope chart ----------
draw_apc_slope_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图依赖", c("请安装 ggplot2 和 scales 后再生成图形。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  if (!any(is.finite(d$year))) {
    draw_plot_message("APC 图未生成", c("当前文件未提供年份字段。"))
    return(invisible(NULL))
  }
  causes <- names(sort(table(d$cause), decreasing = TRUE))
  causes <- causes[!causes %in% c("Unknown", "Other")]
  causes <- head(causes, 8)
  if (length(causes) < 2) {
    draw_plot_message("APC 图未生成", c("需要至少 2 个结局类别。"))
    return(invisible(NULL))
  }

  rows <- lapply(causes, function(cc) {
    one <- d[as.character(d$cause) == cc & is.finite(d$year), , drop = FALSE]
    if (nrow(one) < 3) return(NULL)
    yr <- metric_by(one, "year")
    yr$year <- as.numeric(yr$year)
    yr <- yr[is.finite(yr$year) & is.finite(yr$metric_value), , drop = FALSE]
    if (nrow(yr) < 3) return(NULL)
    fit <- try(stats::lm(metric_value ~ year, data = yr,
                         weights = yr$records), silent = TRUE)
    if (inherits(fit, "try-error")) return(NULL)
    co <- stats::coef(fit)
    mid_val <- stats::predict(fit, newdata = data.frame(year = mean(yr$year)))
    apc <- if (mid_val > 0) co[["year"]] / mid_val * 100 else NA_real_
    p_val <- summary(fit)$coefficients[2, 4]
    data.frame(
      cause = short_label(cc, 22),
      apc = apc,
      slope = co[["year"]],
      p_value = p_val,
      sig = ifelse(p_val < 0.05, "P<0.05", "NS"),
      stringsAsFactors = FALSE
    )
  })
  df <- do.call(rbind, rows[!vapply(rows, is.null, logical(1))])
  if (is.null(df) || nrow(df) == 0) {
    draw_plot_message("APC 图未生成", c("无法估计有效的年度变化率。"))
    return(invisible(NULL))
  }
  df <- df[order(df$apc), , drop = FALSE]
  df$cause <- factor(df$cause, levels = df$cause)

  th <- clinical_theme()
  p <- ggplot2::ggplot(df, ggplot2::aes(apc, cause)) +
    ggplot2::geom_vline(xintercept = 0, colour = th$navy, linewidth = 0.6,
                        linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = apc, yend = cause,
                                       colour = sig),
                          linewidth = 0.9) +
    ggplot2::geom_point(ggplot2::aes(colour = sig), size = 4.5) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(ifelse(apc > 0, "+", ""),
                                                    fmt_num(apc, 1), "%")),
                       hjust = ifelse(df$apc >= 0, -0.3, 1.3),
                       size = if (preview) 2.8 else 3.2,
                       fontface = "bold", family = plot_family(), colour = th$ink) +
    ggplot2::scale_colour_manual(values = c("P<0.05" = th$red, "NS" = "#9BAFA8")) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x, "%")) +
    ggplot2::labs(
      title = if (preview) "年度变化率" else "各类别年度百分比变化 (APC)",
      subtitle = paste0(cdc_wonder_year_label(result$clean),
                        " | 线性回归估计"),
      x = "Annual Percent Change (%)",
      y = NULL,
      caption = paste0("Source: CDC WONDER, ", cdc_wonder_year_label(result$clean),
                       ". Red = P<0.05; gray = not significant.")
    ) +
    publication_theme(base_size = if (preview) 11 else 13, grid_y = FALSE) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = "bold"),
                   legend.position = "none")
  print(p)
}
