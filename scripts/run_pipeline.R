# CDC WONDER 数据挖掘工作台 — 命令行批处理
# 项目根目录运行：Rscript scripts/run_pipeline.R [input_file] [output_dir]
args <- commandArgs(trailingOnly = TRUE)

source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

out_dir <- if (length(args) >= 2) args[[2]] else "outputs"
in_path <- if (length(args) >= 1) args[[1]] else NULL

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

message("CDC WONDER 数据挖掘工作台 — 批处理")
message("=====================================")

if (!is.null(in_path) && file.exists(in_path)) {
  message("读取文件：", in_path)
  cdc <- read_cdc_wonder_file(in_path)
} else {
  message("未提供输入文件，使用内置演示数据。")
  cdc <- make_example_cdc_wonder()
}

result <- analyze_cdc_wonder(cdc, topic = "mortality_trend", rate_var = "adj_rate")

# CSV exports
write_csv_excel(result$clean$analysis, file.path(out_dir, "cdc_clean_analysis_ready.csv"))
write_csv_excel(result$table1,          file.path(out_dir, "cdc_table1.csv"))
write_csv_excel(result$trend_table,     file.path(out_dir, "cdc_trend_table.csv"))
write_csv_excel(result$disparity_race,  file.path(out_dir, "cdc_disparity_race.csv"))
write_csv_excel(result$disparity_sex,   file.path(out_dir, "cdc_disparity_sex.csv"))
write_csv_excel(result$disparity_state, file.path(out_dir, "cdc_disparity_state.csv"))

# Reports
writeLines(cleaning_report_lines(result),  file.path(out_dir, "cdc_cleaning_report.txt"),    useBytes = TRUE)
writeLines(analysis_report_lines(result),  file.path(out_dir, "cdc_analysis_report.txt"),    useBytes = TRUE)
writeLines(manuscript_text_lines(result),  file.path(out_dir, "cdc_manuscript_draft.txt"),    useBytes = TRUE)

# Figures
plots <- list(
  list(name = "figure_cohort_flow.png",       fn = draw_cdc_flow_plot,           w = 3600, h = 2500),
  list(name = "figure_trend.png",             fn = draw_trend_plot,              w = 3900, h = 2500),
  list(name = "figure_multicause_trend.png",  fn = draw_multicause_trend_plot,   w = 4200, h = 2500),
  list(name = "figure_cause_ranking.png",     fn = draw_cause_ranking_plot,      w = 4200, h = 2500),
  list(name = "figure_disparity_race.png",    fn = function(r) draw_disparity_forest_plot(r, "race"), w = 3700, h = 2500),
  list(name = "figure_disparity_sex.png",     fn = function(r) draw_disparity_forest_plot(r, "sex"),  w = 3700, h = 1800),
  list(name = "figure_geographic_heatmap.png",fn = draw_geographic_heatmap,     w = 3700, h = 3600),
  list(name = "figure_age_gradient.png",      fn = draw_age_gradient_plot,      w = 3700, h = 2300),
  list(name = "figure_year_cause_heatmap.png",fn = draw_heatmap_plot,           w = 4200, h = 2500),
  list(name = "figure_data_completeness.png", fn = draw_completeness_plot,      w = 3600, h = 2000)
)

for (p in plots) {
  fname <- file.path(out_dir, p$name)
  message("  生成图形：", fname)
  open_plot_device(fname, width = p$w, height = p$h, res = 360)
  p$fn(result)
  dev.off()
}

message("完成。输出目录：", normalizePath(out_dir))
