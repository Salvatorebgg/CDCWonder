# CDC Wonder Workbench — smoke test
# Run from project root: Rscript tests/smoke.R
message("=== CDC Wonder Smoke Test ===")

source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

stopifnot <- function(cond, msg) {
  if (!isTRUE(cond)) stop("FAIL: ", msg)
}

# 1. Demo data generation
message("1. Demo data ...")
demo <- make_example_cdc_wonder(n_rows = 300)
stopifnot(nrow(demo) >= 100, "Demo data should have >= 100 rows")
stopifnot("Year" %in% names(demo), "Year column missing")
stopifnot("Deaths" %in% names(demo), "Deaths column missing")
cancer_demo <- make_demo_cdc_wonder("cancer_sites", n_rows = 240)
stopifnot(nrow(cancer_demo) >= 100, "Cancer demo data should have >= 100 rows")
stopifnot("Malignant" %in% paste(names(cancer_demo), collapse = " ") ||
          "UCD - ICD-10" %in% names(cancer_demo), "Cancer demo cause column missing")

# 2. Standardization
message("2. Standardization ...")
std <- standardize_cdc_wonder_data(demo)
stopifnot(nrow(std) > 0, "Standardization produced empty data")
stopifnot("year" %in% names(std), "year field missing after standardization")
stopifnot("rate_per_100k" %in% names(std) || "crude_rate" %in% names(std),
          "No rate field after standardization")
message(sprintf("   Standardized: %d rows, %d states, %d causes",
                nrow(std), length(unique(std$state)), length(unique(std$cause))))

natality <- data.frame(
  `Census Region of Residence` = c(
    "Census Region 1: Northeast (CENS-R1)",
    "Census Region 2: Midwest (CENS-R2)",
    "Census Region 3: South (CENS-R3)",
    "Census Region 4: West (CENS-R4)"
  ),
  Births = c("134,436", "177,221", "349,932", "196,396"),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
std_natality <- standardize_cdc_wonder_data(natality)
stopifnot(nrow(std_natality) == 4, "Natality count-only rows should be retained")
stopifnot("births" %in% names(std_natality), "Births field missing after standardization")
stopifnot(sum(std_natality$births, na.rm = TRUE) == 857985,
          "Natality Births count parsed incorrectly")
stopifnot(length(unique(std_natality$state)) == 4,
          "Census Region of Residence should map to geography")

# 3. CSV round-trip
message("3. CSV round-trip ...")
tmp <- tempfile(fileext = ".csv")
write_csv_excel(demo, tmp)
rd <- read_cdc_wonder_file(tmp)
stopifnot(nrow(rd) > 0, "CSV round-trip failed")
unlink(tmp)

# 4. Topic catalog and manifests
message("4. Manifests and templates ...")
stopifnot(nrow(cdc_wonder_topic_catalog()) >= 4, "Topic catalog too short")
stopifnot(nrow(cdc_wonder_demo_catalog()) >= 2, "Demo catalog too short")
stopifnot(nrow(cdc_wonder_download_manifest("mortality_trend")) >= 5, "Download manifest too short")
stopifnot(nrow(cdc_wonder_download_manifest("cause_disparity")) >= 5, "Disparity manifest too short")
stopifnot(nrow(cdc_wonder_download_artifact_plan("mortality_trend")) >= 8,
          "Download artifact plan too short")
stopifnot(nrow(cdc_wonder_variable_template()) >= 5, "Variable template too short")
stopifnot(nrow(cdc_wonder_official_steps()) >= 5, "Official steps too short")
stopifnot(nrow(cdc_wonder_readiness_questions()) >= 5, "Readiness questions too short")
stopifnot(nrow(cdc_wonder_database_fit_table()) >= 3, "Database fit table too short")
stopifnot(nrow(cdc_wonder_route_cards()) >= 4, "Route cards too short")
stopifnot(nrow(cdc_wonder_resource_catalog()) >= 4, "Resource catalog too short")
stopifnot(nrow(cdc_wonder_field_summary(demo)) >= 5, "Field summary too short")

# 5. Analysis pipeline
message("5. Analysis pipeline ...")
result <- analyze_cdc_wonder(demo, topic = "mortality_trend", rate_var = "adj_rate")
stopifnot(!is.null(result$clean), "Analysis clean object missing")
stopifnot(nrow(result$clean$analysis) > 0, "Analysis set is empty")
message(sprintf("   Clean: %d cells, %d-%d, %d areas, %d causes",
                result$clean$records_n, result$clean$year_min,
                result$clean$year_max, result$clean$n_states,
                result$clean$n_causes))

natality_result <- analyze_cdc_wonder(natality, topic = "natality_trend", rate_var = "adj_rate")
stopifnot(natality_result$clean$metric_kind == "count",
          "Natality count-only data should fall back to count analysis")
stopifnot(natality_result$clean$records_n == 4, "Natality analysis rows should be retained")
stopifnot(natality_result$clean$year_label == "未提供",
          "Natality without Year should report missing year range")
stopifnot(natality_result$clean$total_events == 857985,
          "Natality total events should equal uploaded Births")

# 6. Tables
message("6. Tables ...")
stopifnot(nrow(result$table1) > 0, "Table 1 empty")
stopifnot(nrow(result$flow) > 0, "Flow table empty")
if (nrow(result$trend_table) > 0) message("   Trend table: OK")
if (nrow(result$disparity_race) > 0) message("   Disparity race: OK")

# 7. Insights and paper
message("7. Insights and paper template ...")
stopifnot(length(result$insights) >= 2, "Should have at least 2 insights")
stopifnot(nchar(result$paper$title) > 0, "Paper title missing")
stopifnot(length(result$paper$abstract) >= 2, "Abstract too short")
stopifnot(length(result$paper$methods) >= 2, "Methods too short")
stopifnot(length(result$paper$results) >= 2, "Results too short")
stopifnot(length(result$paper$discussion) >= 2, "Discussion too short")

# 8. Reports
message("8. Reports ...")
ar <- analysis_report_lines(result)
stopifnot(length(ar) >= 5, "Analysis report too short")
cr <- cleaning_report_lines(result)
stopifnot(length(cr) >= 5, "Cleaning report too short")
mt <- manuscript_text_lines(result)
stopifnot(length(mt) >= 5, "Manuscript text too short")

# 9. Code generator
message("9. Code generator ...")
code <- make_analysis_code()
stopifnot(nchar(code) > 100, "Generated code too short")

# 10. Submission checklist
message("10. Submission checklist ...")
stopifnot(nrow(cdc_wonder_submission_checklist()) >= 8, "Checklist too short")

# 11. Figure functions (syntax check only — don't open devices)
message("11. Figure function signatures ...")
plot_fns <- c("draw_cdc_flow_plot", "draw_trend_plot", "draw_multicause_trend_plot",
              "draw_cause_ranking_plot", "draw_disparity_forest_plot",
              "draw_geographic_heatmap", "draw_age_gradient_plot",
              "draw_heatmap_plot", "draw_completeness_plot",
              "draw_lollipop_plot", "draw_apc_slope_plot",
              "draw_state_distribution_plot")
for (fn in plot_fns) {
  stopifnot(is.function(get(fn)), paste("Missing function:", fn))
}

message("=== All smoke tests passed ===")
