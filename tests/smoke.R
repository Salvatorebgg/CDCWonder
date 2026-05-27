# CDC WONDER Teaching Navigator smoke test
# Run from project root: Rscript tests/smoke.R

message("=== CDC WONDER Teaching Navigator Smoke Test ===")

source(file.path("R", "guide.R"), encoding = "UTF-8")

stopifnot2 <- function(cond, msg) {
  if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE)
}

message("1. Official sources ...")
sources <- cdc_wonder_official_sources()
stopifnot2(nrow(sources) >= 10, "Official source directory is too short")
stopifnot2(any(grepl("quickstart", sources$url)), "Quick Start official link missing")
stopifnot2(any(grepl("table_response", sources$url)), "Results/Table help official link missing")
stopifnot2(any(grepl("chart_response", sources$url)), "Chart help official link missing")
stopifnot2(any(grepl("map_response", sources$url)), "Map help official link missing")
stopifnot2(any(grepl("wonder-api", sources$url)), "API help official link missing")

message("2. Research goals and official tool catalog ...")
goals <- cdc_wonder_research_goals()
catalog <- cdc_wonder_tool_catalog()
stopifnot2(nrow(goals) == 7, "Expected 7 teaching goals")
stopifnot2(all(c("mortality_trend", "natality_summary", "api_repro") %in% goals$goal),
           "Core research goals missing")
stopifnot2(all(c("results_table", "chart_line", "map_state", "api_options") %in% catalog$key),
           "Core WONDER tools missing")

message("3. Plan generation ...")
plan <- cdc_wonder_make_plan(
  goal = "geographic_map",
  database = "Underlying Cause of Death, ICD-10",
  group_by = "State",
  and_by = "Year",
  measure = "Age-Adjusted Rate",
  geography = "United States / State",
  year_range = "2018-2022"
)
stopifnot2(plan$tool$key[[1]] == "map_state", "Geographic map goal should default to Map")
stopifnot2(nrow(cdc_wonder_parameter_log(plan)) >= 10, "Parameter log is incomplete")
stopifnot2(nrow(cdc_wonder_workflow_steps(plan)) == 8, "Workflow should have 8 official steps")
stopifnot2(any(grepl("Map", cdc_wonder_plan_summary(plan)$内容)), "Plan summary should mention Map")

message("4. Downloadable templates ...")
stopifnot2(nrow(cdc_wonder_output_decision_table()) >= 8, "Output decision table is incomplete")
stopifnot2(nrow(cdc_wonder_reproducibility_checklist()) >= 12, "Checklist is incomplete")
stopifnot2(length(cdc_wonder_methods_template(plan)) >= 5, "Methods template too short")
stopifnot2(length(cdc_wonder_beginner_manual(plan)) >= 10, "Beginner manual too short")

tmp_csv <- tempfile(fileext = ".csv")
write_csv_excel(cdc_wonder_parameter_log(plan), tmp_csv)
stopifnot2(file.exists(tmp_csv) && file.info(tmp_csv)$size > 100, "CSV writer failed")
unlink(tmp_csv)

message("5. Compatibility helpers ...")
stopifnot2(nrow(cdc_wonder_links()) >= 8, "Compatibility official links missing")
stopifnot2(nrow(cdc_wonder_workflow()) == 7, "Compatibility workflow should have 7 teaching steps")
stopifnot2(nrow(cdc_wonder_asset_checklist()) >= 8, "Asset checklist missing")
stopifnot2(all(c("database", "query_date", "saved_url", "measures", "citation") %in% cdc_wonder_query_log_template()$field),
           "Query log template missing required fields")

message("6. Shiny app parses ...")
invisible(parse("app.R"))

message("=== All CDC WONDER smoke tests passed ===")
