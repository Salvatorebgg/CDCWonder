# ============================================================
# CDC Wonder Workbench — data.R
# Data ingestion, field standardization, demo generation,
# download manifests, and resource templates.
# ============================================================

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

safe_numeric <- function(x) {
  raw <- trimws(as.character(x))
  raw[raw %in% c("", "NA", "N/A", "NaN", "Suppressed", "Missing", "Unreliable",
                 "Not Applicable", "Unknown", ".")] <- NA_character_
  raw <- gsub(",", "", raw, fixed = TRUE)
  raw <- gsub("[^0-9.\\-]+", "", raw)
  suppressWarnings(as.numeric(raw))
}

fmt_num <- function(x, digits = 1) {
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits, big.mark = ","))
}

fmt_pct <- function(x, digits = 1) {
  ifelse(is.na(x), "", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}

fmt_p <- function(p) {
  ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
}

fmt_rate <- function(x, digits = 1) {
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits, big.mark = ","))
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

open_plot_device <- function(file, width = 3600, height = 2400, res = 400) {
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(filename = file, width = width, height = height, units = "px",
                  res = res, background = "white")
  } else {
    png(file, width = width, height = height, res = res, bg = "white")
  }
}

# ---------- CDC Wonder URLs ----------
cdc_wonder_home_url <- function() "https://wonder.cdc.gov/"
cdc_wonder_mortality_url <- function() "https://wonder.cdc.gov/ucd-icd10.html"
cdc_wonder_natality_url <- function() "https://wonder.cdc.gov/natality.html"
cdc_wonder_population_url <- function() "https://wonder.cdc.gov/bridged-race-population.html"
cdc_wonder_data_access_url <- function() "https://wonder.cdc.gov/"
cdc_wonder_query_guide_url <- function() "https://wonder.cdc.gov/wonder/help/faq.html"
cdc_wonder_export_help_url <- function() "https://wonder.cdc.gov/wonder/help/faq.html#Export"

# ---------- Name normalization ----------
normalize_name <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_|_$", "", x)
}

first_existing <- function(data, candidates) {
  nm <- normalize_name(names(data))
  hit <- match(normalize_name(candidates), nm)
  hit <- hit[!is.na(hit)]
  if (length(hit) == 0) return(NA_character_)
  names(data)[hit[[1]]]
}

# ---------- File readers ----------
read_txt_smart <- function(path) {
  raw <- readLines(path, warn = FALSE, encoding = "UTF-8")
  # strip BOM
  if (length(raw) > 0 && grepl("^\xEF\xBB\xBF", raw[[1]])) {
    raw[[1]] <- sub("^\xEF\xBB\xBF", "", raw[[1]])
  }
  # Find the data header line (tabular data starts after query metadata)
  # CDC Wonder exports have a header line starting with "Notes" or tab-separated columns
  # The actual data table starts after metadata notes
  header_idx <- which(grepl("^\t", raw) | grepl("^Notes", raw) | grepl("^\"Notes", raw))
  data_start <- if (length(header_idx) > 0) {
    # Find the first line that looks like a tab-separated header (no leading spaces, multiple tabs)
    tab_line <- which(grepl("^[^\t]+\t[^\t]+", raw))
    if (length(tab_line) > 0) tab_line[[1]] else 1L
  } else {
    # Try to find tab-separated header
    tab_line <- which(grepl("\t", raw))
    if (length(tab_line) > 0) tab_line[[1]] else 1L
  }

  # Read just the tabular data portion
  body <- raw[data_start:length(raw)]
  # Remove trailing "---" or total rows
  total_idx <- which(grepl("^Total", body, ignore.case = TRUE))
  if (length(total_idx) > 0) body <- body[1:(total_idx[[1]] - 1)]

  if (length(body) < 2) {
    # Fall-back: try reading whole file as TSV
    return(utils::read.delim(path, stringsAsFactors = FALSE, check.names = FALSE,
                             fileEncoding = "UTF-8", na.strings = c("", "NA", "Suppressed", "Missing")))
  }

  con <- textConnection(paste(body, collapse = "\n"))
  on.exit(close(con), add = TRUE)
  utils::read.delim(con, stringsAsFactors = FALSE, check.names = FALSE,
                    na.strings = c("", "NA", "Suppressed", "Missing", "Unreliable"))
}

read_csv_smart <- function(path) {
  first <- try(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                               fileEncoding = "UTF-8-BOM"), silent = TRUE)
  if (!inherits(first, "try-error") && ncol(first) > 1) return(first)
  second <- try(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                                 fileEncoding = "UTF-8"), silent = TRUE)
  if (!inherits(second, "try-error") && ncol(second) > 1) return(second)
  utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

read_cdc_wonder_file <- function(path, name = basename(path)) {
  ext <- tolower(tools::file_ext(name))
  if (ext == "csv") return(standardize_cdc_wonder_data(read_csv_smart(path)))
  if (ext %in% c("tsv", "txt")) {
    return(standardize_cdc_wonder_data(read_txt_smart(path)))
  }
  if (ext == "rds") return(standardize_cdc_wonder_data(readRDS(path)))
  if (ext %in% c("dta", "sav", "por")) {
    if (requireNamespace("haven", quietly = TRUE)) {
      if (ext == "dta") return(standardize_cdc_wonder_data(
        as.data.frame(haven::read_dta(path), stringsAsFactors = FALSE)))
      if (ext == "sav") return(standardize_cdc_wonder_data(
        as.data.frame(haven::read_sav(path), stringsAsFactors = FALSE)))
      return(standardize_cdc_wonder_data(
        as.data.frame(haven::read_por(path), stringsAsFactors = FALSE)))
    }
    if (ext == "dta" && requireNamespace("foreign", quietly = TRUE)) {
      return(standardize_cdc_wonder_data(
        as.data.frame(foreign::read.dta(path), stringsAsFactors = FALSE)))
    }
    stop("Reading DTA/SAV/POR requires haven package. Alternatively, export as CSV from CDC WONDER.")
  }
  if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE))
      stop("Reading Excel requires readxl package. Alternatively, export as CSV from CDC WONDER.")
    return(standardize_cdc_wonder_data(
      as.data.frame(readxl::read_excel(path), stringsAsFactors = FALSE)))
  }
  stop("Supported formats: CSV/TSV/TXT (CDC WONDER export), DTA/SAV/RDS/XLSX.")
}

# ---------- Field parsers ----------
as_sex_cdc <- function(x) {
  raw <- trimws(tolower(as.character(x)))
  num <- suppressWarnings(as.numeric(raw))
  out <- rep(NA_character_, length(raw))
  out[grepl("male|^m$", raw) | num == 1] <- "Male"
  out[grepl("female|^f$", raw) | num == 2] <- "Female"
  factor(out, levels = c("Male", "Female"))
}

as_race_ethnicity <- function(x) {
  raw <- trimws(as.character(x))
  out <- rep("Other/Unknown", length(raw))
  out[grepl("White|^w$|Non-Hispanic White", raw, ignore.case = TRUE)] <- "Non-Hispanic White"
  out[grepl("Black|African", raw, ignore.case = TRUE)] <- "Non-Hispanic Black"
  out[grepl("Hispanic|Latino", raw, ignore.case = TRUE)] <- "Hispanic"
  out[grepl("Asian|Pacific|Native Hawaiian", raw, ignore.case = TRUE)] <- "Asian/Pacific Islander"
  out[grepl("American Indian|Alaska Native", raw, ignore.case = TRUE)] <- "American Indian/Alaska Native"
  factor(out, levels = c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic",
                          "Asian/Pacific Islander", "American Indian/Alaska Native", "Other/Unknown"))
}

age_group_levels <- function() {
  c("< 1 year", "1-4 years", "5-14 years", "15-24 years", "25-34 years",
    "35-44 years", "45-54 years", "55-64 years", "65-74 years", "75-84 years", "85+ years")
}

as_age_group <- function(x) {
  raw <- trimws(as.character(x))
  lvls <- age_group_levels()
  out <- rep(NA_character_, length(raw))
  for (l in lvls) {
    out[grepl(gsub("[<>+.-]", ".", l), raw, ignore.case = TRUE) |
        grepl(l, raw, fixed = TRUE)] <- l
  }
  out[is.na(out)] <- raw[is.na(out)]
  factor(out, levels = lvls)
}

compact_factor <- function(x, max_levels = 12, unknown = "Unknown") {
  raw <- trimws(as.character(x))
  raw[is.na(raw) | !nzchar(raw)] <- unknown
  tab <- sort(table(raw), decreasing = TRUE)
  keep <- names(tab)[seq_len(min(max_levels, length(tab)))]
  raw[!(raw %in% keep)] <- "Other"
  factor(raw, levels = unique(c(keep, "Other")))
}

# ---------- Standardization ----------
standardize_cdc_wonder_data <- function(data) {
  data <- as.data.frame(data, stringsAsFactors = FALSE, check.names = FALSE)
  n <- nrow(data)

  field_map <- list(
    year        = c("Year", "year", "YEAR", "Year Code", "Yearcode"),
    month       = c("Month", "month", "MONTH", "Month Code"),
    state       = c("State", "STATE", "state", "Residence State", "Occurrence State",
                    "State of Residence", "Census Region of Residence",
                    "Census Region", "Residence Census Region",
                    "Region of Residence", "Region", "HHS Region"),
    county      = c("County", "COUNTY", "county", "County of Residence",
                    "Residence County"),
    age_group   = c("Age Group", "age_group", "Age", "Ten-Year Age Groups",
                    "Five-Year Age Groups", "Single-Year Ages", "Age Range"),
    sex         = c("Gender", "gender", "Sex", "sex", "SEX"),
    race        = c("Race", "race", "RACE", "Race/Ethnicity", "Ethnicity",
                    "Single Race", "Bridged Race"),
    hispanic    = c("Hispanic Origin", "Hispanic", "HISPANIC", "Ethnicity"),
    cause       = c("Cause of Death", "Cause", "UCD - ICD-10", "ICD-10",
                    "Underlying Cause of Death", "UCD - 113 Cause",
                    "MCD - ICD-10", "Multiple Cause of Death",
                    "UCD - 39 Cause", "UCD - 130 Cause"),
    deaths      = c("Deaths", "deaths", "DEATHS", "Death Count", "Number of Deaths"),
    births      = c("Births", "births", "BIRTHS", "Live Births", "Live Births Count",
                    "Number of Births", "Number of Live Births", "Total Births",
                    "Natality"),
    cases       = c("Cases", "cases", "CASE_COUNT", "Case Count", "Number of Cases",
                    "Cancer Cases", "Incident Cases", "Incidence Count"),
    event_count = c("Count", "Counts", "Event Count", "Events", "Records",
                    "Number", "Frequency", "Total"),
    population  = c("Population", "population", "POPULATION",
                    "Total Population", "Estimated Population"),
    crude_rate  = c("Crude Rate", "CrudeRate", "Crude Death Rate",
                    "Crude Birth Rate", "Birth Rate", "General Fertility Rate",
                    "Fertility Rate", "crude_rate"),
    adj_rate    = c("Age Adjusted Rate", "Adjusted Rate", "Age-Adjusted Rate",
                    "Age-adjusted Rate", "adj_rate", "AdjustedRate"),
    rate_se     = c("Standard Error", "Std Error", "Standard Error for Rate",
                    "rate_se", "SE"),
    rate_ci_low  = c("95% CI Lower", "Lower 95% CI", "CI Lower", "Lower CI",
                     "95%CI Lower Limit", "Lower Confidence Limit"),
    rate_ci_high = c("95% CI Upper", "Upper 95% CI", "CI Upper", "Upper CI",
                     "95%CI Upper Limit", "Upper Confidence Limit"),
    note        = c("Notes", "note", "NOTE", "Suppressed", "Flag")
  )

  pull <- function(field, default = NA) {
    col <- first_existing(data, field_map[[field]])
    if (is.na(col)) rep(default, n) else data[[col]]
  }

  out <- data.frame(
    row_id      = seq_len(n),
    year        = safe_numeric(pull("year", NA)),
    month       = safe_numeric(pull("month", NA)),
    state       = compact_factor(pull("state", NA), max_levels = 56, unknown = "Unknown"),
    county      = compact_factor(pull("county", NA), max_levels = 100, unknown = "Unknown"),
    age_group   = as_age_group(pull("age_group", NA)),
    sex         = as_sex_cdc(pull("sex", NA)),
    race        = as_race_ethnicity(pull("race", NA)),
    cause       = compact_factor(pull("cause", "Unknown"), max_levels = 50),
    deaths      = safe_numeric(pull("deaths", NA)),
    births      = safe_numeric(pull("births", NA)),
    cases       = safe_numeric(pull("cases", NA)),
    event_count = safe_numeric(pull("event_count", NA)),
    population  = safe_numeric(pull("population", NA)),
    crude_rate  = safe_numeric(pull("crude_rate", NA)),
    adj_rate    = safe_numeric(pull("adj_rate", NA)),
    rate_se     = safe_numeric(pull("rate_se", NA)),
    rate_ci_low  = safe_numeric(pull("rate_ci_low", NA)),
    rate_ci_high = safe_numeric(pull("rate_ci_high", NA)),
    note        = pull("note", ""),
    stringsAsFactors = FALSE
  )

  # Derive computed fields
  out$event_count <- ifelse(is.finite(out$event_count), out$event_count,
                            ifelse(is.finite(out$deaths), out$deaths,
                            ifelse(is.finite(out$births), out$births,
                            ifelse(is.finite(out$cases), out$cases, NA_real_))))

  out$event_type <- ifelse(is.finite(out$deaths), "Deaths",
                           ifelse(is.finite(out$births), "Births",
                           ifelse(is.finite(out$cases), "Cases",
                           ifelse(is.finite(out$event_count), "Events",
                           ifelse(is.finite(out$population), "Population", "Unknown")))))

  out$rate_per_100k <- ifelse(is.finite(out$crude_rate), out$crude_rate,
                              ifelse(is.finite(out$deaths) & is.finite(out$population) &
                                       out$population > 0,
                                     out$deaths / out$population * 1e5, NA_real_))

  # Age group numeric midpoint for trend analysis
  age_mid <- c("< 1 year" = 0.5, "1-4 years" = 2.5, "5-14 years" = 10,
               "15-24 years" = 20, "25-34 years" = 30, "35-44 years" = 40,
               "45-54 years" = 50, "55-64 years" = 60, "65-74 years" = 70,
               "75-84 years" = 80, "85+ years" = 90)
  out$age_midpoint <- age_mid[as.character(out$age_group)]
  out$age_midpoint[!is.finite(out$age_midpoint)] <- NA_real_

  # Suppression flag
  has_death_data <- any(is.finite(out$deaths))
  out$suppressed <- grepl("Suppressed|Unreliable|Missing", out$note, ignore.case = TRUE) |
    (has_death_data & is.finite(out$deaths) & out$deaths < 10 &
       (is.finite(out$population) | nzchar(as.character(out$note))))

  # Remove fully empty rows
  meaningful <- is.finite(out$year) |
    as.character(out$state) != "Unknown" |
    as.character(out$county) != "Unknown" |
    as.character(out$cause) != "Unknown" |
    is.finite(out$event_count) |
    is.finite(out$population) |
    is.finite(out$crude_rate) |
    is.finite(out$adj_rate)
  out <- out[meaningful, , drop = FALSE]

  rownames(out) <- NULL
  out
}

# ---------- Demo data ----------
make_example_cdc_wonder <- function(n_rows = 1200, seed = 20260519) {
  set.seed(seed)
  years <- 1999:2020
  states <- c("Alabama", "Alaska", "Arizona", "Arkansas", "California", "Colorado",
              "Connecticut", "Delaware", "Florida", "Georgia", "Hawaii", "Idaho",
              "Illinois", "Indiana", "Iowa", "Kansas", "Kentucky", "Louisiana",
              "Maine", "Maryland", "Massachusetts", "Michigan", "Minnesota",
              "Mississippi", "Missouri", "Montana", "Nebraska", "Nevada",
              "New Hampshire", "New Jersey", "New Mexico", "New York",
              "North Carolina", "North Dakota", "Ohio", "Oklahoma", "Oregon",
              "Pennsylvania", "Rhode Island", "South Carolina", "South Dakota",
              "Tennessee", "Texas", "Utah", "Vermont", "Virginia", "Washington",
              "West Virginia", "Wisconsin", "Wyoming", "District of Columbia")
  age_groups <- age_group_levels()
  sex_levels <- c("Male", "Female")
  race_levels <- c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic",
                   "Asian/Pacific Islander", "American Indian/Alaska Native")
  causes <- c("Diseases of heart", "Malignant neoplasms", "Cerebrovascular diseases",
              "Chronic lower respiratory diseases", "Alzheimer disease",
              "Diabetes mellitus", "Influenza and pneumonia", "Nephritis",
              "Intentional self-harm", "Unintentional injury",
              "Chronic liver disease and cirrhosis", "Septicemia",
              "Essential hypertension", "Parkinson disease", "COVID-19")

  rows <- list()
  for (i in seq_len(n_rows)) {
    yr <- sample(years, 1)
    st <- sample(states, 1)
    ag <- sample(age_groups, 1)
    sx <- sample(sex_levels, 1)
    rc <- sample(race_levels, 1, prob = c(0.60, 0.13, 0.16, 0.06, 0.05))
    cs <- sample(causes, 1)
    pop <- round(runif(1, 5000, 2e6))
    base_mort <- switch(cs,
      "Diseases of heart" = 180, "Malignant neoplasms" = 165,
      "Cerebrovascular diseases" = 42, "Chronic lower respiratory diseases" = 40,
      "Alzheimer disease" = 32, "Diabetes mellitus" = 25,
      "Influenza and pneumonia" = 18, "Nephritis" = 14,
      "Intentional self-harm" = 13, "Unintentional injury" = 45,
      "Chronic liver disease and cirrhosis" = 11, "Septicemia" = 10,
      "Essential hypertension" = 9, "Parkinson disease" = 8, "COVID-19" = 55)
    # Adjust for age
    age_factor <- ifelse(ag %in% c("75-84 years", "85+ years"), 4.5,
                        ifelse(ag %in% c("65-74 years"), 3.2,
                        ifelse(ag %in% c("55-64 years"), 2.0,
                        ifelse(ag %in% c("45-54 years"), 1.2, 0.3))))
    # Time trend: mortality declining ~1% per year
    time_factor <- exp(-0.01 * (yr - 1999))
    deaths <- round(base_mort * age_factor * time_factor * pop / 1e5 *
                    rnorm(1, 1, 0.08))
    deaths <- pmax(0, deaths)
    crude <- deaths / pop * 1e5
    adj <- crude * (0.85 + 0.15 * (ag %in% c("75-84 years", "85+ years")))
    se <- crude / sqrt(pmax(deaths, 1)) * 0.5
    rows[[i]] <- data.frame(
      Year = yr, State = st, `Age Group` = ag, Gender = sx,
      Race = rc, `UCD - ICD-10` = cs,
      Deaths = deaths, Population = pop,
      `Crude Rate` = round(crude, 1),
      `Age Adjusted Rate` = round(adj, 1),
      `Standard Error` = round(se, 2),
      `95% CI Lower` = round(crude - 1.96 * se, 1),
      `95% CI Upper` = round(crude + 1.96 * se, 1),
      Notes = "",
      check.names = FALSE, stringsAsFactors = FALSE
    )
    # Add some suppression for small cells
    if (deaths < 10 && runif(1) < 0.8) {
      rows[[i]]$Deaths <- NA
      rows[[i]]$`Crude Rate` <- NA
      rows[[i]]$`Age Adjusted Rate` <- NA
      rows[[i]]$Notes <- "Suppressed"
    }
  }

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

make_example_cdc_wonder_cancer <- function(n_rows = 1000, seed = 20260525) {
  set.seed(seed)
  years <- 2005:2022
  states <- c("Alabama", "Alaska", "Arizona", "Arkansas", "California", "Colorado",
              "Connecticut", "Delaware", "Florida", "Georgia", "Hawaii", "Idaho",
              "Illinois", "Indiana", "Iowa", "Kansas", "Kentucky", "Louisiana",
              "Maine", "Maryland", "Massachusetts", "Michigan", "Minnesota",
              "Mississippi", "Missouri", "Montana", "Nebraska", "Nevada",
              "New Hampshire", "New Jersey", "New Mexico", "New York",
              "North Carolina", "North Dakota", "Ohio", "Oklahoma", "Oregon",
              "Pennsylvania", "Rhode Island", "South Carolina", "South Dakota",
              "Tennessee", "Texas", "Utah", "Vermont", "Virginia", "Washington",
              "West Virginia", "Wisconsin", "Wyoming", "District of Columbia")
  age_groups <- c("25-34 years", "35-44 years", "45-54 years", "55-64 years",
                  "65-74 years", "75-84 years", "85+ years")
  sex_levels <- c("Male", "Female")
  race_levels <- c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic",
                   "Asian/Pacific Islander", "American Indian/Alaska Native")
  sites <- c("Lung and bronchus cancer", "Colorectal cancer", "Female breast cancer",
             "Prostate cancer", "Pancreatic cancer", "Liver cancer",
             "Leukemia", "Non-Hodgkin lymphoma", "Melanoma of skin",
             "Kidney and renal pelvis cancer")

  rows <- vector("list", n_rows)
  for (i in seq_len(n_rows)) {
    yr <- sample(years, 1)
    st <- sample(states, 1)
    ag <- sample(age_groups, 1)
    sx <- sample(sex_levels, 1)
    rc <- sample(race_levels, 1, prob = c(0.58, 0.14, 0.17, 0.07, 0.04))
    site <- sample(sites, 1)
    pop <- round(runif(1, 12000, 1.8e6))
    base_rate <- switch(site,
      "Lung and bronchus cancer" = 44,
      "Colorectal cancer" = 16,
      "Female breast cancer" = ifelse(sx == "Female", 21, 1.5),
      "Prostate cancer" = ifelse(sx == "Male", 19, 0.3),
      "Pancreatic cancer" = 12,
      "Liver cancer" = 9,
      "Leukemia" = 7,
      "Non-Hodgkin lymphoma" = 6,
      "Melanoma of skin" = 3,
      "Kidney and renal pelvis cancer" = 4)
    age_factor <- switch(as.character(ag),
      "25-34 years" = 0.08, "35-44 years" = 0.22,
      "45-54 years" = 0.72, "55-64 years" = 1.7,
      "65-74 years" = 3.0, "75-84 years" = 4.3, "85+ years" = 5.0)
    site_trend <- switch(site,
      "Lung and bronchus cancer" = -0.024,
      "Colorectal cancer" = -0.014,
      "Female breast cancer" = -0.008,
      "Prostate cancer" = -0.010,
      "Pancreatic cancer" = 0.006,
      "Liver cancer" = 0.018,
      "Leukemia" = -0.004,
      "Non-Hodgkin lymphoma" = -0.012,
      "Melanoma of skin" = -0.006,
      "Kidney and renal pelvis cancer" = 0.004)
    race_factor <- ifelse(rc == "Non-Hispanic Black", 1.18,
                   ifelse(rc == "American Indian/Alaska Native", 1.12,
                   ifelse(rc == "Asian/Pacific Islander", 0.78, 1.0)))
    sex_factor <- ifelse(sx == "Male", 1.12, 0.96)
    rate <- base_rate * age_factor * exp(site_trend * (yr - min(years))) *
            race_factor * sex_factor * rnorm(1, 1, 0.09)
    rate <- pmax(rate, 0.05)
    deaths <- round(rate * pop / 1e5)
    crude <- deaths / pop * 1e5
    adj <- crude * (0.92 + 0.08 * (ag %in% c("75-84 years", "85+ years")))
    se <- crude / sqrt(pmax(deaths, 1)) * 0.55
    rows[[i]] <- data.frame(
      Year = yr, State = st, `Age Group` = ag, Gender = sx,
      Race = rc, `UCD - ICD-10` = site,
      Deaths = deaths, Population = pop,
      `Crude Rate` = round(crude, 1),
      `Age Adjusted Rate` = round(adj, 1),
      `Standard Error` = round(se, 2),
      `95% CI Lower` = round(pmax(0, crude - 1.96 * se), 1),
      `95% CI Upper` = round(crude + 1.96 * se, 1),
      Notes = "",
      check.names = FALSE, stringsAsFactors = FALSE
    )
    if (deaths < 10 && runif(1) < 0.75) {
      rows[[i]]$Deaths <- NA
      rows[[i]]$`Crude Rate` <- NA
      rows[[i]]$`Age Adjusted Rate` <- NA
      rows[[i]]$Notes <- "Suppressed"
    }
  }

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

cdc_wonder_demo_catalog <- function() {
  data.frame(
    id = c("mortality_core", "cancer_sites"),
    title = c("演示数据 A：主要死因死亡率", "演示数据 B：肿瘤死亡趋势"),
    description = c(
      "1999-2020 年，州/年龄/性别/种族/死因分层，用于展示标准死亡率流程。",
      "2005-2022 年，常见肿瘤部位分层，用于展示专病趋势和差异分析。"
    ),
    stringsAsFactors = FALSE
  )
}

make_demo_cdc_wonder <- function(dataset = "mortality_core", n_rows = NULL) {
  dataset <- dataset %||% "mortality_core"
  if (identical(dataset, "cancer_sites")) {
    return(make_example_cdc_wonder_cancer(n_rows = n_rows %||% 1000))
  }
  make_example_cdc_wonder(n_rows = n_rows %||% 1200)
}

# ---------- Topic catalog ----------
cdc_wonder_topic_catalog <- function() {
  data.frame(
    topic = c("mortality_trend", "cause_disparity", "geographic_compare",
              "cancer_trend", "natality_trend", "demographic_analysis", "custom"),
    title = c(
      "全因/专因死亡率时间趋势",
      "死因别/种族健康差异",
      "州/县地理空间比较",
      "肿瘤发病率/死亡率趋势",
      "出生结局与母婴健康趋势",
      "人口学分层描述分析",
      "自定义 CDC WONDER 研究"
    ),
    database = c(
      "根本死因数据库 (UCD)",
      "根本死因 / 多重死因数据库",
      "根本死因 / 桥接种族人口估算",
      "CDC WONDER 肿瘤统计",
      "CDC WONDER 出生数据",
      "Underlying Cause of Death / Natality / Population",
      "按需求选择 CDC WONDER 数据库"
    ),
    exposure = c("年份 / 时间段", "种族-族裔 / ICD-10 死因",
                 "州 / 县", "年份 / 肿瘤部位",
                 "年份 / 孕产妇特征", "年龄 / 性别 / 种族分层",
                 "自定义分层变量"),
    outcome = c("每 10 万人年龄调整死亡率",
                "死因别死亡率差异 / 率比",
                "地理率差异 / 空间聚集",
                "肿瘤发病率或死亡率",
                "婴儿死亡率 / 早产率",
                "率或计数的描述性汇总",
                "自定义结局"),
    note = c(
      "最经典的分析路径，适合做 Joinpoint 趋势、年龄-时期-队列模型。",
      "适合健康公平性研究，需要报告绝对和相对差异。",
      "适合公共卫生资源配置、热点探测和环境健康研究。",
      "注意区分发病率/死亡率、原发/全部部位。",
      "需要关注出生登记完整性，可采用多水平模型。",
      "适合报告基线特征和分层估计。",
      "上传后在左侧选择数据库、暴露和结局变量即可。"
    ),
    stringsAsFactors = FALSE
  )
}

# ---------- Download manifest ----------
cdc_wonder_download_manifest <- function(topic = "mortality_trend") {
  catalog <- cdc_wonder_topic_catalog()
  row <- catalog[catalog$topic == topic, , drop = FALSE]
  if (nrow(row) == 0) row <- catalog[1, , drop = FALSE]
  data.frame(
    item = c("官方入口", "数据库", "权限要求", "查询步骤", "推荐分组",
             "指标选择", "必选变量", "建议变量", "导出格式", "上传后分析"),
    value = c(
      cdc_wonder_mortality_url(),
      row$database[[1]],
      "公开数据，无需额外权限。下载前建议阅读 CDC WONDER 使用条款和数据引用要求。",
      "1. 选择数据库 -> 2. 组织表格布局(行/列变量) -> 3. 选择指标(死亡数/率) -> 4. 设定筛选条件 -> 5. 发送查询 -> 6. 导出 TSV/CSV",
      "按年份(行) × 死因(列) 或 按年份(行) × 州(列) 等布局，一次查询覆盖分析所需的全部分层。",
      "勾选 Deaths + Population + Crude Rate + Age-adjusted Rate，后续分析会用到。",
      "Year; Deaths; Population; Crude Rate；至少保留一个分组变量。",
      "Age Group; Sex; Race; State; Cause of Death; Standard Error; 95% CI 上下限。",
      "导出时选择 Export -> Tab-delimited (.tsv) 或 CSV；保留原始列名和 Notes 字段。",
      paste0(row$title[[1]], "：", row$exposure[[1]], " -> ", row$outcome[[1]])
    ),
    note = c(
      "CDC WONDER 首页 -> Underlying Cause of Death 或 Natality 等。",
      "根据研究目的选择，注意区分粗死亡率与年龄调整率。",
      "CDC WONDER 为公开政府数据，但发表时需引用数据来源。",
      "建议先做一次小范围查询测试变量和取值后再导出正式分析文件。",
      "每个维度的分类级别合理控制（如年龄用十岁组而非单岁），避免零格点过多。",
      "Age-adjusted rate 使用 2000 US Standard Population。",
      "年份是趋势分析的必需变量，没有年份只能做汇总描述。",
      "这些字段用于分层、混杂控制和写作解释。",
      "不要手动修改 CDC WONDER 导出的列名和格式；系统会自动识别常见字段。",
      row$note[[1]]
    ),
    stringsAsFactors = FALSE
  )
}

cdc_wonder_download_artifact_plan <- function(topic = "mortality_trend") {
  catalog <- cdc_wonder_topic_catalog()
  row <- catalog[catalog$topic == topic, , drop = FALSE]
  if (nrow(row) == 0) row <- catalog[1, , drop = FALSE]
  topic_slug <- normalize_name(topic %||% row$topic[[1]])
  if (!nzchar(topic_slug)) topic_slug <- row$topic[[1]]

  data.frame(
    stage = sprintf("%02d", 1:8),
    artifact = c(
      "原始结果表",
      "图表图片",
      "地图图片",
      "Notes / Citation",
      "Query Criteria",
      "Request Form 截图",
      "API Options / 请求参数",
      "本项目分析产物"
    ),
    where = c(
      "Results 页签右上角 Export / Download",
      "Chart 页签中的图形区域或页面下载控件",
      "Map 页签中的地图区域或页面下载控件",
      "Results、Chart、Map 页面下方 Notes 与 Citation 区域",
      "页面下方 Query Criteria 链接或结果页末尾",
      "Request Form 页签，尤其是分组、筛选、指标选择区域",
      "API Options 按钮或结果页中的 API 入口",
      "本 Shiny 项目 STEP 04 / STEP 05 下载按钮"
    ),
    action = c(
      "优先导出 CSV 或 Tab-delimited 文本；保留原始列名、Notes 和 Total 行，另存一份清洗副本。",
      "保存 PNG/图片；若页面没有直接下载按钮，右键图片另存或将网页打印为 PDF。",
      "保存地图 PNG/图片；同时保存图例，图例有时是单独图片或页面元素。",
      "复制或保存整段 Notes、Citation、查询日期和数据版本，投稿时直接引用。",
      "保存查询条件，确保后续能复现行列布局、筛选条件、指标和排序方式。",
      "截屏保存完整 Request Form；特别适合记录复杂 ICD、年龄组、州/县筛选。",
      "保存 API 请求参数，适合批量复现或后续写 R/Python 抓取脚本。",
      "导出清洗数据、Table 1、趋势表、图表 PNG、清洗报告、分析报告和论文模板。"
    ),
    recommended_format = c(
      "CSV / TSV / TXT",
      "PNG / PDF",
      "PNG / PDF",
      "TXT / PDF / HTML",
      "TXT / PDF / HTML",
      "PNG / PDF",
      "TXT / XML / JSON",
      "CSV / PNG / TXT"
    ),
    file_name = c(
      paste0(topic_slug, "_01_raw_results.tsv"),
      paste0(topic_slug, "_02_wonder_chart.png"),
      paste0(topic_slug, "_03_wonder_map.png"),
      paste0(topic_slug, "_04_notes_citation.txt"),
      paste0(topic_slug, "_05_query_criteria.txt"),
      paste0(topic_slug, "_06_request_form.png"),
      paste0(topic_slug, "_07_api_options.txt"),
      paste0(topic_slug, "_08_analysis_outputs.zip")
    ),
    app_usage = c(
      "上传到 STEP 03 做字段识别、清洗和分析。",
      "作为官网原始图备份，与本项目重绘图互相核对。",
      "作为官网原始地图备份，必要时用于补充材料。",
      "用于 Methods、Data source、Figure footnote 和参考文献。",
      "用于审稿复现、敏感性分析和版本追踪。",
      "用于团队交接和投稿前人工复核。",
      "用于自动化复现，不建议替代原始结果表归档。",
      "用于论文初稿、补充材料和内部交付。"
    ),
    archive_note = c(
      "原始文件只读保存；不要直接在原件上改列名或删行。",
      "记录图表页使用的分组、排序和指标。",
      "地图需同时记录地理层级和颜色分组。",
      "保留 CDC WONDER 建议引用和查询日期。",
      "与原始结果表放在同一文件夹。",
      "复杂查询必须保存，避免复现时遗漏筛选。",
      "API 输出若很长，可压缩保存。",
      "正式投稿前以人工复核后的版本为准。"
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# ---------- Variable template ----------
cdc_wonder_variable_template <- function() {
  data.frame(
    field = c("project", "database", "query_date", "years", "geography",
              "population", "exposure", "outcome", "covariates",
              "age_standard", "exclusions", "codebook_note"),
    value = "",
    example = c(
      "1999-2020 年美国成人心脏病死亡率趋势",
      "CDC WONDER 根本死因数据库，ICD-10：I00-I09, I11, I13, I20-I51",
      "2026-05-20 从 wonder.cdc.gov 查询并导出",
      "1999-2020，按年",
      "美国全国、50 州和 DC",
      "全部年龄、男女合计、全部种族",
      "年份（连续）/ 时期（1999-2005、2006-2013、2014-2020）",
      "每 10 万人年龄调整心脏病死亡率",
      "年龄组、性别、种族/族裔、州、城乡分层",
      "2000 US Standard Population（CDC WONDER 默认）",
      "CDC WONDER 抑制 <10 死亡数的单元；排除不完整年份",
      "记录 ICD-10 编码、年龄组、抑制规则和人口标准"
    ),
    stringsAsFactors = FALSE
  )
}

# ---------- Official steps ----------
cdc_wonder_official_steps <- function() {
  data.frame(
    step = sprintf("Step %d", 1:8),
    action = c(
      "打开 CDC WONDER 首页",
      "选择目标数据库",
      "组织查询布局",
      "设定筛选条件",
      "选择输出指标",
      "发送查询并检查",
      "导出数据文件",
      "上传到本项目"
    ),
    detail = c(
      "访问 wonder.cdc.gov，阅读数据库列表和简要说明。",
      "如 Underlying Cause of Death、Natality、Cancer、Bridged-Race Population 等。",
      "把年份拖到行、死因拖到列，形成交叉表；也可按州、年龄、性别进一步分层。",
      "建议按年龄组和年份限定分析范围，避免数据过大。",
      "必须选择 Deaths + Population + Crude Rate + Age-Adjusted Rate。",
      "确认结果页无异常零值或全部抑制的小格点，必要时调整分组。",
      "Export -> Tab-delimited (.tsv) 或 CSV，保存原始文件到本地。",
      "上传 TSV/CSV/TXT；系统自动识别 CDC WONDER 字段并启动标准化。"
    ),
    common_mistake = c(
      "用非官方转发链接或过期缓存。",
      "选错数据库导致指标不匹配（如用 Multiple Cause 做根本死因分析）。",
      "把过多维度压进一次查询（如年份×州×年龄×性别×种族），导致太多零值。",
      "忘记排除不完整的年份或地理单位。",
      "只勾选 Deaths 不选 Population 和 Rate。",
      "零值处不检查是否被 CDC WONDER 抑制。",
      "使用 CSV 但丢失了列名或编码，导致字段无法识别。",
      "上传前手动合并多个查询文件，破坏字段对应关系。"
    ),
    stringsAsFactors = FALSE
  )
}

# ---------- Readiness questions ----------
cdc_wonder_readiness_questions <- function() {
  data.frame(
    question = c("研究问题", "数据库选型", "时间跨度", "地理单元", "人群定义",
                 "指标定义", "分析单元", "写作边界"),
    standard = c(
      "能写成 人群 + 时间范围 + 地理 + 暴露/分层 + 结局/指标 这一句话。",
      "清楚使用的是根本死因(UCD)、多重死因(MCD)、出生数据还是人口估算。",
      "年份范围、间隔(年/月)明确，且数据在该时间内完整可用。",
      "国家、州或县级水平的聚合分析，不推断个体。",
      "年龄组、性别、种族的纳入标准清楚。",
      "死亡率、发病率、粗率与调整率的选择和计算方式被确认。",
      "数据是聚合计数，分析单位为 年份-州-分组 等交叉格点。",
      "写 ecological association / population-level trend，避免虚假个体推断。"
    ),
    output = c("PECO/ecological", "Methods", "time series", "spatial unit",
               "population", "rate definition", "data structure", "limitations"),
    stringsAsFactors = FALSE
  )
}

# ---------- Database fit table ----------
cdc_wonder_database_fit_table <- function() {
  data.frame(
    fit = c("高度适合", "谨慎使用", "探索性", "不适合"),
    study_type = c(
      "死亡率、出生结局或肿瘤率的生态学时间趋势、地理比较和人口差异分析",
      "空间回归、年龄-时期-队列分解、小区域估计",
      "Joinpoint 回归、贝叶斯时空模型、监测方法展示",
      "个体临床风险预测、治疗疗效、因果推断、医院特异结局"
    ),
    reason = c(
      "CDC WONDER 是美国人口层面死亡、出生和部分肿瘤统计的权威公开来源，并提供标准化率。",
      "需要谨慎处理抑制单元、空间自相关和生态学偏倚。",
      "复杂模型可挖掘更多模式，但必须透明报告假设和敏感性分析。",
      "这些问题需要个体级或临床数据；CDC WONDER 只提供聚合计数。"
    ),
    writing_boundary = c(
      "人口层面趋势 / 地理差异 / 生态学关联",
      "补充敏感性分析，并明确讨论生态学谬误",
      "假设生成 / 方法展示",
      "考虑 NHANES、SEER、MIMIC 或其他个体级数据"
    ),
    stringsAsFactors = FALSE
  )
}

# ---------- Route cards ----------
cdc_wonder_route_cards <- function() {
  data.frame(
    step = c("01", "02", "03", "04", "05"),
    title = c("研究设计", "数据包", "清洗质控", "图表分析", "写作导出"),
    text = c(
      "问题、数据库、指标",
      "官网查询与导出规格",
      "字段识别与抑制处理",
      "Table 1、趋势、差异",
      "图表、表格、论文骨架"
    ),
    stringsAsFactors = FALSE
  )
}

# ---------- Resource catalog ----------
cdc_wonder_resource_catalog <- function() {
  data.frame(
    resource = c("官方下载核对清单 CSV", "演示聚合数据 CSV",
                 "变量记录模板 CSV", "可复现 R 代码",
                 "论文模板 TXT", "投稿核对表 CSV"),
    purpose = c(
      "按清单完成数据库、布局、指标和年份选择。",
      "离线跑通上传、清洗、趋势分析、作图和写作流程。",
      "记录数据库版本、ICD 编码、年龄组、抑制规则和人口标准。",
      "在 Shiny 之外用 Rscript 复现关键结果。",
      "快速生成摘要、方法、结果和讨论的初稿骨架。",
      "投稿前复核 STROBE、数据来源、图注和局限性。"
    ),
    stringsAsFactors = FALSE
  )
}

# ---------- Field inventory ----------
cdc_wonder_field_label <- function(field) {
  labels <- c(
    year = "年份",
    month = "月份",
    state = "州/地区",
    county = "县",
    age_group = "年龄组",
    sex = "性别",
    race = "种族/族裔",
    cause = "死因",
    deaths = "死亡数",
    births = "出生数",
    cases = "病例数",
    event_count = "事件数",
    event_type = "事件类型",
    population = "人口数",
    crude_rate = "每 10 万人粗率",
    adj_rate = "每 10 万人年龄调整率",
    rate_se = "率标准误",
    rate_ci_low = "95%CI 下限",
    rate_ci_high = "95%CI 上限",
    rate_per_100k = "每 10 万人率",
    suppressed = "抑制标记"
  )
  if (field %in% names(labels)) labels[[field]] else field
}

cdc_wonder_field_label_en <- function(field) {
  labels <- c(
    year = "Year",
    month = "Month",
    state = "State/Territory",
    county = "County",
    age_group = "Age Group",
    sex = "Sex",
    race = "Race/Ethnicity",
    cause = "Cause of Death",
    deaths = "Deaths",
    births = "Births",
    cases = "Cases",
    event_count = "Event Count",
    event_type = "Event Type",
    population = "Population",
    crude_rate = "Crude Rate per 100,000",
    adj_rate = "Age-Adjusted Rate per 100,000",
    rate_se = "Standard Error",
    rate_ci_low = "95% CI Lower",
    rate_ci_high = "95% CI Upper",
    rate_per_100k = "Rate per 100,000",
    suppressed = "Suppression Flag"
  )
  if (field %in% names(labels)) labels[[field]] else field
}

cdc_wonder_field_summary <- function(data) {
  data <- standardize_cdc_wonder_data(data)
  fields <- c("year", "state", "age_group", "sex", "race", "cause",
              "deaths", "births", "cases", "event_count", "population",
              "crude_rate", "adj_rate", "rate_per_100k")
  rows <- lapply(fields, function(field) {
    vals <- data[[field]]
    missing <- mean(is.na(vals) | (!is.numeric(vals) & !nzchar(as.character(vals))))
    examples <- if (is.numeric(vals) || is.integer(vals)) {
      num <- vals[is.finite(vals)]
      if (length(num) > 0) {
        rng <- range(num, na.rm = TRUE)
        paste0(fmt_num(rng[[1]], 1), " – ", fmt_num(rng[[2]], 1))
      } else ""
    } else {
      paste(head(sort(unique(as.character(stats::na.omit(vals)))), 8), collapse = "; ")
    }
    data.frame(
      字段 = field,
      标签 = cdc_wonder_field_label(field),
      唯一值数 = length(unique(stats::na.omit(as.character(vals)))),
      缺失率 = fmt_pct(missing),
      示例 = examples,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# ---------- R code generator ----------
make_analysis_code <- function() {
  paste(
    'source(file.path("R", "data.R"), encoding = "UTF-8")',
    'source(file.path("R", "analysis.R"), encoding = "UTF-8")',
    '',
    '# Read CDC WONDER export (TSV/CSV/TXT)',
    'cdc <- read_cdc_wonder_file("cdc_wonder_export.txt")',
    'result <- analyze_cdc_wonder(',
    '  cdc,',
    '  topic     = "mortality_trend",',
    '  rate_var  = "adj_rate",',
    '  filter_state = NULL,',
    '  filter_cause = NULL',
    ')',
    '',
    '# Export tables',
    'write_csv_excel(result$clean$analysis, "cdc_clean_analysis.csv")',
    'write_csv_excel(result$table1, "cdc_table1.csv")',
    'write_csv_excel(result$trend_table, "cdc_trend_table.csv")',
    '',
    '# Publication-grade figures (400 DPI)',
    'open_plot_device("fig1_trend.png", width = 3600, height = 2400, res = 400)',
    'draw_trend_plot(result)',
    'dev.off()',
    '',
    'open_plot_device("fig2_ranking.png", width = 3600, height = 2800, res = 400)',
    'draw_cause_ranking_plot(result)',
    'dev.off()',
    '',
    'open_plot_device("fig3_forest_race.png", width = 3600, height = 2400, res = 400)',
    'draw_disparity_forest_plot(result, "race")',
    'dev.off()',
    '',
    'open_plot_device("fig4_heatmap.png", width = 3600, height = 2400, res = 400)',
    'draw_heatmap_plot(result)',
    'dev.off()',
    '',
    'open_plot_device("fig5_age.png", width = 3600, height = 2400, res = 400)',
    'draw_age_gradient_plot(result)',
    'dev.off()',
    '',
    'open_plot_device("fig6_lollipop.png", width = 3600, height = 2400, res = 400)',
    'draw_lollipop_plot(result)',
    'dev.off()',
    '',
    'open_plot_device("fig7_apc.png", width = 3600, height = 2400, res = 400)',
    'draw_apc_slope_plot(result)',
    'dev.off()',
    '',
    '# Manuscript template',
    'writeLines(manuscript_text_lines(result), "manuscript_draft.txt")',
    sep = "\n"
  )
}

# ---------- Submission checklist ----------
cdc_wonder_submission_checklist <- function() {
  data.frame(
    item = c(
      "Database & version", "Query date", "ICD codes", "Time period",
      "Geographic unit", "Age standard", "Age groups", "Measure definition",
      "Suppression rule", "Sample flow", "Model specification", "Figure footnotes",
      "Ecological framing", "Reproducibility"
    ),
    check = c(
      "Specify CDC WONDER database (e.g., UCD ICD-10), data years, and access date.",
      "Report the exact date the query was executed and file exported.",
      "List all ICD-10 codes used to define outcome categories.",
      "State study period and justify year selection (data availability, policy changes).",
      "Define geographic level (national, state, county) and any exclusions.",
      "State age-adjustment standard (2000 US Standard Population for CDC WONDER).",
      "List included age groups and any exclusions (e.g., <1 year excluded).",
      "Define deaths, population, crude rate, age-adjusted rate, and confidence intervals.",
      "Describe handling of CDC WONDER suppressed cells (<10 events).",
      "Report: exported units -> standardized -> excluded -> final analytic set.",
      "If regression used: specify covariates, link function, weights, and software version.",
      "Each figure: data source, measure, population, time period, suppression note.",
      "Use 'ecological association' / 'population-level trend'; avoid individual-level causal language.",
      "Archive raw export, query screenshot, R script, and sessionInfo() output."
    ),
    stringsAsFactors = FALSE
  )
}
