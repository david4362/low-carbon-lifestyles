# Load the study data from the TRE or from a local mock file and prepare the
# tables that this pipeline uses. In TRE mode, `load_common_data.R` defines
# the paths to the raw files and recalculates aviation emissions from
# spending.

.loader_dir = tryCatch(getSrcDirectory(function() {})[1], error = function(e) NA_character_)
if (is.na(.loader_dir) || !nzchar(.loader_dir)) {
  .loader_dir = if (file.exists("R/load_common_data.R")) file.path(getwd(), "R") else getwd()
}
.loader_dir = normalizePath(.loader_dir, winslash = "/", mustWork = TRUE)
.project_dir = normalizePath(file.path(.loader_dir, ".."), winslash = "/", mustWork = TRUE)

.loader_mode = getOption("lowcarbon.data_mode", "auto")
if (!.loader_mode %in% c("auto", "tre", "mock")) {
  stop("lowcarbon.data_mode must be 'auto', 'tre', or 'mock'.")
}

# Use TRE data automatically when the study directory exists. Stop with an
# error if loading TRE data fails rather than switching to a local file.
.tre_root = file.path("/safe", "data", "studie_konsumtion_och_attityder")
.load_tre = .loader_mode == "tre" || (.loader_mode == "auto" && dir.exists(.tre_root))
USING_REAL_DATA = FALSE

if (.load_tre) {
  message("Using project-local real data loader: ", file.path(.loader_dir, "load_common_data.R"))
  source(file.path(.loader_dir, "load_common_data.R"), local = TRUE, keep.source = TRUE)

  # Rename category columns to dot suffixes because the downstream scripts
  # require dot notation and the column name `da_credit_.kr`.
  data.table::setnames(transactions, sub("_co2e$", ".co2e", sub("_kr$", ".kr", names(transactions))))
  data.table::setnames(transactions, "da_credit.kr", "da_credit_.kr")

  # Keep the latest survey and app profile for each participant. Attach columns
  # from the sampling frame and registers in place so that unmatched
  # participants remain in `users`.
  survey = survey[order(aid, submitdate), .SD[.N], by = aid]
  users[, date := as.Date(date)]
  users[, `user-created` := as.Date(`user-created`)]
  users = users[order(aid, date), .SD[.N], by = aid]
  users[profile.hometype %in% c("Villa", "Radhus"), profile.hometype := "Villa/Radhus"]
  users[sampling_frame, on = "aid", c("age", "sex", "randomsample") := .(i.age, i.gender, i.randomsample)]
  users[, sex := data.table::fcase(sex == "Kvinna", "female", sex == "Man", "male")]
  users[scb, on = "aid", c("Sun2020Niva", "pop_density") := .(i.Sun2020Niva, i.density)]

  # Sum bank income by participant, month, and income category.
  monthly_incomes = daily_income[, .(income = sum(income, na.rm = TRUE)),
                                  by = .(aid, date = month, category)]

  # Convert loaded tables to plain data frames for the downstream `dplyr`
  # scripts and remove intermediate tables to free memory.
  data.table::setDF(transactions)
  data.table::setDF(survey)
  data.table::setDF(users)
  data.table::setDF(monthly_incomes)
  data.table::setDF(sampling_frame)
  rm(transactions_long, daily_income, demographics, scb, linkage)
  invisible(gc())

  using_mock_data = FALSE
  using_prefiltered_mock = FALSE
} else {
  .mock_override = Sys.getenv("MOCK_DATA_FILE", unset = "")
  .mock_candidates = if (nzchar(.mock_override)) .mock_override else c(
    file.path(.loader_dir, "default_filter.RData"),
    file.path(.project_dir, "default_filter.RData")
  )
  .mock_file = .mock_candidates[file.exists(.mock_candidates)][1]
  if (is.na(.mock_file)) {
    stop("No mock data file found. Create default_filter.RData or set MOCK_DATA_FILE; ",
         "use lowcarbon.data_mode = 'tre' for the TRE data.")
  }
  message("Using local data file: ", .mock_file)
  .loaded = load(.mock_file)
  using_mock_data = TRUE
  if (!"using_prefiltered_mock" %in% .loaded) using_prefiltered_mock = FALSE
  USING_REAL_DATA = FALSE

  # Apply the same emissions factor for aviation to local data files that
  # `load_common_data.R` applies to TRE data.
  AVIATION_COMBUSTION_CO2_PER_PKM = 0.08
  AVIATION_TICKET_SEK_PER_PKM = 0.82
  AVIATION_NON_CO2_UPLIFT = 1.5
  AVIATION_UPSTREAM_SHARE = 0.20
  AVIATION_CO2E_PER_SEK = (
    AVIATION_COMBUSTION_CO2_PER_PKM * AVIATION_NON_CO2_UPLIFT +
      AVIATION_COMBUSTION_CO2_PER_PKM * AVIATION_UPSTREAM_SHARE
  ) / AVIATION_TICKET_SEK_PER_PKM

  if ("transactions" %in% .loaded && all(c("aviation.kr", "aviation.co2e") %in% names(transactions))) {
    aviation_idx = !is.na(transactions$aviation.kr)
    transactions$aviation.co2e[aviation_idx] = transactions$aviation.kr[aviation_idx] * AVIATION_CO2E_PER_SEK
  }
  if (all(c("monthly_emissions", "monthly_spending") %in% .loaded)) {
    aviation_spending = monthly_spending |>
      dplyr::filter(category == "aviation.kr") |>
      dplyr::transmute(aid, date, aviation_co2e = kr * AVIATION_CO2E_PER_SEK)
    monthly_emissions = monthly_emissions |>
      dplyr::left_join(aviation_spending, by = c("aid", "date")) |>
      dplyr::mutate(co2e = dplyr::if_else(
        category == "aviation.co2e" & !is.na(aviation_co2e), aviation_co2e, co2e
      )) |>
      dplyr::select(-aviation_co2e)
  }
}

# Load the lookup tables for categories from the project directory in both
# data modes.
broad_cat = read.csv(file.path(.project_dir, "broad-category.csv"), stringsAsFactors = FALSE)
broad_cat_kr = read.csv(file.path(.project_dir, "broad-category-kr.csv"), stringsAsFactors = FALSE)
USING_REAL_DATA = .load_tre
