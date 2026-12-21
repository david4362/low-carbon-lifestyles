# Load the raw TRE study files (or a local synthetic `.RData` file in mock mode)
# and build the six analysis-ready tables used by this pipeline:
#   - `transactions`    daily category spending and emissions (wide, dot suffixes)
#   - `users`           latest dated app profile per participant, joined to frame and SCB registers
#   - `survey`          latest submitted pre-treatment survey per participant (preferring complete ESI)
#   - `monthly_incomes` bank income summed per participant x month x category (fallback and coverage)
#   - `scb_incomes`     annual SCB LISA disposable income (SEK) per participant x year
#   - `sampling_frame`  first demographics record per participant for sampling-IPW robustness
#
# In TRE mode, the six processed tables are written to `cache/` (sibling of
# `R/`) so subsequent runs can restore them via `11_read_cache.R`.

.loader_dir = tryCatch(getSrcDirectory(function() {})[1], error = function(e) NA_character_)
if (is.na(.loader_dir) || !nzchar(.loader_dir)) {
  .loader_dir = if (file.exists("R/10_load_data.R")) file.path(getwd(), "R") else getwd()
}
.loader_dir  = normalizePath(.loader_dir, winslash = "/", mustWork = TRUE)
.project_dir = normalizePath(file.path(.loader_dir, ".."), winslash = "/", mustWork = TRUE)

.loader_mode = getOption("lowcarbon.data_mode", "auto")
if (!.loader_mode %in% c("auto", "tre", "mock")) {
  stop("lowcarbon.data_mode must be 'auto', 'tre', or 'mock'.")
}

# Use TRE data automatically when the study directory exists. Stop with an
# error if loading TRE data fails rather than switching to a local file.
.load_tre = .loader_mode == "tre" || (.loader_mode == "auto" && dir.exists(TRE_ROOT))
USING_REAL_DATA = FALSE

if (.load_tre) {
  data_dir = file.path(TRE_ROOT, "data_raw")
  scb_dir  = file.path(data_dir, "register_data", "scb", "Forskningsstudie om konsumtion och attityder")
  message("Loading raw TRE study files from: ", data_dir)

  # Daily transactions: one row per participant x date, wide per-category
  # columns. Rename Stata suffixes to the dot convention used downstream and
  # apply the canonical aviation emission-intensity override from `00_constants.R`.
  transactions = haven::read_dta(file.path(data_dir, "konsumtionskollen", "full_data_prerecats_postt_260121.dta"))
  data.table::setDT(transactions)
  data.table::setnames(transactions, sub("co2e_pr2$", ".co2e", sub("kr_pr2$", ".kr", names(transactions))))
  data.table::setnames(transactions, "da_credit.kr", "da_credit_.kr")
  transactions[, date := as.Date(date)]
  transactions[, aviation.co2e := aviation.kr * AVIATION_CO2E_PER_SEK]

  # App profiles: multiple snapshots per participant keyed by `date`. Keep the
  # latest dated snapshot per `aid` (`na.last = FALSE` prevents undated rows
  # from overwriting valid snapshots) and group single-family home types.
  users = data.table::fread(file.path(data_dir, "konsumtionskollen", "kk-handels-data-dynamic-2024-09-16.csv"))
  data.table::setnames(users, gsub(":", ".", names(users)))
  users[, date := as.Date(date)]
  users[, `user-created` := as.Date(`user-created`)]
  users = users[order(aid, date, na.last = FALSE), .SD[.N], by = aid]
  users[profile.hometype %in% c("Villa", "Radhus"), profile.hometype := "Villa/Radhus"]

  # Pre-treatment survey: keep the latest submitted response per participant,
  # preferring responses with all three ESI items answered.
  survey = readxl::read_excel(file.path(data_dir, "survey_pre_treatment", "1648_Svalna_Data.xlsx"))
  data.table::setDT(survey)
  data.table::setnames(survey, "ef_id", "aid")
  survey[, .has_submit := !is.na(submitdate) & nzchar(trimws(as.character(submitdate)))]
  survey[, .has_esi := !is.na(array3_8) & !is.na(array3_9) & !is.na(array3_11)]
  survey = survey[order(aid, .has_esi, .has_submit, submitdate, na.last = FALSE), .SD[.N], by = aid]
  survey[, c(".has_submit", ".has_esi") := NULL]

  # Invitation-frame demographics: some `aid`s carry duplicate records ordered
  # by `order`; keep the first record per `aid` as the canonical sampling frame.
  demographics = haven::read_dta(file.path(data_dir, "misc", "efid_demographics.dta"))
  data.table::setDT(demographics)
  data.table::setnames(demographics, "efid", "aid")
  demographics[, gender := data.table::fcase(
    gender == "Kvinna", "Kvinna",
    gender == "K",      "Kvinna",
    gender == "Man",    "Man",
    gender == "M",      "Man"
  )]
  sampling_frame = demographics[order(aid, order), .SD[1], by = aid]

  # SCB registers: link LopNr <-> aid, attach DeSO population density and LISA
  # 2024 education (`Sun2020Niva`), and drop unlinked non-study rows.
  linkage = data.table::fread(file.path(scb_dir, "JE_Lev_KopplingLopNr.txt"))
  data.table::setnames(linkage, c("LopNr", "aid"))
  deso = data.table::fread(file.path(scb_dir, "JE_Lev_Valdelt_EU_2024.txt"))[, .(LopNr, deso = DeSO)]
  deso_density = data.table::fread(file.path(scb_dir, "deso_2018_density.csv"))
  edu_level = data.table::fread(file.path(scb_dir, "JE_Lev_LISA_2024.txt"), select = c("LopNr", "Sun2020Niva"))
  deso = merge(deso, deso_density, by = "deso", all.x = TRUE)
  scb  = merge(linkage, deso, by = "LopNr", all.x = TRUE)
  scb  = merge(scb, edu_level, by = "LopNr", all.x = TRUE)
  scb  = scb[!is.na(aid)]

  # Attach frame demographics and register controls onto `users` in place so
  # unmatched participants remain in `users`.
  users[sampling_frame, on = "aid", c("age", "sex", "randomsample") := .(i.age, i.gender, i.randomsample)]
  users[, sex := data.table::fcase(sex == "Kvinna", "female", sex == "Man", "male")]
  users[scb, on = "aid", c("Sun2020Niva", "pop_density") := .(i.Sun2020Niva, i.density)]

  # Annual SCB LISA disposable income (`DispInk04`, 100-SEK units -> annual SEK)
  # across `LISA_INCOME_YEARS` for window-weighted income matching.
  scb_incomes = data.table::rbindlist(lapply(LISA_INCOME_YEARS, function(y) {
    d = data.table::fread(file.path(scb_dir, paste0("JE_Lev_LISA_", y, ".txt")),
                          select = c("LopNr", "DispInk04"))
    d[, year := as.integer(y)]
    d
  }))
  scb_incomes = merge(linkage, scb_incomes, by = "LopNr")
  scb_incomes = scb_incomes[
    !is.na(aid),
    .(aid, year, annual_income = as.numeric(DispInk04) * 100)
  ][!is.na(annual_income)]

  # Daily bank income: sum by participant, calendar month, and income category.
  daily_income = data.table::fread(file.path(
    data_dir, "konsumtionskollen", "handels-export-2025-01-13",
    "handels-export-2025-01-13", "kk-handels-income-data-2025-01-10.csv"
  ))
  daily_income[, date := as.Date(date)]
  daily_income[, month := trunc.Date(date, "months")]
  monthly_incomes = daily_income[, .(income = sum(income, na.rm = TRUE)),
                                  by = .(aid, date = month, category)]

  # Convert loaded tables to plain data frames for the downstream `dplyr`
  # scripts and release intermediate objects.
  data.table::setDF(transactions)
  data.table::setDF(users)
  data.table::setDF(survey)
  data.table::setDF(monthly_incomes)
  data.table::setDF(scb_incomes)
  data.table::setDF(sampling_frame)
  rm(demographics, linkage, deso, deso_density, edu_level, scb, daily_income)
  invisible(gc())

  using_mock_data = FALSE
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
  load(.mock_file)
  using_mock_data = TRUE

  # Apply the same canonical aviation emission factor to synthetic mock data.
  aviation_idx = !is.na(transactions$aviation.kr)
  transactions$aviation.co2e[aviation_idx] <- transactions$aviation.kr[aviation_idx] * AVIATION_CO2E_PER_SEK
}

# Load the static category-to-broad-category lookups from the project root.
broad_cat    = read.csv(file.path(.project_dir, "broad-category.csv"),    stringsAsFactors = FALSE)
broad_cat_kr = read.csv(file.path(.project_dir, "broad-category-kr.csv"), stringsAsFactors = FALSE)

# Write processed TRE tables to `cache/` (sibling of `R/`) so subsequent runs
# can read them via `11_read_cache.R`. Mock mode never writes the cache.
if (.load_tre) {
  .cache_dir = file.path(.project_dir, "cache")
  dir.create(.cache_dir, recursive = TRUE, showWarnings = FALSE)
  nanoparquet::write_parquet(transactions,    file.path(.cache_dir, "transactions.parquet"))
  nanoparquet::write_parquet(users,           file.path(.cache_dir, "users.parquet"))
  nanoparquet::write_parquet(survey,          file.path(.cache_dir, "survey.parquet"))
  nanoparquet::write_parquet(monthly_incomes, file.path(.cache_dir, "monthly_incomes.parquet"))
  nanoparquet::write_parquet(scb_incomes,     file.path(.cache_dir, "scb_incomes.parquet"))
  nanoparquet::write_parquet(sampling_frame,  file.path(.cache_dir, "sampling_frame.parquet"))
  message("Saved parquet cache: ", .cache_dir)
}

USING_REAL_DATA = .load_tre
