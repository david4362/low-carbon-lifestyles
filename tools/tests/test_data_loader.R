# Test `R/10_load_data.R`, `R/11_read_cache.R`, `R/12_load_mock.R`,
# `tools/preflight_check.R`, `R/20_filter_data.R`, `R/87_recategorized_robustness.R`, and
# `R/88_green_sample.R` using small synthetic files in a temporary directory.

local({
  library(data.table)
  library(haven)

  project = normalizePath(getwd(), winslash = "/")
  stopifnot(length(list.files(project, pattern = "\\.R$")) == 0)
  sandbox = tempfile("lowcarbon-loader-")
  dir.create(sandbox)
  old_wd = getwd()
  on.exit({ setwd(old_wd); unlink(sandbox, recursive = TRUE) }, add = TRUE)

  r_scripts = c("00_constants.R", "01_run_logging.R", "02_utils.R",
                "10_load_data.R", "11_read_cache.R", "12_load_mock.R", "20_filter_data.R",
                "87_recategorized_robustness.R")
  lookups = c("broad-category.csv", "broad-category-kr.csv")
  dir.create(file.path(sandbox, "R"))
  dir.create(file.path(sandbox, "tools"))
  stopifnot(
    all(file.copy(file.path(project, "R", r_scripts), file.path(sandbox, "R"))),
    file.copy(file.path(project, "tools", "preflight_check.R"), file.path(sandbox, "tools")),
    all(file.copy(file.path(project, lookups), sandbox))
  )
  setwd(sandbox)
  cache = file.path(sandbox, "cache")

  # Create temporary TRE-shaped raw fixtures under `sandbox/tre/data_raw/`.
  tre_root   = file.path(sandbox, "tre")
  raw        = file.path(tre_root, "data_raw")
  konsumtion = file.path(raw, "konsumtionskollen")
  income_dir = file.path(konsumtion, "handels-export-2025-01-13", "handels-export-2025-01-13")
  survey_dir = file.path(raw, "survey_pre_treatment")
  misc_dir   = file.path(raw, "misc")
  scb_dir    = file.path(raw, "register_data", "scb", "Forskningsstudie om konsumtion och attityder")
  for (d in c(income_dir, survey_dir, misc_dir, scb_dir)) dir.create(d, recursive = TRUE)

  dates = seq(as.Date("2018-01-15"), by = "month", length.out = 14)
  tx = expand.grid(aid = c("A", "B", "D", "E"), date = dates, stringsAsFactors = FALSE)
  tx$aviationkr_pr2 = 10
  tx$aviationco2e_pr2 = 999
  tx$grocerieskr_pr2 = 100
  tx$groceriesco2e_pr2 = 10
  tx$uncategorizedkr_pr2 = 1
  tx$uncategorizedco2e_pr2 = 1
  tx$transfer_to_creditcardkr_pr2 = 0
  tx$transfer_to_creditcardco2e_pr2 = 0
  tx$da_credit_kr = 1000
  write_dta(tx, file.path(konsumtion, "full_data_prerecats_postt_260121.dta"))

  app = data.frame(
    aid = c("A", "A", "A", "B", "C", "D", "E"),
    date = as.Date(c("2019-01-01", "2020-01-01", NA, "2020-01-01", "2020-01-01", "2020-01-01", "2020-01-01")),
    `user-created` = as.Date(rep("2022-01-01", 7)),
    `nr-of-bank-accounts` = c(1, 2, 99, 1, 1, 1, 1),
    `profile:hometype` = c("Villa", "Radhus", "Lägenhet", "Lägenhet", "Villa", "Lägenhet", "Lägenhet"),
    `profile:kommun` = c("Göteborg", "Göteborg", "Stockholm", "Malmö", "Uppsala", "Malmö", "Uppsala"),
    `profile:ncars` = c(1, 0, 1, 1, 0, 1, 1),
    `profile:field_profile_household_adults` = 1, `profile:field_profile_household_children` = 0,
    `profile:field_food_diet` = c("mixed", "vegetarian", "mixed", "mixed", "mixed", "mixed", "mixed"), check.names = FALSE
  )
  fwrite(app, file.path(konsumtion, "kk-handels-data-dynamic-2024-09-16.csv"))

  # Write synthetic survey as CSV; the temporary copy of `10_load_data.R` reads
  # it with `fread`. Include an unsubmitted NA row for `A` to verify that
  # incomplete rows never overwrite submitted ones.
  survey = data.frame(ef_id = c("A", "A", "A", "B", "D", "E"),
                      submitdate = c("2024-01-01", "2024-02-01", NA_character_, "2024-01-01", "2024-01-01", "2024-01-01"),
                      array3_8 = c(1, 2, NA, 3, 2, 2), array3_9 = c(1, 2, NA, 3, 2, 2), array3_11 = c(1, 2, NA, 3, 2, 2))
  fwrite(survey, file.path(survey_dir, "1648_Svalna_Data.xlsx"))
  frame = data.frame(efid = c("A", "A", "B", "C", "D", "E", "FRAME"), order = c(1, 2, 1, 1, 1, 1, 1),
                     age = c(40, 90, 50, 60, 35, 45, 30), gender = c("K", "M", "Man", "Kvinna", "Man", "Kvinna", "M"),
                     randomsample = c(1, 0, 1, 0, 1, 1, 1), postort = "Göteborg")
  write_dta(frame, file.path(misc_dir, "efid_demographics.dta"))

  # Participant E is linked to SCB and has education and income, but has no row
  # in the DeSO file (excluded by valid_aids_density).
  fwrite(data.frame(LopNr = 1:4, aid = c("A", "B", "D", "E")), file.path(scb_dir, "JE_Lev_KopplingLopNr.txt"), sep = "\t")
  fwrite(data.frame(LopNr = 1:3, DeSO = c("D1", "D2", "D2")), file.path(scb_dir, "JE_Lev_Valdelt_EU_2024.txt"), sep = "\t")
  fwrite(data.frame(deso = c("D1", "D2"), density = c(100, 200)), file.path(scb_dir, "deso_2018_density.csv"))
  fwrite(data.frame(LopNr = 1:4, Sun2020Niva = c(400, 500, 500, 500)), file.path(scb_dir, "JE_Lev_LISA_2024.txt"), sep = "\t")
  # Write annual LISA files (2018-2023) with DispInk04 in 100-SEK units.
  # Participant A has SCB income every year; B lacks SCB income (uses KK bank
  # fallback); D lacks both SCB and bank income (excluded by valid_aids_income).
  for (yr in 2018:2023) {
    disp_a = if (yr == 2018) 3000 else 3600
    fwrite(data.frame(LopNr = 1:4, DispInk04 = c(disp_a, NA_real_, NA_real_, 3000)),
           file.path(scb_dir, paste0("JE_Lev_LISA_", yr, ".txt")), sep = "\t")
  }
  daily = data.frame(aid = c("A", "A", "A", "B", "B"),
                     date = as.Date(c("2018-01-05", "2018-01-20", "2018-02-05", "2018-01-05", "2018-02-05")),
                     category = c("income_salary", "income_salary", "income_salary", "income_other", "income_other"),
                     income = c(10, 20, 40, 50, 50))
  fwrite(daily, file.path(income_dir, "kk-handels-income-data-2025-01-10.csv"))

  # Point the sandboxed `00_constants.R` to the temporary TRE root and switch
  # `readxl::read_excel` to `data.table::fread` in the sandboxed loader copy.
  constants = readLines("R/00_constants.R", warn = FALSE)
  const_root = 'TRE_ROOT = file.path("/safe", "data", "studie_konsumtion_och_attityder")'
  stopifnot(sum(constants == const_root) == 1)
  constants[constants == const_root] = paste0("TRE_ROOT = ", encodeString(tre_root, quote = '"'))
  writeLines(constants, "R/00_constants.R")

  loader = readLines("R/10_load_data.R", warn = FALSE)
  stopifnot(sum(grepl("survey = readxl::read_excel(", loader, fixed = TRUE)) == 1)
  loader = sub("survey = readxl::read_excel(", "survey = data.table::fread(", loader, fixed = TRUE)
  writeLines(loader, "R/10_load_data.R")

  # Verify that `tools/preflight_check.R` works from both project root and
  # `tools/`, writes the sibling `cache/` on cold run, and reads it on warm run.
  for (preflight_source in c('source("tools/preflight_check.R", keep.source = TRUE)',
                             'setwd("tools"); source("preflight_check.R", keep.source = TRUE)')) {
    command = paste('options(lowcarbon.data_mode = "tre");',
                    preflight_source, '; stopifnot(isTRUE(USING_REAL_DATA), "aviation.kr" %in% broad_cat_kr$category)')
    result = suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(command)),
                                      stdout = TRUE, stderr = TRUE))
    stopifnot(is.null(attr(result, "status")), any(grepl("OK real TRE data were loaded", result, fixed = TRUE)))
  }
  cache_files = c("transactions.parquet", "users.parquet", "survey.parquet",
                  "monthly_incomes.parquet", "scb_incomes.parquet", "sampling_frame.parquet")
  stopifnot(all(file.exists(file.path(cache, cache_files))),
            length(list.files(cache)) == length(cache_files))

  options(lowcarbon.data_mode = "tre", konsumtion.code_dir = NULL)
  real = new.env(parent = globalenv())
  invisible(capture.output(source("R/00_constants.R", local = real, keep.source = TRUE)))
  invisible(capture.output(source("R/02_utils.R",     local = real, keep.source = TRUE)))
  invisible(capture.output(source("R/10_load_data.R", local = real, keep.source = TRUE)))

  # Sourcing `10_load_data.R` with `keep.source = FALSE` still resolves lookups.
  real_plain = new.env(parent = globalenv())
  invisible(capture.output(source("R/00_constants.R", local = real_plain, keep.source = FALSE)))
  invisible(capture.output(source("R/10_load_data.R", local = real_plain, keep.source = FALSE)))
  stopifnot(isTRUE(real_plain$USING_REAL_DATA), "aviation.kr" %in% real_plain$broad_cat_kr$category)
  rm(real_plain)

  # A warm preflight must use `11_read_cache.R` without calling `10_load_data.R`,
  # and `11_read_cache.R` must restore matching plain data frames.
  loader_source = readLines("R/10_load_data.R", warn = FALSE)
  writeLines('stop("raw loader was unexpectedly called")', "R/10_load_data.R")
  warm_pf = suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c("-e", shQuote('options(lowcarbon.data_mode = "tre"); source("tools/preflight_check.R", keep.source = TRUE); stopifnot(isTRUE(USING_REAL_DATA))')),
    stdout = TRUE, stderr = TRUE
  ))
  stopifnot(is.null(attr(warm_pf, "status")),
            any(grepl("Reading parquet cache:", warm_pf, fixed = TRUE)),
            any(grepl("OK real TRE data were loaded", warm_pf, fixed = TRUE)))

  cached = new.env(parent = globalenv())
  invisible(capture.output(source("R/00_constants.R",  local = cached, keep.source = TRUE)))
  invisible(capture.output(source("R/02_utils.R",      local = cached, keep.source = TRUE)))
  invisible(capture.output(source("R/11_read_cache.R", local = cached, keep.source = TRUE)))
  normalize_dates = function(df) {
    for (j in seq_along(df)) if (inherits(df[[j]], "Date")) df[[j]] = as.Date(df[[j]])
    df
  }
  for (name in c("transactions", "users", "survey", "monthly_incomes", "scb_incomes",
                 "sampling_frame", "broad_cat", "broad_cat_kr")) {
    stopifnot(is.data.frame(cached[[name]]), !is.data.table(cached[[name]]),
              identical(names(cached[[name]]), names(real[[name]])),
              nrow(cached[[name]]) == nrow(real[[name]]),
              isTRUE(all.equal(normalize_dates(cached[[name]]), normalize_dates(real[[name]]),
                               check.attributes = FALSE)))
  }
  stopifnot(isTRUE(cached$USING_REAL_DATA),
            inherits(cached$transactions$date, "Date"),
            inherits(cached$users$`user-created`, "Date"),
            inherits(cached$monthly_incomes$date, "Date"))

  # Removing one parquet file forces a reload from `10_load_data.R`.
  unlink(file.path(cache, "users.parquet"))
  incomplete_pf = suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c("-e", shQuote('options(lowcarbon.data_mode = "tre"); source("tools/preflight_check.R", keep.source = TRUE)')),
    stdout = TRUE, stderr = TRUE
  ))
  stopifnot(!is.null(attr(incomplete_pf, "status")),
            any(grepl("raw loader was unexpectedly called", incomplete_pf, fixed = TRUE)))
  writeLines(loader_source, "R/10_load_data.R")
  reload_env = new.env(parent = globalenv())
  invisible(capture.output(source("R/00_constants.R", local = reload_env, keep.source = TRUE)))
  invisible(capture.output(source("R/10_load_data.R", local = reload_env, keep.source = TRUE)))
  stopifnot(all(file.exists(file.path(cache, cache_files))))

  stopifnot(isTRUE(real$USING_REAL_DATA),
            is.data.frame(real$transactions), !is.data.table(real$transactions),
            all(c("aviation.kr", "aviation.co2e", "da_credit_.kr") %in% names(real$transactions)),
            !"da_credit.kr" %in% names(real$transactions),
            all(real$transactions$aviation.co2e == real$transactions$aviation.kr * (0.08 * 1.5 + 0.08 * 0.20) / 0.82),
            !exists("transactions_long", envir = real, inherits = FALSE),
            inherits(real$users$`user-created`, "Date"), inherits(real$monthly_incomes$date, "Date"),
            !anyDuplicated(real$users$aid), !anyDuplicated(real$survey$aid),
            real$users$age[real$users$aid == "A"] == 40,
            real$users$sex[real$users$aid == "A"] == "female",
            real$users$randomsample[real$users$aid == "A"] == 1,
            real$users$`nr-of-bank-accounts`[real$users$aid == "A"] == 2,
            real$users$profile.hometype[real$users$aid == "A"] == "Villa/Radhus",
            real$users$Sun2020Niva[real$users$aid == "A"] == 400,
            real$users$Sun2020Niva[real$users$aid == "B"] == 500,
            real$users$pop_density[real$users$aid == "B"] == 200,
            real$users$Sun2020Niva[real$users$aid == "E"] == 500,
            is.na(real$users$pop_density[real$users$aid == "E"]),
            is.na(real$users$Sun2020Niva[real$users$aid == "C"]),
            real$survey$array3_8[real$survey$aid == "A"] == 2,
            "FRAME" %in% real$sampling_frame$aid,
            real$monthly_incomes$income[real$monthly_incomes$aid == "A" &
              real$monthly_incomes$date == as.Date("2018-01-01")] == 30,
            real$scb_incomes$annual_income[real$scb_incomes$aid == "A" &
              real$scb_incomes$year == 2018L] == 300000,
            real$scb_incomes$annual_income[real$scb_incomes$aid == "A" &
              real$scb_incomes$year == 2023L] == 360000,
            !"B" %in% real$scb_incomes$aid,
            "aviation.co2e" %in% real$broad_cat$category,
            "aviation.kr" %in% real$broad_cat_kr$category)

  # Verify window-weighted SCB income matching (exact cross-year weighting,
  # 2024 carry-forward to 2023, KK bank fallback, missing exclusion) and linear
  # control construction without a missing-income dummy.
  w_exact = data.frame(aid = "A", date = seq(as.Date("2018-07-01"), by = "month", length.out = 12))
  w_mixed = data.frame(aid = "A", date = seq(as.Date("2023-07-01"), by = "month", length.out = 12))
  w_carry = data.frame(aid = "A", date = seq(as.Date("2024-01-01"), by = "month", length.out = 12))
  w_fall  = data.frame(aid = c("B", "D"), date = as.Date("2018-02-01"))
  inc_exact = real$compute_window_income(real$scb_incomes, real$monthly_incomes, w_exact, "A")
  inc_mixed = real$compute_window_income(real$scb_incomes, real$monthly_incomes, w_mixed, "A")
  inc_carry = real$compute_window_income(real$scb_incomes, real$monthly_incomes, w_carry, "A")
  inc_fall  = real$compute_window_income(real$scb_incomes, real$monthly_incomes, w_fall,  c("B", "D"))
  stopifnot(abs(inc_exact$monthly_income - 27500) < 1e-9,
            inc_exact$income_source == "scb_window_match",
            abs(inc_mixed$monthly_income - 30000) < 1e-9,
            inc_mixed$income_source == "scb_partial_carryforward",
            abs(inc_carry$monthly_income - 30000) < 1e-9,
            inc_carry$income_source == "scb_carryforward_only",
            abs(inc_fall$monthly_income[inc_fall$aid == "B"] - 50) < 1e-9,
            inc_fall$income_source[inc_fall$aid == "B"] == "kk_fallback",
            is.na(inc_fall$monthly_income[inc_fall$aid == "D"]),
            inc_fall$income_source[inc_fall$aid == "D"] == "missing")

  # Verify that `20_filter_data.R` keeps SCB (`A`) and KK-fallback (`B`)
  # participants, excludes missing-income participant (`D`) and
  # missing-density participant (`E`), and runs identically on fresh and
  # cached tables.
  real$output = file.path(sandbox, "output", "test-analysis")
  invisible(capture.output(source("R/20_filter_data.R", local = real)))
  stopifnot(dir.exists(real$output),
            setequal(real$selected_aids, c("A", "B")),
            "D" %in% real$filtered$valid_aids_income,
            "E" %in% real$filtered$valid_aids_density,
            !"E" %in% real$filtered$valid_aids_income,
            !"da_credit_.kr" %in% real$monthly_spending$category,
            !anyNA(real$monthly_spending$broad_category),
            !anyNA(real$monthly_emissions$broad_category))

  ctrl_check = real$build_control_data(
    real$users, real$scb_incomes, real$monthly_incomes, real$selected_months, real$selected_aids
  )
  stopifnot("income_centered" %in% names(ctrl_check),
            !"income_missing" %in% names(ctrl_check),
            !anyNA(ctrl_check$income_centered),
            abs(mean(ctrl_check$income_centered)) < 1e-9,
            !anyNA(ctrl_check$pop_density_log_centered),
            abs(mean(ctrl_check$pop_density_log_centered)) < 1e-9)

  cached$output = file.path(sandbox, "output", "test-analysis-cached")
  invisible(capture.output(source("R/20_filter_data.R", local = cached)))
  stopifnot(identical(cached$selected_aids, real$selected_aids),
            isTRUE(all.equal(cached$selected_months, real$selected_months, check.attributes = FALSE)),
            isTRUE(all.equal(cached$monthly_spending, real$monthly_spending, check.attributes = FALSE)),
            isTRUE(all.equal(cached$monthly_emissions, real$monthly_emissions, check.attributes = FALSE)))

  # Verify that `tools/preflight_check.R` prints `NO-GO` when a required column is missing.
  real$sampling_frame = data.frame(aid = sprintf("F%05d", 1:50000), postort = "Göteborg",
                                   age = 40, gender = "Man", randomsample = 1)
  preflight = capture.output(source("tools/preflight_check.R", local = real))
  stopifnot(any(grepl("PRE-FLIGHT: GO", preflight, fixed = TRUE)))
  saved_transactions = real$transactions
  real$transactions$aviation.co2e = NULL
  preflight = capture.output(source("tools/preflight_check.R", local = real))
  stopifnot(any(grepl("PRE-FLIGHT: NO-GO", preflight, fixed = TRUE)))
  real$transactions = saved_transactions

  # Verify that `USING_REAL_DATA` stays `FALSE` if reading a lookup table fails.
  stopifnot(file.rename("broad-category.csv", "broad-category.csv.saved"))
  incomplete = new.env(parent = globalenv())
  invisible(capture.output(source("R/00_constants.R", local = incomplete, keep.source = TRUE)))
  err = tryCatch(suppressWarnings(source("R/10_load_data.R", local = incomplete, keep.source = TRUE)), error = identity)
  stopifnot(inherits(err, "error"), !incomplete$USING_REAL_DATA)
  stopifnot(file.rename("broad-category.csv.saved", "broad-category.csv"))

  # Verify that Step 87 retains the main aviation override, annual P99 caps,
  # and plain parquet caching in `cache/`.
  recat_script = readLines(file.path(project, "R", "87_recategorized_robustness.R"), warn = FALSE)
  stopifnot(any(grepl("AVIATION_CO2E_PER_SEK", recat_script, fixed = TRUE)),
            any(grepl('winsorize_p99(recat_emissions, "co2e", recat_cap_cats)', recat_script, fixed = TRUE)),
            !any(grepl("winsorize_col", recat_script, fixed = TRUE)))

  recat_root    = file.path(sandbox, "recat_test")
  recat_proj    = file.path(recat_root, "projects", "low-carbon-lifestyles")
  recat_raw_dir = file.path(recat_root, "data_raw", "konsumtionskollen")
  dir.create(recat_proj, recursive = TRUE)
  dir.create(recat_raw_dir, recursive = TRUE)
  recat_dta = file.path(recat_raw_dir, "full_data_norecats_filters_260121.dta")
  write_dta(tx, recat_dta)
  recat_env = new.env(parent = globalenv())
  suppressPackageStartupMessages({ library(dplyr); library(collapse) })
  source("R/00_constants.R", local = recat_env)
  source("R/02_utils.R",     local = recat_env)
  recat_env$USING_REAL_DATA = TRUE
  recat_env$data_dir        = file.path(recat_root, "data_raw")
  recat_env$CACHE_DIR       = file.path(recat_proj, "cache")
  recat_env$output          = file.path(recat_proj, "out_cold")
  dir.create(recat_env$output, recursive = TRUE)
  recat_env$selected_aids   = real$selected_aids
  recat_env$selected_months = real$selected_months
  recat_env$users           = real$users
  recat_env$broad_cat       = real$broad_cat
  recat_env$target_data     = data.frame(aid = c("A", "B"), no_car = c(TRUE, FALSE),
                                         no_flying = c(TRUE, FALSE), no_meat = c(TRUE, FALSE), esi = c(0, 1))
  recat_env$ctrl_vars       = character()
  recat_env$run_lifestyle_models = function(df, ctrl) {
    data.frame(lifestyle = "no_car", outcome = "total", N = nrow(df),
               variable = "no_carTRUE", estimate = mean(df$total), p = 0.5)
  }
  setwd(recat_proj)
  invisible(capture.output(source(file.path(sandbox, "R", "87_recategorized_robustness.R"), local = recat_env)))
  recat_parquet = file.path(recat_proj, "cache", "transactions_norecats.parquet")
  stopifnot(file.exists(recat_parquet),
            file.exists(file.path(recat_env$output, "robustness_recategorized_summary.csv")))
  cold_summary = read.csv(file.path(recat_env$output, "robustness_recategorized_summary.csv"))

  unlink(recat_dta)
  recat_env$output = file.path(recat_proj, "out_warm")
  dir.create(recat_env$output, recursive = TRUE)
  invisible(capture.output(source(file.path(sandbox, "R", "87_recategorized_robustness.R"), local = recat_env)))
  warm_summary = read.csv(file.path(recat_env$output, "robustness_recategorized_summary.csv"))
  stopifnot(identical(cold_summary, warm_summary))

  recat_env$USING_REAL_DATA = FALSE
  recat_env$output = file.path(recat_proj, "out_mock")
  dir.create(recat_env$output, recursive = TRUE)
  invisible(capture.output(source(file.path(sandbox, "R", "87_recategorized_robustness.R"), local = recat_env)))
  mock_summary = read.csv(file.path(recat_env$output, "robustness_recategorized_summary.csv"))
  stopifnot(identical(mock_summary$status, "missing_recat_file"))
  setwd(sandbox)

  # Verify that `88_green_sample.R` excludes missing ESI values when computing
  # ESI bin shares.
  green_script = readLines(file.path(project, "R", "88_green_sample.R"), warn = FALSE)
  g_first  = grep("  esi_bin_row = function(d, label) {", green_script, fixed = TRUE)
  g_writes = grep("  write.csv(", green_script, fixed = TRUE)
  g_last   = g_writes[g_writes > g_first][1] - 1L
  stopifnot(length(g_first) == 1, length(g_last) == 1)
  bin_env = new.env(parent = globalenv())
  suppressPackageStartupMessages({ library(dplyr); library(tidyr) })
  eval(parse(text = green_script[g_first:g_last]), envir = bin_env)
  bin_out = bin_env$esi_bin_row(data.frame(esi = c(-1.5, -0.5, 0.5, 1.5, NA_real_)), "test")
  stopifnot(abs(bin_out$z_lt_minus_1   - 0.25) < 1e-12,
            abs(bin_out$z_minus_1_to_0 - 0.25) < 1e-12,
            abs(bin_out$z_0_to_1       - 0.25) < 1e-12,
            abs(bin_out$z_ge_1         - 0.25) < 1e-12)

  # Verify that `12_load_mock.R` loads the synthetic file named by
  # `MOCK_DATA_FILE`, applies the aviation override, and never writes `cache/`.
  mock_data = new.env(parent = emptyenv())
  mock_data$transactions    = data.frame(aid = "M", date = as.Date("2018-01-01"),
                                         aviation.kr = 10, aviation.co2e = 999)
  mock_data$users           = data.frame(aid = "M")
  mock_data$survey          = data.frame(aid = "M")
  mock_data$monthly_incomes = data.frame(aid = "M")
  mock_data$scb_incomes     = data.frame(aid = "M", year = 2023L, annual_income = 300000)
  mock_data$sampling_frame  = data.frame(aid = "M")
  save(list = ls(mock_data), file = "mock.RData", envir = mock_data)
  file.copy("mock.RData", "default_filter.RData")
  Sys.setenv(MOCK_DATA_FILE = file.path(sandbox, "mock.RData"))
  unlink(cache, recursive = TRUE)
  mock = new.env(parent = globalenv())
  invisible(capture.output(source("R/00_constants.R", local = mock, keep.source = TRUE)))
  invisible(capture.output(source("R/12_load_mock.R", local = mock, keep.source = TRUE)))
  stopifnot(!mock$USING_REAL_DATA, !dir.exists(cache),
            identical(mock$.mock_file, file.path(sandbox, "mock.RData")),
            mock$transactions$aviation.co2e == 10 * (0.08 * 1.5 + 0.08 * 0.20) / 0.82,
            "aviation.kr" %in% mock$broad_cat_kr$category)

  # Verify that `10_load_data.R` stops with an error when a raw TRE file is
  # missing and never loads the synthetic file, whatever the data mode is.
  unlink(file.path(konsumtion, "full_data_prerecats_postt_260121.dta"))
  for (mode in c("tre", "auto", "mock")) {
    options(lowcarbon.data_mode = mode)
    failed = new.env(parent = globalenv())
    invisible(capture.output(source("R/00_constants.R", local = failed, keep.source = TRUE)))
    err = tryCatch(source("R/10_load_data.R", local = failed, keep.source = TRUE), error = identity)
    stopifnot(inherits(err, "error"), !failed$USING_REAL_DATA,
              !exists("transactions", envir = failed, inherits = FALSE))
  }

  # Verify that preflight sources `12_load_mock.R` in explicit mock mode, and
  # in auto mode when TRE_ROOT does not exist.
  run_preflight = function(mode) {
    suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"),
      c("-e", shQuote(paste0('options(lowcarbon.data_mode = "', mode, '"); ',
                             'source("tools/preflight_check.R", keep.source = TRUE); ',
                             "stopifnot(!USING_REAL_DATA)"))),
      stdout = TRUE, stderr = TRUE
    ))
  }
  mock_pf = run_preflight("mock")
  constants_absent = sub(encodeString(tre_root, quote = '"'),
                         encodeString(file.path(sandbox, "absent"), quote = '"'),
                         constants, fixed = TRUE)
  writeLines(constants_absent, "R/00_constants.R")
  auto_pf = run_preflight("auto")
  for (pf in list(mock_pf, auto_pf)) {
    stopifnot(is.null(attr(pf, "status")),
              any(grepl("Using local data file:", pf, fixed = TRUE)),
              any(grepl("Local mock data was used", pf, fixed = TRUE)),
              any(grepl("PRE-FLIGHT: NO-GO", pf, fixed = TRUE)))
  }

  # Verify that `12_load_mock.R` finds `default_filter.RData` in the project
  # root when `MOCK_DATA_FILE` is unset.
  Sys.unsetenv("MOCK_DATA_FILE")
  fallback = new.env(parent = globalenv())
  invisible(capture.output(source("R/00_constants.R", local = fallback, keep.source = TRUE)))
  invisible(capture.output(source("R/12_load_mock.R", local = fallback, keep.source = TRUE)))
  stopifnot(!fallback$USING_REAL_DATA, !dir.exists(cache),
            identical(fallback$.mock_file, file.path(sandbox, "default_filter.RData")))

  # Verify that `R/default_filter.RData` takes precedence over a root copy and
  # sourcing from `R/` still finds lookup tables at the project root.
  stopifnot(file.copy("mock.RData", "R/default_filter.RData"))
  setwd("R")
  fallback_r = new.env(parent = globalenv())
  invisible(capture.output(source("00_constants.R", local = fallback_r, keep.source = FALSE)))
  invisible(capture.output(source("12_load_mock.R", local = fallback_r, keep.source = FALSE)))
  stopifnot(!fallback_r$USING_REAL_DATA,
            identical(fallback_r$.mock_file, file.path(sandbox, "R", "default_filter.RData")),
            "aviation.kr" %in% fallback_r$broad_cat_kr$category)
  setwd(sandbox)
})

cat("Data loader contract checks passed.\n")
