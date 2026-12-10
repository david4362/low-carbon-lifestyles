# Test `10_load_data.R` using small synthetic files in a temporary directory.
# This test modifies only a temporary copy of `load_common_data.R` and leaves
# the project copy unchanged.

local({
  library(data.table)
  library(haven)

  project = normalizePath(getwd(), winslash = "/")
  stopifnot(length(list.files(project, pattern = "\\.R$")) == 0)
  sandbox = tempfile("lowcarbon-loader-")
  dir.create(sandbox)
  old_wd = getwd()
  on.exit({ setwd(old_wd); unlink(sandbox, recursive = TRUE) }, add = TRUE)

  scripts = c("10_load_data.R", "load_common_data.R", "00_constants.R", "01_utils.R", "20_filter_data.R", "05_preflight_check.R")
  lookups = c("broad-category.csv", "broad-category-kr.csv")
  dir.create(file.path(sandbox, "R"))
  stopifnot(all(file.copy(file.path(project, "R", scripts), file.path(sandbox, "R"))),
            all(file.copy(file.path(project, lookups), sandbox)))
  setwd(sandbox)

  raw = file.path(sandbox, "raw")
  konsumtion = file.path(raw, "konsumtionskollen")
  income_dir = file.path(konsumtion, "handels-export-2025-01-13", "handels-export-2025-01-13")
  survey_dir = file.path(raw, "survey_pre_treatment")
  misc_dir = file.path(raw, "misc")
  scb_dir = file.path(raw, "register_data", "scb", "Forskningsstudie om konsumtion och attityder")
  for (dir in c(income_dir, survey_dir, misc_dir, scb_dir)) dir.create(dir, recursive = TRUE)

  dates = seq(as.Date("2018-01-15"), by = "month", length.out = 14)
  tx = expand.grid(aid = c("A", "B"), date = dates, stringsAsFactors = FALSE)
  tx$aviationkr_pr2 = 10
  tx$aviationco2e_pr2 = 999
  tx$grocerieskr_pr2 = 100
  tx$groceriesco2e_pr2 = 10
  tx$uncategorizedkr_pr2 = 1
  tx$uncategorizedco2e_pr2 = 1
  tx$transfer_to_creditcardkr_pr2 = 0
  tx$transfer_to_creditcardco2e_pr2 = 0
  tx$da_creditkr_pr2 = 1000
  write_dta(tx, file.path(konsumtion, "full_data_norecats_filters_260121.dta"))

  app = data.frame(
    aid = c("A", "A", "B", "C"), date = as.Date(c("2019-01-01", "2020-01-01", "2020-01-01", "2020-01-01")),
    `user-created` = as.Date(c("2022-01-01", "2022-01-01", "2022-01-01", "2022-01-01")),
    `nr-of-bank-accounts` = c(1, 2, 1, 1), `profile:hometype` = c("Villa", "Radhus", "Lägenhet", "Villa"),
    `profile:kommun` = c("Göteborg", "Göteborg", "Malmö", "Uppsala"), `profile:ncars` = c(1, 0, 1, 0),
    `profile:field_profile_household_adults` = 1, `profile:field_profile_household_children` = 0,
    `profile:field_food_diet` = c("mixed", "vegetarian", "mixed", "mixed"), check.names = FALSE
  )
  fwrite(app, file.path(konsumtion, "kk-handels-data-dynamic-2024-09-16.csv"))

  # Write the synthetic survey as a CSV file because the temporary copy of
  # `load_common_data.R` reads it with `fread`.
  survey = data.frame(ef_id = c("A", "A", "B"), submitdate = c("2024-01-01", "2024-02-01", "2024-01-01"),
                      array3_8 = c(1, 2, 3), array3_9 = c(1, 2, 3), array3_11 = c(1, 2, 3))
  fwrite(survey, file.path(survey_dir, "1648_Svalna_Data.xlsx"))
  frame = data.frame(efid = c("A", "A", "B", "C", "FRAME"), order = c(1, 2, 1, 1, 1),
                     age = c(40, 90, 50, 60, 30), gender = c("K", "M", "Man", "Kvinna", "M"),
                     randomsample = c(1, 0, 1, 0, 1), postort = "Göteborg")
  write_dta(frame, file.path(misc_dir, "efid_demographics.dta"))

  fwrite(data.frame(LopNr = 1:2, aid = c("A", "B")), file.path(scb_dir, "JE_Lev_KopplingLopNr.txt"), sep = "\t")
  fwrite(data.frame(LopNr = 1:2, DeSO = c("D1", "D2")), file.path(scb_dir, "JE_Lev_Valdelt_EU_2024.txt"), sep = "\t")
  fwrite(data.frame(deso = c("D1", "D2"), density = c(100, 200)), file.path(scb_dir, "deso_2018_density.csv"))
  fwrite(data.frame(LopNr = 1:2, Sun2020Niva = c(400, 500)), file.path(scb_dir, "JE_Lev_LISA_2024.txt"), sep = "\t")
  inc = data.frame(LopNr = 1:2, DispInk04 = 1, HuvInkKallaAlt = 1, StudDelt = 0, StudDeltTyp = 0,
                   BostBidrFam = 0, ArbSokNov = 0, ArbLos = 0, ALosDag = 0)
  fwrite(inc, file.path(scb_dir, "JE_Lev_LISA_2023.txt"), sep = "\t")
  daily = data.frame(aid = c("A", "A", "A", "B"), date = as.Date(c("2018-01-05", "2018-01-20", "2018-02-05", "2018-01-05")),
                     category = c("income_salary", "income_salary", "income_salary", "income_other"),
                     income = c(10, 20, 40, 50))
  fwrite(daily, file.path(income_dir, "kk-handels-income-data-2025-01-10.csv"))

  core = readLines("R/load_common_data.R", warn = FALSE)
  path_line = 'data_dir = file.path("/safe", "data", "studie_konsumtion_och_attityder", "data_raw")'
  stopifnot(sum(core == path_line) == 1, sum(grepl("survey = read_excel(", core, fixed = TRUE)) == 1)
  core[core == path_line] = paste0("data_dir = ", encodeString(raw, quote = '"'))
  core = sub("survey = read_excel(", "survey = fread(", core, fixed = TRUE)
  writeLines(core, "R/load_common_data.R")

  # Verify that scripts inside `R/` take precedence over stale copies at the
  # project root.
  writeLines('stop("stale root loader used")', "10_load_data.R")
  writeLines('stop("stale root constants used")', "00_constants.R")
  command = 'options(konsumtion.code_dir = getwd()); source("R/01_utils.R"); source_R("00_constants.R")'
  result = suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(command)),
                                    stdout = TRUE, stderr = TRUE))
  stopifnot(is.null(attr(result, "status")))

  # Verify that `05_preflight_check.R` finds the loader and lookup tables at
  # the project root from both the project root and `R/`.
  for (preflight_source in c('source("R/05_preflight_check.R", keep.source = TRUE)',
                             'setwd("R"); source("05_preflight_check.R", keep.source = TRUE)')) {
    command = paste('options(lowcarbon.data_mode = "tre");', preflight_source,
                    '; stopifnot(isTRUE(USING_REAL_DATA), "aviation.kr" %in% broad_cat_kr$category)')
    result = suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(command)),
                                      stdout = TRUE, stderr = TRUE))
    stopifnot(is.null(attr(result, "status")), any(grepl("OK real data loader was used", result, fixed = TRUE)))
  }

  options(lowcarbon.data_mode = "tre", konsumtion.code_dir = NULL)
  real = new.env(parent = globalenv())
  invisible(capture.output(source("R/10_load_data.R", local = real, keep.source = TRUE)))
  # Verify that sourcing `10_load_data.R` with `keep.source = FALSE` still
  # finds the project layout.
  real_plain = new.env(parent = globalenv())
  invisible(capture.output(source("R/10_load_data.R", local = real_plain, keep.source = FALSE)))
  stopifnot(isTRUE(real_plain$USING_REAL_DATA), "aviation.kr" %in% real_plain$broad_cat_kr$category)
  rm(real_plain)

  stopifnot(isTRUE(real$USING_REAL_DATA), !real$using_mock_data,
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
            is.na(real$users$Sun2020Niva[real$users$aid == "C"]),
            real$survey$array3_8[real$survey$aid == "A"] == 2,
            "FRAME" %in% real$sampling_frame$aid,
            real$monthly_incomes$income[real$monthly_incomes$aid == "A" &
              real$monthly_incomes$date == as.Date("2018-01-01")] == 30,
            "aviation.co2e" %in% real$broad_cat$category,
            "aviation.kr" %in% real$broad_cat_kr$category)

  # Verify that `20_filter_data.R` runs without errors on the tables that
  # `10_load_data.R` creates.
  invisible(capture.output(source("R/00_constants.R", local = real)))
  invisible(capture.output(source("R/20_filter_data.R", local = real)))
  stopifnot(setequal(real$selected_aids, c("A", "B")),
            !"da_credit_.kr" %in% real$monthly_spending$category,
            !anyNA(real$monthly_spending$broad_category),
            !anyNA(real$monthly_emissions$broad_category))

  # Verify that `05_preflight_check.R` prints `NO-GO` when a required column is
  # missing.
  real$sampling_frame = data.frame(aid = sprintf("F%05d", 1:50000), postort = "Göteborg",
                                   age = 40, gender = "Man", randomsample = 1)
  preflight = capture.output(source("R/05_preflight_check.R", local = real))
  stopifnot(any(grepl("PRE-FLIGHT: GO", preflight, fixed = TRUE)))
  saved_transactions = real$transactions
  real$transactions$aviation.co2e = NULL
  preflight = capture.output(source("R/05_preflight_check.R", local = real))
  stopifnot(any(grepl("PRE-FLIGHT: NO-GO", preflight, fixed = TRUE)))
  real$transactions = saved_transactions

  # Verify that `USING_REAL_DATA` stays `FALSE` if reading a lookup table
  # fails.
  stopifnot(file.rename("broad-category.csv", "broad-category.csv.saved"))
  incomplete = new.env(parent = globalenv())
  err = tryCatch(suppressWarnings(source("R/10_load_data.R", local = incomplete, keep.source = TRUE)), error = identity)
  stopifnot(inherits(err, "error"), !incomplete$USING_REAL_DATA)
  stopifnot(file.rename("broad-category.csv.saved", "broad-category.csv"))

  # Verify that `87_recategorized_robustness.R` produces a warning only when
  # its input file matches the main file of transactions.
  recat_script = readLines(file.path(project, "R", "87_recategorized_robustness.R"), warn = FALSE)
  first = grep("  if (isTRUE(USING_REAL_DATA) && identical(", recat_script, fixed = TRUE)
  last = grep('  cat("  Loading recategorized transactions', recat_script, fixed = TRUE) - 1L
  stopifnot(length(first) == 1, length(last) == 1)
  warning_check = parse(text = recat_script[first:last])
  data_dir = raw
  recat_file = file.path(konsumtion, "full_data_norecats_filters_260121.dta")
  USING_REAL_DATA = TRUE
  warning_message = NULL
  withCallingHandlers(eval(warning_check), warning = function(w) {
    warning_message <<- conditionMessage(w)
    invokeRestart("muffleWarning")
  })
  stopifnot(grepl("same non-recategorized transaction file", warning_message, fixed = TRUE))
  recat_file = file.path(konsumtion, "other.dta")
  stopifnot(file.copy(file.path(konsumtion, "full_data_norecats_filters_260121.dta"), recat_file))
  warning_message = NULL
  withCallingHandlers(eval(warning_check), warning = function(w) {
    warning_message <<- conditionMessage(w)
    invokeRestart("muffleWarning")
  })
  stopifnot(is.null(warning_message))

  # Verify that explicit mock mode never sources `load_common_data.R`, even
  # when the TRE directory exists.
  mock_data = new.env(parent = emptyenv())
  mock_data$transactions = data.frame(aid = "M", date = as.Date("2018-01-01"),
                                      aviation.kr = 10, aviation.co2e = 999)
  mock_data$users = data.frame(aid = "M")
  mock_data$survey = data.frame(aid = "M")
  mock_data$monthly_incomes = data.frame(aid = "M")
  mock_data$sampling_frame = data.frame(aid = "M")
  save(list = ls(mock_data), file = "mock.RData", envir = mock_data)
  file.copy("mock.RData", "default_filter.RData")
  writeLines('stop("test real loader failure")', "R/load_common_data.R")
  loader = readLines("R/10_load_data.R", warn = FALSE)
  root_line = '.tre_root = file.path("/safe", "data", "studie_konsumtion_och_attityder")'
  stopifnot(sum(loader == root_line) == 1)
  loader[loader == root_line] = paste0(".tre_root = ", encodeString(raw, quote = '"'))
  writeLines(loader, "R/10_load_data.R")
  Sys.setenv(MOCK_DATA_FILE = file.path(sandbox, "mock.RData"))
  options(lowcarbon.data_mode = "mock")
  mock = new.env(parent = globalenv())
  invisible(capture.output(source("R/10_load_data.R", local = mock, keep.source = TRUE)))
  stopifnot(!mock$USING_REAL_DATA, mock$using_mock_data,
            mock$transactions$aviation.co2e == 10 * (0.08 * 1.5 + 0.08 * 0.20) / 0.82)

  # Verify that TRE and auto modes stop with an error instead of switching to
  # mock data when `load_common_data.R` fails.
  for (mode in c("tre", "auto")) {
    options(lowcarbon.data_mode = mode)
    failed = new.env(parent = globalenv())
    err = tryCatch(source("R/10_load_data.R", local = failed, keep.source = TRUE), error = identity)
    stopifnot(inherits(err, "error"), grepl("test real loader failure", conditionMessage(err), fixed = TRUE),
              !failed$USING_REAL_DATA, !exists("transactions", envir = failed, inherits = FALSE))
  }

  # Verify that auto mode loads the local mock file when the TRE directory
  # does not exist.
  loader = sub(paste0(".tre_root = ", encodeString(raw, quote = '"')),
               paste0(".tre_root = ", encodeString(file.path(sandbox, "absent"), quote = '"')),
               loader, fixed = TRUE)
  writeLines(loader, "R/10_load_data.R")
  Sys.unsetenv("MOCK_DATA_FILE")
  options(lowcarbon.data_mode = "auto")
  fallback = new.env(parent = globalenv())
  invisible(capture.output(source("R/10_load_data.R", local = fallback, keep.source = TRUE)))
  stopifnot(!fallback$USING_REAL_DATA, fallback$using_mock_data,
            identical(fallback$.mock_file, file.path(sandbox, "default_filter.RData")))

  # Verify that `R/default_filter.RData` takes precedence over a root copy and
  # that sourcing from `R/` still finds lookup tables at the project root.
  stopifnot(file.copy("mock.RData", "R/default_filter.RData"))
  setwd("R")
  fallback_r = new.env(parent = globalenv())
  invisible(capture.output(source("10_load_data.R", local = fallback_r, keep.source = FALSE)))
  stopifnot(!fallback_r$USING_REAL_DATA, fallback_r$using_mock_data,
            identical(fallback_r$.mock_file, file.path(sandbox, "R", "default_filter.RData")),
            "aviation.kr" %in% fallback_r$broad_cat_kr$category)
  setwd(sandbox)
})

cat("Data loader contract checks passed.\n")
