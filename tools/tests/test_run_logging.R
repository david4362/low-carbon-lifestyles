# Exercise run directories and diagnostic logging without study data.
local({
  project = normalizePath(getwd(), winslash = "/")
  source(file.path(project, "R", "01_run_logging.R"), local = TRUE)
  sandbox = tempfile("lowcarbon-run-logging-")
  dir.create(sandbox)
  old_wd = getwd()
  on.exit({
    setwd(old_wd)
    unlink(sandbox, recursive = TRUE)
  }, add = TRUE)

  fixed_time = as.POSIXct("2024-01-02 03:04:05", tz = "UTC")
  first = create_run_directory(file.path(sandbox, "collision"), fixed_time)
  writeLines("preserve", file.path(first, "sentinel.txt"))
  second = create_run_directory(file.path(sandbox, "collision"), fixed_time)
  stopifnot(basename(first) == "2024-01-02-030405", basename(second) == "2024-01-02-030405-01",
            identical(readLines(file.path(first, "sentinel.txt")), "preserve"))
  occupied = file.path(dirname(first), "2024-01-02-030405-02")
  writeLines("preserve", occupied)
  third = create_run_directory(file.path(sandbox, "collision"), fixed_time)
  stopifnot(basename(third) == "2024-01-02-030405-03", identical(readLines(occupied), "preserve"))
  blocked = file.path(sandbox, "blocked")
  writeLines("not a directory", blocked)
  stopifnot(inherits(tryCatch(create_run_directory(blocked), error = identity), "error"))

  # Warnings and messages must reach both the log and the caller's handlers;
  # errors must retain the original condition and include source locations.
  failing_script = file.path(sandbox, "failing_step.R")
  writeLines(c("outer = function() {", "  inner = function() {", "    stop('fixture failure')", "  }", "  inner()", "}", "outer()"),
             failing_script)
  failure_log = file.path(sandbox, "failure.log")
  connection = file(failure_log, open = "at")
  connection_number = as.integer(connection)
  sinks_before = sink.number(type = "output")
  seen_message = NULL
  seen_warning = NULL
  failure = withCallingHandlers(
    tryCatch(with_run_log(connection, {
      cat("Fixture console output\n")
      message("Fixture message")
      warning("Fixture warning")
      source(failing_script, local = TRUE, keep.source = TRUE)
    }), error = identity),
    message = function(m) {
      seen_message <<- conditionMessage(m)
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      seen_warning <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  )
  failure_lines = readLines(failure_log, warn = FALSE)
  stopifnot(inherits(failure, "error"), conditionMessage(failure) == "fixture failure",
            grepl("Fixture message", seen_message, fixed = TRUE), seen_warning == "Fixture warning",
            any(grepl("Fixture console output", failure_lines, fixed = TRUE)),
            any(grepl("MESSAGE: Fixture message", failure_lines, fixed = TRUE)),
            any(grepl("WARNING: Fixture warning", failure_lines, fixed = TRUE)),
            any(grepl("ERROR: fixture failure", failure_lines, fixed = TRUE)),
            any(grepl("TRACEBACK:", failure_lines, fixed = TRUE)),
            any(grepl(paste0(failing_script, ":3]"), failure_lines, fixed = TRUE)),
            any(grepl("LOADED NAMESPACES:", failure_lines, fixed = TRUE)),
            any(grepl("RUN: FAILED", failure_lines, fixed = TRUE)),
            !any(grepl("RUN: COMPLETED", failure_lines, fixed = TRUE)),
            grep("Fixture console output", failure_lines, fixed = TRUE)[1] <
              grep("MESSAGE: Fixture message", failure_lines, fixed = TRUE)[1],
            grep("MESSAGE: Fixture message", failure_lines, fixed = TRUE)[1] <
              grep("WARNING: Fixture warning", failure_lines, fixed = TRUE)[1],
            sink.number(type = "output") == sinks_before,
            !connection_number %in% getAllConnections())

  # An existing output sink must still receive console output and remain open.
  success_log = file.path(sandbox, "success.log")
  connection = file(success_log, open = "at")
  console = capture.output(with_run_log(connection, {
    cat("Visible fixture output\n")
    log_run_step(connection, "START", "fixture step")
    log_run_step(connection, "END", "fixture step")
  }))
  success_lines = readLines(success_log, warn = FALSE)
  stopifnot(any(grepl("Visible fixture output", console, fixed = TRUE)),
            any(grepl("Visible fixture output", success_lines, fixed = TRUE)),
            any(grepl("START: fixture step", success_lines, fixed = TRUE)),
            any(grepl("END: fixture step", success_lines, fixed = TRUE)),
            any(grepl("RUN: COMPLETED", success_lines, fixed = TRUE)),
            sink.number(type = "output") == sinks_before)

  # Warnings promoted to errors must still stop the run and restore sinks.
  old_warn = getOption("warn")
  options(warn = 2)
  promoted_log = file.path(sandbox, "promoted-warning.log")
  promoted = tryCatch(with_run_log(file(promoted_log, open = "at"), {
    warning("Fixture promoted warning")
  }), error = identity)
  options(warn = old_warn)
  promoted_lines = readLines(promoted_log, warn = FALSE)
  stopifnot(inherits(promoted, "error"),
            any(grepl("WARNING: Fixture promoted warning", promoted_lines, fixed = TRUE)),
            any(grepl("RUN: FAILED", promoted_lines, fixed = TRUE)),
            sink.number(type = "output") == sinks_before)

  nested_log = file.path(sandbox, "nested-sink.log")
  nested = tryCatch(with_run_log(file(nested_log, open = "at"), {
    capture.output(stop("Fixture nested sink failure"))
  }), error = identity)
  nested_lines = readLines(nested_log, warn = FALSE)
  stopifnot(inherits(nested, "error"), any(grepl("Fixture nested sink failure", nested_lines, fixed = TRUE)),
            any(grepl("RUN: FAILED", nested_lines, fixed = TRUE)), sink.number(type = "output") == sinks_before)

  interrupt_log = file.path(sandbox, "interrupt.log")
  interrupt = structure(list(message = "Fixture interrupt", call = NULL), class = c("interrupt", "condition"))
  interrupted = tryCatch(with_run_log(file(interrupt_log, open = "at"), stop(interrupt)), interrupt = identity)
  interrupt_lines = readLines(interrupt_log, warn = FALSE)
  stopifnot(inherits(interrupted, "interrupt"), any(grepl("RUN: INTERRUPTED", interrupt_lines, fixed = TRUE)),
            !any(grepl("RUN: COMPLETED", interrupt_lines, fixed = TRUE)), sink.number(type = "output") == sinks_before)

  # A process that exits without unwinding still leaves its last flushed step.
  abrupt_log = file.path(sandbox, "abrupt.log")
  abrupt_command = paste0(
    "source(", encodeString(file.path(project, "R", "01_run_logging.R"), quote = '"'), "); ",
    "con = file(", encodeString(abrupt_log, quote = '"'), ", open = 'at'); ",
    "with_run_log(con, { log_run_step(con, 'START', 'abrupt fixture'); quit(save = 'no', status = 7) })"
  )
  abrupt = suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(abrupt_command)),
                                    stdout = TRUE, stderr = TRUE))
  abrupt_lines = readLines(abrupt_log, warn = FALSE)
  stopifnot(!is.null(attr(abrupt, "status")), any(grepl("START: abrupt fixture", abrupt_lines, fixed = TRUE)),
            !any(grepl("RUN: COMPLETED", abrupt_lines, fixed = TRUE)),
            !any(grepl("RUN: FAILED", abrupt_lines, fixed = TRUE)))

  # Use a small project copy to exercise the real entry points and early
  # failures without requiring analysis packages or study inputs.
  fixture = file.path(sandbox, "project")
  dir.create(file.path(fixture, "R"),     recursive = TRUE)
  dir.create(file.path(fixture, "tools"), recursive = TRUE)
  writeLines("not a project lookup", file.path(fixture, "unrelated.csv"))
  r_scripts = c("master_analysis.R", "00_constants.R", "01_run_logging.R",
                "03_csv_table_png.R", "11_read_cache.R")
  stopifnot(
    all(file.copy(file.path(project, "R", r_scripts), file.path(fixture, "R"))),
    file.copy(file.path(project, "tools", "preflight_check.R"), file.path(fixture, "tools")),
    all(file.copy(file.path(project, c("broad-category.csv", "broad-category-kr.csv")), fixture))
  )
  writeLines("invisible(NULL)", file.path(fixture, "R", "02_utils.R"))
  # The same failing fixture replaces the TRE loader and the mock loader.
  for (loader in c("10_load_data.R", "12_load_mock.R")) {
    writeLines(c("cat('Fixture loader output\\n')", "message('Fixture loader message')",
                 "warning('Fixture loader warning')", "stop('Fixture loader failure')"),
               file.path(fixture, "R", loader))
  }
  master_path = file.path(fixture, "R", "master_analysis.R")
  master = readLines(master_path, warn = FALSE)
  package_start = grep("required_packages = c\\(", master)
  stopifnot(length(package_start) == 1L)
  package_end = grep("^  \\)$", master)
  package_end = package_end[package_end > package_start][1]
  write_master = function(package_line) {
    writeLines(c(master[seq_len(package_start - 1L)], paste0("  ", package_line),
                 master[seq.int(package_end + 1L, length(master))]), master_path)
  }
  run_r = function(command) {
    suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(command)),
                             stdout = TRUE, stderr = TRUE))
  }
  new_directories = function(before) {
    setdiff(list.dirs("output", recursive = FALSE, full.names = TRUE), before)
  }
  setwd(fixture)
  dir.create(file.path("output", "no filtering"), recursive = TRUE)
  writeLines("preserve", file.path("output", "no filtering", "sentinel.txt"))

  write_master('required_packages = "lowcarbon_missing_package_for_test"')
  before = list.dirs("output", recursive = FALSE, full.names = TRUE)
  result = run_r('options(lowcarbon.data_mode = "mock"); source("R/master_analysis.R", keep.source = TRUE)')
  dirs = new_directories(before)
  stopifnot(!is.null(attr(result, "status")), length(dirs) == 1L)
  lines = readLines(file.path(dirs, "run.log"), warn = FALSE)
  stopifnot(any(grepl("Missing packages: lowcarbon_missing_package_for_test", lines, fixed = TRUE)),
            any(grepl("broad-category.csv", lines, fixed = TRUE)),
            !any(grepl("unrelated.csv", lines, fixed = TRUE)),
            any(grepl("RUN: FAILED", lines, fixed = TRUE)),
            !any(grepl("START: 10_load_data.R", lines, fixed = TRUE)),
            !any(grepl("START: 11_read_cache.R", lines, fixed = TRUE)),
            !any(grepl("START: 12_load_mock.R", lines, fixed = TRUE)))

  write_master("required_packages = character()")
  before = list.dirs("output", recursive = FALSE, full.names = TRUE)
  result = run_r(paste('options(lowcarbon.data_mode = "mock", lowcarbon.sync_results = FALSE, warn = 1);',
                       'n = sink.number(); for (i in 1:2) try(source("R/master_analysis.R", keep.source = TRUE),',
                       "silent = TRUE); stopifnot(sink.number() == n)"))
  dirs = new_directories(before)
  stopifnot(is.null(attr(result, "status")), length(dirs) == 2L,
            identical(readLines(file.path("output", "no filtering", "sentinel.txt")), "preserve"))
  for (d in dirs) {
    lines = readLines(file.path(d, "run.log"), warn = FALSE)
    stopifnot(any(grepl("START: 12_load_mock.R", lines, fixed = TRUE)),
              !any(grepl("START: 10_load_data.R", lines, fixed = TRUE)),
              any(grepl("Fixture loader output", lines, fixed = TRUE)),
              any(grepl("MESSAGE: Fixture loader message", lines, fixed = TRUE)),
              any(grepl("WARNING: Fixture loader warning", lines, fixed = TRUE)),
              any(grepl("12_load_mock.R:3", grep("WARNING LOCATION:", lines, value = TRUE), fixed = TRUE)),
              any(grepl("ERROR: Fixture loader failure", lines, fixed = TRUE)),
              any(grepl("12_load_mock.R:4]", lines, fixed = TRUE)),
              any(grepl("RUN: FAILED", lines, fixed = TRUE)),
              !any(grepl("RUN: COMPLETED", lines, fixed = TRUE)))
  }

  # The master script anchors output to the project root when sourced from R/
  # or via an absolute path from another working directory.
  commands = c(
    'setwd("R"); options(lowcarbon.data_mode = "mock"); source("master_analysis.R", keep.source = TRUE)',
    paste0('setwd(tempdir()); options(lowcarbon.data_mode = "mock"); source(',
           encodeString(master_path, quote = '"'), ", keep.source = TRUE)")
  )
  for (command in commands) {
    before = list.dirs("output", recursive = FALSE, full.names = TRUE)
    result = run_r(command)
    dirs = new_directories(before)
    stopifnot(!is.null(attr(result, "status")), length(dirs) == 1L,
              file.exists(file.path(dirs, "run.log")))
  }

  before = list.dirs("output", recursive = FALSE, full.names = TRUE)
  result = run_r('options(lowcarbon.data_mode = "tre", warn = 1); source("tools/preflight_check.R", keep.source = TRUE)')
  dirs = new_directories(before)
  stopifnot(!is.null(attr(result, "status")), length(dirs) == 1L)
  lines = readLines(file.path(dirs, "preflight.log"), warn = FALSE)
  stopifnot(any(grepl("START: Preflight data loading", lines, fixed = TRUE)),
            any(grepl("ERROR: Fixture loader failure", lines, fixed = TRUE)),
            any(grepl("10_load_data.R:4]", lines, fixed = TRUE)),
            any(grepl("RUN: FAILED", lines, fixed = TRUE)))

  before = list.dirs("output", recursive = FALSE, full.names = TRUE)
  result = run_r(paste("transactions = data.frame(); sampling_frame = data.frame(); USING_REAL_DATA = FALSE;",
                       'source("tools/preflight_check.R", keep.source = TRUE)'))
  dirs = new_directories(before)
  stopifnot(is.null(attr(result, "status")), length(dirs) == 1L)
  lines = readLines(file.path(dirs, "preflight.log"), warn = FALSE)
  stopifnot(any(grepl("PRE-FLIGHT: NO-GO", lines, fixed = TRUE)),
            any(grepl("RUN: COMPLETED", lines, fixed = TRUE)))

  # A cold TRE-mode run calls `10_load_data.R`, never the mock loader.
  before = list.dirs("output", recursive = FALSE, full.names = TRUE)
  result = run_r('options(lowcarbon.data_mode = "tre", lowcarbon.sync_results = FALSE); source("R/master_analysis.R", keep.source = TRUE)')
  dirs = new_directories(before)
  stopifnot(!is.null(attr(result, "status")), length(dirs) == 1L)
  lines = readLines(file.path(dirs, "run.log"), warn = FALSE)
  stopifnot(any(grepl("START: 10_load_data.R", lines, fixed = TRUE)),
            any(grepl("10_load_data.R:4]", lines, fixed = TRUE)),
            !any(grepl("START: 11_read_cache.R", lines, fixed = TRUE)),
            !any(grepl("START: 12_load_mock.R", lines, fixed = TRUE)))

  # Warm sibling `cache/` bypasses `10_load_data.R` and reaches filtering.
  dir.create(file.path(fixture, "cache"), recursive = TRUE)
  arrow::write_parquet(data.frame(aid = "fixture"), file.path(fixture, "cache", "transactions.parquet"))
  arrow::write_parquet(data.frame(aid = "fixture", randomsample = 1), file.path(fixture, "cache", "users.parquet"))
  arrow::write_parquet(data.frame(aid = "fixture"), file.path(fixture, "cache", "survey.parquet"))
  arrow::write_parquet(data.frame(aid = "fixture"), file.path(fixture, "cache", "monthly_incomes.parquet"))
  arrow::write_parquet(data.frame(aid = "fixture", year = 2023L, annual_income = 300000),
                             file.path(fixture, "cache", "scb_incomes.parquet"))
  arrow::write_parquet(data.frame(aid = "fixture"), file.path(fixture, "cache", "sampling_frame.parquet"))
  writeLines('stop("fixture reached filtering")', file.path(fixture, "R", "20_filter_data.R"))
  warm_commands = c(
    'options(lowcarbon.data_mode = "tre", lowcarbon.sync_results = FALSE); source("R/master_analysis.R", keep.source = TRUE)',
    paste0('setwd(tempdir()); options(lowcarbon.data_mode = "tre", lowcarbon.sync_results = FALSE); source(',
           encodeString(master_path, quote = '"'), ", keep.source = TRUE)")
  )
  for (cmd in warm_commands) {
    before = list.dirs("output", recursive = FALSE, full.names = TRUE)
    result = run_r(cmd)
    dirs = new_directories(before)
    stopifnot(!is.null(attr(result, "status")), length(dirs) == 1L)
    lines = readLines(file.path(dirs, "run.log"), warn = FALSE)
    stopifnot(any(grepl("START: 11_read_cache.R", lines, fixed = TRUE)),
              any(grepl("Reading parquet cache:", lines, fixed = TRUE)),
              any(grepl("START: 20_filter_data.R", lines, fixed = TRUE)),
              any(grepl("ERROR: fixture reached filtering", lines, fixed = TRUE)),
              !any(grepl("Fixture loader failure", lines, fixed = TRUE)))
  }

  # Mock mode ignores the sibling `cache/` and calls `12_load_mock.R`.
  before = list.dirs("output", recursive = FALSE, full.names = TRUE)
  result = run_r('options(lowcarbon.data_mode = "mock", lowcarbon.sync_results = FALSE); source("R/master_analysis.R", keep.source = TRUE)')
  dirs = new_directories(before)
  stopifnot(!is.null(attr(result, "status")), length(dirs) == 1L)
  lines = readLines(file.path(dirs, "run.log"), warn = FALSE)
  stopifnot(any(grepl("START: 12_load_mock.R", lines, fixed = TRUE)),
            any(grepl("ERROR: Fixture loader failure", lines, fixed = TRUE)),
            !any(grepl("START: 10_load_data.R", lines, fixed = TRUE)),
            !any(grepl("START: 11_read_cache.R", lines, fixed = TRUE)))
})

cat("Run directory and logging checks passed.\n")
