# Create a separate directory for each preflight or analysis run, including
# runs that start in the same second.
create_run_directory = function(project_dir, now = Sys.time()) {
  output_root = file.path(project_dir, "output")
  dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(output_root)) stop("Cannot create output directory: ", output_root)

  timestamp = format(now, "%Y-%m-%d-%H%M%S")
  suffix = 0L
  repeat {
    name = if (suffix == 0L) timestamp else paste0(timestamp, "-", sprintf("%02d", suffix))
    run_dir = file.path(output_root, name)
    if (dir.create(run_dir, showWarnings = FALSE)) return(run_dir)
    if (!file.exists(run_dir)) stop("Cannot create run directory: ", run_dir)
    suffix = suffix + 1L
  }
}

# Record the software and the project files used, without reading study data.
log_run_header = function(entry_point, project_dir, run_dir) {
  cat("This log may contain study data, identifiers, and private paths. Review it before export.\n")
  cat("Entry point:", entry_point, "\n")
  cat("Output directory:", run_dir, "\n")
  cat("R version:", R.version.string, "\n")
  cat("Platform:", R.version$platform, "\n")
  cat("Operating system:", paste(Sys.info()[c("sysname", "release", "machine")], collapse = " / "), "\n")
  cat("Locale:", Sys.getlocale(), "\n")
  cat("Time zone:", Sys.timezone(), "\n")
  cat("Working directory:", getwd(), "\n")
  cat("Warning option:", getOption("warn"), "\n")
  cat("Requested data mode:", getOption("lowcarbon.data_mode", "auto"), "\n")
  cat("Sync to results:", getOption("lowcarbon.sync_results", TRUE), "\n")

  scripts = list.files(file.path(project_dir, "R"), pattern = "\\.R$", full.names = TRUE)
  lookup_names = c("broad-category.csv", "broad-category-kr.csv", "categories.csv", "deso_2018_density.csv")
  lookups = file.path(project_dir, lookup_names)
  paths = c(scripts, lookups)
  labels = c(file.path("R", basename(scripts)), basename(lookups))
  hashes = unname(tools::md5sum(paths))
  cat("Project script and lookup checksums (MD5):\n")
  cat(paste0("  ", hashes, "  ", labels, collapse = "\n"), "\n\n", sep = "")
}

log_package_versions = function(packages) {
  cat("Package versions:\n")
  for (package in packages) {
    available = length(find.package(package, quiet = TRUE)) > 0L
    version = if (available) as.character(packageVersion(package)) else "unavailable"
    cat("  ", package, ": ", version, "\n", sep = "")
  }
}

# Print and flush step boundaries so a partial log identifies the last step
# even when the process terminates without an R error.
log_run_step = function(connection, event, step) {
  cat(sprintf("[%s] %s: %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"), event, step))
  flush(connection)
}

# Mirror R console output and record conditions while leaving their normal
# behavior unchanged. Both log connections use append mode so condition
# entries do not overwrite buffered console output. Sinks are restored on exit.
with_run_log = function(connection, code) {
  expression = substitute(code)
  caller = parent.frame()
  previous_sinks = sink.number(type = "output")
  event_connection = NULL
  on.exit({
    while (sink.number(type = "output") > previous_sinks) sink(type = "output")
    if (!is.null(event_connection)) close(event_connection)
    close(connection)
  }, add = TRUE)
  log_path = normalizePath(summary(connection)$description, winslash = "/", mustWork = TRUE)
  event_connection = file(log_path, open = "at", encoding = "UTF-8")
  sink(connection, split = TRUE)

  log_line = function(kind, text) {
    text = sub("[[:space:]]+$", "", text)
    flush(connection)
    cat(sprintf("[%s] %s: %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"), kind, text), file = event_connection)
    flush(event_connection)
  }
  format_call = function(call) {
    text = paste(deparse(call, width.cutoff = 160L, nlines = 3L), collapse = " ")
    if (nchar(text) > 500L) text = paste0(substr(text, 1L, 500L), " ...")
    text
  }
  source_location = function(call) {
    ref = attr(call, "srcref")
    if (is.null(ref)) return("")
    filename = attr(ref, "srcfile")$filename
    if (is.null(filename)) return("")
    paste0(filename, ":", as.integer(ref)[1])
  }
  format_trace = function(calls) {
    vapply(seq_along(calls), function(i) {
      call = calls[[i]]
      location = source_location(call)
      if (nzchar(location)) location = paste0(" [", location, "]")
      paste0("  ", i, ": ", format_call(call), location)
    }, character(1))
  }

  log_line("RUN", "STARTED")
  result = withCallingHandlers(
    eval(expression, envir = caller),
    message = function(m) log_line("MESSAGE", conditionMessage(m)),
    warning = function(w) {
      locations = vapply(sys.calls(), source_location, character(1))
      locations = locations[nzchar(locations)]
      log_line("WARNING", conditionMessage(w))
      if (!is.null(conditionCall(w))) log_line("WARNING CALL", format_call(conditionCall(w)))
      if (length(locations)) log_line("WARNING LOCATION", tail(locations, 1L))
    },
    error = function(e) {
      calls = sys.calls()
      log_line("ERROR CLASS", paste(class(e), collapse = ", "))
      log_line("ERROR", conditionMessage(e))
      if (!is.null(conditionCall(e))) log_line("ERROR CALL", format_call(conditionCall(e)))
      log_line("TRACEBACK", paste(c("", format_trace(calls)), collapse = "\n"))
      packages = loadedNamespaces()
      versions = vapply(packages, function(p) as.character(getNamespaceVersion(p)), character(1))
      log_line("LOADED NAMESPACES", paste(paste0(packages, " ", versions), collapse = ", "))
      log_line("RUN", "FAILED")
    },
    interrupt = function(e) {
      log_line("INTERRUPT", "The R run was interrupted.")
      log_line("RUN", "INTERRUPTED")
    }
  )
  log_line("RUN", "COMPLETED")
  invisible(result)
}
