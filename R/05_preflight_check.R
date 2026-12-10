# Verify that the TRE data and required objects are available before running
# the analysis. Run these commands from the project directory in a fresh R
# session:
#   options(lowcarbon.data_mode = "tre")
#   source("R/05_preflight_check.R", keep.source = TRUE)
# This script loads raw data when they are absent from memory, without
# building the analytical sample.

cat("\n=============================================================\n")
cat("TRE PRE-FLIGHT CHECK\n")
cat("=============================================================\n")

# Locate the directory that contains the numbered scripts in the pipeline.
.pf_dir <- {
  if      (file.exists("R/10_load_data.R"))    file.path(getwd(), "R")
  else if (file.exists("10_load_data.R"))      getwd()
  else if (file.exists("Code/10_load_data.R")) file.path(getwd(), "Code")
  else                                         NA_character_
}
if (is.na(.pf_dir))
  stop("Could not find 10_load_data.R from the working directory '", getwd(),
       "'. cd to the folder that holds the numbered scripts, then re-run.")

.pf_src <- function(f) {
  p <- file.path(.pf_dir, f)
  if (!file.exists(p)) stop("Missing required script: ", p)
  source(p, keep.source = TRUE)
}

# Load the study tables only when they are not already in memory.
if (!exists("transactions") || !exists("sampling_frame")) {
  cat("\n[1/3] Loading data (sourcing 00_constants.R, 01_utils.R, 10_load_data.R)...\n")
  options(keep.source = TRUE)
  suppressPackageStartupMessages(library(data.table))
  .pf_src("00_constants.R")
  .pf_src("01_utils.R")
  .pf_src("10_load_data.R")
} else {
  cat("\n[1/3] Data objects already in memory; skipping re-load.\n")
}

# Confirm that the session loaded real TRE data rather than local mock data.
cat("\n[2/3] Data source:\n")
.pf_real <- get0("USING_REAL_DATA", ifnotfound = NA)
if (is.na(.pf_real)) {
  cat("  ?  USING_REAL_DATA flag not set (older loader?). Cannot auto-confirm.\n")
  cat("     Check the messages above identify the project-local real data loader.\n")
} else if (.pf_real) {
  cat("  OK real data loader was used (USING_REAL_DATA = TRUE).\n")
} else {
  cat("  X  Local mock data was used (USING_REAL_DATA = FALSE).\n")
  cat("     Set lowcarbon.data_mode = 'tre' and start a fresh R session.\n")
}

# Check that every required table exists in memory.
cat("\n[3/3] Required objects:\n")
.pf_required <- c("users", "survey", "transactions", "monthly_incomes",
                  "sampling_frame", "broad_cat", "broad_cat_kr")
.pf_problems <- character(0)

for (nm in .pf_required) {
  if (!exists(nm)) {
    cat(sprintf("  X  %-16s MISSING\n", nm))
    .pf_problems <- c(.pf_problems, paste0("missing object: ", nm))
  } else {
    obj <- get(nm)
    n   <- if (is.data.frame(obj)) nrow(obj) else length(obj)
    cat(sprintf("  OK %-16s present (%s rows/elements)\n", nm, format(n, big.mark = ",")))
  }
}

# Check the columns, date types, and unique participant IDs that downstream
# scripts require.
.pf_columns <- list(
  transactions = c("aid", "date", "aviation.kr", "aviation.co2e", "uncategorized.kr", "da_credit_.kr"),
  users = c("aid", "date", "user-created", "nr-of-bank-accounts", "age", "sex", "randomsample",
            "Sun2020Niva", "pop_density", "profile.hometype", "profile.kommun", "profile.ncars",
            "profile.field_profile_household_adults", "profile.field_profile_household_children",
            "profile.field_food_diet"),
  survey = c("aid", "array3_8", "array3_9", "array3_11"),
  monthly_incomes = c("aid", "date", "category", "income"),
  broad_cat = c("category", "broad_category"),
  broad_cat_kr = c("category", "broad_category")
)
for (nm in names(.pf_columns)) {
  if (exists(nm)) {
    .pf_missing <- setdiff(.pf_columns[[nm]], names(get(nm)))
    if (length(.pf_missing)) {
      cat("  X  ", nm, " missing columns: ", paste(.pf_missing, collapse = ", "), "\n", sep = "")
      .pf_problems <- c(.pf_problems, paste(nm, "missing columns:", paste(.pf_missing, collapse = ", ")))
    } else {
      cat("  OK ", nm, " required columns present\n", sep = "")
    }
  }
}
for (.pf_date in list(c("transactions", "date"), c("users", "user-created"), c("monthly_incomes", "date"))) {
  if (exists(.pf_date[1]) && .pf_date[2] %in% names(get(.pf_date[1])) &&
      !inherits(get(.pf_date[1])[[.pf_date[2]]], "Date")) {
    .pf_problems <- c(.pf_problems, paste(.pf_date[1], .pf_date[2], "is not a Date"))
  }
}
for (nm in c("users", "survey")) {
  if (exists(nm) && "aid" %in% names(get(nm)) && anyDuplicated(get(nm)$aid)) {
    .pf_problems <- c(.pf_problems, paste(nm, "has duplicate participant IDs"))
  }
}
if (isTRUE(.pf_real) && exists("data_dir")) {
  cat("  Main transaction source: ",
      file.path(data_dir, "konsumtionskollen", "full_data_norecats_filters_260121.dta"), "\n", sep = "")
  cat("  Check whether Step 11 uses this same file before interpreting its classification comparison.\n")
}

# Verify the columns and size of `sampling_frame` for the sampling weights.
cat("\nsampling_frame detail (drives the sampling-IPW table):\n")
if (!exists("sampling_frame") || !is.data.frame(sampling_frame)) {
  cat("  X  sampling_frame is absent or not a data.frame.\n")
  cat("     The project-local loader must build it from the demographics data.\n")
  .pf_problems <- c(.pf_problems, "sampling_frame absent / not a data.frame")
} else {
  .pf_need_cols <- c("aid", "postort", "age", "gender", "randomsample")
  .pf_has <- .pf_need_cols %in% names(sampling_frame)
  cat(sprintf("  rows: %s\n", format(nrow(sampling_frame), big.mark = ",")))
  for (i in seq_along(.pf_need_cols))
    cat(sprintf("  %s column '%s'\n", if (.pf_has[i]) "OK" else "X ", .pf_need_cols[i]))

  if (!all(.pf_has)) {
    .pf_problems <- c(.pf_problems,
      paste0("sampling_frame missing columns: ",
             paste(.pf_need_cols[!.pf_has], collapse = ", ")))
  }
  if (nrow(sampling_frame) < 50000) {
    cat("  !  WARNING: fewer than 50,000 rows; expected the ~80k invitation frame.\n")
    .pf_problems <- c(.pf_problems,
      sprintf("sampling_frame has only %s rows (expected ~80,000)",
              format(nrow(sampling_frame), big.mark = ",")))
  }
  if (all(.pf_has) && "randomsample" %in% names(sampling_frame)) {
    n_rs <- sum(sampling_frame$randomsample == 1, na.rm = TRUE)
    cat(sprintf("  randomsample == 1: %s rows\n", format(n_rs, big.mark = ",")))
    if (n_rs == 0)
      .pf_problems <- c(.pf_problems, "no rows with randomsample == 1")
  }
}

# Print the final verdict on whether the checks passed or failed.
cat("\n-------------------------------------------------------------\n")
if (length(.pf_problems) == 0 && isTRUE(.pf_real)) {
  cat("PRE-FLIGHT: GO\n")
  cat("  All required objects present and sampling_frame looks valid.\n")
  cat("  From the project root, run: source(\"R/master_analysis.R\", keep.source = TRUE)\n")
} else {
  cat("PRE-FLIGHT: NO-GO\n")
  if (!isTRUE(.pf_real))
    cat("  - Not confirmed on the real data loader (see [2/3] above).\n")
  for (p in .pf_problems) cat("  - ", p, "\n", sep = "")
  cat("  Fix the above, then re-run source(\"R/05_preflight_check.R\") from the project root.\n")
  cat("  (master_analysis.R Step 6b will STOP on a real run if sampling_frame\n")
  cat("   is missing, so do not skip this.)\n")
}
cat("-------------------------------------------------------------\n\n")

suppressWarnings(rm(.pf_dir, .pf_src, .pf_real, .pf_required, .pf_problems,
                    .pf_columns, .pf_missing, .pf_date, .pf_need_cols, .pf_has))
