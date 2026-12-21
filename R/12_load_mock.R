# Load the local synthetic data file written by
# `tools/generate_synthetic_data.R` in place of the TRE study data. Synthetic
# data exist only to test that the pipeline runs outside the TRE, and their
# output is never a study result. `master_analysis.R` sources this script
# instead of `10_load_data.R` or `11_read_cache.R` in mock mode. It provides
# the same six tables and category lookups, and it never reads or writes
# `cache/`.

.loader_dir = tryCatch(getSrcDirectory(function() {})[1], error = function(e) NA_character_)
if (is.na(.loader_dir) || !nzchar(.loader_dir)) {
  .loader_dir = if (file.exists("R/12_load_mock.R")) file.path(getwd(), "R") else getwd()
}
.loader_dir  = normalizePath(.loader_dir, winslash = "/", mustWork = TRUE)
.project_dir = normalizePath(file.path(.loader_dir, ".."), winslash = "/", mustWork = TRUE)

# The synthetic file is `default_filter.RData` in `R/` or in the project root,
# unless the `MOCK_DATA_FILE` environment variable names another file.
.mock_override = Sys.getenv("MOCK_DATA_FILE", unset = "")
.mock_candidates = if (nzchar(.mock_override)) .mock_override else c(
  file.path(.loader_dir, "default_filter.RData"),
  file.path(.project_dir, "default_filter.RData")
)
.mock_file = .mock_candidates[file.exists(.mock_candidates)][1]
if (is.na(.mock_file)) {
  stop("No mock data file found. Create default_filter.RData with ",
       "tools/generate_synthetic_data.R or set MOCK_DATA_FILE.")
}
message("Using local data file: ", .mock_file)
load(.mock_file)

# Apply the same canonical aviation emission factor as `10_load_data.R`.
aviation_idx = !is.na(transactions$aviation.kr)
transactions$aviation.co2e[aviation_idx] <- transactions$aviation.kr[aviation_idx] * AVIATION_CO2E_PER_SEK

# Load the static category-to-broad-category lookups from the project root.
broad_cat    = read.csv(file.path(.project_dir, "broad-category.csv"),    stringsAsFactors = FALSE)
broad_cat_kr = read.csv(file.path(.project_dir, "broad-category-kr.csv"), stringsAsFactors = FALSE)

# Step 87 has no second transaction file in mock runs and reads this flag.
USING_REAL_DATA = FALSE
