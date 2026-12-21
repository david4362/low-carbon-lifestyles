# Restore the six processed TRE tables produced by `10_load_data.R` from the
# parquet cache in `cache/` (sibling of `R/`) without reading raw files.
USING_REAL_DATA = FALSE

.loader_dir = tryCatch(getSrcDirectory(function() {})[1], error = function(e) NA_character_)
if (is.na(.loader_dir) || !nzchar(.loader_dir)) {
  .loader_dir = if (file.exists("R/11_read_cache.R")) file.path(getwd(), "R") else getwd()
}
.loader_dir  = normalizePath(.loader_dir, winslash = "/", mustWork = TRUE)
.project_dir = normalizePath(file.path(.loader_dir, ".."), winslash = "/", mustWork = TRUE)
.cache_dir   = file.path(.project_dir, "cache")

message("Reading parquet cache: ", .cache_dir)
transactions    = as.data.frame(nanoparquet::read_parquet(file.path(.cache_dir, "transactions.parquet")))
users           = as.data.frame(nanoparquet::read_parquet(file.path(.cache_dir, "users.parquet")))
survey          = as.data.frame(nanoparquet::read_parquet(file.path(.cache_dir, "survey.parquet")))
monthly_incomes = as.data.frame(nanoparquet::read_parquet(file.path(.cache_dir, "monthly_incomes.parquet")))
scb_incomes     = as.data.frame(nanoparquet::read_parquet(file.path(.cache_dir, "scb_incomes.parquet")))
sampling_frame  = as.data.frame(nanoparquet::read_parquet(file.path(.cache_dir, "sampling_frame.parquet")))

broad_cat    = read.csv(file.path(.project_dir, "broad-category.csv"),    stringsAsFactors = FALSE)
broad_cat_kr = read.csv(file.path(.project_dir, "broad-category-kr.csv"), stringsAsFactors = FALSE)

data_dir = file.path(TRE_ROOT, "data_raw")
scb_dir  = file.path(data_dir, "register_data", "scb", "Forskningsstudie om konsumtion och attityder")
using_mock_data = FALSE
USING_REAL_DATA = TRUE
