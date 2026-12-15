# Check sensitivity to the non-recategorized transaction file
# (`full_data_norecats_filters_260121.dta`) in TRE runs, applying the same
# aviation emission-intensity override and annual person-category P99 caps as
# the main analysis. Caches the processed table in `cache/transactions_norecats.parquet`.
# Writes `robustness_recategorized.csv` and `robustness_recategorized_summary.csv`
# to `output`.
#
# Unit of observation:
#   - `recat_person`: one row per matched analytical participant

local({
  # Synthetic mock runs have no second transaction file; write a status summary
  # row and return.
  if (!isTRUE(USING_REAL_DATA)) {
    cat("  Mock mode: non-recategorized transaction file not available; skipping.\n\n")
    write.csv(
      tibble(status = "missing_recat_file", lifestyle = NA_character_,
             outcome = NA_character_, N = NA_integer_, variable = NA_character_,
             estimate = NA_real_, p = NA_real_),
      file.path(output, "robustness_recategorized_summary.csv"), row.names = FALSE
    )
    return(invisible(NULL))
  }

  recat_cache = file.path(CACHE_DIR, "transactions_norecats.parquet")
  recat_file  = file.path(data_dir, "konsumtionskollen", "full_data_norecats_filters_260121.dta")

  if (file.exists(recat_cache)) {
    message("Reading non-recategorized transaction cache: ", recat_cache)
    tr = as.data.frame(nanoparquet::read_parquet(recat_cache))
  } else {
    message("Loading non-recategorized transactions: ", recat_file)
    tr = haven::read_dta(recat_file) |> tibble::as_tibble(.name_repair = "universal")
    names(tr) <- gsub("_pr2$", "",      names(tr))
    names(tr) <- gsub("co2e$", ".co2e", names(tr))
    names(tr) <- gsub("kr$",   ".kr",   names(tr))
    aviation_idx = !is.na(tr$aviation.kr)
    tr$aviation.co2e[aviation_idx] <- tr$aviation.kr[aviation_idx] * AVIATION_CO2E_PER_SEK
    dir.create(dirname(recat_cache), recursive = TRUE, showWarnings = FALSE)
    nanoparquet::write_parquet(tr, recat_cache)
    message("Saved non-recategorized transaction cache: ", recat_cache)
  }

  recat_selected = tr |>
    filter(aid %in% selected_aids) |>
    left_join(users |> select(aid, `user-created`), by = "aid") |>
    filter(date < `user-created`) |>
    mutate(date = clock::date_build(clock::get_year(date), clock::get_month(date))) |>
    semi_join(selected_months, by = c("aid", "date"))

  recat_emissions = recat_selected |>
    select(aid, date, ends_with(".co2e")) |>
    collapse::pivot(ids = c("aid", "date")) |>
    rename(category = variable, co2e = value) |>
    mutate(co2e = if_else(category %in% c("exclude.co2e", "savings.co2e", "charity.co2e"), 0, co2e)) |>
    fgroup_by(aid, date, category) |>
    fsummarise(co2e = fsum(co2e, na.rm = TRUE)) |>
    mutate(co2e = coalesce(co2e, 0)) |>
    left_join(broad_cat, by = "category")

  recat_cap_cats  = p99_target_categories(recat_emissions$category)
  recat_capped    = winsorize_p99(recat_emissions, "co2e", recat_cap_cats)
  recat_emissions = recat_capped$data
  cat(sprintf("  Step 11 P99: %d personxcategory values capped across %d categories\n",
              recat_capped$n_capped, length(recat_cap_cats)))

  recat_person = aggregate_person_co2e(recat_emissions) |>
    inner_join(target_data, by = "aid")
  cat(sprintf("  Recategorized sample: N = %d\n", nrow(recat_person)))

  recat_results = run_lifestyle_models(recat_person, ctrl_vars)
  write.csv(recat_results, file.path(output, "robustness_recategorized.csv"), row.names = FALSE)
  write.csv(
    recat_results |>
      filter(outcome == "total",
             variable %in% c("no_carTRUE", "no_flyingTRUE", "no_meatTRUE",
                             "esi:no_carTRUE", "esi:no_flyingTRUE", "esi:no_meatTRUE")) |>
      transmute(status = "ok", lifestyle, outcome, N, variable, estimate, p),
    file.path(output, "robustness_recategorized_summary.csv"), row.names = FALSE
  )
  cat("  Saved: robustness_recategorized.csv + summary.csv\n\n")
  invisible(gc())
})
