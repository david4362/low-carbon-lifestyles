# Check sensitivity to an alternative raw transaction file when present,
# applying daily-cell 99th-percentile capping without the main aviation
# override. Emits a warning if the resolved file is identical to the main
# transaction source. Writes `robustness_recategorized.csv` and
# `robustness_recategorized_summary.csv` to `output`.
#
# Unit of observation:
#   - `recat_person`: one row per matched analytical participant

local({
  winsorize_col <- function(x) pmin(x, quantile(x, 0.99, na.rm = TRUE))
  recat_candidates <- c(
    file.path(dirname(dirname(getwd())), "data_raw", "konsumtionskollen", "full_data_norecats_filters_260121.dta"),
    "/safe/data/studie_konsumtion_och_attityder/data_raw/konsumtionskollen/full_data_norecats_filters_260121.dta",
    "/safe/data/studie_konsumtion_och_attityder/data_raw/konsumtionskollen/full_data_no_recats_filters_260121.dta"
  )
  recat_existing <- recat_candidates[file.exists(recat_candidates)]
  recat_file     <- if (length(recat_existing) > 0) recat_existing[[1]] else recat_candidates[[1]]

  if (file.exists(recat_file)) {
  if (isTRUE(USING_REAL_DATA) && identical(
      normalizePath(recat_file, mustWork = TRUE),
      normalizePath(file.path(data_dir, "konsumtionskollen", "full_data_norecats_filters_260121.dta"), mustWork = TRUE))) {
    warning("Step 11 uses the same non-recategorized transaction file as the main analysis; ",
            "it is not a comparison of distinct transaction classifications.")
  }
  cat("  Loading recategorized transactions...\n")
    tr <- haven::read_dta(recat_file) |> as_tibble(.name_repair = "universal")
    names(tr) <- gsub("_pr2$", "",      names(tr))
    names(tr) <- gsub("co2e$", ".co2e", names(tr))
    names(tr) <- gsub("kr$",   ".kr",   names(tr))
    for (col in names(tr)[grepl("\\.(kr|co2e)$", names(tr))]) {
      tr[[col]] <- winsorize_col(tr[[col]])
    }

    recat_selected <- tr |>
      filter(aid %in% selected_aids) |>
      left_join(users |> select(aid, `user-created`), by = "aid") |>
      filter(date < `user-created`) |>
      mutate(date = clock::date_build(clock::get_year(date), clock::get_month(date))) |>
      semi_join(selected_months, by = c("aid", "date"))

    recat_emissions <- recat_selected |>
      select(aid, date, ends_with(".co2e")) |>
      collapse::pivot(ids = c("aid", "date")) |>
      rename(category = variable, co2e = value) |>
      mutate(co2e = if_else(category %in% c("exclude.co2e", "savings.co2e", "charity.co2e"), 0, co2e)) |>
      fgroup_by(aid, date, category) |>
      fsummarise(co2e = fsum(co2e, na.rm = TRUE)) |>
      left_join(broad_cat, by = "category")

    recat_person <- aggregate_person_co2e(recat_emissions) |>
      inner_join(target_data, by = "aid")
    cat(sprintf("  Recategorized sample: N = %d\n", nrow(recat_person)))

    recat_results <- run_lifestyle_models(recat_person, ctrl_vars)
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
  } else {
    cat("  Recategorized file not found:", recat_file, "\n  Skipping.\n\n")
    write.csv(
      tibble(status = "missing_recat_file", recat_file = recat_file,
             recat_candidates = paste(recat_candidates, collapse = " | "),
             lifestyle = NA_character_, outcome = NA_character_, N = NA_integer_,
             variable = NA_character_, estimate = NA_real_, p = NA_real_),
      file.path(output, "robustness_recategorized_summary.csv"), row.names = FALSE
    )
  }
})
