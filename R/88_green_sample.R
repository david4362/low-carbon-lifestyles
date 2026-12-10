# Replicate the main interaction models in the non-random green oversample
# (`randomsample == 0`), projecting environmental self-identity onto the main
# sample's factor solution and scale. Writes
# `table5_esi_distribution_with_green.csv`, `robustness_green_sample.csv`, and
# `robustness_green_sample_summary.csv` to `output`.
#
# Unit of observation:
#   - `green_person`: one row per eligible non-random participant

local({
  green_aids_all <- users |> filter(randomsample == 0) |> pull(aid)
  cat(sprintf("  Green sample users in data: %d\n", length(green_aids_all)))

  if (length(green_aids_all) == 0) {
    cat("  No green sample users found.\n\n")
    write.csv(
      tibble(status = "no_green_users_found", lifestyle = NA_character_,
             outcome = NA_character_, N = 0L, variable = NA_character_,
             estimate = NA_real_, p = NA_real_),
      file.path(output, "robustness_green_sample_summary.csv"), row.names = FALSE
    )
    return(invisible(NULL))
  }

  green_single   <- users |> filter(profile.field_profile_household_adults <= 1) |> pull(aid)
  green_edu      <- users |> filter(Sun2020Niva != 999)                          |> pull(aid)
  green_eligible <- Reduce(intersect, list(green_aids_all, green_single, green_edu,
                                           unique(monthly_spending$aid)))
  green_months   <- select_uncat_months(monthly_spending |> filter(aid %in% green_eligible))
  green_pre_cc   <- unique(green_months$aid)
  green_cc_excluded <- compute_cc_excluded_aids(monthly_spending, green_pre_cc, green_months,
                                                CC_SHARE_THRESHOLD_DEFAULT)
  cat(sprintf("  Green sample: CC share exclusion removed %d aids\n", length(green_cc_excluded)))
  green_final_aids <- setdiff(green_pre_cc, green_cc_excluded)
  cat(sprintf("  Green sample after all filters: N = %d\n", length(green_final_aids)))

  if (length(green_final_aids) < 30) {
    cat("  Too few green sample observations after filtering. Skipping.\n\n")
    write.csv(
      tibble(status = "too_few_green_after_filters",
             lifestyle = NA_character_, outcome = NA_character_,
             N = length(green_final_aids), variable = NA_character_,
             estimate = NA_real_, p = NA_real_),
      file.path(output, "robustness_green_sample_summary.csv"), row.names = FALSE
    )
    return(invisible(NULL))
  }

  green_em <- monthly_emissions |> filter(aid %in% green_final_aids) |>
    semi_join(green_months, by = c("aid", "date"))
  green_sp <- monthly_spending |> filter(aid %in% green_final_aids) |>
    semi_join(green_months, by = c("aid", "date"))
  g_caps   <- apply_p99_caps(green_em, green_sp)
  green_em <- g_caps$emissions
  cat(sprintf("  Green sample P99: %d personxcategory values capped\n", g_caps$n_capped_co2e))

  green_esi    <- project_esi(survey, green_final_aids, esi_main)
  green_ctrl   <- build_control_data(users, monthly_incomes, green_months, green_final_aids)
  green_target <- build_target_data(users, green_em, green_esi, green_ctrl)

  esi_bin_row <- function(d, label) {
    d |>
      mutate(bin = case_when(esi < -1 ~ "z_lt_minus_1",
                             esi <  0 ~ "z_minus_1_to_0",
                             esi <  1 ~ "z_0_to_1",
                             TRUE     ~ "z_ge_1")) |>
      count(bin, name = "n") |>
      mutate(share = n / sum(n)) |>
      select(bin, share) |>
      pivot_wider(names_from = bin, values_from = share) |>
      mutate(sample = label)
  }
  write.csv(
    bind_rows(esi_bin_row(target_data, "analytical_sample"),
              esi_bin_row(green_target, "green_sample_nonrandom")) |>
      select(sample, z_lt_minus_1, z_minus_1_to_0, z_0_to_1, z_ge_1),
    file.path(output, "table5_esi_distribution_with_green.csv"), row.names = FALSE
  )
  cat("  Saved: table5_esi_distribution_with_green.csv\n")

  green_person    <- aggregate_person_co2e(green_em) |> inner_join(green_target, by = "aid")
  green_ctrl_vars <- ctrl_var_names(green_ctrl)
  cat(sprintf("  Running regressions on green sample (N = %d)...\n", nrow(green_person)))
  cat(sprintf("    Car-free: %d, Flight-free: %d, Meat-free: %d\n",
              sum(green_person$no_car, na.rm = TRUE),
              sum(green_person$no_flying, na.rm = TRUE),
              sum(green_person$no_meat, na.rm = TRUE)))

  green_results <- run_lifestyle_models(green_person, green_ctrl_vars)
  write.csv(green_results, file.path(output, "robustness_green_sample.csv"), row.names = FALSE)
  write.csv(
    green_results |>
      filter(outcome == "total",
             variable %in% c("no_carTRUE", "no_flyingTRUE", "no_meatTRUE",
                             "esi:no_carTRUE", "esi:no_flyingTRUE", "esi:no_meatTRUE")) |>
      transmute(status = "ok", lifestyle, outcome, N, variable, estimate, p),
    file.path(output, "robustness_green_sample_summary.csv"), row.names = FALSE
  )
  cat("  Saved: robustness_green_sample.csv + summary.csv\n")
  for (lf in LIFESTYLES) {
    key <- green_results |> filter(lifestyle == lf, outcome == "total",
                                   grepl(paste0(lf, "TRUE"), variable))
    if (nrow(key) > 0) {
      cat(sprintf("    %s total: est = %.0f, p = %.4f\n", lf, key$estimate[1], key$p[1]))
    }
  }
  cat("\n")
  invisible(gc())
})
