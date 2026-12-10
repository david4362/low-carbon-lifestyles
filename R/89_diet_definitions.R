# Compare alternative definitions of meat-free diets in the main interaction
# specification. Writes `robustness_diet_group_counts.csv`,
# `robustness_diet_definitions_summary.csv`, and
# `robustness_diet_definitions.csv` to `output`.
#
# Unit of observation:
#   - `diet_data`: one row per analytical participant

local({
  diet_data <- aggregate_person_co2e(selected_emissions) |>
    select(aid, total, direct_no_meat, indirect_no_meat) |>
    inner_join(target_data |> select(aid, esi, all_of(ctrl_vars)), by = "aid") |>
    inner_join(selected_users |> select(aid, profile.field_food_diet), by = "aid") |>
    rename(diet_group = profile.field_food_diet)

  diet_counts <- diet_data |>
    count(diet_group, name = "N") |>
    mutate(share = N / sum(N), sufficient_for_standalone_model = N >= 30) |>
    arrange(desc(N))
  write.csv(diet_counts, file.path(output, "robustness_diet_group_counts.csv"), row.names = FALSE)

  diet_definitions <- list(
    baseline_non_meat   = function(x) x != "mixed",
    non_meat_excl_vegan = function(x) x != "mixed" & x != "vegan",
    vegan_only          = function(x) x == "vegan",
    vegetarian_only     = function(x) x == "vegetarian",
    vegfish_only        = function(x) x == "vegfish"
  )
  diet_summary <- tibble()
  diet_results <- tibble()

  for (def_name in names(diet_definitions)) {
    d   <- diet_data |> mutate(diet_indicator = as.logical(diet_definitions[[def_name]](diet_group)))
    ng  <- sum(d$diet_indicator, na.rm = TRUE)
    no  <- sum(!d$diet_indicator, na.rm = TRUE)
    ran <- ng >= 10 & no >= 10
    diet_summary <- bind_rows(diet_summary, tibble(
      definition = def_name, N = nrow(d), n_group = ng, n_other = no,
      share_group = ng / nrow(d),
      sufficient_for_standalone_model = ng >= 30, model_ran = ran
    ))
    if (!ran) {
      cat(sprintf("  %s: skipped (n_group=%d, n_other=%d)\n", def_name, ng, no))
      next
    }
    cat(sprintf("  %s: n_group=%d (%.1f%%), n_other=%d\n",
                def_name, ng, 100 * ng / nrow(d), no))
    for (dv in c("total", "direct_no_meat", "indirect_no_meat")) {
      f  <- as.formula(paste(dv, "~ esi * diet_indicator +", paste(ctrl_vars, collapse = "+")))
      rb <- tryCatch(fit_robust(f, d, glance = TRUE), error = function(e) NULL)
      if (is.null(rb)) next
      key <- grepl("diet_indicatorTRUE|esi:diet_indicatorTRUE|diet_indicatorTRUE:esi", rb$variable)
      if (any(key)) {
        diet_results <- bind_rows(diet_results, tibble(
          definition = def_name, outcome = dv, N = rb$model_n[key],
          n_group = ng, n_other = no, variable = rb$variable[key],
          estimate = rb$estimate[key], stderr = rb$stderr[key],
          t = rb$t[key], p = rb$p[key]
        ))
      }
    }
  }
  write.csv(diet_summary, file.path(output, "robustness_diet_definitions_summary.csv"), row.names = FALSE)
  write.csv(diet_results, file.path(output, "robustness_diet_definitions.csv"),         row.names = FALSE)

  vegan_n <- diet_counts |> filter(diet_group == "vegan") |> pull(N)
  if (length(vegan_n) == 0) vegan_n <- 0
  cat(sprintf("  Vegan subgroup size: n = %d (%s for n>=30)\n",
              vegan_n, if (vegan_n >= 30) "sufficient" else "small"))
  cat("  Saved: robustness_diet_*\n\n")
})
