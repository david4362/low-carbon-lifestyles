# Refit the nine interaction models across five 99th-percentile capping
# specifications and compare each against the main specification. Writes
# `sensitivity_p99_ladder.csv` to `output`.
#
# Unit of observation:
#   - `em_raw`: one row per participant x month x category (uncapped)
#   - `ladder_out`: one row per capping specification x model x lifestyle term

local({
  em_raw <- monthly_emissions |>
    filter(aid %in% selected_aids) |>
    semi_join(selected_months, by = c("aid", "date"))

  headline_cats <- p99_target_categories(em_raw$category)
  focal_cats <- intersect(
    unique(c(monthly_emissions |>
               filter(broad_category %in% c("Car_Public_co2e", "Aviation_LDT_co2e")) |>
               pull(category) |> unique(),
             "groceries.co2e")),
    unique(em_raw$category)
  )
  all_cats <- unique(em_raw$category)

  cap_person_total <- function(em) {
    totals <- em |> fgroup_by(aid) |> fsummarise(annual_total = fsum(co2e))
    cap    <- quantile(totals$annual_total, P99_QUANTILE_DEFAULT, na.rm = TRUE)
    scales <- totals |> filter(annual_total > cap) |>
      mutate(scale = cap / annual_total) |> select(aid, scale)
    if (nrow(scales) == 0) return(list(data = em, n_capped = 0))
    capped <- em |>
      left_join(scales, by = "aid") |>
      mutate(co2e = if_else(!is.na(scale), co2e * scale, co2e)) |>
      select(-scale)
    list(data = capped, n_capped = nrow(scales))
  }

  spec_defs <- list(
    none                             = list(kind = "per_cat", cats = character()),
    headline_residual_plus_financial = list(kind = "per_cat", cats = headline_cats),
    headline_plus_focal              = list(kind = "per_cat", cats = unique(c(headline_cats, focal_cats))),
    all_categories                   = list(kind = "per_cat", cats = all_cats),
    person_total                     = list(kind = "person",  cats = NULL)
  )

  fit_spec <- function(spec) {
    if (spec$kind == "person") {
      capped <- cap_person_total(em_raw)
    } else {
      capped <- if (length(spec$cats) == 0) list(data = em_raw, n_capped = 0) else
        winsorize_p99(em_raw, "co2e", spec$cats)
    }
    dat <- aggregate_person_co2e(capped$data) |> left_join(target_data, by = "aid")
    res <- run_interaction_models(dat, ctrl_vars, value = "co2e")$df
    list(df = res, n_capped = capped$n_capped,
         n_target_cats = if (spec$kind == "per_cat") length(spec$cats) else NA_integer_)
  }

  ladder <- list()
  for (nm in names(spec_defs)) {
    fs <- fit_spec(spec_defs[[nm]])
    cat(sprintf("  %-32s n_capped = %5d, target_cats = %s\n",
                nm, fs$n_capped,
                if (is.na(fs$n_target_cats)) "person-total" else fs$n_target_cats))
    ladder[[nm]] <- fs$df |>
      transmute(specification = nm, model_name, term,
                estimate, std.error, p.value)
  }
  ladder_df <- bind_rows(ladder) |> filter(term_is_lifestyle(term))

  head_ref <- ladder_df |>
    filter(specification == "headline_residual_plus_financial") |>
    transmute(model_name, term, estimate_head = estimate, p_head = p.value)

  ladder_out <- ladder_df |>
    inner_join(head_ref, by = c("model_name", "term")) |>
    mutate(delta_abs = estimate - estimate_head,
           delta_pct = ifelse(abs(estimate_head) > 0,
                              100 * delta_abs / abs(estimate_head), NA_real_),
           sign_flip = sign(estimate) != sign(estimate_head),
           sig_flip  = (p_head < 0.05) != (p.value < 0.05)) |>
    select(specification, model_name, term,
           estimate_head, estimate, delta_abs, delta_pct,
           p_head, p.value, sign_flip, sig_flip)

  write.csv(ladder_out, file.path(output, "sensitivity_p99_ladder.csv"), row.names = FALSE)

  flip_summary <- ladder_out |>
    filter(specification != "headline_residual_plus_financial") |>
    group_by(specification) |>
    summarise(n_terms           = n(),
              n_sign_flip       = sum(sign_flip, na.rm = TRUE),
              n_sig_flip        = sum(sig_flip,  na.rm = TRUE),
              max_abs_delta_pct = max(abs(delta_pct), na.rm = TRUE),
              .groups           = "drop")
  cat("  Robustness vs. headline (sign / significance flips per spec):\n")
  for (i in seq_len(nrow(flip_summary))) {
    cat(sprintf("    %-32s sign_flip=%d sig_flip=%d max|delta|=%.0f%%\n",
                flip_summary$specification[i],
                flip_summary$n_sign_flip[i],
                flip_summary$n_sig_flip[i],
                flip_summary$max_abs_delta_pct[i]))
  }
  cat("  Saved: sensitivity_p99_ladder.csv\n\n")
  invisible(gc())
})
