# Re-estimate the main interaction models with inverse probability weights
# for lifestyle adoption (`ipw_robustness.csv`) and for sample inclusion from
# `sampling_frame` (`sampling_ipw_*.csv` and `robustness_sampling_ipw*.csv`).
#
# Unit of observation:
#   - `ipw_em`, `sipw_person_co2e`: one row per analytical participant
#   - `sframe`: one row per invitation-frame individual

local({
  person_co2e <- aggregate_person_co2e(selected_emissions)
  ipw_results <- tibble()

  for (lf in LIFESTYLES) {
    ps_data    <- target_data |> filter(!is.na(esi))
    ps_formula <- as.formula(paste(lf, "~", paste(ctrl_vars, collapse = "+")))
    ps_data    <- ps_data[complete.cases(ps_data[, all.vars(ps_formula), drop = FALSE]), , drop = FALSE]
    ps_model   <- tryCatch(
      glm(ps_formula, data = ps_data, family = binomial("logit")),
      error = function(e) { cat("  Warning: PS model failed for", lf, "\n"); NULL }
    )
    if (is.null(ps_model)) next
    ps    <- predict(ps_model, type = "response")
    treat <- as.logical(ps_data[[lf]])
    w     <- ifelse(treat, 1 / ps, 1 / (1 - ps))
    w     <- pmin(w, quantile(w, 0.99, na.rm = TRUE))
    w     <- w / mean(w)

    ipw_em <- person_co2e |>
      transmute(
        aid,
        total_co2e    = total,
        direct_co2e   = .data[[paste0("direct_", lf)]],
        indirect_co2e = .data[[paste0("indirect_", lf)]]
      ) |>
      inner_join(ps_data |> mutate(ipw = w), by = "aid")

    for (dv in c("total_co2e", "direct_co2e", "indirect_co2e")) {
      rb <- fit_robust(make_interaction_formula(dv, lf, ctrl_vars),
                       ipw_em, weights = ipw_em$ipw)
      model_label <- if (dv == "total_co2e") "Total (IPW)" else
        if (dv == "direct_co2e") "Direct (IPW)" else "Indirect (IPW)"
      ipw_results <- bind_rows(ipw_results, tibble(
        lifestyle = lf, model = model_label, variable = rb$variable,
        estimate = rb$estimate, stderr = rb$stderr, t = rb$t, p = rb$p
      ))
    }
    cat(sprintf("  %s: treated wt = %.2f, control wt = %.2f\n",
                lf, mean(w[treat]), mean(w[!treat])))
  }
  write.csv(ipw_results, file.path(output, "ipw_robustness.csv"), row.names = FALSE)
  cat("  Saved: ipw_robustness.csv\n")

  # Re-weight the analytical sample by inverse probability of inclusion from
  # the random-invitation sampling frame.
  if (!exists("sampling_frame") || !is.data.frame(sampling_frame)) {
    if (isTRUE(get0("USING_REAL_DATA", ifnotfound = FALSE))) {
      stop("STOP (Sampling IPW): real-data run but `sampling_frame` is missing.\n",
           "  Fix: check that the project-local loader builds `sampling_frame`\n",
           "  with columns (aid, postort, age, gender, randomsample), then re-run.\n",
           "  See TRE_REVIEW_RUNBOOK.md for the preflight check.")
    }
    cat("  Skipping sampling IPW: sampling_frame not available (mock mode).\n\n")
    return(invisible(NULL))
  }

  sframe_raw <- as_tibble(sampling_frame)
  if ("efid" %in% names(sframe_raw) && !"aid" %in% names(sframe_raw)) {
    sframe_raw <- sframe_raw |> rename(aid = efid)
  }
  needed_cols  <- c("aid", "postort", "age", "gender", "randomsample")
  missing_cols <- setdiff(needed_cols, names(sframe_raw))
  if (length(missing_cols) > 0) {
    stop("Sampling frame missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  sframe <- sframe_raw |>
    mutate(
      gender = haven::as_factor(gender) |> as.character(),
      gender = case_when(
        gender %in% c("man", "male", "Man", "Male") ~ "male",
        gender %in% c("woman", "female", "kvinna", "Woman", "Female", "Kvinna") ~ "female",
        TRUE ~ NA_character_
      ),
      postort  = as.character(haven::as_factor(postort)),
      age      = as.numeric(age),
      analyzed = as.integer(aid %in% selected_aids)
    ) |>
    left_join(.age_group_table(), by = "age") |>
    mutate(
      major_city = postort %in% c("Göteborg", "Malmö", "Stockholm",
                                  "GÖTEBORG", "MALMÖ", "STOCKHOLM")
    )

  .step_drops <- function(df, mask, label) {
    n0 <- sum(df$analyzed)
    n1 <- sum(df$analyzed & mask, na.rm = TRUE)
    if (n0 - n1 > 0) {
      cat(sprintf("    [filter] %-30s drops %d analyzed (%d -> %d)\n",
                  label, n0 - n1, n0, n1))
    }
    df[which(mask), , drop = FALSE]
  }
  sframe <- .step_drops(sframe, sframe$randomsample == 1 | sframe$analyzed == 1, "randomsample == 1")
  sframe <- .step_drops(sframe, !is.na(sframe$age),     "non-NA age")
  sframe <- .step_drops(sframe, !is.na(sframe$gender),  "non-NA gender")
  sframe <- .step_drops(sframe, !is.na(sframe$postort), "non-NA postort")
  sframe <- .step_drops(sframe, !is.na(sframe$age_group) & sframe$age_group != "<18", "age_group >= 18")
  sframe <- sframe |>
    mutate(
      gender    = .set_reference_factor(gender, "male", c("male", "female")),
      age_group = .set_reference_factor(age_group, "45-65", c("45-65", "18-29", "30-44", "65+"))
    )

  n_frame    <- nrow(sframe)
  n_analyzed <- sum(sframe$analyzed)
  n_target   <- length(intersect(sframe_raw$aid, selected_aids))
  cat(sprintf("  Random-invitation frame: N = %d | analyzed = %d (%.2f%%)\n",
              n_frame, n_analyzed, 100 * n_analyzed / n_frame))
  if (n_analyzed < n_target) {
    cat(sprintf("  NOTE: %d of %d analyzed individuals in the sampling frame were dropped above.\n",
                n_target - n_analyzed, n_target))
  }

  ps_fit    <- glm(analyzed ~ age_group + gender + major_city,
                   data = sframe, family = binomial("logit"))
  sframe$ps <- predict(ps_fit, type = "response")

  cell_balance <- sframe |>
    group_by(age_group, gender, major_city) |>
    summarise(n_frame = n(), n_analyzed = sum(analyzed),
              raw_pr = mean(analyzed), mean_ps = mean(ps), .groups = "drop") |>
    arrange(desc(n_frame))
  write.csv(cell_balance, file.path(output, "sampling_ipw_cell_balance.csv"), row.names = FALSE)

  sw_tbl <- sframe |>
    filter(analyzed == 1) |>
    transmute(aid, ps, sw_raw = 1 / ps)
  q99    <- quantile(sw_tbl$sw_raw, 0.99, na.rm = TRUE)
  sw_tbl <- sw_tbl |>
    mutate(sw_trimmed = pmin(sw_raw, q99),
           sw         = sw_trimmed / mean(sw_trimmed, na.rm = TRUE))
  cat(sprintf("  Weights: min = %.2f, median = %.2f, mean = %.2f, max = %.2f, P99 trim = %.2f\n",
              min(sw_tbl$sw), median(sw_tbl$sw), mean(sw_tbl$sw), max(sw_tbl$sw), q99))
  cat(sprintf("  Effective sample size (Kish): %.0f / %d\n",
              sum(sw_tbl$sw)^2 / sum(sw_tbl$sw^2), nrow(sw_tbl)))
  write.csv(sw_tbl, file.path(output, "sampling_ipw_weights.csv"), row.names = FALSE)

  sipw_person_co2e <- person_co2e |>
    inner_join(target_data, by = "aid") |>
    inner_join(sw_tbl |> select(aid, sw), by = "aid")

  sipw_results <- run_lifestyle_models(sipw_person_co2e, ctrl_vars,
                                       weights = sipw_person_co2e$sw)
  write.csv(sipw_results, file.path(output, "robustness_sampling_ipw.csv"), row.names = FALSE)

  unw <- read.csv(file.path(output, "interaction regressions co2e.csv")) |>
    select(model_name, term, estimate_unw = estimate, p_unw = p.value)
  outcome_to_model <- list(
    no_car    = list(total = "Total emissions Car ownership",
                     direct = "Direct emissions Car ownership",
                     indirect = "Indirect emissions Car ownership"),
    no_flying = list(total = "Total emissions Air travel",
                     direct = "Direct emissions Air travel",
                     indirect = "Indirect emissions Air travel"),
    no_meat   = list(total = "Total emissions Diet",
                     direct = "Direct emissions Diet",
                     indirect = "Indirect emissions Diet")
  )
  sipw_compare <- sipw_results |>
    mutate(
      outcome_kind = case_when(outcome == "total" ~ "total",
                               grepl("^direct_",   outcome) ~ "direct",
                               grepl("^indirect_", outcome) ~ "indirect"),
      model_name = vapply(seq_len(n()), function(i)
        outcome_to_model[[lifestyle[i]]][[outcome_kind[i]]], character(1))
    ) |>
    rename(term = variable, estimate_ipw = estimate, p_ipw = p) |>
    inner_join(unw, by = c("model_name", "term")) |>
    filter(term_is_lifestyle(term)) |>
    mutate(
      delta_abs = estimate_ipw - estimate_unw,
      delta_pct = ifelse(abs(estimate_unw) > 0, 100 * delta_abs / abs(estimate_unw), NA_real_),
      sign_flip = sign(estimate_ipw) != sign(estimate_unw),
      sig_flip  = (p_unw < 0.05) != (p_ipw < 0.05)
    ) |>
    select(lifestyle, model_name, term,
           estimate_unw, estimate_ipw, delta_abs, delta_pct,
           p_unw, p_ipw, sign_flip, sig_flip)
  write.csv(sipw_compare, file.path(output, "robustness_sampling_ipw_summary.csv"), row.names = FALSE)

  cat(sprintf("  Headline vs. unweighted: sign_flip=%d, sig_flip=%d, max|delta|=%.0f%%\n",
              sum(sipw_compare$sign_flip, na.rm = TRUE),
              sum(sipw_compare$sig_flip,  na.rm = TRUE),
              max(abs(sipw_compare$delta_pct), na.rm = TRUE)))
  cat("  Saved: sampling_ipw_weights.csv, sampling_ipw_cell_balance.csv,\n")
  cat("         robustness_sampling_ipw.csv, robustness_sampling_ipw_summary.csv\n\n")
  invisible(gc())
})
