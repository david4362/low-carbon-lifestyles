# Define shared helper functions for data aggregation, capping, filtering,
# variable construction, and regression modeling.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(sandwich)
  library(lmtest)
  library(zoo)
  library(lubridate)
  library(collapse)
})

# Source a pipeline script from the stored directory of the project, `R/`, or
# the current working directory. Checking the stored directory first keeps
# sourcing reliable even after another script changes the working directory.
source_R <- function(script) {
  base <- getOption("konsumtion.code_dir", NULL)
  candidates <- character(0)
  if (!is.null(base) && nzchar(base)) {
    candidates <- c(file.path(base, "R", script), file.path(base, script))
  }
  candidates <- c(candidates, file.path("R", script), script)
  for (p in candidates) if (file.exists(p)) { source(p, keep.source = TRUE); return(invisible()) }
  stop(sprintf("Could not find %s in code dir, R/, or current directory", script))
}

# Compute total, direct, and indirect emissions or spending for each
# participant across all three lifestyles.
aggregate_person_co2e <- function(emissions) {
  emissions |>
    fgroup_by(aid) |>
    fsummarise(
      total              = fsum(co2e),
      direct_no_car      = fsum(co2e * (broad_category == "Car_Public_co2e")),
      indirect_no_car    = fsum(co2e * (broad_category != "Car_Public_co2e")),
      direct_no_flying   = fsum(co2e * (broad_category == "Aviation_LDT_co2e")),
      indirect_no_flying = fsum(co2e * (broad_category != "Aviation_LDT_co2e")),
      direct_no_meat     = fsum(co2e * (category       == "groceries.co2e")),
      indirect_no_meat   = fsum(co2e * (category       != "groceries.co2e"))
    )
}

aggregate_person_kr <- function(spending, drop_non_cost = TRUE) {
  if (drop_non_cost) {
    spending <- spending |> filter(!(category %in% non_cost_categories))
  }
  spending |>
    fgroup_by(aid) |>
    fsummarise(
      total              = fsum(kr),
      direct_no_car      = fsum(kr * (broad_category == "Car_Public_kr")),
      indirect_no_car    = fsum(kr * (broad_category != "Car_Public_kr")),
      direct_no_flying   = fsum(kr * (broad_category == "Aviation_LDT_kr")),
      indirect_no_flying = fsum(kr * (broad_category != "Aviation_LDT_kr")),
      direct_no_meat     = fsum(kr * (category       == "groceries.kr")),
      indirect_no_meat   = fsum(kr * (category       != "groceries.kr"))
    )
}

# Cap annual totals for each participant and target category at the specified
# percentile. Values for participants who exceed the cap are scaled down
# proportionally so that each annual total equals the cap.
winsorize_p99 <- function(df, value_col, target_categories, q = P99_QUANTILE_DEFAULT) {
  target_categories <- intersect(target_categories, unique(df$category))
  if (length(target_categories) == 0) return(list(data = df, thresholds = tibble(), n_capped = 0))

  # Copy the target column to a fixed temporary name because `collapse` does
  # not evaluate dynamic column names here.
  df_tmp <- df
  df_tmp[[".__val__"]] <- df_tmp[[value_col]]

  annual <- df_tmp |>
    filter(category %in% target_categories) |>
    fgroup_by(aid, category) |>
    fsummarise(annual_total = fsum(.__val__))

  thresholds <- annual |>
    fgroup_by(category) |>
    fsummarise(p99 = quantile(annual_total, q))

  scale_factors <- annual |>
    left_join(thresholds, by = "category") |>
    filter(annual_total > p99) |>
    mutate(scale = p99 / annual_total) |>
    select(aid, category, scale)

  if (nrow(scale_factors) > 0) {
    df <- df |>
      left_join(scale_factors, by = c("aid", "category"))
    df[[value_col]] <- ifelse(!is.na(df$scale), df[[value_col]] * df$scale, df[[value_col]])
    df$scale <- NULL
  }
  list(data = df, thresholds = thresholds, n_capped = nrow(scale_factors))
}

# Return the emission categories targeted for 99th-percentile capping: every
# `_other.co2e` category plus the extra categories listed in `00_constants.R`.
# Consumed by `apply_p99_caps`, `80_deferred_consumption_tests.R`, and
# `86_p99_ladder.R`.
p99_target_categories <- function(categories) {
  cats <- unique(categories)
  intersect(
    c(grep("_other\\.co2e$", cats, value = TRUE), p99_target_suffix_co2e),
    cats
  )
}

# Cap `_other` categories and the extra target categories at the 99th
# percentile for both emissions and spending.
apply_p99_caps <- function(emissions, spending, output_dir = NULL) {
  cats_co2e <- p99_target_categories(emissions$category)
  cats_kr   <- sub("\\.co2e$", ".kr", cats_co2e)

  c_em <- winsorize_p99(emissions, "co2e", cats_co2e)
  c_sp <- winsorize_p99(spending,  "kr",   cats_kr)

  if (!is.null(output_dir)) {
    log <- bind_rows(
      mutate(c_em$thresholds, type = "co2e"),
      mutate(c_sp$thresholds, type = "kr")
    )
    write.csv(log, file.path(output_dir, "p99_cap_thresholds.csv"), row.names = FALSE)
  }

  list(
    emissions = c_em$data, spending = c_sp$data,
    n_capped_co2e = c_em$n_capped, n_capped_kr = c_sp$n_capped,
    target_categories_co2e = cats_co2e
  )
}

# Build the one-row-per-participant table of non-focal spending and non-focal
# emissions used to compute re-spending carbon intensity. Non-purchase transfer
# categories are excluded from spending. Consumed by `55_benchmark_baselines.R`
# and `60_waterfall.R`.
compute_indirect_intensity_data <- function(emissions, spending, target_data) {
  spending |>
    filter(!category %in% non_purchase_categories) |>
    group_by(aid) |>
    summarise(
      indirect_car_kr    = sum(kr[broad_category != "Car_Public_kr"]),
      indirect_flying_kr = sum(kr[broad_category != "Aviation_LDT_kr"]),
      indirect_meat_kr   = sum(kr[category       != "groceries.kr"]),
      .groups = "drop"
    ) |>
    left_join(
      emissions |>
        group_by(aid) |>
        summarise(
          indirect_car_co2e    = sum(co2e[broad_category != "Car_Public_co2e"]),
          indirect_flying_co2e = sum(co2e[broad_category != "Aviation_LDT_co2e"]),
          indirect_meat_co2e   = sum(co2e[category       != "groceries.co2e"]),
          .groups = "drop"
        ),
      by = "aid"
    ) |>
    left_join(target_data |> select(aid, all_of(LIFESTYLES)), by = "aid")
}

# Compute aggregate non-focal carbon intensity (kg CO2e per SEK) for either
# non-adopters (`adopter = FALSE`) or adopters (`adopter = TRUE`) of one
# lifestyle. Consumed by `55_benchmark_baselines.R` and `60_waterfall.R`.
compute_non_focal_intensity <- function(intensity_data, lifestyle, adopter = FALSE) {
  suffix <- sub("no_", "", lifestyle)
  mask <- if (adopter) {
    !is.na(intensity_data[[lifestyle]]) & intensity_data[[lifestyle]]
  } else {
    !is.na(intensity_data[[lifestyle]]) & !intensity_data[[lifestyle]]
  }
  subset_df <- intensity_data[mask, , drop = FALSE]
  sum(subset_df[[paste0("indirect_", suffix, "_co2e")]]) /
    sum(subset_df[[paste0("indirect_", suffix, "_kr")]])
}

# Return the participant IDs whose spending on transfers to credit cards
# exceeds the allowed share of total consumption.
compute_cc_excluded_aids <- function(monthly_spending, aids, months,
                                     threshold = CC_SHARE_THRESHOLD_DEFAULT) {
  monthly_spending |>
    filter(aid %in% aids) |>
    semi_join(months, by = c("aid", "date")) |>
    fgroup_by(aid, category) |>
    fsummarise(kr = fsum(kr)) |>
    mutate(
      is_noncost = category %in% non_cost_categories,
      is_cc      = category == "transfer_to_creditcard.kr"
    ) |>
    fgroup_by(aid) |>
    fsummarise(
      consumption = fsum(kr * !is_noncost),
      cc          = fsum(kr * is_cc)
    ) |>
    mutate(share = if_else(consumption > 0, cc / consumption, 0)) |>
    filter(share > threshold) |>
    pull(aid)
}

# Select the latest consecutive window of months for each participant whose
# combined share of uncategorized spending is at or below the threshold.
select_uncat_months <- function(monthly_spending,
                                threshold      = UNCAT_THRESHOLD_DEFAULT,
                                window         = CONSECUTIVE_MONTHS_DEFAULT,
                                min_consumption = 1000) {
  monthly_spending |>
    arrange(aid, date) |>
    group_by(aid, date) |>
    filter(sum(kr[!(category %in% non_cost_categories)]) > min_consumption) |>
    summarise(
      uncat_kr = sum(kr[category == "uncategorized.kr"], na.rm = TRUE),
      total_kr = sum(kr[!(category %in% non_cost_categories)], na.rm = TRUE),
      .groups  = "drop"
    ) |>
    group_by(aid,
             grp = cumsum(date - lag(date, default = as.Date("1900-01-01")) > 32)) |>
    mutate(
      uncat_sum   = zoo::rollsum(uncat_kr, k = window, fill = NA, align = "right"),
      total_sum   = zoo::rollsum(total_kr, k = window, fill = NA, align = "right"),
      uncat_share = if_else(total_sum > 0, uncat_sum / total_sum, NA_real_)
    ) |>
    filter(any(!is.na(uncat_share)), any(uncat_share <= threshold, na.rm = TRUE)) |>
    group_by(aid) |>
    mutate(target_month = max(date[uncat_share <= threshold], na.rm = TRUE)) |>
    filter(date <= target_month, date >= (target_month %m-% months(window - 1))) |>
    select(aid, date) |>
    ungroup()
}

# Fit a linear regression with optional weights and return a table of
# coefficients with HC3 standard errors. Set `glance = TRUE` to add
# goodness-of-fit statistics and the sample size.
fit_robust <- function(formula, data, weights = NULL, glance = FALSE) {
  call_args <- list(formula = formula, data = data)
  if (!is.null(weights)) call_args$weights <- weights
  m <- do.call(lm, call_args)
  V <- vcovHC(m, type = "HC3")
  ct <- coeftest(m, vcov. = V)
  out <- as.data.frame(ct[, , drop = FALSE])
  names(out) <- c("estimate", "stderr", "t", "p")
  out$variable <- rownames(out)
  out <- as_tibble(out)
  if (glance) {
    g <- broom::glance(m)
    out$r.squared     <- g$r.squared
    out$adj.r.squared <- g$adj.r.squared
    out$model_n       <- g$nobs
  }
  attr(out, "model") <- m
  attr(out, "vcov")  <- V
  out
}

# Build the formula for the interaction regressions with environmental
# self-identity, the lifestyle indicator, their interaction, and all control
# variables.
make_interaction_formula <- function(outcome, lifestyle, ctrl_vars) {
  rhs <- paste(c(paste("esi *", lifestyle), ctrl_vars), collapse = " + ")
  as.formula(paste(outcome, "~", rhs))
}

# Build the formula for the additive regressions with environmental
# self-identity, the lifestyle indicator, and all control variables.
make_additive_formula <- function(outcome, lifestyle, ctrl_vars) {
  rhs <- paste(c("esi", lifestyle, ctrl_vars), collapse = " + ")
  as.formula(paste(outcome, "~", rhs))
}

ctrl_var_names <- function(control_data) {
  setdiff(names(control_data), "aid")
}

# Define helper functions that assign age groups and reference levels for
# control variables.
.age_group_table <- function() {
  bind_rows(
    tibble(age = 0:17,    age_group = "<18"),
    tibble(age = 18:29,   age_group = "18-29"),
    tibble(age = 30:44,   age_group = "30-44"),
    tibble(age = 45:65,   age_group = "45-65"),
    tibble(age = 66:120,  age_group = "65+")
  )
}

.set_reference_factor <- function(values, preferred_ref, all_levels) {
  present <- all_levels[all_levels %in% unique(values)]
  ref     <- if (preferred_ref %in% present) preferred_ref else present[[1]]
  factor(values, levels = c(ref, setdiff(all_levels, ref)))
}

build_control_data <- function(users, monthly_incomes, months, aids) {
  # Average each participant's monthly income across the selected months.
  # Using the monthly mean rather than the sum keeps this control comparable
  # across analyses that use different window lengths.
  income_levels <- monthly_incomes |>
    filter(aid %in% aids) |>
    semi_join(months, by = c("aid", "date")) |>
    group_by(aid, date) |>
    summarise(income = sum(income, na.rm = TRUE), .groups = "drop") |>
    group_by(aid) |>
    summarise(
      monthly_income = if (all(is.na(income))) NA_real_
                       else mean(income, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      income_missing  = is.na(monthly_income),
      income_centered = monthly_income - mean(monthly_income, na.rm = TRUE)
    ) |>
    select(aid, income_centered, income_missing)

  users |>
    filter(aid %in% aids) |>
    mutate(pop_density_log_centered = log(pop_density) - mean(log(pop_density))) |>
    transmute(
      aid, age, sex,
      separate_house = profile.hometype == "Villa/Radhus",
      no_children    = profile.field_profile_household_children == 0,
      pop_density_log_centered,
      major_city     = profile.kommun %in% c("Göteborg", "Malmö", "Stockholm"),
      education = case_when(
        Sun2020Niva < 300 ~ "Grundskola",
        Sun2020Niva < 400 ~ "Gymnasium",
        Sun2020Niva < 500 ~ "Eftergymnasial <2 år",
        Sun2020Niva < 600 ~ "Eftergymnasial >=2 år",
        Sun2020Niva >= 600 ~ "Forskare"
      )
    ) |>
    left_join(income_levels, by = "aid") |>
    left_join(.age_group_table(), by = "age") |>
    select(-age) |>
    mutate(
      income_missing  = as.integer(replace_na(income_missing, TRUE)),
      income_centered = replace_na(income_centered, 0),
      education = .set_reference_factor(
        education, "Grundskola",
        c("Grundskola","Gymnasium","Eftergymnasial <2 år","Eftergymnasial >=2 år","Forskare")
      ),
      sex = .set_reference_factor(sex, "male", c("male", "female")),
      age_group = .set_reference_factor(
        age_group, "45-65", c("45-65", "18-29", "30-44", "65+")
      )
    )
}

# Estimate standardized scores for environmental self-identity from three
# survey items using factor analysis. The returned list also stores the raw
# items, mean, and standard deviation so that `project_esi` can score other
# samples on this scale.
build_esi <- function(survey, aids) {
  s     <- filter(survey, aid %in% aids) |> select(aid, array3_8, array3_9, array3_11)
  items <- s |> select(-aid)
  fa    <- psych::fa(items, rotate = "none")
  list(
    esi        = tibble(aid = s$aid, esi = as.numeric(scale(fa$scores))),
    fa         = fa,
    items      = items,
    score_mean = mean(fa$scores, na.rm = TRUE),
    score_sd   = sd(  fa$scores, na.rm = TRUE),
    alpha      = suppressWarnings(psych::alpha(items, warnings = FALSE))
  )
}

# Score another sample on the factor solution stored in `main_esi`.
# This function standardizes the projected scores with the main sample's mean
# and standard deviation rather than re-standardizing within the new sample.
project_esi <- function(survey, aids, main_esi) {
  s <- filter(survey, aid %in% aids) |> select(aid, array3_8, array3_9, array3_11)
  raw_scores <- predict(main_esi$fa,
                        data     = s |> select(-aid),
                        old.data = main_esi$items)
  tibble(
    aid = s$aid,
    esi = as.numeric((raw_scores - main_esi$score_mean) / main_esi$score_sd)
  )
}

# Combine lifestyle indicators, environmental self-identity scores, and
# control variables into one table per participant.
build_target_data <- function(users, emissions, esi_tbl, control_data) {
  non_flying <- emissions |>
    fgroup_by(aid) |>
    fsummarise(no_flying = fsum(co2e * (category == "aviation.co2e")) == 0)

  lifestyles <- users |>
    transmute(
      aid,
      no_car  = profile.ncars == 0,
      no_meat = profile.field_food_diet != "mixed"
    )

  control_data |>
    left_join(lifestyles, by = "aid") |>
    left_join(esi_tbl,    by = "aid") |>
    left_join(non_flying, by = "aid")
}

# Fit the nine interaction models across the three lifestyles and three
# outcomes. This function returns both the fitted `lm` objects and a combined
# table of HC3 coefficients.
run_interaction_models <- function(person_data, ctrl_vars, value = c("co2e", "kr")) {
  value <- match.arg(value)
  labels <- if (value == "co2e") interaction_model_labels else interaction_model_labels_kr
  models <- vector("list", 9); names(models) <- labels
  rows <- vector("list", 9)
  i <- 0
  for (ls in LIFESTYLES) {
    for (tp in c("total", "direct", "indirect")) {
      i <- i + 1
      dv <- if (tp == "total") "total" else paste0(tp, "_", ls)
      f  <- make_interaction_formula(dv, ls, ctrl_vars)
      rb <- fit_robust(f, person_data, glance = TRUE)
      models[[i]] <- attr(rb, "model")
      rows[[i]]   <- rb |>
        rename(term = variable, std.error = stderr, statistic = t, p.value = p) |>
        mutate(model_name = labels[[i]])
    }
  }
  list(models = models, df = bind_rows(rows))
}

# Fit the nine additive models without an interaction between lifestyle and
# environmental self-identity. Each lifestyle coefficient estimates the
# average difference between adopters and non-adopters across all identity
# levels.
run_additive_models <- function(person_data, ctrl_vars, value = c("co2e", "kr")) {
  value <- match.arg(value)
  labels <- if (value == "co2e") interaction_model_labels else interaction_model_labels_kr
  models <- vector("list", 9); names(models) <- labels
  rows <- vector("list", 9)
  i <- 0
  for (ls in LIFESTYLES) {
    for (tp in c("total", "direct", "indirect")) {
      i <- i + 1
      dv <- if (tp == "total") "total" else paste0(tp, "_", ls)
      f  <- make_additive_formula(dv, ls, ctrl_vars)
      rb <- fit_robust(f, person_data, glance = TRUE)
      models[[i]] <- attr(rb, "model")
      rows[[i]]   <- rb |>
        rename(term = variable, std.error = stderr, statistic = t, p.value = p) |>
        mutate(model_name = labels[[i]])
    }
  }
  list(models = models, df = bind_rows(rows))
}

# Compute predicted differences between adopters and non-adopters at low,
# mean, and high environmental self-identity from the fitted interaction
# models. Low and high values are one standard deviation below and above the
# sample mean. Each row reports the HC3 standard error and p-value in kg CO2e
# or SEK per year.
compute_esi_marginal_effects <- function(models, person_data,
                                         value = c("co2e", "kr")) {
  value <- match.arg(value)
  m <- mean(person_data$esi, na.rm = TRUE)
  s <- sd(  person_data$esi, na.rm = TRUE)
  levels_tbl <- tibble(esi_level = c("low", "mean", "high"),
                       esi_value = c(m - s, m, m + s))
  types <- c("total", "direct", "indirect")
  rows <- list()
  for (i in seq_along(models)) {
    mod <- models[[i]]
    if (is.null(mod)) next
    lifestyle <- LIFESTYLES[ceiling(i / 3)]
    outcome   <- types[((i - 1) %% 3) + 1]
    ls_term <- paste0(lifestyle, "TRUE")
    ix_term <- paste0("esi:", lifestyle, "TRUE")
    b <- coef(mod)
    if (!(ls_term %in% names(b)) || !(ix_term %in% names(b))) next
    V        <- sandwich::vcovHC(mod, type = "HC3")
    df_resid <- mod$df.residual
    for (j in seq_len(nrow(levels_tbl))) {
      e    <- levels_tbl$esi_value[j]
      est  <- b[[ls_term]] + e * b[[ix_term]]
      varc <- V[ls_term, ls_term] + e^2 * V[ix_term, ix_term] +
              2 * e * V[ls_term, ix_term]
      se   <- sqrt(varc)
      tval <- est / se
      rows[[length(rows) + 1L]] <- tibble(
        model_name = names(models)[i],
        lifestyle  = lifestyle,
        outcome    = outcome,
        esi_level  = levels_tbl$esi_level[j],
        esi_value  = e,
        estimate   = est,
        se         = se,
        t          = tval,
        df         = df_resid,
        p          = 2 * pt(-abs(tval), df_resid),
        n          = stats::nobs(mod)
      )
    }
  }
  bind_rows(rows)
}

# Identify coefficient names for lifestyle indicators, environmental
# self-identity, and their interactions.
term_is_lifestyle <- function(x) grepl("TRUE$|^esi$|esi:", x)

# Fit interaction regressions across the specified lifestyles and outcome
# types, with optional observation weights. Pass a named list in `extra_cols`
# to attach columns with constant values to every returned row.
run_lifestyle_models <- function(data, ctrl_vars, weights = NULL,
                                 lifestyles = LIFESTYLES,
                                 outcomes   = c("total", "direct", "indirect"),
                                 extra_cols = NULL) {
  rows <- list()
  for (lf in lifestyles) {
    for (tp in outcomes) {
      dv <- if (tp == "total") "total" else paste0(tp, "_", lf)
      rb <- tryCatch(
        fit_robust(make_interaction_formula(dv, lf, ctrl_vars),
                   data, weights = weights, glance = TRUE),
        error = function(e) NULL
      )
      if (is.null(rb)) next
      rows[[length(rows) + 1L]] <- tibble(
        lifestyle = lf, outcome = dv, N = rb$model_n,
        variable = rb$variable, estimate = rb$estimate,
        stderr = rb$stderr, t = rb$t, p = rb$p
      )
    }
  }
  out <- bind_rows(rows)
  if (!is.null(extra_cols) && nrow(out) > 0)
    out <- bind_cols(as_tibble(extra_cols)[rep(1, nrow(out)), , drop = FALSE], out)
  out
}
