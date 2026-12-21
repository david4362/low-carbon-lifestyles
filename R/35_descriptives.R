# Compute descriptive tables, income-source audit counts, reliability
# diagnostics for environmental self-identity, and Kolmogorov-Smirnov tests on
# indirect-emission residuals. Writes `table1_continuous.csv`,
# `table1_categorical.csv`, `table4_controls_descriptives.csv`,
# `income_source_audit.csv`, `esi_distribution.png`, and
# `distributional_ks_tests.csv` to `output`.
#
# Unit of observation:
#   - `desc_data`, `person_indirect`: one row per analytical participant

income_monthly_selected = compute_window_income(
  scb_incomes, monthly_incomes, selected_months, selected_aids
) |>
  transmute(
    aid,
    monthly_income_selected_months = monthly_income,
    income_source
  )

person_emissions <- aggregate_person_co2e(selected_emissions) |>
  transmute(aid, total_co2e = total)
person_spending  <- aggregate_person_kr(selected_spending, drop_non_cost = TRUE) |>
  transmute(aid, total_kr = total)
person_months    <- selected_months |>
  group_by(aid) |>
  summarise(n_months = n(), .groups = "drop")

desc_data <- target_data |>
  left_join(person_emissions, by = "aid") |>
  left_join(person_spending,  by = "aid") |>
  left_join(person_months,    by = "aid") |>
  left_join(income_monthly_selected, by = "aid") |>
  mutate(monthly_income = monthly_income_selected_months,
         monthly_co2e   = total_co2e / n_months,
         monthly_kr     = total_kr   / n_months)

cat("  N =", nrow(desc_data),
    "| Months/person:", round(mean(desc_data$n_months), 1),
    "+/-", round(sd(desc_data$n_months), 1), "\n")
for (lf in LIFESTYLES) {
  cat(sprintf("  %s: %d (%.1f%%)\n", lf,
              sum(desc_data[[lf]]), 100 * mean(desc_data[[lf]])))
}

table1_continuous <- data.frame(
  Variable = c("Monthly CO2e (kg)", "Monthly spending (SEK)",
               "Monthly income (SEK, SCB selected months)", "ESI score", "N months"),
  Mean   = c(mean(desc_data$monthly_co2e), mean(desc_data$monthly_kr),
             mean(desc_data$monthly_income_selected_months, na.rm = TRUE),
             mean(desc_data$esi, na.rm = TRUE), mean(desc_data$n_months)),
  SD     = c(sd(desc_data$monthly_co2e), sd(desc_data$monthly_kr),
             sd(desc_data$monthly_income_selected_months, na.rm = TRUE),
             sd(desc_data$esi, na.rm = TRUE), sd(desc_data$n_months)),
  Median = c(median(desc_data$monthly_co2e), median(desc_data$monthly_kr),
             median(desc_data$monthly_income_selected_months, na.rm = TRUE),
             median(desc_data$esi, na.rm = TRUE), median(desc_data$n_months))
)
table1_categorical <- data.frame(
  Variable = c(paste0("Sex: ",  names(table(desc_data$sex))),
               paste0("Age: ",  names(table(desc_data$age_group))),
               paste0("Edu: ",  names(table(desc_data$education))),
               "Car-free", "Flight-free", "Meat-free"),
  N = c(as.numeric(table(desc_data$sex)),
        as.numeric(table(desc_data$age_group)),
        as.numeric(table(desc_data$education)),
        sum(desc_data$no_car), sum(desc_data$no_flying), sum(desc_data$no_meat)),
  Percent = round(c(
    as.numeric(prop.table(table(desc_data$sex))) * 100,
    as.numeric(prop.table(table(desc_data$age_group))) * 100,
    as.numeric(prop.table(table(desc_data$education))) * 100,
    mean(desc_data$no_car) * 100, mean(desc_data$no_flying) * 100,
    mean(desc_data$no_meat) * 100), 1)
)
write.csv(table1_continuous,  file.path(output, "table1_continuous.csv"),  row.names = FALSE)
write.csv(table1_categorical, file.path(output, "table1_categorical.csv"), row.names = FALSE)

control_descriptives <- desc_data |> summarise(
  N = n(),
  female_share                  = mean(sex == "female", na.rm = TRUE),
  age_18_29                     = mean(age_group == "18-29", na.rm = TRUE),
  age_30_44                     = mean(age_group == "30-44", na.rm = TRUE),
  age_45_65                     = mean(age_group == "45-65", na.rm = TRUE),
  age_65_plus                   = mean(age_group == "65+",   na.rm = TRUE),
  edu_grundskola                = mean(education == "Grundskola", na.rm = TRUE),
  edu_gymnasium                 = mean(education == "Gymnasium",  na.rm = TRUE),
  edu_postsec_lt2               = mean(education == "Eftergymnasial <2 år",  na.rm = TRUE),
  edu_postsec_ge2               = mean(education == "Eftergymnasial >=2 år", na.rm = TRUE),
  edu_forskare                  = mean(education == "Forskare",   na.rm = TRUE),
  no_children_share             = mean(no_children, na.rm = TRUE),
  separate_house_share          = mean(separate_house, na.rm = TRUE),
  major_city_share              = mean(major_city, na.rm = TRUE),
  pop_density_log_centered_mean = mean(pop_density_log_centered, na.rm = TRUE),
  pop_density_log_centered_sd   = sd(pop_density_log_centered, na.rm = TRUE),
  income_selected_mean          = mean(monthly_income_selected_months, na.rm = TRUE),
  income_selected_sd            = sd(monthly_income_selected_months, na.rm = TRUE)
)
write.csv(
  control_descriptives |> pivot_longer(everything(), names_to = "measure", values_to = "value"),
  file.path(output, "table4_controls_descriptives.csv"), row.names = FALSE
)

income_source_audit = desc_data |>
  count(income_source, name = "participants") |>
  mutate(share = participants / sum(participants))
write.csv(income_source_audit, file.path(output, "income_source_audit.csv"), row.names = FALSE)
cat("  Income source breakdown:\n")
for (i in seq_len(nrow(income_source_audit))) {
  cat(sprintf("    %-26s %d (%.1f%%)\n",
              income_source_audit$income_source[i],
              income_source_audit$participants[i],
              100 * income_source_audit$share[i]))
}
cat("  Saved: table1_continuous.csv, table1_categorical.csv, table4_controls_descriptives.csv, income_source_audit.csv\n")

# Print reliability diagnostics for environmental self-identity and plot its
# standardized distribution.
cat(sprintf("  Cronbach's alpha (3 items): %.3f\n", env_alpha$total$raw_alpha))
cat(sprintf("    Drop array3_8:  %.3f\n", env_alpha_no8$total$raw_alpha))
cat(sprintf("    Drop array3_9:  %.3f\n", env_alpha_no9$total$raw_alpha))
cat(sprintf("    Drop array3_11: %.3f\n", env_alpha_no11$total$raw_alpha))
print(env_fa$loadings)
cat(sprintf("  Variance explained: %.1f%%\n\n  ESI by lifestyle:\n",
            env_fa$Vaccounted[2, 1] * 100))
for (lf in LIFESTYLES) {
  ad = desc_data[desc_data[[lf]] == TRUE,  "esi", drop = TRUE]
  na = desc_data[desc_data[[lf]] == FALSE, "esi", drop = TRUE]
  ad = ad[is.finite(ad)]
  na = na[is.finite(na)]
  pv = t.test(ad, na)$p.value
  cat(sprintf("    %s: adopters %.2f (n=%d), non-adopters %.2f (n=%d), p=%.4f\n",
              lf, mean(ad), length(ad), mean(na), length(na), pv))
}
ggsave(file.path(output, "esi_distribution.png"),
       ggplot(desc_data |> filter(is.finite(esi)), aes(x = esi)) +
         geom_histogram(bins = 30, fill = "steelblue", color = "white", alpha = 0.8) +
         theme_minimal() + labs(x = "ESI score (standardised)", y = "Count"),
       width = 16, height = 10, units = "cm")
cat("  Saved: esi_distribution.png\n")

# Compare distributions of covariate-adjusted indirect residuals between
# adopters and non-adopters with Kolmogorov-Smirnov tests.
ctrl_vars <- ctrl_var_names(control_data)
person_indirect <- aggregate_person_co2e(selected_emissions) |>
  transmute(aid,
            indirect_car    = indirect_no_car,
            indirect_flying = indirect_no_flying,
            indirect_meat   = indirect_no_meat) |>
  left_join(target_data, by = "aid")

ks_results <- tibble()
for (lf in LIFESTYLES) {
  iv <- paste0("indirect_", sub("no_", "", lf))
  m  <- lm(as.formula(paste(iv, "~", paste(ctrl_vars, collapse = "+"))),
           data = person_indirect, na.action = na.exclude)
  person_indirect$resid_indirect <- residuals(m)
  ad <- person_indirect$resid_indirect[person_indirect[[lf]] %in% TRUE &
                                       is.finite(person_indirect$resid_indirect)]
  na <- person_indirect$resid_indirect[person_indirect[[lf]] %in% FALSE &
                                       is.finite(person_indirect$resid_indirect)]
  k  = ks.test(ad, na)
  sa = round(100 * mean(ad > 0), 1)
  sn = round(100 * mean(na > 0), 1)
  ks_results = bind_rows(ks_results, tibble(
    Lifestyle = lf, KS_D = round(k$statistic, 4),
    KS_p = format.pval(k$p.value, digits = 4),
    Mean_adopters = round(mean(ad), 1), Mean_nonadopters = round(mean(na), 1),
    Median_adopters = round(median(ad), 1), Median_nonadopters = round(median(na), 1),
    Share_positive_adopters = sa, Share_positive_nonadopters = sn))
  cat(sprintf("  %s: KS D = %.4f, p = %s | %%positive: adopters=%.1f%%, non-adopters=%.1f%%\n",
              lf, k$statistic, format.pval(k$p.value), sa, sn))
}
write.csv(ks_results, file.path(output, "distributional_ks_tests.csv"), row.names = FALSE)
cat("  Saved: distributional_ks_tests.csv\n\n")
