# Build filtered study tables, scores for environmental self-identity,
# control variables, and lifestyle indicators for the selected participants.
# Shared functions in `01_utils.R` compute the scores, controls, and target
# table.
#
# Unit of observation:
#   - `selected_spending`, `selected_emissions`: participant x month x category
#   - `selected_survey`, `selected_users`, `esi`, `control_data`, `target_data`:
#     one row per analytical participant

suppressPackageStartupMessages(library(dplyr))
if (!requireNamespace("psych", quietly = TRUE))
  stop("Package 'psych' is required. Install it with install.packages('psych').")

selected_spending  <- monthly_spending  |> filter(aid %in% selected_aids) |>
  semi_join(selected_months, by = c("aid", "date"))
selected_emissions <- monthly_emissions |> filter(aid %in% selected_aids) |>
  semi_join(selected_months, by = c("aid", "date"))
selected_incomes   <- monthly_incomes   |> filter(aid %in% selected_aids)
selected_survey    <- filter(survey, aid %in% selected_aids)
selected_users     <- filter(users,  aid %in% selected_aids)

# Retain the full factor solution in `esi_main` so that other samples can be
# scored on this same scale without refitting.
esi_main  <- build_esi(selected_survey, selected_aids)
esi       <- esi_main$esi
env_fa    <- esi_main$fa
env_alpha <- esi_main$alpha

.alpha_quiet <- function(d) suppressWarnings(psych::alpha(d, warnings = FALSE))
env_alpha_no8  <- selected_survey |> select(array3_9,  array3_11) |> .alpha_quiet()
env_alpha_no9  <- selected_survey |> select(array3_8,  array3_11) |> .alpha_quiet()
env_alpha_no11 <- selected_survey |> select(array3_8,  array3_9)  |> .alpha_quiet()

control_data <- build_control_data(selected_users, selected_incomes,
                                   selected_months, selected_aids)
target_data  <- build_target_data(selected_users, selected_emissions,
                                  esi, control_data)
