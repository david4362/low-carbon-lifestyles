# Generate synthetic study tables so that the analysis pipeline can be tested
# outside the TRE. Run `source("tools/generate_synthetic_data.R")` from the
# project root to write `default_filter.RData` with all required input tables.

library(dplyr)
library(tidyr)

# Set the sample size of the synthetic data, observation span in months, and
# random seed.
N_USERS <- 1500
N_MONTHS <- 42
SEED <- 42

# Generate three correlated survey items on a five-point scale for
# environmental self-identity.
generate_esi_items <- function(n, rho = 0.6) {
  latent <- rnorm(n)
  noise_sd <- sqrt(1 - rho^2)
  
  items <- cbind(
    latent + rnorm(n, sd = noise_sd),
    latent + rnorm(n, sd = noise_sd),
    latent + rnorm(n, sd = noise_sd)
  )
  
  apply(items, 2, function(x) {
    x_std <- (x - mean(x)) / sd(x)
    pmax(1, pmin(5, round(3 + x_std * 0.8)))
  })
}

# Return baseline weights for spending by broad and detailed category, modeled
# on expenditure shares of Swedish households.
get_category_params <- function() {
  list(
    Car_Public = list(
      fuel         = 0.050,
      car_maint    = 0.015,
      car_rent     = 0.008,
      vehicles     = 0.025,
      public_trans = 0.012,
      bus          = 0.003,
      taxi         = 0.005,
      transport_other = 0.004,
      escooter     = 0.003
    ),
    
    Aviation_LDT = list(
      aviation = 0.035
    ),
    
    Food = list(
      groceries   = 0.140,
      restaurant  = 0.055,
      alcohol     = 0.012,
      bar         = 0.008,
      snacks      = 0.010,
      tobacco     = 0.006,
      food_other  = 0.009
    ),
    
    Housing = list(
      rent               = 0.180,
      electricity        = 0.025,
      gas                = 0.005,
      district_heating  = 0.035,
      solid_fuels       = 0.002,
      liquid_fuels      = 0.003,
      repair_home       = 0.015,
      repair_build      = 0.008,
      housing_other     = 0.010,
      utilities_heating_other = 0.005
    ),
    
    Other_products = list(
      clothing       = 0.035,
      electronics   = 0.020,
      furniture     = 0.018,
      appliances    = 0.012,
      books         = 0.006,
      toys          = 0.005,
      sports        = 0.008,
      pets          = 0.007,
      agriculture   = 0.003,
      pharmacy      = 0.008,
      glasses_lenses = 0.004,
      jewelry       = 0.004,
      shopping_other = 0.010,
      home_garden_other = 0.006
    ),
    
    Other_services = list(
      beauty         = 0.010,
      culture        = 0.015,
      health         = 0.008,
      health_care    = 0.006,
      health_other   = 0.004,
      insurance      = 0.020,
      financial_service = 0.008,
      internet_tele  = 0.012,
      leisure_other  = 0.008,
      repair_rent    = 0.005,
      services       = 0.010,
      sports         = 0.007
    ),
    
    Vacation_LDT = list(
      ferry     = 0.004,
      train_bus = 0.008,
      travel    = 0.015
    ),
    
    Other_misc = list(
      uncategorized      = 0.050,
      transaction       = 0.030,
      cash              = 0.015,
      outlay            = 0.010,
      transfer_to_creditcard = 0.025
    )
  )
}

# Return approximate emission intensities in kg CO2e per SEK for each
# spending category.
get_emission_intensities <- function() {
  list(
    fuel         = 0.0029,
    car_maint    = 0.0015,
    car_rent     = 0.0020,
    vehicles     = 0.0015,
    public_trans = 0.0004,
    bus          = 0.0005,
    taxi         = 0.0020,
    transport_other = 0.0015,
    escooter     = 0.0008,
    aviation     = 0.0014,
    ferry        = 0.0008,
    train_bus    = 0.0003,
    travel       = 0.0010,
    
    groceries   = 0.0012,
    restaurant   = 0.0010,
    alcohol      = 0.0008,
    bar          = 0.0008,
    snacks       = 0.0008,
    tobacco      = 0.0020,
    food_other   = 0.0008,
    
    rent         = 0.0002,
    electricity  = 0.0003,
    gas          = 0.0020,
    district_heating = 0.0004,
    solid_fuels  = 0.0010,
    liquid_fuels = 0.0025,
    repair_home  = 0.0010,
    repair_build = 0.0010,
    housing_other = 0.0008,
    utilities_heating_other = 0.0005,
    
    clothing     = 0.0018,
    electronics  = 0.0008,
    furniture    = 0.0010,
    appliances   = 0.0012,
    books        = 0.0005,
    toys         = 0.0010,
    sports       = 0.0010,
    pets         = 0.0010,
    agriculture  = 0.0015,
    pharmacy     = 0.0005,
    glasses_lenses = 0.0005,
    jewelry      = 0.0010,
    shopping_other = 0.0010,
    home_garden_other = 0.0010,
    
    beauty       = 0.0006,
    culture      = 0.0005,
    health       = 0.0005,
    health_care  = 0.0005,
    health_other = 0.0005,
    insurance    = 0.0003,
    financial_service = 0.0002,
    internet_tele = 0.0004,
    leisure_other = 0.0005,
    repair_rent  = 0.0010,
    services     = 0.0005,
    sports       = 0.0005,
    
    uncategorized = 0.0003,
    transaction  = 0.0,
    cash         = 0.0,
    outlay       = 0.0,
    transfer_to_creditcard = 0.0,
    
    savings      = 0.0,
    exclude      = 0.0
  )
}

set.seed(SEED)
cat("Generating synthetic data for Konsumtionskollen pipeline...\n\n")

cat("  Creating users (N =", N_USERS, ")...\n")

aids <- sprintf("user_%06d", seq_len(N_USERS))
ages <- sample(18:80, N_USERS, replace = TRUE)
sexes <- sample(c("male", "female"), N_USERS, replace = TRUE)
randomsample <- rbinom(N_USERS, 1, 0.8)

edu_codes <- sample(c(100, 200, 300, 400, 500, 600, 999), N_USERS, 
                    replace = TRUE, prob = c(0.1, 0.2, 0.15, 0.1, 0.3, 0.1, 0.05))

n_adults <- sample(1:2, N_USERS, replace = TRUE, prob = c(0.4, 0.6))
hometypes <- sample(c("Lägenhet", "Villa/Radhus"), N_USERS, replace = TRUE)
municipalities <- sample(c("Stockholm", "Göteborg", "Malmö", "Uppsala", "Other"), 
                         N_USERS, replace = TRUE, prob = c(0.15, 0.08, 0.05, 0.04, 0.68))
pop_density <- exp(rnorm(N_USERS, log(500), 1.5))
# Leave every 50th synthetic participant without a DeSO density (to exercise
# the missing-density exclusion filter). Fixed positions keep the random-number
# sequence of every later draw unchanged.
pop_density[seq(10, N_USERS, by = 50)] <- NA_real_
n_cars <- rbinom(N_USERS, 3, 0.3)
diets <- sample(c("mixed", "vegetarian", "vegfish", "vegan"), N_USERS, 
                replace = TRUE, prob = c(0.75, 0.10, 0.10, 0.05))

user_created <- sample(seq(as.Date("2019-01-01"), as.Date("2022-01-01"), by = "day"),
                       N_USERS, replace = TRUE)

users <- tibble(
  aid = aids,
  date = as.Date(Sys.time()),
  `historic-rank-value` = NA_real_,
  `bank-updated-in-period` = NA_real_,
  `first-bank-access` = user_created - sample(30:180, N_USERS, replace = TRUE),
  bank1 = "bank_a",
  bank2 = NA_character_,
  bank3 = NA_character_,
  `nr-of-bank-accounts` = 1,
  `bank-accounts-not-shared` = 0,
  `bank-accounts-shared-2` = 0,
  `bank-accounts-shared-3` = 0,
  `bank-accounts-shared-gt-3` = 0,
  `has-excluded-account` = 0,
  `user-created` = user_created,
  `last-bank-date` = user_created + sample(365:730, N_USERS, replace = TRUE),
  `last-access` = as.Date(Sys.time()),
  `income-level` = sample(1:5, N_USERS, replace = TRUE),
  `nr-of-saved-actions` = sample(0:50, N_USERS, replace = TRUE),
  `study-group` = "control",
  `absolute-impact-guess` = NA_real_,
  `relative-impact-guess` = NA_character_,
  `rank-stat-for-impact-guess` = NA_real_,
  `activity-total-engagements` = sample(0:100, N_USERS, replace = TRUE),
  `activity-total-seconds` = sample(0:10000, N_USERS, replace = TRUE),
  `activity-groups-engagements` = NA,
  `activity-groups-seconds` = NA,
  `activity-target-engagements` = sample(0:50, N_USERS, replace = TRUE),
  `activity-target-seconds` = sample(0:5000, N_USERS, replace = TRUE),
  `activity-overview-engagements` = sample(0:30, N_USERS, replace = TRUE),
  `activity-overview-seconds` = sample(0:3000, N_USERS, replace = TRUE),
  `profile:date` = as.Date(Sys.time()),
  `profile:has-adress` = 1,
  `profile:kommun` = municipalities,
  `profile:kommungrupp` = "Sweden",
  `profile:hometype` = hometypes,
  `profile:home-heating` = "district_heating",
  `profile:home-heating-efficiency` = NA_real_,
  `profile:home-heating-efficiency-part-electric` = NA_real_,
  `profile:ncars` = n_cars,
  `profile:car1:fuel_term` = ifelse(n_cars >= 1, "petrol", NA_character_),
  `profile:car1:fuel_consumption` = ifelse(n_cars >= 1, runif(sum(n_cars >= 1), 6, 12), NA_real_),
  `profile:car1:distance` = ifelse(n_cars >= 1, runif(sum(n_cars >= 1), 5000, 20000), NA_real_),
  `profile:car2:fuel_term` = ifelse(n_cars >= 2, "petrol", NA_character_),
  `profile:car2:fuel_consumption` = NA_real_,
  `profile:car2:distance` = NA_real_,
  `profile:car3:fuel_term` = NA_character_,
  `profile:car3:fuel_consumption` = NA_real_,
  `profile:car3:distance` = NA_real_,
  `profile.field_profile_household_adults` = n_adults,
  `profile.field_profile_household_children` = rbinom(N_USERS, 3, 0.3),
  `profile.field_profile_home_size` = sample(30:200, N_USERS, replace = TRUE),
  `profile.field_profile_home_kwh` = NA_real_,
  `profile.field_profile_home_m3` = NA_real_,
  `profile.field_profile_home_year` = sample(1950:2020, N_USERS, replace = TRUE),
  `profile.field_profile_home_kg` = NA_real_,
  `profile.field_profile_home_el_know` = NA_character_,
  `profile.field_profile_commute_distance` = sample(1:50, N_USERS, replace = TRUE),
  `profile.field_profile_commute_public` = runif(N_USERS),
  `profile.field_profile_commute_bike` = runif(N_USERS),
  `profile.field_profile_commute_car` = runif(N_USERS),
  `profile.field_profile_target_level` = sample(1:5, N_USERS, replace = TRUE),
  `profile.field_food_diet` = diets,
  `profile.field_food_physical_activity` = sample(1:5, N_USERS, replace = TRUE),
  `profile.field_food_waste` = sample(1:5, N_USERS, replace = TRUE),
  `profile.field_food_price_class` = sample(1:5, N_USERS, replace = TRUE),
  `profile.field_food_cheese` = sample(1:5, N_USERS, replace = TRUE),
  `profile.field_food_milk` = sample(1:5, N_USERS, replace = TRUE),
  `profile.field_food_creame` = sample(1:5, N_USERS, replace = TRUE),
  `profile.field_food_fish` = sample(1:5, N_USERS, replace = TRUE),
  `profile.field_food_beef` = sample(1:5, N_USERS, replace = TRUE),
  `profile.field_food_pork` = sample(1:5, N_USERS, replace = TRUE),
  `profile.field_food_game` = sample(1:5, N_USERS, replace = TRUE)
)

users$age <- ages
users$sex <- sexes
users$Sun2020Niva <- edu_codes
users$randomsample <- randomsample
users$pop_density <- pop_density

# Replace colons with dots in column names in `users` to match the naming
# convention that the pipeline requires.
names(users) <- gsub(":", ".", names(users))

cat("  Creating survey...\n")

esi_items <- generate_esi_items(N_USERS, rho = 0.65)

survey <- tibble(
  aid = aids,
  array3_8 = esi_items[, 1],
  array3_9 = esi_items[, 2],
  array3_11 = esi_items[, 3]
)

cat("  Creating monthly incomes...\n")

base_income <- 25000 + edu_codes * 50 + (ages - 30) * 200
base_income <- pmax(15000, pmin(80000, base_income + rnorm(N_USERS, 0, 10000)))

monthly_incomes <- tibble(
  aid = rep(aids, each = N_MONTHS),
  date = rep(seq(as.Date("2018-01-01"), by = "month", length.out = N_MONTHS), N_USERS),
  category = "salary",
  income = rep(base_income, each = N_MONTHS) * runif(N_USERS * N_MONTHS, 0.9, 1.1)
)

# Generate monthly transactions in wide format with one row for each
# participant and month.
cat("  Creating transactions (with all categories)...\n")

no_car <- n_cars == 0
no_flying <- runif(N_USERS) < 0.15
# Ensure that at least one synthetic participant flies so that aviation
# spending is present.
if (all(no_flying)) no_flying[1] <- FALSE
no_meat <- diets != "mixed"

cat_params <- get_category_params()
emission_intensities <- get_emission_intensities()

# Flatten the nested weights for spending and strip the broad-category
# prefixes. Drop the duplicate `sports` entry so that every category name
# stays unique.
base_weights_vec <- unlist(cat_params, recursive = TRUE)
names(base_weights_vec) <- sub(".*\\.", "", names(base_weights_vec))
base_weights_vec <- base_weights_vec[!duplicated(names(base_weights_vec))]
all_cats <- names(base_weights_vec)

# Build a matrix of spending weights by category for each participant and
# adjust the weights by lifestyle and housing type.
user_weights <- matrix(rep(base_weights_vec, each = N_USERS),
                       nrow = N_USERS, dimnames = list(NULL, all_cats))

user_weights[, "fuel"] <- ifelse(no_car, 0.002, user_weights[, "fuel"])
user_weights[, "car_maint"] <- ifelse(no_car, 0.003, user_weights[, "car_maint"])
user_weights[, "car_rent"] <- ifelse(no_car, 0.001, user_weights[, "car_rent"])
user_weights[, "vehicles"] <- ifelse(no_car, 0.002, user_weights[, "vehicles"])
user_weights[, "public_trans"] <- ifelse(no_car, 0.020, user_weights[, "public_trans"])
user_weights[, "taxi"] <- ifelse(no_car, 0.008, user_weights[, "taxi"])

user_weights[, "aviation"] <- ifelse(no_flying, 0, user_weights[, "aviation"])
user_weights[, "ferry"] <- ifelse(no_flying, 0.006, user_weights[, "ferry"])
user_weights[, "travel"] <- ifelse(no_flying, 0.010, user_weights[, "travel"])

user_weights[, "groceries"] <- ifelse(no_meat, 0.120, user_weights[, "groceries"])
user_weights[, "restaurant"] <- ifelse(no_meat, 0.045, user_weights[, "restaurant"])
user_weights[, "alcohol"] <- ifelse(no_meat, 0.008, user_weights[, "alcohol"])

is_renter <- hometypes == "Lägenhet"
user_weights[, "rent"] <- ifelse(is_renter, 0.220, 0.120)
user_weights[, "repair_home"] <- ifelse(is_renter, 0.005, 0.025)
user_weights[, "repair_build"] <- ifelse(is_renter, 0.003, 0.015)

row_sums <- rowSums(user_weights)
user_weights <- user_weights / row_sums

n_rows <- N_USERS * N_MONTHS

transactions <- tibble(
  aid = rep(aids, each = N_MONTHS),
  date = rep(seq(as.Date("2018-01-01"), by = "month", length.out = N_MONTHS), N_USERS)
)

spend_ratio <- runif(N_USERS, 0.55, 0.80)
monthly_total <- rep(base_income * spend_ratio, each = N_MONTHS) * runif(n_rows, 0.85, 1.15)

for (cat_name in all_cats) {
  user_wts <- rep(user_weights[, cat_name], each = N_MONTHS)
  kr_vals <- monthly_total * user_wts * runif(n_rows, 0.7, 1.3)
  
  # Set aviation spending to zero for non-flyers and to a positive minimum for
  # flyers because the pipeline defines `no_flying` as zero aviation emissions.
  if (cat_name == "aviation") {
    flyer <- rep(!no_flying, each = N_MONTHS)
    kr_vals[!flyer] <- 0
    kr_vals[flyer]  <- pmax(kr_vals[flyer], monthly_total[flyer] * 0.005)
  }
  
  if (cat_name %in% c("fuel", "car_maint", "car_rent", "vehicles")) {
    no_car_expanded <- rep(no_car, each = N_MONTHS)
    kr_vals[no_car_expanded] <- kr_vals[no_car_expanded] * 0.15
  }
  
  transactions[[paste0(cat_name, ".kr")]] <- kr_vals
  
  intensity <- emission_intensities[[cat_name]]
  if (is.null(intensity)) intensity <- 0.0005
  
  transactions[[paste0(cat_name, ".co2e")]] <- kr_vals * intensity * runif(n_rows, 0.8, 1.2)
}

# Add transfer, charity, and income columns that the pipeline requires in
# transaction tables.
transactions$savings.kr <- monthly_total * runif(n_rows, 0.02, 0.08)
transactions$savings.co2e <- 0
transactions$exclude.kr <- 0
transactions$exclude.co2e <- 0

transactions$charity.kr <- monthly_total * runif(n_rows, 0.005, 0.02)
transactions$charity.co2e <- transactions$charity.kr * 0.0003

transactions$income_salary.kr <- 0
transactions$income_salary.co2e <- 0
transactions$income_financial.kr <- 0
transactions$income_financial.co2e <- 0
transactions$income_benefits.kr <- 0
transactions$income_benefits.co2e <- 0
transactions$income_pensions.kr <- 0
transactions$income_pensions.co2e <- 0
transactions$income_refund.kr <- 0
transactions$income_refund.co2e <- 0
transactions$income_other.kr <- 0
transactions$income_other.co2e <- 0

cat("  Creating sampling frame...\n")

frame_n <- N_USERS * 8

sampling_frame <- tibble(
  aid = c(aids, sprintf("frame_%06d", seq_len(frame_n - N_USERS))),
  postort = sample(c("Stockholm", "GÖTEBORG", "MALMÖ", "Uppsala", "Other"),
                   frame_n, replace = TRUE, prob = c(0.15, 0.08, 0.05, 0.04, 0.68)),
  age = sample(18:80, frame_n, replace = TRUE),
  gender = sample(c("Man", "Kvinna"), frame_n, replace = TRUE),
  randomsample = c(rep(1, N_USERS), rep(0, frame_n - N_USERS)),
  efid = c(aids, sprintf("frame_%06d", seq_len(frame_n - N_USERS)))
)

cat("  Creating annual SCB LISA incomes...\n")

scb_years <- 2018:2023
# Reserve a small set of synthetic participants without SCB income (to exercise
# the bank-income fallback) and a tiny set without either income source (to
# exercise the missing-income exclusion filter).
no_both_aids <- tail(aids, 8)
kk_only_aids <- aids[(N_USERS - 37):(N_USERS - 8)]
scb_aids <- setdiff(aids, c(no_both_aids, kk_only_aids))
scb_base <- setNames(base_income, aids)[scb_aids]

scb_incomes <- tibble(
  aid = rep(scb_aids, each = length(scb_years)),
  year = rep(as.integer(scb_years), length(scb_aids)),
  annual_income = rep(unname(scb_base) * 12, each = length(scb_years)) *
    runif(length(scb_aids) * length(scb_years), 0.95, 1.05)
)
monthly_incomes <- monthly_incomes |> filter(!(aid %in% no_both_aids))

OUTPUT_FILE <- if (exists("OUTPUT_FILE")) OUTPUT_FILE else "default_filter.RData"
cat(sprintf("\nSaving to %s...\n", OUTPUT_FILE))

save(transactions, survey, users, monthly_incomes, scb_incomes, sampling_frame,
     file = OUTPUT_FILE)

cat(sprintf("Done! File size: %.1f MB\n", file.info(OUTPUT_FILE)$size / 1024^2))
cat("\nObjects created:\n")
cat(sprintf("  transactions: %d x %d\n", nrow(transactions), ncol(transactions)))
cat(sprintf("  users: %d x %d\n", nrow(users), ncol(users)))
cat(sprintf("  survey: %d x %d\n", nrow(survey), ncol(survey)))
cat(sprintf("  monthly_incomes: %d x %d\n", nrow(monthly_incomes), ncol(monthly_incomes)))
cat(sprintf("  scb_incomes: %d x %d\n", nrow(scb_incomes), ncol(scb_incomes)))
cat(sprintf("  sampling_frame: %d x %d\n", nrow(sampling_frame), ncol(sampling_frame)))
cat("\nTo run the pipeline:\n")
cat('  source("R/master_analysis.R")\n')
