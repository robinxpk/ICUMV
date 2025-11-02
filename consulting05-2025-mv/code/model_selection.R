# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")
baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
bestmodel_filename <- "consulting05-2025-mv/code/models/model_selection/bestmodel.Rds"

# Run model selection
# TODO: put factorization into load_data
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
patient_transitions <- create_model_df(patient_long)
ped <- create_ped_data(patient_transitions)
n_cores <- 20
baseline <- readRDS(file = baseline_filename)

cluster <- parallel::makeCluster(n_cores, outfile = "cluster.log")
doParallel::registerDoParallel(cluster)
on.exit(parallel::stopCluster(cluster))

numerical_variables <- c("completed_mv_duration", "apache_score", "age", "bmi")
categorical_variables <- c("n_days_oral_nutrition_d1_4", "n_days_low_protein_intake_d1_4", "n_days_low_calorie_intake_d1_4", "n_days_propofol_d1_4", "year", "primary_diagnosis", "admission_type", "sex")
addons <- c(
  #### For each numerical variable:
  # Every numerical variable already contained as: time-constant, linear, ph
  # TODO: Think of k, add gamma = 1.4
  # TODO: Think of what to remove when adding a new effect --> Always remove all terms containing variable name - inlcuding linear one - and have model fit new formula. NEVER Remove transition
  # Smooth main effect (time-constant, non-linear, ph)
  paste0("s(", numerical_variables, ', bs = "cr")'),
  # 's(completed_mv_duration, bs = "cr")',
  # Smooth main effect by transition (time-constant, non-linear, non-ph)
  paste0("s(", numerical_variables, ', by = transition, bs = "cr")'),
  # 's(completed_mv_duration, by = transition, bs = "cr")',
  # Time varying main effect (time-varying, linear (at t), ph)
  paste0("s(tend, by = ", numerical_variables, ', bs = "cr")'),
  # 's(tend, by=completed_mv_duration, bs="cr")',
  # Time varying, smooth effect (time-varying, non-linear (at t), ph)
  # "te(tend, completed_mv_duration)", # te: Includes smooth main effects and ti
  paste0("s(", numerical_variables, ', bs = "cr") + ti(', numerical_variables, ', tend, bs = "cr")'),
  # 's(completed_mv_duration, bs = "cr") + ti(completed_mv_duration, tend, bs = "cr")'
  # Time varying, smooth effect by transition (time-varying, non-linear, non-ph)
  paste0("s(", numerical_variables, ', bs = "cr", by = transition) + ti(', numerical_variables, ', tend, bs = "cr", by = transition)'),
  # 's(completed_mv_duration, bs = "cr", by = transition) + ti(completed_mv_duration, tend, bs = "cr", by = transition)'
  # "te(tend, completed_mv_duration, by=transition)",
  # RE:
  # From baseline model, we have a random intercept by ICU
  # Hierarchical RE by country and icu_id
  # 's(icu_id, by = country_id, bs = "re")', # Remove RE then

  # For categorical variables: Allow non-ph
  paste0(categorical_variables, ":transition + ", categorical_variables)
  # "n_days_oral_nutrition_d1_4:transition",
  # "n_days_low_protein_intake_d1_4:transition",
  # "n_days_low_calorie_intake_d1_4:transition",
  # "n_days_propofol_d1_4:transition",
  # "year:transition",
  # "primary_diagnosis:transition",
  # "admission_type:transition",
  # "sex:transition"
)
bestmodel <- run_parallel_model_selection(
  base_model = baseline,
  lower_model = baseline, # Do not allow a model that is less complex than the baseline model! We want all these confounders in our model
  data = ped,
  direction = "both",
  n_cores = n_cores,
  all_variables = c(numerical_variables, categorical_variables),
  addons = addons
)
saveRDS(bestmodel, bestmodel_filename)

bestmodel <- readRDS(bestmodel_filename)

history <- read.csv2("consulting05-2025-mv/code/models/model_selection/model_lookup_file.txt") |>
  dplyr::mutate(selection_criterion = as.numeric(selection_criterion))

history |>
  dplyr::mutate(log_selection_criterion = log(selection_criterion)) |>
  ggplot(aes(color = best, x = as.factor(step_no), y = selection_criterion)) +
  geom_boxplot() +
  facet_wrap(~ as.factor(step_no), scales = "free")

history |>
  dplyr::summarise(.by = c(step_no), best_no = sum(best), min(selection_criterion))

history |>
  dplyr::summarise(.by = c(step_no), best_no = sum(best), aic = min(selection_criterion)) |>
  ggplot(aes(x = step_no, y = aic)) +
  geom_line()

# What does Code do if two models have smallest AIC?
history |>
  dplyr::filter(best) |>
  # dplyr::summarise(.by = c(step_no, formula))
  dplyr::mutate(
    mdl_index = dplyr::row_number(),
    .by = step_no
  ) |>
  dplyr::filter(mdl_index > 1) |>
  dplyr::mutate(
    lag_formula = dplyr::lag(formula)
  )

# Can find at which step what
history |>
  dplyr::filter(best) |>
  dplyr::mutate(
    mdl_index = dplyr::row_number(), .by = step_no
  ) |>
  tidyr::separate_rows(
    formula,
    sep = "\\s*\\+\\s*"
  )

# Add country level?
