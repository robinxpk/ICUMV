# nohup R CMD BATCH ./consulting05-2025-mv/code/model_selection.R &
# Current: 1958237
# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")
baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
bestmodel_filename <- "consulting05-2025-mv/code/models/model_selection/bestmodel.Rds"

### Preprare data for model selection
## Read data
patient = readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
patient_transitions <- create_model_df(patient_long)
ped <- create_ped_data(patient_transitions)


baseline <- mgcv::bam(
  formula = ped_status ~ transition +
    s(tend, by = transition, bs = "cr") +
    # Time varying variables
    completed_mv_duration +
    # Time constant variables
    ## -- Summary of first 4 days info (all numerical - discrete)
    n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 +
    ## -- Variables at admission
    apache_score + age + bmi + # Numerical
    year + primary_diagnosis + admission_type + sex + # Factor / Categorical
    # Random ICU Effect (frailty)
    s(country_id, bs = "re"),
  discrete = TRUE,
  select = TRUE,
  gamma = log(nrow(ped)) / 2, 
  family = binomial(),
  data = ped,
  method = "fREML"
)


# Run model selection
n_cores <- 20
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

  # --------------
  paste0("s(", numerical_variables, ', bs = "cr")'),
  paste0("s(", numerical_variables, ', by = transition, bs = "cr")'),
  # paste0("s(", numerical_variables, ', by = from_mvno, bs = "cr")'),
  # paste0("s(", numerical_variables, ', by = has_completed_mv, bs = "cr")'),
  paste0("s(tend, by = ", numerical_variables, ', bs = "cr")'),
  paste0("s(", numerical_variables, ', bs = "cr") + ti(', numerical_variables, ', tend, bs = "cr")'),
  paste0("s(", numerical_variables, ', bs = "cr", by = transition) + ti(', numerical_variables, ', tend, bs = "cr", by = transition)'),
  # paste0("s(", numerical_variables, ', bs = "cr", by = from_mvno) + ti(', numerical_variables, ', tend, bs = "cr", by = from_mvno)'),
  # paste0("s(", numerical_variables, ', bs = "cr", by = has_completed_mv) + ti(', numerical_variables, ', tend, bs = "cr", by = has_completed_mv)'),

  # RE:
  # From baseline model, we have a random intercept by ICU
  # Hierarchical RE by country and icu_id
  # 's(icu_id, by = country_id, bs = "re")', # Remove RE then
  # For categorical variables: Allow non-ph
  paste0(categorical_variables, ":transition + ", categorical_variables),
  # paste0(categorical_variables, ":from_mvno + ", categorical_variables),
  # paste0(categorical_variables, ":has_completed_mv + ", categorical_variables)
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

# Output is written into .Rout file:
mgcv::concurvity(bestmodel, full = TRUE)

# # Viz
# baseline_df <- data.frame(
#   formula = as.character(formula(baseline)),
#   error = "none",
#   selection_criterion = AIC(baseline),
#   step_no = 0,
#   addon = "baseline",
#   reduced = "none",
#   best = TRUE
# )

# history <- read.csv2("consulting05-2025-mv/code/models/model_selection/model_lookup_file.txt") |>
#   dplyr::mutate(selection_criterion = as.numeric(selection_criterion))

# history <- rbind(baseline_df, history)


# # Not sure why last point does not show? Maybe related to next point..
# ggplot(history |> dplyr::filter(best), mapping = aes(x = step_no, y = selection_criterion)) +
#   geom_boxplot(data = history, mapping = aes(group = step_no, y = selection_criterion)) +
#   geom_line(linetype = 2) +
#   geom_point(size = 2, color = "red") +
#   geom_text(mapping = aes(label = gsub("\\+", "\\+\n", addon)), check_overlap = TRUE, hjust = 1, vjust = 1) +
#   labs(x = "Iteration Index", y = "Criterion")

# # The run may yield two models with smallest criterion. I am curious if these only happend during last step:
# history |>
#   dplyr::mutate(.by = step_no, smallest_criterion = selection_criterion == min(selection_criterion)) |>
#   dplyr::summarise(.by = c(step_no, smallest_criterion), n = dplyr::n()) |>
#   dplyr::arrange(step_no)

# history |>
#   dplyr::summarise(.by = c(step_no), best_no = sum(best), min(selection_criterion))

# history |>
#   dplyr::summarise(.by = c(step_no), best_no = sum(best), aic = min(selection_criterion)) |>
#   ggplot(aes(x = step_no, y = aic)) +
#   geom_line()

# # What does Code do if two models have smallest AIC?
# history |>
#   dplyr::filter(best) |>
#   # dplyr::summarise(.by = c(step_no, formula))
#   dplyr::mutate(
#     mdl_index = dplyr::row_number(),
#     .by = step_no
#   ) |>
#   dplyr::filter(mdl_index > 1) |>
#   dplyr::mutate(
#     lag_formula = dplyr::lag(formula)
#   )

# # Can find at which step what
# history |>
#   dplyr::filter(best) |>
#   dplyr::mutate(
#     mdl_index = dplyr::row_number(), .by = step_no
#   ) |>
#   tidyr::separate_rows(
#     formula,
#     sep = "\\s*\\+\\s*"
#   )

# # Add country level?
