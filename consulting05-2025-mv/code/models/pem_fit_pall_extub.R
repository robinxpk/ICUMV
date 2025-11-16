# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_fit_pall_extub.R &
# ID: 1284081
setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")
source("consulting05-2025-mv/code/load_data.R")

model_baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
# model_mboost_filename = "consulting05-2025-mv/code/models/dumps/model_mboost.Rds"
model_new_filename = "consulting05-2025-mv/code/models/dumps/model_palliative_bias.Rds"

model_filename = model_mgcv_filename

# Create data without truncation of time spent in ICU
load_data(bias_correction_threshold = 1)
# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
# Overwrite patient and patient_long to be usual data for main model
load_data()

patient_transitions = create_model_df(
    patient_long,
        rename_mapping = list(
            "study_id" = "id", 
            "state" = "from",
            "next_state" = "to"
        )
    ) 
ped <- create_ped_data(patient_transitions) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )

model = readRDS(file = model_filename)

model <- mgcv::bam(
    formula = model$formula,
    discrete = TRUE,
    select = TRUE,
    family = binomial(),
    data = ped,
    method = "fREML"
)
saveRDS(model, file = model_new_filename)