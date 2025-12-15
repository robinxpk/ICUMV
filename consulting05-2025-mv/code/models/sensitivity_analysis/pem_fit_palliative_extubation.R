# nohup R CMD BATCH ./consulting05-2025-mv/code/models/sensitivity_analysis/pem_fit_palliative_extubation.R &
# ID: 1278143
Sys.setenv(OMP_NUM_THREADS = "10", MKL_NUM_THREADS = "10")

# If linked to BLAS with threads:
library(RhpcBLASctl)
blas_set_num_threads(10)
omp_set_num_threads(10)
setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")
source("consulting05-2025-mv/code/load_data.R")

model_filename = "consulting05-2025-mv/code/models/dumps/model_mgcv_palliative_bias_2d.Rds"

# Create data without truncation of time spent in ICU
load_data(bias_correction_threshold = 2)

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long <- readRDS("consulting05-2025-mv/data/patient_long_pall_ex_2d.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )

patient_transitions = create_model_df(
    patient_long,
    rename_mapping = list(
        "study_id" = "id", 
        "state" = "from",
        "next_state" = "to"
    )
) 
ped <- create_ped_data(patient_transitions)

### fit model based on formula of model fitted on non-adjusted data
model = fit_mgcv(ped)


saveRDS(model, file = model_filename)