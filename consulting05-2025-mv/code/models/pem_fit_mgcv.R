# This script fits the model. 
# Use the following to let it run in the background:
#   nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_fit_mgcv.R &
# Current PID: 

# Track start time and ensure correct working directory
lubridate::now()

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"

# Prepare data
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") 
patient_transitions <- create_model_df(patient_long)
ped <- create_ped_data(patient_transitions) 

# Fit model and write summary into output file if run in background
model_mgcv = fit_mgcv(ped = ped)

saveRDS(model_mgcv, file = model_mgcv_filename)
summary(model_mgcv)