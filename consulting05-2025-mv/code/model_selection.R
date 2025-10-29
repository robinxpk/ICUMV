# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")
baseline_filename = "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
bestmodel_filename = "consulting05-2025-mv/code/models/model_selection/bestmodel.Rds"

# Run model selection
# TODO: put factorization into load_data
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds") |> 
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4), 
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
patient_transitions = create_model_df(patient_long) 
ped = create_ped_data(patient_transitions)
n_cores = 20
baseline = readRDS(file = baseline_filename)

cluster = parallel::makeCluster(n_cores, outfile = "cluster.log")
doParallel::registerDoParallel(cluster)
on.exit(parallel::stopCluster(cluster))

bestmodel = run_parallel_model_selection(
  base_model = baseline, 
  lower_model = baseline, # Do not allow a model that is less complex than the baseline model! We want all these confounders in our model
  data = ped,
  direction = "both",
  n_cores = n_cores, 
  addons = c(
    # # Reduced from what Simon and I implemented. 
    # Reason: #Permutations goes brr (i.e. reduce computational burdon by reducing number of possible model additions)
    's(completed_mv_duration, bs = "cr")',
    's(completed_mv_duration, by = transition, bs = "cr")',
    's(tend, by=completed_mv_duration, bs="cr")', 
    'te(tend, completed_mv_duration, by=transition)',  

    's(apache_score, bs="cr")',
    's(apache_score, by=transition, bs="cr")',
    's(tend, by=apache_score, bs="cr")',  
    'te(tend, apache_score, by=transition)',  

    's(age, bs="cr")',
    's(age, by=transition, bs="cr")',
    's(tend, by=age, bs="cr")',  
    'te(tend, age, by=transition)',  

    's(bmi, bs="cr")',
    's(bmi, by=transition, bs="cr")',
    's(tend, by=bmi, bs="cr")',  
    'te(tend, bmi, by=transition)',  

    # For categorical variables: Allow non-ph
    'n_days_oral_nutrition_d1_4:transition',
    'n_days_low_protein_intake_d1_4:transition',
    'n_days_low_calorie_intake_d1_4:transition',
    'n_days_propofol_d1_4:transition',
    'year:transition',
    'primary_diagnosis:transition',
    'admission_type:transition',
    'sex:transition'
    )
)
saveRDS(bestmodel, bestmodel_filename)

history = read.csv2("consulting05-2025-mv/code/models/model_selection/model_lookup_file.txt") |> 
  dplyr::mutate(selection_criterion = as.numeric(selection_criterion))

history |> 
    dplyr::mutate(log_selection_criterion = log(selection_criterion)) |> 
    ggplot(aes(color = best, x = as.factor(step_no), y = log_selection_criterion)) +
    geom_boxplot() + 
    facet_wrap(~as.factor(step_no), scales = "free")
