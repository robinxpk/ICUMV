setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")


### MODEL
model_pe2_filename = "consulting05-2025-mv/code/models/dumps/model_mgcv_palliative_bias_2d.Rds"
model_pe2 = readRDS(file = model_pe2_filename)

all_smooth_effects = gratia::smooth_estimates(model_pe2)
smooths_string = unique(all_smooth_effects$.smooth)
smooths = sub(":.*$", "", smooths_string) |> unique()

plot_dir = "consulting05-2025-mv/images/model_fit/palliative_bias_2d/"

lapply(smooths, function(smooth){
  gratia::draw(model_pe2, select = smooth, partial_match = TRUE) |> ggplot2::ggsave(filename = paste0(plot_dir, smooth, ".png"))
})

#summary(model_pe2, re.test = F)
#summary(model_pe2)
model_pe2$formula



### DATA
patient <- readRDS("consulting05-2025-mv/data/patient.Rds")
patient_pe2d <- readRDS("consulting05-2025-mv/data/patient_pall_ex_2d.Rds")

patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
#patient_long_pe2d <- readRDS("consulting05-2025-mv/data/patient_long_pall_ex_2d.Rds") |>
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

#patient_transitions_pe2d = create_model_df(
#    patient_long_pe2d,
#    rename_mapping = list(
#        "study_id" = "id", 
#        "state" = "from",
#        "next_state" = "to"
#    )
#)
#ped_pe2d <- create_ped_data(patient_transitions_pe2d)

summary(patient)
summary(patient_transitions |> dplyr::filter(transition == '3->5'))
summary(patient_transitions |> dplyr::filter(transition == '3->2'))
summary(patient_transitions |> dplyr::filter(transition == '2->5'))
summary(patient_transitions |> dplyr::filter(transition == '2->1'))
summary(patient_transitions |> dplyr::filter(transition == '1->5'))
summary(patient_transitions |> dplyr::filter(transition == '1->4'))

# x-axis: tend
# y-axis: hazard ratio between

# 'median patient'
# transition
# tend                                by transition
# completed_mv_duration,              by transition (1_4, 1_5, 2_1, 2_5)
# apache_score                        by transition
#   overall (from patient)  22
#   transition_3_5          22
#   transition_3_2          22
#   transition_2_5          21
#   transition_2_1          21
#   transition_1_5          21
#   transition_1_4          21
# age                                 by transition
#   overall (from patient)  62
#   transition_3_5          62
#   transition_3_2          62
#   transition_2_5          61
#   transition_2_1          61
#   transition_1_5          61
#   transition_1_4          61
# bmi                                 by transition
#   overall (from patient)  26
#   transition_3_5          26
#   transition_3_2          26
#   transition_2_5          26
#   transition_2_1          26
#   transition_1_5          26
#   transition_1_4          26
# n_days_oral_nutrition_d1_4
# n_days_low_protein_intake_d1_4
# n_days_low_calorie_intake_d1_4
# n_days_propofol_d1_4
# year
#                           2014
# primary_diagnosis
#                           respiratory
# admission_type
#                           medical
# sex
#                           male
# icu_id                              by transition
#   overall (from patient)  63
#   transition_3_5          1780
#   transition_3_2          1780
#   transition_2_5          1654
#   transition_2_1          1654
#   transition_1_5          1654
#   transition_1_4          1654

get_mode <- function(x) {
  names(sort(table(x), decreasing = TRUE))[1]
}

trans = '1->4'
ped |> pammtools::make_newdata(
  transition = trans,
  tend = unique(tend),
  # transition specific median / mean
  completed_mv_duration = patient_transitions |> dplyr::filter(transition == trans) |> dplyr::pull(completed_mv_duration) |> median(),
  trans_1_4 = ped |> dplyr::filter(transition == trans) |> dplyr::pull(trans_1_4) |> mean(),  # no need to only take one row per id as trans_* is a dummy variable and always 0/1 for all patients in that transition, so wouldn't have a difference on mean
  trans_1_5 = ped |> dplyr::filter(transition == trans) |> dplyr::pull(trans_1_5) |> mean(),  # no need to only take one row per id as trans_* is a dummy variable and always 0/1 for all patients in that transition, so wouldn't have a difference on mean
  trans_2_1 = ped |> dplyr::filter(transition == trans) |> dplyr::pull(trans_2_1) |> mean(),  # no need to only take one row per id as trans_* is a dummy variable and always 0/1 for all patients in that transition, so wouldn't have a difference on mean
  trans_2_5 = ped |> dplyr::filter(transition == trans) |> dplyr::pull(trans_2_5) |> mean(),  # no need to only take one row per id as trans_* is a dummy variable and always 0/1 for all patients in that transition, so wouldn't have a difference on mean
  apache_score = patient_transitions |> dplyr::filter(transition == trans) |> dplyr::pull(apache_score) |> median(),
  age = patient_transitions |> dplyr::filter(transition == trans) |> dplyr::pull(age) |> median(),
  bmi = patient_transitions |> dplyr::filter(transition == trans) |> dplyr::pull(bmi) |> median(),
  # global mean / median / mode
  n_days_oral_nutrition_d1_4 = patient_transitions |> dplyr::group_by(id) |> dplyr::slice_head(n=1) |> dplyr::ungroup() |> dplyr::pull(n_days_oral_nutrition_d1_4) |> as.character() |> as.numeric() |> median(),  # as.character is necessary to preserve original numbers, otherwise we'd get the internal factor levels
  n_days_low_protein_intake_d1_4 = patient_transitions |> dplyr::group_by(id) |> dplyr::slice_head(n=1) |> dplyr::ungroup() |> dplyr::pull(n_days_low_protein_intake_d1_4) |> as.character() |> as.numeric() |> median(),  # as.character is necessary to preserve original numbers, otherwise we'd get the internal factor levels
  n_days_low_calorie_intake_d1_4 = patient_transitions |> dplyr::group_by(id) |> dplyr::slice_head(n=1) |> dplyr::ungroup() |> dplyr::pull(n_days_low_calorie_intake_d1_4) |> as.character() |> as.numeric() |> median(),  # as.character is necessary to preserve original numbers, otherwise we'd get the internal factor levels
  n_days_propofol_d1_4 = patient_transitions |> dplyr::group_by(id) |> dplyr::slice_head(n=1) |> dplyr::ungroup() |> dplyr::pull(n_days_propofol_d1_4) |> as.character() |> as.numeric() |> median(),  # as.character is necessary to preserve original numbers, otherwise we'd get the internal factor levels
  year = patient |> dplyr::pull(year) |> get_mode(),
  primary_diagnosis = patient |> dplyr::pull(primary_diagnosis) |> get_mode(),
  admission_type = patient |> dplyr::pull(admission_type) |> get_mode(),
  sex = patient |> dplyr::pull(sex) |> get_mode(),
  # transition specific mode
  icu_id = patient_transitions |> dplyr::filter(transition == trans) |> dplyr::pull(icu_id) |> get_mode()
) |> View()

# TODO: repeat for each transition + concatenate, then plot