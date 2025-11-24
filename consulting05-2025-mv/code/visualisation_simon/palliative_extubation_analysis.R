library(ggplot2)



setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")



### MODELS
model_filename = "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
model_pe2_filename = "consulting05-2025-mv/code/models/dumps/model_mgcv_palliative_bias_2d.Rds"
model = readRDS(file = model_filename)
model_pe2 = readRDS(file = model_pe2_filename)

all_smooth_effects = gratia::smooth_estimates(model_pe2)
smooths_string = unique(all_smooth_effects$.smooth)
smooths = sub(":.*$", "", smooths_string) |> unique()

plot_dir = "consulting05-2025-mv/images/model_fit/palliative_bias_2d/"

lapply(smooths, function(smooth){
  gratia::draw(model_pe2, select = smooth, partial_match = TRUE) |> ggplot2::ggsave(filename = paste0(plot_dir, smooth, ".png"))
})

# re.test = F omits spline summaries
summary(model, re.test = F)
summary(model_pe2, re.test = F)

model$formula
model_pe2$formula



### DATA
patient <- readRDS("consulting05-2025-mv/data/patient.Rds")
patient_pe2 <- readRDS("consulting05-2025-mv/data/patient_pall_ex_2d.Rds")

patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
#patient_long_pe2 <- readRDS("consulting05-2025-mv/data/patient_long_pall_ex_2d.Rds") |>
  # dplyr::mutate(
  #   n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
  #   n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
  #   n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
  #   n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  # )

patient_transitions = create_model_df(
    patient_long,
    rename_mapping = list(
        "study_id" = "id", 
        "state" = "from",
        "next_state" = "to"
    )
)
ped <- create_ped_data(patient_transitions)

#patient_transitions_pe2 = create_model_df(
#    patient_long_pe2,
#    rename_mapping = list(
#        "study_id" = "id", 
#        "state" = "from",
#        "next_state" = "to"
#    )
#)
#ped_pe2 <- create_ped_data(patient_transitions_pe2)

summary(patient)
summary(patient_transitions |> dplyr::filter(transition == '3->5'))
summary(patient_transitions |> dplyr::filter(transition == '3->2'))
summary(patient_transitions |> dplyr::filter(transition == '2->5'))
summary(patient_transitions |> dplyr::filter(transition == '2->1'))
summary(patient_transitions |> dplyr::filter(transition == '1->5'))
summary(patient_transitions |> dplyr::filter(transition == '1->4'))

# x-axis: tend
# y-axis: hazard ratio between

### TRANSITION SPECIFIC MEAN / MEDIAN
# make_newdata_pall_extub = function(ped, trans) {
#     get_mode <- function(x) {
#       names(sort(table(x), decreasing = TRUE))[1]
#     }

#     ped |> pammtools::make_newdata(
#       transition = trans,
#       tend = unique(tend),
#       # transition specific median / mean
#       completed_mv_duration = patient_transitions |> dplyr::filter(transition == trans) |> dplyr::pull(completed_mv_duration) |> median(),
#       trans_1_4 = ped |> dplyr::filter(transition == trans) |> dplyr::pull(trans_1_4) |> mean(),  # no need to only take one row per id as trans_* is a dummy variable and always 0/1 for all patients in that transition, so wouldn't have a difference on mean
#       trans_1_5 = ped |> dplyr::filter(transition == trans) |> dplyr::pull(trans_1_5) |> mean(),  # no need to only take one row per id as trans_* is a dummy variable and always 0/1 for all patients in that transition, so wouldn't have a difference on mean
#       trans_2_1 = ped |> dplyr::filter(transition == trans) |> dplyr::pull(trans_2_1) |> mean(),  # no need to only take one row per id as trans_* is a dummy variable and always 0/1 for all patients in that transition, so wouldn't have a difference on mean
#       trans_2_5 = ped |> dplyr::filter(transition == trans) |> dplyr::pull(trans_2_5) |> mean(),  # no need to only take one row per id as trans_* is a dummy variable and always 0/1 for all patients in that transition, so wouldn't have a difference on mean
#       apache_score = patient_transitions |> dplyr::filter(transition == trans) |> dplyr::pull(apache_score) |> median(),
#       age = patient_transitions |> dplyr::filter(transition == trans) |> dplyr::pull(age) |> median(),
#       bmi = patient_transitions |> dplyr::filter(transition == trans) |> dplyr::pull(bmi) |> median(),
#       # global mean / median / mode
#       n_days_oral_nutrition_d1_4 = patient_transitions |> dplyr::group_by(id) |> dplyr::slice_head(n=1) |> dplyr::ungroup() |> dplyr::pull(n_days_oral_nutrition_d1_4) |> as.character() |> as.numeric() |> median(),  # as.character is necessary to preserve original numbers, otherwise we'd get the internal factor levels
#       n_days_low_protein_intake_d1_4 = patient_transitions |> dplyr::group_by(id) |> dplyr::slice_head(n=1) |> dplyr::ungroup() |> dplyr::pull(n_days_low_protein_intake_d1_4) |> as.character() |> as.numeric() |> median(),  # as.character is necessary to preserve original numbers, otherwise we'd get the internal factor levels
#       n_days_low_calorie_intake_d1_4 = patient_transitions |> dplyr::group_by(id) |> dplyr::slice_head(n=1) |> dplyr::ungroup() |> dplyr::pull(n_days_low_calorie_intake_d1_4) |> as.character() |> as.numeric() |> median(),  # as.character is necessary to preserve original numbers, otherwise we'd get the internal factor levels
#       n_days_propofol_d1_4 = patient_transitions |> dplyr::group_by(id) |> dplyr::slice_head(n=1) |> dplyr::ungroup() |> dplyr::pull(n_days_propofol_d1_4) |> as.character() |> as.numeric() |> median(),  # as.character is necessary to preserve original numbers, otherwise we'd get the internal factor levels
#       year = patient |> dplyr::pull(year) |> get_mode(),
#       primary_diagnosis = patient |> dplyr::pull(primary_diagnosis) |> get_mode(),
#       admission_type = patient |> dplyr::pull(admission_type) |> get_mode(),
#       sex = patient |> dplyr::pull(sex) |> get_mode(),
#       # transition specific mode
#       # TODO: switch to usual icu, which has effect closest to 0 for that specific transition
#       icu_id = patient_transitions |> dplyr::filter(transition == trans) |> dplyr::pull(icu_id) |> get_mode()
#     )
# }
# lapply(
#   X=unique(patient_transitions$transition),
#   FUN=function(t) {make_newdata_pall_extub(ped, t)}
# )
# then concatenate



### SAME AS MAIN RESULT ANALYSIS, GLOBAL MEAN / MEDIAN
ndf = ped |> pammtools::make_newdata(
  icu_id = c(1577),  # "usual icu id", i.e. icu with globally smallest impact
  completed_mv_duration = min(completed_mv_duration),
  transition = unique(transition),
  tend = unique(tend)
) |> 
# Following variables are actually wrong or disrupt the data
dplyr::select(-transition_label, -has_completed_mv) |> 
dplyr::mutate(
  trans_1_4 = as.numeric(transition == "1->4"),
  trans_1_5 = as.numeric(transition == "1->5"),
  trans_2_1 = as.numeric(transition == "2->1"),
  trans_2_5 = as.numeric(transition == "2->5"),
  completed_mv_duration = dplyr::case_when(
    # set completed_mv_duration = 0 if from-state is mv:yes (patient is still being mv'd)
    #(transition %in% c('3->2', '3->5')) ~ 0,
    # set to global second minimal element (as global min will be 0) else, to be able to plot the most amount of tends (we can only plot tend starting from completed_mv_duration)
    TRUE ~ ped |> dplyr::filter(completed_mv_duration > min(completed_mv_duration)) |> dplyr::pull(completed_mv_duration) |> min()
  )
) |>
dplyr::filter(
  (transition %in% c('3->2', '3->5')) |
  (transition %in% c('1->4', '1->5') & completed_mv_duration < tstart) |  # from hospital:  completed_mv_duration < tstart
  (transition %in% c('2->1', '2->5') & completed_mv_duration <= tstart)   # from mv_no:     completed_mv_duration <= tstart
)



### PLOTTING
ndf$haz = predict(model, type="response", newdata = ndf)
ndf$haz_pe2 = predict(model_pe2, type="response", newdata = ndf)
ndf$hr = ndf$haz_pe2 / ndf$haz
ndf |> View()

plot_df = get_plot_df(
  ndf = ndf,
  mdl = model_pe2,
  transition = unique(ped$transition),
  ci_hazard = FALSE, 
  ci_trans = FALSE, 
  nsim = 300, 
  alpha = 0.05
)
plot_df |> View()



transition_labels <- c(
  "1->4" = "Hospital → Discharge",
  "1->5" = "Hospital → Death",
  "2->1" = "MV:no → Hospital",
  "2->5" = "MV:no → Death",
  "3->2" = "MV:yes → MV:no",
  "3->5" = "MV:yes → Death"
)

# hazard ratios
ggplot(ndf, aes(x = tend, y = hr)) +
  
  # Red reference line at HR = 1
  geom_hline(yintercept = 1, color = "red", size = 1) +
  
  # Stepwise hazard ratio curve
  geom_step(color = "black", size = 1) +
  
  # Confidence interval (optional; will work once columns exist)
  #geom_step(aes(y = ci_lower), linetype = "dotted", color = "black") +
  #geom_step(aes(y = ci_upper), linetype = "dotted", color = "black") +
  
  # Facet by transition if you want separate panels:
  facet_wrap(~ transition, scales = "free_x", labeller = labeller(transition = transition_labels)) +
  
  # Axes labels
  labs(
    x = "Time",
    y = "Hazard Ratio",
    title = "Hazard Ratio Over Time",
    subtitle = "Adjusted vs Unadjusted Multi-State Model"
  ) +
  
  # Theme adjustments for white background + light grey grid
  theme_bw() +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold")
  )


# hazards individually
ggplot(ndf, aes(x = tend)) +
  
  # Stepwise hazard (unadjusted)
  geom_step(aes(y = haz, color = "Unadjusted"), size = 1) +
  
  # Stepwise hazard (palliative-extubation adjusted)
  geom_step(aes(y = haz_pe2, color = "Adjusted (PE2)"), size = 1) +

  # TODO: add CIs
  
  # Facet by transition, one plot per transition
  facet_wrap(~ transition, scales = "free_y", labeller = labeller(transition = transition_labels)) +
  
  # Axes labels
  labs(
    x = "Time",
    y = "Hazard",
    title = "Transition-Specific Hazards",
    color = "Model"
  ) +
  
  # Colors for the two models
  scale_color_manual(
    values = c(
      "Unadjusted" = "blue",
      "Adjusted (PE2)" = "purple"
    )
  ) +
  
  # White background & light grey grid
  theme_bw() +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )
