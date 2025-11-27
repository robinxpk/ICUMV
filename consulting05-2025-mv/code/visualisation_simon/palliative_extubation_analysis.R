library(ggplot2)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

plot_dir = 'consulting05-2025-mv/images/simon/'
usual_icu_id = 2323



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
  try(gratia::draw(model_pe2, select = smooth, partial_match = TRUE) |> ggplot2::ggsave(filename = paste0(plot_dir, smooth, ".png")))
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
ped = create_ped_data(patient_transitions)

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
ndf_hr_from_3 = ped |> pammtools::make_newdata(
  icu_id = c(usual_icu_id),  # "usual icu id", i.e. icu with globally smallest impact
  completed_mv_duration = c(0),
  transition = unique(transition),
  tend = unique(tend)
) |> 
# Following variables are actually wrong or disrupt the data
dplyr::select(-transition_label, -has_completed_mv) |> 
dplyr::mutate(
  trans_1_4 = as.numeric(transition == "1->4"),
  trans_1_5 = as.numeric(transition == "1->5"),
  trans_2_1 = as.numeric(transition == "2->1"),
  trans_2_5 = as.numeric(transition == "2->5")
) |>
dplyr::filter(grepl("3->", transition))



### PLOTTING
transition_labels <- c(
  "1->4" = "Hospital → Hospital Discharge",
  "1->5" = "Hospital → Death",
  "2->1" = "ICU: No MV → Hospital",
  "2->5" = "ICU: No MV → Death",
  "3->2" = "ICU: MV → ICU: No MV",
  "3->5" = "ICU: MV → Death"
)

ndf_hr_from_3$haz = predict(model, newdata = ndf_hr_from_3, type = "response")
ndf_hr_from_3$haz_pe2 = predict(model_pe2, newdata = ndf_hr_from_3, type = "response")
ndf_hr_from_3$hr = ndf_hr_from_3$haz_pe2 / ndf_hr_from_3$haz

# HRs only for transition from 3 (mv:yes)
plot_hr_from_3_pe2 = ndf_hr_from_3 |> 
  ggplot(aes(x = tend)) +

  # CI ribbon (semi-transparent)
  # geom_ribbon(
  #   aes(ymin = hr_lower, ymax = hr_upper),
  #   fill = "black",
  #   alpha = 0.15
  # ) +
  
  # Red reference line at HR = 1
  geom_hline(yintercept = 1, color = "red", size = 1) +
  geom_vline(xintercept = max(ndf_hr_from_3$completed_mv_duration - 3)) + 
  
  # Stepwise hazard ratio curve
  # geom_step(aes(y = log(hr)), color = "black", size = 1) +
  # geom_step(aes(y = log(hr_upper)), color = "black", size = 1) +
  # geom_step(aes(y = log(hr_lower)), color = "black", size = 1) +
  geom_step(aes(y = hr), color = "black", size = 1) +
  # geom_step(aes(y = hr_upper), color = "black", size = 1) +
  # geom_step(aes(y = hr_lower), color = "black", size = 1) +
  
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
  ) + 
  ylim(c(0, 2))
plot_hr_from_3_pe2
ggsave(
  filename = paste0(plot_dir, "hazard_ratio_from_3_pe2.png"), 
  plot = plot_hr_from_3_pe2,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 8,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)



ndf_hr_from_1_and_2 = ped |> pammtools::make_newdata(
  icu_id = c(usual_icu_id),  # "usual icu id", i.e. icu with globally smallest impact
  completed_mv_duration = c(5),
  transition = unique(transition),
  tend = unique(tend)
) |> 
# Following variables are actually wrong or disrupt the data
dplyr::select(-transition_label, -has_completed_mv) |> 
dplyr::mutate(
  trans_1_4 = as.numeric(transition == "1->4"),
  trans_1_5 = as.numeric(transition == "1->5"),
  trans_2_1 = as.numeric(transition == "2->1"),
  trans_2_5 = as.numeric(transition == "2->5")
) |>
dplyr::filter(transition %in% c('1->4', '1->5', '2->1', '2->5'))

plot_df = get_hazard_ratios(
  ndf = ndf_hr_from_1_and_2,
  # Reference Model
  ref_model = model,
  # Model to be compared with reference
  cmp_model = model_pe2,
  ci = TRUE, 
  nsim = 5, 
  alpha = 0.05
)

ndf_hr_from_1_and_2$haz = plot_df$hazard
ndf_hr_from_1_and_2$haz_pe2 = plot_df$hazard_cmp
ndf_hr_from_1_and_2$hr = plot_df$hazard_ratio
#ndf_hr_from_1_and_2$hr_upper = plot_df$hr_upper
#ndf_hr_from_1_and_2$hr_lower = plot_df$hr_lower

# HRs only for transition from 1 and 2
plot_hr_from_1_and_2_pe2 = ndf_hr_from_1_and_2 |> ggplot(aes(x = tend)) +

  # CI ribbon (semi-transparent)
  # geom_ribbon(
  #   aes(ymin = hr_lower, ymax = hr_upper),
  #   fill = "black",
  #   alpha = 0.15
  # ) +
  
  # Red reference line at HR = 1
  geom_hline(yintercept = 1, color = "red", size = 1) +
  geom_vline(xintercept = max(ndf_hr_from_1_and_2$completed_mv_duration - 3)) + 
  
  # Stepwise hazard ratio curve
  # geom_step(aes(y = log(hr)), color = "black", size = 1) +
  # geom_step(aes(y = log(hr_upper)), color = "black", size = 1) +
  # geom_step(aes(y = log(hr_lower)), color = "black", size = 1) +
  geom_step(aes(y = hr), color = "black", size = 1) +
  # geom_step(aes(y = hr_upper), color = "black", size = 1) +
  # geom_step(aes(y = hr_lower), color = "black", size = 1) +
  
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
plot_hr_from_1_and_2_pe2
ggsave(
  filename = paste0(plot_dir, "hazard_ratio_from_1_and_2_pe2.png"), 
  plot = plot_hr_from_1_and_2_pe2,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10,              # inches (make this larger for more panels)
  height   = 9.6,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)


# hazards individually
# Hazards only for transition from 3
plot_hazards_from_3_pe2 = ndf_hr_from_3 |> ggplot(aes(x = tend)) +
  
  # Stepwise hazard (unadjusted)
  geom_step(aes(y = haz, color = "Unadjusted"), size = 1) +
  
  # Stepwise hazard (palliative-extubation adjusted)
  geom_step(aes(y = haz_pe2, color = "Adjusted (PE2)"), size = 1) +
  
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
plot_hazards_from_3_pe2
ggsave(
  filename = paste0(plot_dir, "hazards_from_3_pe2.png"), 
  plot = plot_hazards_from_3_pe2,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10,              # inches (make this larger for more panels)
  height   = 9.6,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)


# Hazards only for transition from 1 and 2
plot_hazards_from_1_and_2_pe2 = ndf_hr_from_1_and_2 |> ggplot(aes(x = tend)) +
  
  # Stepwise hazard (unadjusted)
  geom_step(aes(y = haz, color = "Unadjusted"), size = 1) +
  
  # Stepwise hazard (palliative-extubation adjusted)
  geom_step(aes(y = haz_pe2, color = "Adjusted (PE2)"), size = 1) +
  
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
plot_hazards_from_1_and_2_pe2
ggsave(
  filename = paste0(plot_dir, "hazards_from_1_and_2_pe2.png"), 
  plot = plot_hazards_from_1_and_2_pe2,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10,              # inches (make this larger for more panels)
  height   = 9.6,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)
