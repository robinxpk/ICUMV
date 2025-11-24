setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")



### MODEL
model_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
mdl = readRDS(model_filename)



### DATA
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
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



### SAME AS MAIN RESULT ANALYSIS, GLOBAL MEAN / MEDIAN
ndf = ped |> pammtools::make_newdata(
  icu_id = as.factor(1577),  # "usual icu id"
  transition = unique(transition),
  tend = unique(tend),
  completed_mv_duration = c(-1)
) |> 
  # Following variables are actually wrong or disrupt the data
  dplyr::select(-transition_label, -has_completed_mv) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )

ndf_from_mv_yes = ndf |>
    dplyr::filter(startsWith(as.character(transition), "3"))



### PLOTTING
plot_df = get_plot_df(
  ndf = ndf_from_mv_yes,
  mdl = mdl, 
  transitions = unique(ped$transition), 
  ci_hazard = TRUE, 
  ci_trans = FALSE,
  # nsim = 1000, 
  nsim = 10, 
  alpha = 0.05
)



transition_labels <- c(
  "1->4" = "Hospital → Discharge",
  "1->5" = "Hospital → Death",
  "2->1" = "MV:no → Hospital",
  "2->5" = "MV:no → Death",
  "3->2" = "MV:yes → MV:no",
  "3->5" = "MV:yes → Death"
)

ggplot(plot_df, aes(x = tend, y = hazard)) +
  
  # Stepwise hazard
  geom_step(color = "blue", size = 1) +

  # Confidence interval (optional; will work once columns exist)
  geom_step(aes(y = hazard_lower), linetype = "dotted", color = "black") +
  geom_step(aes(y = hazard_upper), linetype = "dotted", color = "black") +
  
  # Facet by transition, one plot per transition
  facet_wrap(~ transition, scales = "free_x", labeller = labeller(transition = transition_labels)) +
  
  # Axes labels
  labs(
    x = "Time",
    y = "Hazard",
    title = "Transition-Specific Hazards"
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
