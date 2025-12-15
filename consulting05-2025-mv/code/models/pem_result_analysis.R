# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_result_analysis.R &
# PID: 557922
lubridate::now()
      #  transition     transition_label      events
      #  1->4           hospital->discharge     7945
      #  1->5           hospital->death          924
      #  2->1           mv:no->hospital        10902
      #  2->5              mv:no->death          636
      #  3->2             mv:yes->mv:no        11340
      #  3->5             mv:yes->death         2384
library(survival)
library(ggplot2)
setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

plot_dir = "consulting05-2025-mv/images/model_fit/"
baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
plot_settings = theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
patient_transitions <- create_model_df(patient_long)
ped <- create_ped_data(patient_transitions) 
mdl = readRDS(model_mgcv_filename)

all_smooth_effects = gratia::smooth_estimates(mdl) 
smooths_string = unique(all_smooth_effects$.smooth)
smooths = sub(":.*$", "", smooths_string) |> unique()

lapply(smooths, function(smooth){
  try(gratia::draw(mdl, select = smooth, partial_match = TRUE) |> ggsave(filename = paste0(plot_dir, smooth, ".png"), dpi = 300, width = 7, height = 7), silent = TRUE)
})

# Complexity by transition
get_smooth_edf <- function(mod) {
  smooths <- mod$smooth
  edf_par <- mod$edf   # EDF per coefficient
  
  dplyr::bind_rows(lapply(smooths, function(s) {
    idx <- s$first.para:s$last.para
    tibble::tibble(
      term = s$label,
      edf  = sum(edf_par[idx])
    )
  }))
}

fe = summary(mdl, re.test = F)$p.table

edf_df <- get_smooth_edf(mdl) |> 
  dplyr::mutate(transition_specific = grepl("trans", term)) |> 
  tidyr::separate(term, into = c("smooth", "transition"), sep = ":", fill = "right") |> 
  dplyr::mutate(transition = as.factor(dplyr::case_when(
    is.na(transition) ~ "global",
    transition == "trans_1_4" ~ "transition1->4",
    transition == "trans_1_5" ~ "transition1->4",
    transition == "trans_2_1" ~ "transition1->4",
    transition == "trans_2_5" ~ "transition1->4",
    TRUE ~ transition
  ))) |> 
  dplyr::mutate(
    nums = stringr::str_extract_all(transition, "\\d+"),   # list-column of all integers
    from = purrr::map_int(nums, ~ as.integer(.x[1])),   # 1st integer
    to   = purrr::map_int(nums, ~ as.integer(.x[2]))    # 2nd integer
  ) |> 
  dplyr::select(-nums) 
trans_specific_table = edf_df |> 
  dplyr::filter(transition != "global") |> 
  dplyr::summarise(.by = c(from, to), edfs = sum(edf)) |> 
  dplyr::mutate(transition = paste0("transition", from, "->", to)) |> 
  dplyr::left_join(
    ped |> 
      dplyr::summarise(.by = transition, events = sum(ped_status)) |> dplyr::mutate(transition = paste0("transition", transition)), 
    by = "transition"
  ) |> 
  dplyr::mutate(EPV = events / edfs) |> 
  dplyr::left_join(
    edf_df |> dplyr::mutate(re = startsWith(smooth, "s(icu_id)")) |> dplyr::filter(re) |> dplyr::select(transition), 
    by = "transition"
  ) |> 
  dplyr::select(transition, from, to, events, edfs, EPV) 
global_smooth = edf_df |> dplyr::filter(transition == "global") |> dplyr::select(-from, -to)

trans_specific_table 
global_smooth
length(fe)
sum(length(fe), global_smooth$edf, trans_specific_table$edfs)
ped |> dplyr::filter(ped_status == 1) |> nrow()

  

# Viz
all_smooth_effects = all_smooth_effects |> dplyr::mutate(country_id = as.factor(NA))

# print(mdl$contrast)
# print(mdl$sp)
ri_df = ped |> 
  dplyr::left_join(
    all_smooth_effects |> dplyr::filter(!is.na(icu_id)) |> dplyr::rename(ri_icu = .estimate) |> dplyr::select(icu_id, ri_icu), 
    by = c("icu_id")
  ) 

# To check result for average numerical and reference in every categorical, use a non-relevant RI country_id + icu_id --> i.e. smallest absolute diviation from the global mean
usual_icu_id = ri_df |> 
  dplyr::summarise(
    # Add country to know where the icu is - no other use
    .by = c(icu_id), 
    score = sum(abs(ri_icu))
  ) |> 
  dplyr::arrange(score) |> 
  head(1) |> 
  dplyr::pull(icu_id) 

# All non-specified variables are default, i.e. average or reference
# To have a valid empirical comparison, I use average values WITHIN mv:yes
ndf_separate_mvyes = pammtools::make_newdata(
  ped, 
  icu_id = as.factor(usual_icu_id),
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

ndf_usual <- pammtools::make_newdata(
  ped,
  icu_id = as.factor(usual_icu_id),
  transition = unique(transition),
  tend = unique(tend),
  completed_mv_duration = c(2, 30) 
) |> 
  # Following variables are actually wrong or disrupt the data
  dplyr::select(-transition_label, -has_completed_mv) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )

# Empirical validation
emp_haz = ped |> 
  dplyr::summarise(
    .by = c(transition, tend),
    n_risk_set = dplyr::n(), 
    n_events = sum(ped_status)
  ) |> 
  dplyr::mutate(emp_haz = n_events / n_risk_set)

emp_haz |> 
  ggplot(aes(x = tend, y = emp_haz)) + 
  geom_line() + 
  geom_smooth() + 
  facet_wrap(~transition)

label_info <- ped |>
  dplyr::summarise(
    .by = c(transition_label, transition),
    n = dplyr::n(),
    ratio = 1
  ) 
# https://ggplot2.tidyverse.org/reference/labellers.html
global_labeller <- labeller(
  transition_label = ~ paste0(.x, "[", 1, "]")
)

# Funny part is, given a completed_mv_duration, hazards behave deterministically 
# Thus, consider
# a) mv:yes -> ... hazards which for any value of completed_mv_duration 
# b) hazards for a certain completed_mv_duration 
  # Then, hazards in mv:yes are deterministic: 
  # - all 0 where tend != completed_mv_duration
  # - all cause hazard = 1 --> use conditional cause-specific hazards to identify where someone is going

# a) model-estimated hazard for mv:yes: 
plot_separate_df = get_plot_df(
  ndf = ndf_separate_mvyes, # |> 
  #   dplyr::mutate(from_mvyes = startsWith(as.character(transition), "3")) |> 
  #   dplyr::filter(from_mvyes),
  mdl = mdl, 
  transitions = unique(ped$transition), 
  ci_hazard = TRUE, 
  ci_trans = FALSE,
  # nsim = 1000, 
  nsim = 10, 
  alpha = 0.05
)

plot_separate_df |> 
  dplyr::filter(grepl("3->", transition)) |> 
  ggplot(aes(x = tend)) + 
  geom_ribbon(aes(ymax = hazard_upper, ymin = hazard_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = hazard)) + 
  geom_line(data = emp_haz |> dplyr::filter(grepl("3->", transition)), aes(x = tend, y = emp_haz)) + 
  facet_wrap(~transition, scales = "free")




# b) model-estimates hazards given a value of completed_mv_duration

emp_haz |> 
  ggplot(aes(x = tend, y = emp_haz)) + 
  geom_line() + 
  geom_smooth() + 
  facet_wrap(~transition)
plot_usual_df = get_plot_df(
  ndf = ndf_usual,
  mdl = mdl, 
  transitions = unique(ped$transition), 
  ci_hazard = TRUE, 
  ci_trans = TRUE,
  nsim = 5, 
  alpha = 0.05
)
# Hazard
haz_usual = plot_usual_df |>
  ggplot(aes(x = tend)) +
  geom_ribbon(aes(ymax = hazard_upper , ymin = hazard_lower, group = as.factor(completed_mv_duration), fill = as.factor(completed_mv_duration)), xmin = 0, xmax = Inf, alpha = 0.2) +
  geom_line(aes(y = ghost_hazard, color = as.factor(completed_mv_duration)), linetype = 2, alpha = 0.7) +
  geom_line(aes(y = hazard, color = as.factor(completed_mv_duration))) +
  geom_smooth(data = emp_haz, aes(y = emp_haz)) + 
  # geom_boxplot(data = plot_usual_df |> dplyr::filter(icu_id != usual_icu_id), aes(y = hazard)) + 
  facet_wrap(~transition, labeller = global_labeller, scale = "free", ncol = 3)
haz_usual
ggsave(
  filename = paste0(plot_dir, "haz_usual.png"), 
  plot = haz_usual,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 12,              # inches (make this larger for more panels)
  height   = 8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

# Transition Probabilities
## ---
transprobs_usual = plot_usual_df|>
  # dplyr::filter(icu_id == usual_icu_id) |> 
  ggplot(aes(x = tend)) +
  geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower, fill = as.factor(completed_mv_duration)), xmin = 0, xmax = Inf, alpha = 0.2) +
  geom_line(aes(y = trans_prob, color = as.factor(completed_mv_duration))) +
  # geom_boxplot(data = plot_usual_df |> dplyr::filter(icu_id != usual_icu_id), aes(y = trans_prob)) + 
  # facet_grid(admission_type ~ transition_label, labeller = global_labeller)
  # facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
  ylim(c(0, 1)) + 
  facet_wrap(~transition, labeller = global_labeller, ncol = 3)
transprobs_usual
ggsave(
  filename = paste0(plot_dir, "transprobs_usual.png"), 
  plot = transprobs_usual,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 12,              # inches (make this larger for more panels)
  height   = 8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)


### cond probs plot
ndf_pplot <- pammtools::make_newdata(
  ped,
  # icu_id = as.factor(usual_icu_id),
  transition = unique(transition),
  tend = unique(tend),
  # completed_mv_duration = unique(completed_mv_duration)
  completed_mv_duration = 1:61
) |> 
  # Following variables are actually wrong or disrupt the data
  dplyr::select(-transition_label, -has_completed_mv) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )

get_state_prob_at_t = function(t, ndf, mdl, transitions, obs_start_day = 4, mv_yes_state_idx = 3, mv_no_state_idx = 2, initial_state_dist = c(0, 0, 0, 0, 0)){
  initial_state_dist[mv_yes_state_idx] = 1
  diag_transition_matrix = get_named_transition_matrix(transitions)

  ndf$hazard = predict(mdl, type="response", newdata = ndf)

  ndf = ndf |> dplyr::mutate(from = sub("->(.*)", "", transition), to = sub("(.*)->", "", transition)) 
  ndf = enforce_deterministic_mvyes_hazards(ndf, obs_start_day = obs_start_day)

  ndf = ndf |> 
    dplyr::group_by(
        age, apache_score, bmi, year, primary_diagnosis, admission_type, sex,  
        n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, 
        completed_mv_duration, transition
    ) |>
    dplyr::arrange(
        age, apache_score, bmi, year, year, primary_diagnosis, admission_type, sex,  
        n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, 
        completed_mv_duration, transition, tend
    ) 
  
    ndf = ndf |> dplyr::ungroup(transition) |> dplyr::mutate(trans_prob = NA)
    # List of hazards matrices at each time for each grouping factor
    hazard_matrix_list =  ndf |> 
      dplyr::group_map(.f = ~ get_transition_matrices(data = .x, diag_transition_matrix = diag_transition_matrix, tend_min = min(ndf$tend), tend_max = max(ndf$tend), grp = .y))

    trans_probs_at_fixed_t = list()
    state_dist_at_t = list()
    for (group_idx in unique(dplyr::group_indices(ndf))) {
      hazard_matrices = hazard_matrix_list[[group_idx]]
      trans_probs = Reduce("%*%", hazard_matrices, accumulate = TRUE)

      # NOTE! Hier ist der group_idx die completed_mv_duration, NICHT time
      trans_probs_at_fixed_t[[as.character(group_idx)]] = trans_probs[[t]] 
      
      # If completed_mv_duration is shorter than the day we start our analysis, 
      # a patient ist no longer in state mv:yes, i.e. in this case, the inital state distribution is c(0, 1, 0, 0, 0)
      init_state = initial_state_dist
      if (group_idx <= (obs_start_day - 1)) {
        init_state[mv_yes_state_idx] = 0
        init_state[mv_no_state_idx] = 1
      }
      state_dist_at_t[[as.character(group_idx)]] = init_state %*% trans_probs[[t]]
    }

    return(do.call(rbind, state_dist_at_t) |> as.data.frame() |> dplyr::mutate(completed_mv_duration = dplyr::row_number()))
}
distr = get_state_prob_at_t(t = 57, ndf = ndf_pplot, mdl = mdl, transitions = unique(ped$transition))

# state_occup = distr |> 
#   tidyr::pivot_longer(
#     cols = !contains("completed_mv_duration"),
#     names_to = "state",
#     values_to = "probability"
#   ) |> 
#   ggplot(aes(x = completed_mv_duration, y = probability, fill = state)) +
#   geom_col() + 
#   geom_vline(xintercept = 4, alpha = 0.5) 
# state_occup
# ggsave(
#   filename = paste0(plot_dir, "state_occup.png"), 
#   plot = state_occup,
#   device   = ragg::agg_png,   # high-quality rasterizer
#   width    = 12,              # inches (make this larger for more panels)
#   height   = 8,               # inches
#   units    = "in",
#   dpi      = 400              # 300–600 is typical for print
# )





library(dplyr)
library(tidyr)
library(ggplot2)

state_occup <- distr |>
  pivot_longer(
    cols = -completed_mv_duration,
    names_to  = "state",
    values_to = "probability"
  ) |>
  # stacking order bottom -> top:
  # 3 (ICU:MV), 5 (Death), 4 (Discharge), 1 (Hospital), 2 (ICU:No MV)
  mutate(
    state = factor(state,
                   levels = c("3", "2", "1", "4", "5"))
  )

state_occ_color_blind = ggplot(state_occup,
       aes(x = completed_mv_duration,
           y = probability,
           fill = state)) +
  geom_col(width = 0.9) +
  geom_vline(xintercept = 4, colour = "black", alpha = 1, linewidth = 1) +
  coord_cartesian(ylim = c(0, 1)) +          # no more “removed rows” warning
  scale_x_continuous("Completed MV Duration") +
  scale_y_continuous("State occupation probability") +
  scale_fill_manual(
    name   = NULL,                            # legend title
    breaks = c("3", "2", "1", "4", "5"),      # legend order
    labels = c(
      "ICU:MV",
      "ICU:No MV",
      "Hospital",
      "Discharge",
      "Death"
    ),
    values = c(
    "3" = "#E69F00",  # ICU: MV
    "2" = "#0072B2",  # ICU: No MV
    "1" = "#D55E00",  # Hospital
    "4" = "#009E73",  # Discharge
    "5" = "#CC79A7"   # Death
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position   = "bottom",
    legend.box        = "horizontal",
    panel.grid.major  = element_line(colour = "grey85", linewidth = 0.4),
    panel.grid.minor  = element_blank(),
    axis.title.x      = element_text(margin = margin(t = 8)),
    axis.title.y      = element_text(margin = margin(r = 8))
  )  + 
  labs(
    title = "State occupation probability [t = 57]",
    subtitle = ""
  )  + 
plot_settings 
state_occ_color_blind
ggsave(
  filename = paste0(plot_dir, "state_occup.png"), 
  plot = state_occ_color_blind,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 11.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)


############################################## 
# Time plot in 
# GGally::ggpairs(patient_long |> dplyr::select(time, admission_type, primary_diagnosis, age, sex, bmi))


# # "Integrate out" covariates to display plot only conditional 
# # We are only interesting in completed_mv as during mv, the exposure is time itself 
# non_mv_yes_transitions = unique(ped$transition)[-c(grepl(unique(ped$transition), pattern = "3->") |> which())] 
# non_mv_yes_transitions = droplevels(non_mv_yes_transitions)

# # Pretty much any combination of covariates is unique. 
# # So I just use uniform distribution 1 / nrow(unique(ped$id)) for my covariate prior? 
# # ped |> 
# #   dplyr::select(
# #     c(
# #         id, apache_score, age, bmi, 
# #         year, primary_diagnosis, admission_type, sex,
# #         n_days_oral_nutrition_d1_4, n_days_low_calorie_intake_d1_4, n_days_low_protein_intake_d1_4, n_days_propofol_d1_4
# #       )
# #   ) |> 
# #   dplyr::summarise(
# #   .by = c(
# #       apache_score, age, bmi, 
# #       year, primary_diagnosis, admission_type, sex,
# #       n_days_oral_nutrition_d1_4, n_days_low_calorie_intake_d1_4, n_days_low_protein_intake_d1_4, n_days_propofol_d1_4
# #     )
# #   ) |> 
# #   nrow()
# # length(unique(ped$id))
# covariate_prior = rep(1 / length(unique(ped$id)), length(unique(ped$id)))
# ndf_pplot = ped |> 
#   dplyr::group_by(id) |> 
#   dplyr::slice(1) |> 
#   dplyr::ungroup() |> 
#   # Remove column I'd like to replace anyway to ensure code breaks if I miss them 
#   dplyr::select(-c(
#     tstart, tend, ped_status, has_completed_mv, transition, 
#     transition_label, completed_mv_duration, country_id, from_mvno, interval, offset
#   )) |> 
#   dplyr::mutate(icu_id = usual_icu_id)
# min_tend = min(ped[ped$transition %in% non_mv_yes_transitions, "tend"])
# max_tend = max(ped[ped$transition %in% non_mv_yes_transitions, "tend"])
# max_tend = 3
# # Use expand.grid to create all covariates and then left_join the actual covariates onto the grid which yields the new data
# # test = expand.grid(
# #   id = unique(ped$id), 
# #   tend = min_tend:max_tend, 
# #   completed_mv_duration = min_tend:max_tend, 
# #   transition = non_mv_yes_transitions
# # ) |> 
# #   dplyr::left_join(
# #     ndf_pplot,
# #     by = "id"
# #   ) 

# ndf_pplot = expand.grid(
#   id =  as.factor(usual_icu_id),
#   tend = min_tend:max_tend, 
#   completed_mv_duration = min_tend:max_tend, 
#   transition = non_mv_yes_transitions
# ) |> 
# dplyr::filter(completed_mv_duration < tend) |> 
#   dplyr::left_join(
#     ndf_pplot,
#     by = "id"
#   ) |> 
#   dplyr::mutate(
#     trans_1_4 = as.numeric(transition == "1->4"),
#     trans_1_5 = as.numeric(transition == "1->5"),
#     trans_2_1 = as.numeric(transition == "2->1"),
#     trans_2_5 = as.numeric(transition == "2->5")
#   ) |> 
#   dplyr::arrange(id, transition, tend)

# source("consulting05-2025-mv/code/models/function.R")
# get_plot_df(ndf = ndf_pplot, mdl = mdl, transitions = non_mv_yes_transitions, ci = FALSE)

# # 
# test$pred = predict(mdl, newdata = test, type = "response")
# ndf_pplot = ndf_pplot[rep(seq_len(nrow(ndf_pplot)), each = max_tend), ]



# ndf_pplot <- pammtools::make_newdata(
#   ped,
#   icu_id = usual_icu_id,
#   transition = non_mv_yes_transitions,
#   tend = unique(ped$tend),
#   completed_mv_duration = unique(ped$tend)
# ) |> 
#   dplyr::filter(completed_mv_duration <= tend) |>
#   # Following variables are actually wrong or disrupt the data
#   dplyr::select(-transition_label, -has_completed_mv) |> 
#   dplyr::mutate(
#     trans_1_4 = as.numeric(transition == "1->4"),
#     trans_1_5 = as.numeric(transition == "1->5"),
#     trans_2_1 = as.numeric(transition == "2->1"),
#     trans_2_5 = as.numeric(transition == "2->5")
#   )



# # ----------------------
# # Generate new data for plotting / prediction
# # For first feeling, consider all numericals at their average and all categoricals at their reference for an average country and icu
# # How many countries and ICU ids we have per transition
# # all_smooth_effects |> 
# #   dplyr::filter(grepl("_id", .smooth)) |> 
# #   dplyr::summarise(.by = .smooth, dplyr::n())
# # # Figure out which of these is an average country + icu combination for plotting
# # average_icu_id = all_smooth_effects |> 
# #   dplyr::filter(grepl("_id", .smooth)) |> 
# #   dplyr::summarise(
# #     .by = c(icu_id), RI = sum(abs(.estimate))
# #   ) |> 
# #   dplyr::arrange(RI) |> 
# #   dplyr::pull(icu_id) |> 
# #   head(1) 




# # quantiles <- c(0.05, 0.25, 0.5, 0.75, 0.95)
# # n_days_d1_4 <- 1:3

# # ref_year <- "2011"
# # ref_primary_diagnosis <- unique(ped$primary_diagnosis)[[1]]

# # ndf <- pammtools::make_newdata(
# #   ped,
# #   icu_id = as.factor(27),
# #   transition = unique(transition),
# #   tend = unique(tend),
# #   # completed_mv_duration = quantile(completed_mv_duration, prob = quantiles),
# #   completed_mv_duration = ped |> 
# #     dplyr::filter(completed_mv_duration != 0)  |> 
# #     dplyr::summarise(completed_mv_duration = quantile(completed_mv_duration, prob = quantiles)) |> 
# #     dplyr::pull(completed_mv_duration),
# #   n_days_oral_nutrition_d1_4 = as.factor(1), # n_days_d1_4,
# #   n_days_low_protein_intake_d1_4 = as.factor(1), # n_days_d1_4,
# #   n_days_low_calorie_intake_d1_4 = as.factor(1), # n_days_d1_4,
# #   n_days_propofol_d1_4 = as.factor(1), # n_days_d1_4,
# #   # apache_score = mean(ped$apache_score),
# #   # age = mean(ped$age),
# #   # bmi = mean(ped$bmi),
# #   # Categoricals
# #   year = as.factor(ref_year),
# #   # year = unique(ped$year),
# #   # primary_diagnosis = unique(ped$primary_diagnosis),
# #   primary_diagnosis = ref_primary_diagnosis,
# #   admission_type = unique(admission_type),
# #   sex = unique(sex)
# # )



# # # TODO: Put this into a function
# # # Check also: https://adibender.github.io/pammtools/articles/multi-state.html
# # # TODO: Compare fit to AJ
# # # ## Plots
# # # mdl <- readRDS(file = "consulting05-2025-mv/code/models/dumps/discrete_time_model.Rds")
# # # mdl = baseline

# # # smooths = gratia::smooth_terms(mdl)
# # gratia::smooth_estimates(mdl, select = "icu_id", partial_match = TRUE) 
# # gratia::smooth_estimates(mdl, select = "country_id", partial_match = TRUE) 

# # ci_alpha <- 0.025

# # plot_df <- ndf |>
# #   # reduce ndf complexity for display and reduce calculation burden
# #   # dplyr::filter(
# #   # completed_mv_duration,
# #   # n_days_oral_nutrition_d1_4 == 0,
# #   # n_days_low_protein_intake_d1_4 == 0,
# #   # n_days_low_calorie_intake_d1_4  == 0,
# #   # n_days_propofol_d1_4  == 0,
# #   # apache_score
# #   # age
# #   # bmi
# #   # year == "2011",
# #   # admission_type
# #   # primary_diagnosis == "sepsis",
# #   # sex == "male"
# #   # ) |>
# #   # !! Group ndf by all categorical data BEFORE calculating values of interest
# #   dplyr::group_by(year, primary_diagnosis, admission_type, sex,  n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, completed_mv_duration, transition) |>
# #   dplyr::arrange(year, primary_diagnosis, admission_type, sex,  n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, completed_mv_duration, transition, tend) |>
# #   # Add values of interest
# #   # TODO: What level of confidence are these ci?
# #   pammtools::add_cumu_hazard(mdl, ci = TRUE) |>
# #   # Adding transition probabilities causes some problems. Also, the ci are odd anyway...
# #   pammtools::add_trans_prob(mdl, ci = TRUE) |>
# #   # NOTE: using add_hazard BEFORE add_cumu_hazard and add_trans_prob just breaks calculation. What??
# #   pammtools::add_hazard(mdl, ci = TRUE) |>
# #   dplyr::ungroup() |>
# #   dplyr::select(-transition_label) |> # These are not the ones we are looking for
# #   dplyr::left_join(
# #     patient_transitions |> dplyr::select(transition, transition_label) |> unique(),
# #     by = "transition"
# #   )

# # label_info <- ped |>
# #   dplyr::summarise(
# #     .by = c(transition_label, transition),
# #     n = dplyr::n(),
# #     events = sum(ped_status),
# #     ratio = events / n,
# #     edf_ratio = NA
# #   ) |>
# #   # Arrange by transition laben bc then order is as facet_grid applies it
# #   dplyr::arrange(transition_label)

# # # https://ggplot2.tidyverse.org/reference/labellers.html
# # global_labeller <- labeller(
# #   transition_label = ~ paste0(.x, "[", round(label_info$ratio, 3), "]")
# # )

# # # Hazard
# # haz = plot_df |>
# #   dplyr::filter(
# #     # Confounder-model-variables:
# #     # completed_mv_duration: numerical
# #     # n_days_oral_nutrition_d1_4: categorical
# #     n_days_oral_nutrition_d1_4 == 1,
# #     # n_days_low_protein_intake_d1_4: categorical
# #     n_days_low_protein_intake_d1_4 == 1,
# #     # n_days_low_calorie_intake_d1_4: categorical
# #     n_days_low_calorie_intake_d1_4 == 1,
# #     # n_days_propofol_d1_4: categorical
# #     n_days_propofol_d1_4 == 1,
# #     # apache_score: numerical
# #     # age: numerical
# #     # bmi: numerical
# #     # year: categorical
# #     year == "2011",
# #     # primary_diagnosis: categorical
# #     # primary_diagnosis == "sepsis",
# #     # admission_type: categorical
# #     # sex: categorical
# #     sex == "male"
# #   ) |>
# #   ggplot(aes(x = tend, color = as.factor(completed_mv_duration))) +
# #   geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
# #   geom_line(aes(y = hazard)) +
# #   # facet_grid(sex~transition_label, labeller = labeller(transition_label= ~paste0(.x, " [", round(n_events$ratio, 2) ,"]")))
# #   facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
# # ggsave(
# #   filename = paste0(plot_dir, "haz.png"), 
# #   plot = haz,
# #   device   = ragg::agg_png,   # high-quality rasterizer
# #   width    = 12,              # inches (make this larger for more panels)
# #   height   = 8,               # inches
# #   units    = "in",
# #   dpi      = 400              # 300–600 is typical for print
# # )

# # # Cumu Hazard
# # cumhaz = plot_df |>
# #   dplyr::filter(
# #     # Confounder-model-variables:
# #     # completed_mv_duration: numerical
# #     # n_days_oral_nutrition_d1_4: categorical
# #     n_days_oral_nutrition_d1_4 == 1,
# #     # n_days_low_protein_intake_d1_4: categorical
# #     n_days_low_protein_intake_d1_4 == 1,
# #     # n_days_low_calorie_intake_d1_4: categorical
# #     n_days_low_calorie_intake_d1_4 == 1,
# #     # n_days_propofol_d1_4: categorical
# #     n_days_propofol_d1_4 == 1,
# #     # apache_score: numerical
# #     # age: numerical
# #     # bmi: numerical
# #     # year: categorical
# #     year == "2011",
# #     # primary_diagnosis: categorical
# #     # primary_diagnosis == "sepsis",
# #     # admission_type: categorical
# #     # sex: categorical
# #     sex == "male"
# #   ) |>

# #   ggplot(aes(x = tend, color = as.factor(completed_mv_duration))) +
# #   geom_ribbon(aes(ymax = cumu_upper, ymin = cumu_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
# #   geom_line(aes(y = cumu_hazard)) +
# #   # facet_grid(admission_type ~ transition_label, labeller = global_labeller, scale = "free")
# #   facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
# # ggsave(
# #   filename = paste0(plot_dir, "cumhaz.png"), 
# #   plot = cumhaz,
# #   device   = ragg::agg_png,   # high-quality rasterizer
# #   width    = 12,              # inches (make this larger for more panels)
# #   height   = 8,               # inches
# #   units    = "in",
# #   dpi      = 400              # 300–600 is typical for print
# # )

# # # Transition Probabilities
# # # WHAT is going on???
# # plot_df |>
# #   dplyr::filter(trans_upper < trans_prob) |>
# #   dplyr::summarise(.by = c(trans_lower, trans_prob, trans_upper))
# # ## ---
# # transprobs = plot_df |>
# #   # categorical Variables:
# #   dplyr::filter(
# #     # Confounder-model-variables:
# #     # completed_mv_duration: numerical
# #     # n_days_oral_nutrition_d1_4: categorical
# #     n_days_oral_nutrition_d1_4 == 1,
# #     # n_days_low_protein_intake_d1_4: categorical
# #     n_days_low_protein_intake_d1_4 == 1,
# #     # n_days_low_calorie_intake_d1_4: categorical
# #     n_days_low_calorie_intake_d1_4 == 1,
# #     # n_days_propofol_d1_4: categorical
# #     n_days_propofol_d1_4 == 1,
# #     # apache_score: numerical
# #     # age: numerical
# #     # bmi: numerical
# #     # year: categorical
# #     year == "2011",
# #     # primary_diagnosis: categorical
# #     # primary_diagnosis == "sepsis",
# #     # admission_type: categorical
# #     # sex: categorical
# #     sex == "male"
# #   ) |>
# #   ggplot(aes(x = tend, color = as.factor(completed_mv_duration))) +
# #   # geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
# #   geom_line(aes(y = trans_prob)) +
# #   # facet_grid(admission_type ~ transition_label, labeller = global_labeller)
# #   # facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
# #   facet_wrap(~transition_label, labeller = global_labeller, ncol = 3)
# # ggsave(
# #   filename = paste0(plot_dir, "transprobs.png"), 
# #   plot = transprobs,
# #   device   = ragg::agg_png,   # high-quality rasterizer
# #   width    = 12,              # inches (make this larger for more panels)
# #   height   = 8,               # inches
# #   units    = "in",
# #   dpi      = 400              # 300–600 is typical for print
# # )

# # # (S06)
# # # pammtools::gg_re(mdl)
# # # Takes quite some time:
# # # GGally::ggpairs(patient |> dplyr::select(age, bmi, apache_score))

# # # TODO: Write Code to fit an array of different models over night. This takes ages... wtf
# # # And create ndf / plot df right away cause that takes ages as well and is pretty damn large, too
# # # Also, save some model diagnostics (schoenfeld?) or IC value somewhere
# # # --> Need to evaluate schoenfeld based on fitted model, too...







# ####### Conditional hazards
# ndf_conditional <- pammtools::make_newdata(
#   ped,
#   icu_id = unique(ped$icu),
#   transition = unique(transition),
#   completed_mv_duration = unique(ped$completed_mv_duration)
# ) |> 
#   # Following variables are actually wrong or disrupt the data
#   dplyr::select(-transition_label, -has_completed_mv) |> 
#   dplyr::mutate(
#     trans_1_4 = as.numeric(transition == "1->4"),
#     trans_1_5 = as.numeric(transition == "1->5"),
#     trans_2_1 = as.numeric(transition == "2->1"),
#     trans_2_5 = as.numeric(transition == "2->5")
#   )

# ndf_conditional$pred = predict(mdl, newdata = ndf_conditional, type = "response")
# ggplot(ndf_conditional, aes(x = completed_mv_duration, y = pred)) + 
#   geom_line(aes(group = icu_id)) + 
#   facet_wrap(~transition) + 
#   ylim(c(0, 1))

# ggplot(ped, aes(x = apache_score, y = ped_status)) + 
#   geom_point() + 
#   facet_wrap(~transition)
# GGally::ggpairs(patient_long |> dplyr::filter(!event_type %in% c("mv_start", "icu_admission")) |> dplyr::select(time, completed_mv_duration, year, sex, admission_type, primary_diagnosis, event_type) |> unique())

# patient_long |> 
#   dplyr::filter(!event_type %in% c("mv_start", "icu_admission")) |> 
#   ggplot(aes(x = completed_mv_duration, color = primary_diagnosis)) + 
#   geom_boxplot(aes(y = time)) + 
#   facet_wrap(~event_type)

# patient_long |> 
#   dplyr::filter(!event_type %in% c("mv_start", "icu_admission")) |> 
#   dplyr::summarise(.by = c(event_type, primary_diagnosis), median_mv = median(completed_mv_duration), n = dplyr::n())

# Person with largest hazard: 
# ped_test = ped
# ped_test$pred = predict(mdl, newdata = ped, type = "response")
# ped_test |> 
#   dplyr::summarise(
#     .by = transition,
#     max_hazard = max(pred),
#     icu_id = icu_id[which.max(pred)],
#     country_id = country_id[which.max(pred)]
#   )


# # Plots based on averages and references
# plot_usual_df <- ndf_usual |>
#   dplyr::group_by(year, primary_diagnosis, admission_type, sex,  n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, completed_mv_duration, transition) |>
#   dplyr::arrange(year, primary_diagnosis, admission_type, sex,  n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, completed_mv_duration, transition, tend) |>
#   # Add values of interest
#   # TODO: What level of confidence are these ci?
#   pammtools::add_cumu_hazard(mdl, ci = TRUE) |>
#   # Adding transition probabilities causes some problems. Also, the ci are odd anyway...
#   pammtools::add_trans_prob(mdl, ci = TRUE) |>
#   # NOTE: using add_hazard BEFORE add_cumu_hazard and add_trans_prob just breaks calculation. What??
#   pammtools::add_hazard(mdl, ci = TRUE) |>
#   dplyr::ungroup() |>
#   dplyr::left_join(
#     patient_transitions |> dplyr::select(transition, transition_label) |> unique(),
#     by = "transition"
#   )
# saveRDS(plot_usual_df, paste0(plot_dir, "plot_usual_df.Rds"))
# plot_usual_df = readRDS(paste0(plot_dir, "plot_usual_df.Rds"))
# Conservative calculation of FE, i.e. 
  # 1 + p + 2 within every transition
  # 1 for Intercept (not modelled for every transition, but conservative, so I just do)
  # 2 for the two (counrty and icu) variances estimated
  # Where p contains: 
    # Number of transition specific estimates; use EDFs for smooth terms
    # Number of global estimates in model (like year)   
  # --> Thus "conservative"


###### Plotting for presentation
## States in the order you want on the x-axis
states <- c("ICU: MV", "ICU: No MV", "Hospital", "Hospital Discharge", "Death")

## Color palette for the states
state_cols <- c(
  "ICU: MV"            = "#d7191c",
  "ICU: No MV"         = "#2c7bb6",
  "Hospital"           = "#fdae61",
  "Hospital Discharge" = "#abdda4",
  "Death"              = "#313695"
)

## A small theme helper to mimic the style of your figure
state_theme <- theme_minimal(base_size = 14) +
  theme(
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    axis.title.x     = element_text(margin = margin(t = 8)),
    axis.title.y     = element_text(margin = margin(r = 8))
  )

# -------------------------------------------------------------------
# 1) Plot with bars only for ICU: MV and ICU: No MV
# -------------------------------------------------------------------

values1 <- c(0.40, 0.60, 0, 0, 0)   # example numbers (probabilities or counts)

df1 <- data.frame(
  state = factor(states, levels = states),
  value = values1
)

p1 <- ggplot(df1, aes(x = state, y = value, fill = state)) +
  geom_col(width = 0.7) +
  theme(
    panel.grid = element_blank(),   # remove all gridlines
    axis.ticks.y = element_blank(), # remove y-axis ticks
    axis.title.y = element_blank(), # remove y-axis ticks
    axis.text.y  = element_blank(),  # remove y-axis tick labels
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  ) + 
  scale_fill_manual(values = state_cols, guide = "none") +
  labs(
    x = NULL,
    y = NULL
  ) +
  ylim(0, max(values1) * 1.2) +
  theme_minimal()

p1 = p1+ labs(y = NULL) +
  theme_minimal(base_size = 14) +
  theme(
    # remove all y-axis info
    axis.title.y = element_blank(),
    axis.text.y  = element_blank(),
    axis.ticks.y = element_blank(),

    # make x labels larger & bold
    axis.text.x  = element_text(size = 16)
  )
ggsave(
  filename = paste0(plot_dir, "inital_state_occu.png"), 
  plot = p1,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)


# -------------------------------------------------------------------
# 2) Randomise the numbers in each bar and plot again
# -------------------------------------------------------------------

set.seed(123)  # for reproducibility
values2 <- runif(length(states), min = 0, max = 1)
values2 <- values2 / sum(values2)          # normalise to sum to 1 (optional)

df2 <- data.frame(
  state = factor(states, levels = states),
  value = values2
)

p2 <- ggplot(df2, aes(x = state, y = value, fill = state)) +
  geom_col(width = 0.7) +
  theme(
    panel.grid = element_blank(),   # remove all gridlines
    axis.ticks.y = element_blank(), # remove y-axis ticks
    axis.title.y = element_blank(), # remove y-axis ticks
    axis.text.y  = element_blank(),  # remove y-axis tick labels
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  ) + 
  scale_fill_manual(values = state_cols, guide = "none") +
  labs(
    x = NULL,
    y = NULL
  ) +
  ylim(0, max(values1) * 1.2) +
  theme_minimal()

p2 = p2 + 
  labs(y = NULL) +
  theme_minimal(base_size = 14) +
  theme(
    # remove all y-axis info
    axis.title.y = element_blank(),
    axis.text.y  = element_blank(),
    axis.ticks.y = element_blank(),

    # make x labels larger & bold
    axis.text.x  = element_text(size = 16)
  )


ggsave(
  filename = paste0(plot_dir, "later_state_occu.png"), 
  plot = p2,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)




library(ggplot2)

# Toy follow-up times for two subjects
d <- data.frame(
  id      = factor(c("ID 1", "ID 2"), levels = c("ID 1", "ID 2")),
  t_start = 0,
  t_end   = c(8, 15)   # ID 1 ends at 8, ID 2 at 14
)

censoring = ggplot(d, aes(y = id)) +
  # vertical lines for start / end of study (now black;
  # "End study" moved to 14 to cross upper line)
  geom_vline(xintercept = 0,  colour = "black", linewidth = 1) +
  geom_vline(xintercept = 15, colour = "black", linewidth = 1) +

  # subject follow-up segments, upper red, lower green
  geom_segment(aes(x = t_start, xend = t_end, yend = id, colour = id),
               linewidth = 2, lineend = "round") +
  geom_point(aes(x = t_end, colour = id), size = 3) +
  scale_colour_manual(
    values = c("ID 1" = "darkgreen", "ID 2" = "red3"),
    guide = "none"
  ) +


  # axis labels and limits (keep grid lines, only end ticks labelled)
  scale_x_continuous(
    "Days after ICU admission",
    limits = c(0, 20),
    breaks = c(0, 5, 10, 15, 20),
    labels = c("Study Start", "", "", "Study End", "")
  ) +
  labs(y = "Subjects", title = "Censoring example") +

  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_line(colour = "black", linewidth = 0.5),
    panel.grid.major.x = element_line(colour = "grey85", linewidth = 0.4),
    panel.grid.minor   = element_blank(),
    axis.title.x       = element_text(margin = margin(t = 8)),
    axis.title.y       = element_text(margin = margin(r = 8)),
    axis.text          = element_text(colour = "black")
  ) + 
  plot_settings
ggsave(
  filename = paste0(plot_dir, "censoring.png"), 
  plot = censoring,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

