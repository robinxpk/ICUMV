# nohup R CMD BATCH ./consulting05-2025-mv/code/models/sensitivity_analysis/adverse_events.R &
# ID: 
library(ggplot2)
setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")
source("consulting05-2025-mv/code/load_data.R")
plot_dir = "consulting05-2025-mv/images/model_fit/"
mdl_dump_dir = "consulting05-2025-mv/code/models/dumps/"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long <- readRDS("consulting05-2025-mv/data/patient_long_pall_ex_2d.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )

# Goal: We would like to fit a model on lag-time
# i.e. fit a model on time - landmark --> we use time 0 = mv_start_time - landmark which is equal to lagged time
# Then, add transitions to death (no matter from which state) to appear from mv:yes if death takes place within landmark
# Because we then assume that the death is related to the exposre (i.e. time in state of potential adverse event)
hospital_state_idx = 1
mvno_state_idx = 2
mvyes_state_idx = 3
discharge_state_idx = 4
death_state_idx = 5
covariables = c(
    "year", 
    "apache_score", 
    "age", 
    "bmi",
    "n_days_oral_nutrition_d1_4",
    "n_days_low_protein_intake_d1_4",
    "n_days_low_calorie_intake_d1_4",
    "n_days_propofol_d1_4",
    "year",
    "primary_diagnosis",
    "admission_type",
    "sex",
    "country_id", 
    "icu_id"
)
landmarks = c(3, 5, 7)
subject_mv_start_time = patient_long |> dplyr::filter(event_type == "mv_start") |> dplyr::summarise(.by = study_id, mv_start_time = time)
patient_long = patient_long |> dplyr::left_join(by = "study_id", subject_mv_start_time) |> dplyr::mutate(time = time - mv_start_time)


for (landmark in landmarks){
  # For each patient, grab their mv start time to re-center all patients to have 0 as their start mv time
  patient_transitions = create_model_df(
      # Re-center all patients to have time == 0 when mv starts
      patient_long, 
      rename_mapping = list(
          "study_id" = "id", 
          "state" = "from",
          "next_state" = "to"
      ), 
      day_observation_starts = landmark
  ) 

  # Filter to only those patients being mv'd at this time
  # i.e. those patients that potentially experience adverse events
  adverse_event_ids = patient_transitions |> dplyr::filter(tstart == 0, from == mvyes_state_idx) |> dplyr::pull(id)
  adverse_event_df = patient_transitions |> dplyr::filter(id %in% adverse_event_ids)
  # NOTE: patient_transitions already contains counterfactula events
  # - Keep mv:yes -> mv:no transitions 
  # - If mv:no -> death <= mv:no_time + landmark (or hospital->death <= mv:no_time + landmark), keep this observation and frame it as mv:yes -> death
      # --> Just keep all death transitions that happen within mv:no + landmark start time

  ids_mvyes_death = adverse_event_df |> dplyr::filter(status == 1, from == mvyes_state_idx, to == death_state_idx) |> dplyr::pull(id)
  # Reduce remaining patients to those who have died at all
  ids_has_died = adverse_event_df |> dplyr::filter(status == 1, to == death_state_idx) |> dplyr::pull(id)
  ids_death_within_landmark = adverse_event_df |> 
      # Remove mv:yes->death for the following logic to be applicable:
      # - For each patient, grab the current mv:no time [bc the patient did not die during mv:yes, she/he has mv:no time]
      # - Use mv:no time + landmark for each patient who died to check if death took place within timeframe
      dplyr::filter(!id %in% ids_mvyes_death) |> 
      dplyr::filter(id %in% ids_has_died) |> 
      # Consider transitions after mv:yes and only those, that took place 
      dplyr::filter(status == 1, from != mvyes_state_idx) |> 
      # For each patient, identify exturbation time and death time
      dplyr::mutate(
          .by = id, 
          time_exturbation = min(tstart),
          time_death = max(tstop)
      ) |> 
      dplyr::select(id, tstart, tstop, transition, time_exturbation, time_death) |> 
      # Remove those patients that died after landmark extension of exturbation time
      dplyr::filter(time_death <= time_exturbation + landmark) |> 
      dplyr::pull(id)

  patients_to_replace = adverse_event_df |> 
      dplyr::filter(id %in% ids_death_within_landmark) |> 
      dplyr::select(id, tstart, tstop, dplyr::all_of(covariables)) |> 
      dplyr::summarise(
          .by = c(id, dplyr::all_of(covariables)), 
          tstart = 0, 
          # Maximum time per id is death time for sure as this is last event by design
          tstop = max(tstop), 
          status = 1
      ) 

  # For those patients who did not die (have the event of interest) within landmark time, grab times and censor
  patients_to_censor = adverse_event_df |> 
      dplyr::filter((!id %in% ids_mvyes_death), (!id %in% ids_death_within_landmark)) |> 
      dplyr::select(id, tstart, tstop, dplyr::all_of(covariables)) |> 
      dplyr::group_by(id) |> 
      dplyr::slice(1) |> 
      dplyr::ungroup() |> 
      dplyr::mutate(status = 0) 


  # Join result for single event analysis
  # 1) Patients who died during mv:yes
  sana_df = adverse_event_df |> 
      dplyr::filter(id %in% ids_mvyes_death, status == 1) |> 
      dplyr::select(id, tstart, tstop, dplyr::all_of(covariables)) |> 
      dplyr::mutate(status = 1) |> 
      # 2) Patients who died during mv:no time + landmark
      dplyr::bind_rows(patients_to_replace) |> 
      # 3) Censored patients, i.e. those who did not die
      dplyr::bind_rows(patients_to_censor) |> 
      dplyr::arrange(id) |> 
      dplyr::mutate(
          from = mvyes_state_idx, 
          to = death_state_idx, 
          transition = paste0(mvyes_state_idx, "->", death_state_idx),
          transition_label = "mv:yes->death"
      )

  ped = create_ped_data(sana_df |> dplyr::mutate(completed_mv_duration = 0)) |> dplyr::select(-completed_mv_duration)

  mdl <- mgcv::bam(
      ped_status ~ 
          # --- Time main effect (per transition)
          s(tend, bs = "cr", k = 5) +

          # s(apache_score, by = transition, bs = "ts", k = 10) 
          s(apache_score, bs = "cr", k = 5) + 
          s(age,          bs = "cr", k = 5) +
          s(bmi,          bs = "cr", k = 5) +

          # --- Early nutrition summary (numeric, parametric to start)
          n_days_oral_nutrition_d1_4      +  
          n_days_low_protein_intake_d1_4  +  
          n_days_low_calorie_intake_d1_4  +  
          n_days_propofol_d1_4            +  

          # --- Categorical covariates
          year                  +  
          primary_diagnosis     +  
          admission_type        +  
          sex                   ,
      family   = binomial(),          
      discrete = TRUE,
      # select = TRUE, 
      method   = "fREML",
      data     = ped 
  )
  saveRDS(mdl, file = paste0(mdl_dump_dir, "mdl_", landmark, ".Rds"))
}

mdls = lapply(
  landmarks,
  function(landmark) readRDS(paste0(paste0(mdl_dump_dir, "mdl_", landmark, ".Rds")))
)
for (i in seq(length(mdls))){
  mdls[[i]]$landmark = landmarks[i]
}


get_time_smooth = function(mdl, smooth_label = "tend") {
  dat = mdl$model  # underlying model frame; or use the ped you fitted on
  
  # grid of time for this landmark model
  t_seq = seq(0, 50, length.out = 200)
  
  # build reference newdata, using first row as template
  ref <- dat[1, , drop = FALSE]
  
  nd <- ref[rep(1, length(t_seq)), ]
  nd$tend <- t_seq
  
  # get smooth estimates for s(tend)
  se = gratia::smooth_estimates(mdl, smooth = smooth_label, newdata = nd, partial_match = TRUE)
  # se will contain columns: smooth, x (tend), est, se, lower, upper, etc.
  
  return(se)
}




time_smooths <- purrr::imap(mdls, ~ {
  sm <- get_time_smooth(.x, smooth_label = "tend")
  sm$landmark <- .x$landmark   # name of the model: lm05, lm10, ...
  sm$n = .x$model |> nrow()
  sm
}) |> 
  dplyr::bind_rows() |> 
  dplyr::mutate(time = tend + landmark) |> 
  dplyr::mutate(lower = .estimate - 1.96 * .se, upper = .estimate + 1.96* .se) |> 
  dplyr::mutate(group = as.factor(paste0("l: ", landmark, "-n: ", n)))

ggplot(time_smooths, aes(x = time, group = group)) + 
  geom_ribbon(aes(ymin = lower, ymax = upper, fill = group), alpha = 0.1) + 
  geom_line(aes(y = .estimate, color = group))





surv <- purrr::imap(mdls, ~ {
  time = seq(from = 1, to = 60 - .x$landmark, by = 1) 
  browser()
  list(
    time = ndf$tend,
    landmark = .x$landmark, 
    n = .x$model |> nrow(), 
    hazard = predict(
      .x, 
      type = "response", 
      newdata = 
        pammtools::make_newdata(
          ped, 
          tend = time
        ) 
    )
  )
}) |> 
  dplyr::bind_rows() |> 
  dplyr::arrange(landmark, time) |> 
  dplyr::mutate(surv_at_t = 1 - hazard) |> 
  dplyr::mutate(
    .by = landmark,  
    survival = cumprod(surv_at_t)
  ) |> 
  dplyr::mutate(time = time + landmark)

ggplot(surv, aes(x = time, y = survival, color = as.factor(landmark))) + 
  geom_line()


