# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/load_data.R")
source("consulting05-2025-mv/code/models/function.R")
adv_event_get_model = function(form, data){
    mdl = mgcv::bam(
        # For now, use baselinemodel
        formula = form, 
        discrete = TRUE,
        select = TRUE,
        gamma = log(nrow(ped)) / 2, 
        family = binomial(),
        # Gompertz:
        # family = binomial(link = "cloglog"),
        data = data,
        method = "fREML"
    )
    return(mdl)
}
# Create data without truncation of time spent in ICU
load_data(mindays_surv = 0, mindays_icu = 0)
# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient <- readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
# Overwrite patient and patient_long to be usual data for main model
load_data()

patient_transitions <- create_model_df(patient_long, day_observation_starts = 1)
ped <- create_ped_data(patient_transitions)

### Context 
## Medical
# Death during MV either by: 
# - underlying pathology that requires life-sustaining MV but is resistant to causal therapy 
# >>> Illness so severe that patients die within few days 
# - the adverse effects of MV itself (VAP, VILI) --> Leads to death within few days 
# >>> Patients die because of problems caused by the ventilator itself, like a ventilator-related lung injury or a pneumonia that develops while on the machine. These complications usually take longer to show up.
# To account for this bias: Use time window of 5 days to analyse predictors of the MV -> death transition. 
# >>> If we just lump all deaths together, we might mix two very different stories: quick deaths from the original illness and later deaths from ventilator complications. That would bias any analysis of “what predicts death while on MV.”
# NOTE: 5 days appears to be the minimum amount of time required for the adverse effects of MV-associated pathologies to be seen.
threshold_day = 5
threshold_time = threshold_day - 1 # Because time starts at 0
## Statistical
# We are interesting in MV -> death and the bias: 
# >>> Check if factors associated with dying on MV still hold when you focus on the time period where ventilator-related harms could realistically be the cause.
# >>> Limit the influence of very-early deaths driven by the underlying disease, so the analysis is less biased toward “sicker-at-baseline” patients.
# >>> If a predio remains important after day 5, it’s more consistent with risks tied to being on the ventilator (or prolonged critical illness) rather than the initial disease blow.
## NOTE: 
# !! Keep in mind that we moved time 0 to be day 4 !!
# Five days is a pragmatic cutoff; results could be re-checked with 4 or 7 days to see if conclusions change.
# Not a prove of cause, just getting a cleaner signal about which factors matter once MV-related complications could plausibly occur.


### Code
# Reduce multistate to CR because we are only interested in transition FROM mv:yes
cr = ped |> dplyr::filter(startsWith(as.character(transition_label), "mv:yes")) |> 
    dplyr::mutate(transition_before_threshold =  threshold_time > max(tend) - min(tstart), .after = tend, .by = id) 
## Observed transitions in CR (i.e. number of transition per arrow in transition diag)
# Suggests: We only have 3 people dying before day 5:
#       Based on this data, we cannot quantify a potential bias before and after day 5
cr |> 
    dplyr::summarise(
        .by = c(transition_label, transition_before_threshold), 
        events = sum(ped_status),
        n = dplyr::n()
    )
# Here a more detailled look on when and how many people received MV for how long until mv:no or death took place
# patient_long |> dplyr::filter(event_type == "mv_start") |> dplyr::summarise(.by = time, n = dplyr::n())  # ID with tstart > 1: cr |> dplyr::filter(id == "2007_10711")
cr |> 
    dplyr::summarise(.by = id, mv_start_time = min(tstart), event_time = max(tend)) |> 
    dplyr::summarise(.by = c(mv_start_time, event_time), n = dplyr::n()) |> 
    dplyr::arrange(mv_start_time, event_time)
    # dplyr::mutate(censored = event_time == 60) |> 
    # dplyr::summarise(.by = c(mv_start_time, censored), n = sum(n)) |> 
    # dplyr::summarise(.by = censored, n = sum(n))
# This makes a sensitivity analysis for a split at day 5 actually so pointles...

## a) Fallback: Fit model with fix day5 cutoff
# NOTE: Remove completed_mv_duration from model bc only non-zero after MV. Exposure is tend! 
form_potential_bias = as.formula(
    ped_status ~ transition +
        s(tend, by = transition, bs = "cr") +
        n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 + 
        apache_score + age + bmi + 
        year + primary_diagnosis + admission_type + sex +
        s(icu_id, bs = "re")
)

form_unbiased = as.formula(
    ped_status ~ transition:transition_before_threshold +
        s(tend, by = transition_and_before_threshold, bs = "cr") +
        (n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4):transition_before_threshold + 
        (apache_score + age + bmi):transition_before_threshold + 
        (year + primary_diagnosis + admission_type + sex):transition_before_threshold +
        s(icu_id, bs = "re")
)


model_potential_bias = adv_event_get_model(form_potential_bias, data = cr)
summary(model_potential_bias)
model = adv_event_get_model(form_unbiased, data = cr |> dplyr::mutate(transition_and_before_threshold = paste0(transition, transition_before_threshold)))
