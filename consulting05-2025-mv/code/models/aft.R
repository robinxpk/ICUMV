library(survival)
library(flexsurv)
library(lattice)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

patient = readRDS("consulting05-2025-mv/data/patient.Rds") 
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions = create_model_df(patient_long)
patient_transitions = patient_transitions |> dplyr::select(study_id, tstart, tstop, transition, age, sex)

patient_transitions = patient_transitions |> dplyr::mutate(transition = as.factor(transition))

# TODO: apparently AFT not possible for multi-state with survreg??
flexsurvreg(Surv(tstop, transition) ~ 1, data = patient_transitions, dist = "weibull")
flexsurvreg(Surv(tstart, tstop, transition) ~ 1, data = patient_transitions, dist = "weibull")
aft = flexsurvreg(
    formula = Surv(
        time=tstart,
        time2=tstop,
        event=transition,
        type='mstate'
    ) ~ 1,
    data = patient_transitions,
    dist = 'weibull'
)

