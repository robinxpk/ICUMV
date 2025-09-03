library(survival)
library(lattice)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

patient = readRDS("consulting05-2025-mv/data/patient.Rds") 
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions = create_model_df(patient_long)
patient_transitions = patient_transitions |> dplyr::select(study_id, tstart, tstop, transition, age, sex)

patient_transitions = patient_transitions |> dplyr::mutate(transition = as.factor(transition))

# TODO: klären mit Wolfgang, wie mit diesen Cases umgegangen werden soll
patient_transitions = patient_transitions |> dplyr::filter(tstart <= tstop)

# cf. https://stats.stackexchange.com/questions/548018/multi-state-cox-models-different-formulas-for-different-transitions
cph = coxph(
    formula = Surv(
        time=tstart,
        time2=tstop,
        event=transition,
        type='mstate'
    ) ~ age,# + strata(sex),
    data = patient_transitions,
    id = study_id
)

summary(cph)
print(cph)  # explains state mapping

sf = survfit(cph, newdata=patient_transitions)
plot(sf)


# Diagnostics