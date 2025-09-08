# cf. S11-machine-learning-mlr3
library(mlr3)
library(mlr3proba) # for Tasks, Learners and measures for survival analysis
library(mlr3learners) # for ranger: doesn't use as much memory as randomForestSRC
library(mlr3extralearners) # further learners, e.g. randomForestSRC, surv.ranger
library(mlr3viz)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")


patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_long = patient_long |> dplyr::mutate(
    status = dplyr::case_when(
        censored ~ 0,
        event_type == 'hospital_admission' ~ 1,
        event_type == 'icu_admission' ~ 2,
        event_type == 'mv_start' ~ 3,
        event_type == 'mv_discontinued' ~ 4,
        event_type == 'icu_discharge' ~ 5,
        event_type == 'hospital_discharge' ~ 6,
        event_type == 'death' ~ 7,
        TRUE ~ -1  # if any observation is negative, the logic breaks -> this is intended behaviour here, as there shouldn't be any cases in this line
    )
)
tsk_icu = TaskCompRisks$new(
    'icu',
    backend = patient_long,
    time = 'time',
    event = 'status'
)


lrn_km <- lrn("surv.kaplan")
lrn_cox <- lrn("surv.coxph")
lrn_ranger <- lrn("surv.ranger")
lrns_list <- list(lrn_km, lrn_cox, lrn_ranger)


set.seed(22311527)
rsmp_rcv <- rsmp("repeated_cv", folds = 4, repeats = 5)

# get (single-state) survival learners
mlr_learners$mget(mlr_learners$keys("^surv"))
msr_ibs <- msr("surv.graf")
msr_c <- msr("surv.cindex")

# get (multi-state) survival learners
mlr_learners$mget(mlr_learners$keys("^cmprsk"))
# only AJ available... prioritise "traditional" models first

bmr_grd <- benchmark_grid(
    task = tsk_icu,
    learner = lrns_list,
    resampling = rsmp_rcv)
bmr <- benchmark(bmr_grd)
