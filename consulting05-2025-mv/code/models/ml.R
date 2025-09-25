# cf. S11-machine-learning-mlr3
library(mlr3)
library(mlr3proba) # for Tasks, Learners and measures for survival analysis
library(mlr3learners) # for ranger: doesn't use as much memory as randomForestSRC
library(mlr3extralearners) # further learners, e.g. randomForestSRC, surv.ranger
library(mlr3viz)

library(R6)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")


patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions = create_model_df(patient_long)
patient_transitions = patient_transitions |> dplyr::mutate(
    from = state,
    to = next_state
) |> dplyr::select(
    study_id, tstart, tstop, from, to, transition, censored, age, sex
) |> dplyr::mutate_if(is.character, as.factor)

# create numerical transition column (necessary for competing risk task)
transitions = sort(unique(c(patient_transitions$transition)))
transition_id = setNames(seq_along(transitions), transitions)
transition_id_inv <- setNames(names(transition_id), transition_id)
patient_transitions = patient_transitions |> dplyr::mutate(transition_num = transition_id[transition])

# use competing risk task for multi-state wrapper model, should work perfectly fine as it allows multiple events
# instead creating a custom multi-state task to internally separate tasks into per-transition single-state survival tasks
#   would be too much effort when the separation can also be done inside the multi-state learning wrapper with
#   less effort and minimal computational overhead for our use-case
task_cr = TaskCompRisks$new(
    'icu',
    backend = patient_transitions,
    time = 'tstop',
    event = 'transition_num'
)




# multi-state model from per-transition single-state models
#   from-state j, K outgoing transitions j -> k with k = 1, ..., K
#   for each transition, fit "time-to-transition-to-k" model treating all other transitions as censored

# (0) fit models
transitions = task_cr$clone()$data() |> dplyr::select(
    transition,
    transition_num,
    from,
    to
) |> unique() |> dplyr::rename(
    .transition = transition,
    .transition_num = transition_num,
    .from = from,
    .to = to
) |> dplyr::arrange(.transition_num) |> dplyr::filter(
    # skip 'mv:yes -> hospital' for now as all of those constructed tasks have status 0 (i.e. no 'deaths' / transitions 'mv:yes -> hospital')
    # TODO: resolve
    .transition != 'mv:yes -> hospital'
)

tasks_per_transition = transitions |> purrr::pmap(function(.transition, .transition_num, .from, .to) {
    TaskSurv$new(
        paste('icu', .transition_num, .transition),
        backend = task_cr$clone()$data() |> dplyr::filter(from == .from) |> dplyr::mutate(
            status = dplyr::case_when(
                censored ~ 0,
                to != .to ~ 0,
                TRUE ~ 1
            )
        ),
        time = 'tstop',
        event = 'status'
    )
})
learners_per_transition = tasks_per_transition |> lapply(function(task_per_transition) {
    learner_per_transition = lrn(
        "surv.rfsrc",
        ntree = 2,
        id = task_per_transition$id
    )
    learner_per_transition$train(task_per_transition)
})
predictions_per_transition = seq_along(tasks_per_transition) |> lapply(
    function(idx, .learners, .tasks) .learners[[idx]]$predict(.tasks[[idx]]),
    .learners = learners_per_transition,
    .tasks = tasks_per_transition
)

names(tasks_per_transition) = transitions$.transition
names(learners_per_transition) = transitions$.transition
names(predictions_per_transition) = transitions$.transition


# (1) from each per-transition survival curve S_{jk}(t), recover cause-specific hazard
#   h_{jk}(t) = - d/dt log[S_{jk}(t)]
h_jk = function(j, k, t, i) {
    jk = paste(j, '->', k)
    if(any(grepl(jk, names(predictions_per_transition)))) unname(predictions_per_transition[[jk]]$distr[i]$hazard(t))
    else 0
}
h_jk('hospital', 'discharge', 3, 11628)
h_jk('hospital', 'discharge', 4, 11628)


# (2) overall exit hazard from state j
#   h_j(t) = h_{j1}(t) + h_{j2}(t) + ... + h_{jK}(t)
h_j = function(j, t, i) {
    h_jk_list = transitions |> dplyr::filter(.from == j) |> purrr::pmap(function(.transition, .transition_num, .from, .to) {
        h_jk(j, .to, t, i)
    })
    sum(unlist(h_jk_list))
}
h_j('hospital', 3, 11628)
h_j('hospital', 4, 11628)


H_jk = function(j, k, t, i) {
    jk = paste(j, '->', k)
    if(any(grepl(jk, names(predictions_per_transition)))) predictions_per_transition[[jk]]$distr[i]$cumHazard(t)
    else 0
}
H_jk('hospital', 'discharge', 4, 11628)

H_j = function(j, t, i) {
    H_jk_list = transitions |> dplyr::filter(.from == j) |> purrr::pmap(function(.transition, .transition_num, .from, .to) {
        H_jk(j, .to, t, i)
    })
    sum(unlist(H_jk_list))
}
H_j('hospital', 4, 11628)

# (3) probability density of making specific transition j -> k at time u, having been in state j at time 0
#   f_{jk}(u) = h_{jk}(u) exp[- int_0^u h_j(v) dv]
#             = h_{jk}(u) exp[- H_j(u)]
f_jk = function(j, k, t, i) {
    h_jk(j, k, t, i) * exp(- H_j(j, t, i))
}
f_jk('hospital', 'discharge', 4, 11628)


# sanity check: h = f / S
unname(predictions_per_transition[['hospital -> discharge']]$distr[11628]$hazard(4))  # h_jk
f_jk('hospital', 'discharge', 4, 11628) / unname(predictions_per_transition[['hospital -> discharge']]$distr[11628]$survival(4))  # f_jk / S_jk

# thus f = h * S
f_jk('hospital', 'discharge', 4, 11628)  # f_jk
unname(predictions_per_transition[['hospital -> discharge']]$distr[11628]$hazard(4)) * unname(predictions_per_transition[['hospital -> discharge']]$distr[11628]$survival(4))  # h_jk * S_jk

# -> equivalent: no need to go compute it manually, we can simply use h = f / S


# (4) transition probability j -> k in interval [s, t] (Markov assumption)
#   P_{jk}(s,t) = int_s^t[h_{jk}(u) exp[- int_s^u h_j(v) dv] du]
#   which reduces to usual CIF for j -> k for s = 0

# -> we don't even need (4) for now as we're primarily interested in hazards









































# adapted from AJ source R6 implementation, cf. https://mlr3proba.mlr-org.com/reference/mlr_learners_cmprsk.aalen.html and https://github.com/mlr-org/mlr3proba/blob/main/R/LearnerCompRisksAalenJohansen.R
LearnerMultiStateWrapper = R6Class("LearnerMultiStateWrapper",
    inherit = LearnerCompRisks,
    public = list(
        #' @description
        #' Stores a data.frame mapping of transition (character) and transition_num (integer) so that all internal
        #' functions (e.g. .train, .predict) map the same transitions to the same numbers
        transitions = NULL,  # necessary here so it can be accessed via self$transitions later, cf. https://stackoverflow.com/a/62332429

        #' @description
        #' Creates a new instance of this [R6][R6::R6Class] class.
        initialize = function() {
            param_set = paradox::ps(
                model = paradox::p_lgl(default = FALSE, tags = "train")
            )

            super$initialize(
                id = "ms.wrap",
                param_set = param_set,
                # TODO: update to 'haz' or smth, as that is what we want to predict for multi-state (transition hazards are
                #       readily available via functions for all model types we use), needs to be registered with new 'multi-state' task_type
                #       under mlr3::mlr_reflections$learner_predict_types so assertion at https://github.com/mlr-org/mlr3/blob/c594a5b266f3c109d2cdd01d1bb9dd8fcba892b1/R/Learner.R#L233 doesn't fail
                predict_types = "cif",  # can be left like this for now, not super clean but as long as it works for now it's fine
                feature_types = c("logical", "integer", "numeric", "factor"),
                properties = "weights",
                packages = "survival",
                label = "Wrapper multi-state estimator using per-transition single-state estimators",
                man = "mlr3proba::mlr_learners_ms.wrap"
            )
        }
    ),

    private = list(
        .train = function(task) {
            # (1) split (cr) train-task (!= predict-task) into per-transition (single-state survival) tasks
            self$transitions = task$clone()$select('transition')$data() |> dplyr::select(
                transition,
                transition_num
            ) |> unique() |> dplyr::rename(
                .transition = transition,
                .transition_num = transition_num
            ) |> dplyr::arrange(.transition_num)

            tasks_per_transition = self$transitions |> purrr::pmap(function(.transition, .transition_num) create_per_transition_single_state_task(task, .transition, .transition_num))

            # (2) fit 1 model per (now) single-state task
            learners_per_transition = tasks_per_transition |> lapply(function(task_per_transition) {
                learner_per_transition = lrn(
                    "surv.kaplan",  # TODO: switch to ML learner, in tests surv.ranger always ran in segfault error, hence KM estimator for now
                    id = task_per_transition$id
                )
                learner_per_transition$train(task_per_transition)
            })
            
            learners_per_transition
        },

        .predict = function(task) {
            # idea: split the task by 'from-states', then use the respective models to compute the cif
            #       use this later to compute the metrics (e.g. integrated Brier score) per 'from-state - to-state' transition

            # return format of learner$predict()$cif for competing risk task: list of cif matrices
            #       - list: 1 item per competing event (transition, all with same 'from-state')
            #       - matrix: cif: rows = all individuals, columns = time points
            #       -> also see below

            # planned return format for multi-state task: list of list of cif matrices
            #       - outer list: 1 item per 'from-state'
            #       - inner list: 1 item per 'competing event', i.e. transition from that 'from-state'
            #       - matrix: 'competing risk' cif, rows = all individuals of that 'from-state', columns = time points

            # -> return format needs to be somewhat overhauled, cf. as_prediction_data, PredictionData, etc., but overall idea remains

            
            # TODO: (0) assert that the predict-task has the same transitions as the train-task

            # (1) split (cr) predict-task (!= train-task) into per-transition (single-state survival) tasks
            tasks_per_transition = self$transitions |> purrr::pmap(function(.transition, .transition_num) create_per_transition_single_state_task(task, .transition, .transition_num))

            # (2) map tasks_per_transition + learners_per_transition against each other (by id)
            learners_per_transition = self$model

            # tasks_per_transition + learners_per_transition are in the same order anyway -> we can simply map them against each other like this
            ids <- vapply(tasks_per_transition, function(x) x$id, character(1))
            tasks_and_learners_per_transition <- data.frame(
                .id   = ids,
                .task = I(tasks_per_transition),
                .learner = I(learners_per_transition)
            )
            print(tasks_and_learners_per_transition)

            # (3) still (to be sure), assert that the ids in tasks_and_learners_per_transition align (even though they should)
            assertthat::assert_that(
                all(tasks_and_learners_per_transition |> purrr::pmap(function(.id, .task, .learner) {.id == .task$id && .id == .learner$id})),
                msg = 'ids of tasks_per_transition and learners_per_transition do not match.')

            # (4) create a prediction for each row with its corresponding learner
            predictions = tasks_and_learners_per_transition |> purrr::pmap(function(.id, .task, .learner) {
                .learner$predict(.task)
            })
            
            # TODO: currently we get an error that function 'as_prediction_data' doesn't know how to handle 'predictions'
            #       run ?as_prediction_data, read up on it, PredictionData, and Prediction objects
            #       then create respective objects for our prediction type
            predictions
        }
    )
)

mlr3::mlr_learners$add("ms.wrap", LearnerMultiStateWrapper)


learner = lrn("ms.wrap")
learner$train(task_cr)

learner$model

predictions = learner$predict(task_cr)







# test per-transition single-state
task = create_per_transition_single_state_task(task_cr, 'mv:yes -> hospital', 7)
learner = lrn("surv.kaplan", id = task$id)
learner$train(task)
preds = learner$predict(task)
preds
preds$distr[1:3]$survival(57)  # probability of observations 1-3 being alive at t = 57





# competing risk cif return, cf. https://mlr3proba.mlr-org.com/reference/PredictionCompRisks.html#ref-examples
task = tsk("pbc")
learner = lrn("cmprsk.aalen")
part = partition(task)
p = learner$train(task, part$train)$predict(task, part$test)
p

names(p$cif)

p$cif[["1"]][1:5,1:20]
