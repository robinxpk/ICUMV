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

distinct_transitions = patient_transitions |> dplyr::distinct(from, to) |> dplyr::rename(  # renaming is necessary to avoid conflicts with names in filter inside pmap clause
    .from = from,
    .to = to
)

# TODO: same as in AFT, ensure "cens" transitions / to-states are handled properly, currently if they were to occur, they would create a new model
tasks_icu = distinct_transitions |> purrr::pmap(function(.from, .to) {
    TaskSurv$new(
        paste('icu', .from, .to),
        backend = patient_transitions |> dplyr::filter(from == .from, to == .to) |> dplyr::mutate(
            status = dplyr::case_when(
                censored ~ 0,
                TRUE ~ 1
            )
        ),
        # TODO: same as in AFT, find out if this should instead use 'sojourn time', i.e. the time condition upon entering the state, currently this is the time since absolute origin
        #       this would then instead be tstop - tstart
        #       -> competing risk should use tstart, tstop, cf. slideset 10, slide 12
        #       -> multi state should use tstop-ststart, cf. slideset 14 slide 6
        time = 'tstop',
        event = 'status'
    )
})








# create numerical transition column (necessary for competing risk task)
transitions = sort(unique(c(patient_transitions$transition)))
transition_id = setNames(seq_along(transitions), transitions)
transition_id_inv <- setNames(names(transition_id), transition_id)
patient_transitions = patient_transitions |> dplyr::mutate(
    transition_num = dplyr::case_when(
        censored ~ 0,
        TRUE ~ transition_id[transition]
    )
)

# use competing risk task for multi-state wrapper model, should work perfectly fine as it allows multiple events
# instead creating a custom multi-state task to internally separate tasks into per-transition single-state survival tasks
#   would be too much effort when the separation can also be done inside the multi-state learning wrapper with
#   less effort and minimal computational overhead for our use-case
tsk_cmpr_icu = TaskCompRisks$new(
    'icu',
    backend = patient_transitions,
    # TODO: same as in AFT, find out if this should instead use 'sojourn time', i.e. the time condition upon entering the state, currently this is the time since absolute origin
    #       this would then instead be tstop - tstart
    time = 'tstop',
    event = 'transition_num'
)

tsk_cmpr_icu$unique_events()  # only 7 events, despite 'distinct_transitions' containing 8
patient_transitions |> dplyr::count(transition_num)  # transition 7 ('mv:yes -> hospital') never occurs (i.e. is always censored)
# -> makes sense, all good



# TODO: split competing risk task received in here into per-transition single-state survival tasks like for 'tasks_icu' variable
# adapted from AJ source R6 implementation, cf. https://mlr3proba.mlr-org.com/reference/mlr_learners_cmprsk.aalen.html and https://github.com/mlr-org/mlr3proba/blob/main/R/LearnerCompRisksAalenJohansen.R
LearnerMultiStateWrapper = R6Class("LearnerMultiStateWrapper",
    inherit = LearnerCompRisks,
    public = list(
        #' @description
        #' Creates a new instance of this [R6][R6::R6Class] class.
        initialize = function() {
            param_set = paradox::ps(
                model = paradox::p_lgl(default = FALSE, tags = "train")
            )

            super$initialize(
                id = "ms.wrap",
                param_set = param_set,
                predict_types = "cif",  # TODO: needs to be cif per assertion, but technically multi-state doesn't just return a single cif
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
            # TODOs
            # (1) split task into per-transition tasks
            # (2) fit 1 model per now single-state task

            # (1)
            transitions_uncens = tsk_cmpr_icu$clone()$select('transition')$data() |> dplyr::select(
                transition,
                transition_num
            ) |> dplyr::filter(transition_num > 0) |> unique() |> dplyr::rename(
                .transition = transition,
                .transition_num = transition_num
            )

            # TODO: same as in AFT, ensure "cens" transitions / to-states are handled properly, currently if they were to occur, they would create a new model
            tasks_icu_uncens = transitions_uncens |> purrr::pmap(function(.transition, .transition_num) {
                TaskSurv$new(
                    paste('icu', .transition_num, .transition),
                    backend = tsk_cmpr_icu$clone()$data() |> dplyr::filter(transition_num == .transition_num) |> dplyr::mutate(
                        status = dplyr::case_when(
                            censored ~ 0,
                            TRUE ~ 1
                        )
                    ),
                    # TODO: same as in AFT, find out if this should instead use 'sojourn time', i.e. the time condition upon entering the state, currently this is the time since absolute origin
                    #       this would then instead be tstop - tstart
                    #       -> competing risk should use tstart, tstop, cf. slideset 10, slide 12
                    #       -> multi state should use tstop-ststart, cf. slideset 14 slide 6
                    time = 'tstop',
                    event = 'status'
                )
            })

            # TODO: continue here



            # old:
            # pv = self$param_set$get_values(tags = "train")
            # pv$weights = private$.get_weights(task)

            # invoke(survival::survfit,
            #     formula = task$formula(1),
            #     data = task$data(cols = task$target_names),
            #     .args = pv)
        },

        .predict = function(task) {
            trans_mat = self$model$pstate
            trans_mat = trans_mat[, -1] # remove (s0) => prob of staying censored (state 0)

            times = self$model$time # unique train set time points
            n_obs = task$nrow # number of test observations
            cif_list = stats::setNames(vector("list", ncol(trans_mat)), colnames(trans_mat))

            for (i in seq_along(cif_list)) {
                cif_list[[i]] = matrix(
                    data = rep(trans_mat[, i], times = n_obs),
                    nrow = n_obs,
                    byrow = TRUE,
                    dimnames = list(NULL, times)
                )
            }

            list(cif = cif_list)
        }
    )
)

mlr3::mlr_learners$add("ms.wrap", LearnerMultiStateWrapper)


lrn = lrn("ms.wrap")
lrn$train(tsk_cmpr_icu) |> View()

