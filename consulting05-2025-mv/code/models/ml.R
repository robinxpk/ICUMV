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
    # TODO: same as in AFT, find out if this should instead use 'sojourn time', i.e. the time condition upon entering the state, currently this is the time since absolute origin
    #       this would then instead be tstop - tstart
    #       -> competing risk should use tstart, tstop, cf. slideset 10, slide 12
    #       -> multi state should use tstop-ststart, cf. slideset 14 slide 6
    time = 'tstop',
    event = 'transition_num'
)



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
            # (1) split task into per-transition tasks
            self$transitions = task$clone()$select('transition')$data() |> dplyr::select(
                transition,
                transition_num
            ) |> unique() |> dplyr::rename(
                .transition = transition,
                .transition_num = transition_num
            )

            # TODO: same as in AFT, ensure "cens" transitions / to-states are handled properly, currently if they were to occur as a state (not as extra variable 'censored'), they would create a new model
            tasks_per_transition = self$transitions |> purrr::pmap(function(.transition, .transition_num) {
                TaskSurv$new(
                    paste('icu', .transition_num, .transition),
                    backend = task$clone()$data() |> dplyr::filter(transition_num == .transition_num) |> dplyr::mutate(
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
            # TODO: continue here
            learners_per_transition = self$model
            print(learners_per_transition)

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


            return()
            # old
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


learner = lrn("ms.wrap")
learner$train(task_cr)

learner$model

predictions = learner$predict(task_cr)







# competing risk cif return, cf. https://mlr3proba.mlr-org.com/reference/PredictionCompRisks.html#ref-examples
task = tsk("pbc")
learner = lrn("cmprsk.aalen")
part = partition(task)
p = learner$train(task, part$train)$predict(task, part$test)
p

names(p$cif)

p$cif[["1"]][1:5,1:20]
