library(survival)
library(flexsurv)
library(lattice)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

patient = readRDS("consulting05-2025-mv/data/patient.Rds") 
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions = create_model_df(patient_long)
patient_transitions = patient_transitions |> dplyr::mutate(
    from = state,
    to = next_state
) |> dplyr::select(study_id, tstart, tstop, from, to, transition, censored, age, sex)

patient_transitions = patient_transitions |> dplyr::mutate(transition = as.factor(transition))

# flexsurvreg cannot simply fit a multi-state AFT model, we need to transform the data as multiple subsets, each containing
# only one transition, based on that fit a single-state flexsurvreg model, and then use fmsm to fit the multi-state from
# the list of single-state AFT models

# create transition matrix
# TODO: verify transition_matrix for accuracy (currently there are still hospital values)
states = sort(unique(c(patient_transitions$from, patient_transitions$to)))
transition_matrix = matrix(FALSE, length(states), length(states), dimnames = list(states, states))
distinct_transitions = patient_transitions |> dplyr::distinct(from, to)
for (i in 1:nrow(distinct_transitions)) {
    transition_matrix[distinct_transitions$from[i], distinct_transitions$to[i]] = TRUE
}
transition_matrix = ifelse(transition_matrix, 1, NA)  # transform transition matrix, mapping TRUE -> 1, FALSE -> NA, as fmsm requires

# create list of single-state AFT models
models = distinct_transitions |> dplyr::rename(  # renaming is necessary to avoid conflicts with names in filter inside pmap clause
    .from = from,
    .to = to
) |> purrr::pmap(function(.from, .to) {
    flexsurvreg(
        Surv(tstart, tstop, status_single_state) ~ 1,
        # TODO: use function.create_per_transition_single_state_task() (ideally with transition instead of from, to) to later ensure "cens" transitions / to-states are handled properly
        data = patient_transitions |> dplyr::filter(from == .from, to == .to) |> dplyr::mutate(
            status_single_state = dplyr::case_when(
                censored ~ 0,
                TRUE ~ 1
            )
        ),
        dist = 'weibull',
        inits = c(1,123456)  # set some dummy seeds for now (likely not required as soon as formula or data changes) as otherwise the optimiser breaks...
    )
})


# create multi-state AFT model
aft_multi_state = rlang::inject(fmsm(!!!models, trans=transition_matrix))
aft_multi_state


# transition probabilities -> each row-sum equals 1
pmatrix.fs(aft_multi_state, trans = transition_matrix, t = seq(0, 60, 1))


names(aft_multi_state)
transition_ndf = 'mv:yes -> mv:no'
transition_ndf_model_name = 'mv:yes - mv:no'

ndf = patient_transitions |> dplyr::filter(transition == transition_ndf) |> dplyr::mutate(
    status_single_state = dplyr::case_when(
        censored ~ 0,
        TRUE ~ 1
    )
) |> pammtools::make_newdata(
    tstart = c(3),
    tstop = c(17),
    age = c(50),#seq(from = 50, to = 90, by = 10),
    status_single_state = c(0, 1)
)

# hazards
preds_haz = predict(
    aft_multi_state[[transition_ndf_model_name]],
    newdata = ndf,
    type = 'hazard',
    times = seq(0, 60, 1)
)
preds_haz$.pred[[2]] |> View()

preds_haz$.pred |>
    purrr::imap(~ .x |>
        dplyr::select(.eval_time, .pred_hazard) |>
        dplyr::rename(!!paste0("hazard_", .y) := .pred_hazard)) |>
    purrr::reduce(dplyr::left_join, by = ".eval_time") |>
    View()

# survival function
preds_sf = predict(
    aft_multi_state[[transition_ndf_model_name]],
    newdata = ndf,
    type = 'survival',
    times = seq(0, 60, 1)
)
preds_sf$.pred[[2]] |> View()

preds_sf$.pred |>
    purrr::imap(~ .x |>
        dplyr::select(.eval_time, .pred_survival) |>
        dplyr::rename(!!paste0("survival_function_", .y) := .pred_survival)) |>
    purrr::reduce(dplyr::left_join, by = ".eval_time") |>
    View()


# plot survival curves
for (name in names(aft_multi_state)) {
    plot(aft_multi_state[[name]], ylab = "S(t)", xlab = "t (days)", main = name, las = 1)  # las = 1 for horizontal axis ticks
}

# plot hazard rates
for (name in names(aft_multi_state)) {
    plot(aft_multi_state[[name]], type="hazard", ylab = "h(t)", xlab = "t (days)", main = name, las = 1)  # las = 1 for horizontal axis ticks
}
