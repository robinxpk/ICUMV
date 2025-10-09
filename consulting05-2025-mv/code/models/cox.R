library(survival)
library(lattice)
library(mstate)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions = create_model_df(
    patient_long,
    rename_mapping = list(
            "study_id" = "id", 
            "state" = "from",
            "next_state" = "to"
        )
    ) 
# patient_transitions = patient_transitions |> 
#     dplyr::select(id, tstart, tstop, from, to, transition, censored, age, sex)

# create transition matrix
# # TODO: verify transition_matrix for accuracy (currently there are still hospital values and transitions death -> mv:no)
states = sort(unique(c(patient_transitions$from, patient_transitions$to)))
distinct_transitions = patient_transitions |> dplyr::distinct(from, to)
tmat = transMat(
    x = states |> lapply(function(state) {
        transitions_from_state = distinct_transitions[distinct_transitions['from'] == state,]
        to_indices_from_state = match(transitions_from_state$to, states) |> sort()
    }),
    names = states
)

# patient_transitions = patient_transitions |> dplyr::mutate(
#     status = !censored
# ) |> dplyr::rename(
#     id = study_id
# )

# # Use pammtools to add counterfactual transitions for every id
# #   this is the same format as msprep from mstate library, which doesn't work because of cyclical transition matrix
# #   cf. 'msprep' at https://cran.r-project.org/web/packages/mstate/mstate.pdf + 'Paper' at https://www.jstatsoft.org/article/view/v038i07
# # patient_transitions_cfs = patient_transitions |>     
# #     pammtools::add_counterfactual_transitions(
# #         from_col = "from",
# #         to_col = "to",
# #         transition_col = "transition"
# #     )
patient_transitions = patient_transitions |>     
    pammtools::add_counterfactual_transitions(
        from_col = "from",
        to_col = "to",
        transition_col = "transition"
    )
# fit as seen in example code on 'msfit', cf. https://cran.r-project.org/web/packages/mstate/mstate.pdf
cx <- coxph(
    Surv(tstart, tstop, status) ~ age + sex + strata(transition),
    data = patient_transitions,
    method = "breslow"  # only working method for multi-state, cf. 'msfit' at https://cran.r-project.org/web/packages/mstate/mstate.pdf, also general default for multi-state, cf. https://www.rdocumentation.org/packages/survival/versions/3.8-3/topics/coxph
)
summary(cx)


# create newdata as seen in example code on 'msfit', cf. https://cran.r-project.org/web/packages/mstate/mstate.pdf
ndf = patient_transitions |> pammtools::make_newdata(
    transition = unique(patient_transitions$transition),
    #age = seq(from = 40, to = 90, by = 1),
    #sex = c('male', 'female')
) |> dplyr::select('transition', 'age', 'sex') |> dplyr::mutate(
    strata = strata(transition)
)

# get cumulative hazards
cumHaz = msfit(
    cx,
    newdata = ndf,
    trans = tmat
)

# get transition probabilities
probtrans(cumHaz, predt=0)


# TODO: Diagnostics