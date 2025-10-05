library(survival)
library(lattice)
library(mstate)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions = create_model_df(patient_long)
patient_transitions = patient_transitions |> dplyr::mutate(
    from = state,
    to = next_state
) |> dplyr::select(study_id, tstart, tstop, from, to, transition, censored, age, sex)






# TODO: fix and remove
patient_transitions |> dplyr::filter(from == 'death') |> nrow()
patient_transitions = patient_transitions |> dplyr::filter(from != 'death')

# create transition matrix
# TODO: verify transition_matrix for accuracy (currently there are still hospital values and transitions death -> mv:no)
states = sort(unique(c(patient_transitions$from, patient_transitions$to)))
distinct_transitions = patient_transitions |> dplyr::distinct(from, to)
tmat = transMat(
    x = states |> lapply(function(state) {
        transitions_from_state = distinct_transitions[distinct_transitions['from'] == state,]
        to_indices_from_state = match(transitions_from_state$to, states) |> sort()
    }),
    names = states
)

patient_transitions = patient_transitions |> dplyr::mutate(
    status = !censored
) |> dplyr::rename(
    id = study_id
)

# Use pammtools to add counterfactual transitions for every id
#   this is the same format as msprep from mstate library, which doesn't work because of cyclical transition matrix
#   cf. 'msprep' at https://cran.r-project.org/web/packages/mstate/mstate.pdf + 'Paper' at https://www.jstatsoft.org/article/view/v038i07
patient_transitions_cfs = patient_transitions |>     
    pammtools::add_counterfactual_transitions(
        from_col = "from",
        to_col = "to",
        transition_col = "transition"
    )

# fit as seen in example code on 'msfit', cf. https://cran.r-project.org/web/packages/mstate/mstate.pdf
cx <- coxph(
    Surv(tstart, tstop, status) ~ age + sex + strata(transition),
    data = patient_transitions_cfs,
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













# MULTI-STATE VIA STATUS + STRATUM



patient_transitions = patient_transitions |> dplyr::mutate(
    status = dplyr::case_when(
        censored ~ 0,
        TRUE ~ 1
    )
)

cph1 = coxph(
    formula = Surv(
        time=tstart,
        time2=tstop,
        event=status
    ) ~ age + strata(transition),
    data = patient_transitions,
    id = study_id
)

summary(cph1)
print(cph1)
plot(survfit(cph1))












# MULTI-STATE AS DONE VIA COXPH DIRECTLY




# add artificial row to each study_id to accomodate structure of cox
# explanation
#   coxph 'event' for multi-state is actually referring to a state, not a transition (from a state to another), otherwise
#       it would fit a model from a transition to a transition (non-sensical).
#   also, coxph assumes the first factor of 'event' to be the censoring state and calls it (s0), but also uses this as the
#       default starting state, hence we add an artificial row from 'cens' to the actual starting state at tstart = -1, tstop = 0
#       to then be able to transform this to numerical and fit the coxph model
patient_transitions = patient_transitions |>
    dplyr::group_by(study_id) |>
    dplyr::group_modify(~ {
        extra_row = dplyr::slice_head(.x, n = 1) |>
        dplyr::mutate(
            to = from,
            from = 'cens',
            transition = paste('cens ->', to),
            tstart = -1,
            tstop = 0
        )

        dplyr::bind_rows(extra_row, .x)
    }) |>
    dplyr::ungroup()

# create numerical 'to' column (with 0 indicating censoring, Surv treats first level as censoring indicator)
states = sort(unique(c(patient_transitions$from, patient_transitions$to)))
states_id = setNames(seq_along(states) - 1, states)  # -1 ensures 'cens' state is 0 ('cens' is alphabetically first, hence would be 1)
states_id_inv <- setNames(names(states_id), states_id)

# TODO: ensure censoring is handled properly, wait for Robin's ok that a proper censoring (to-)state has been added
#       for now all transitions (instead of only the last, actually censored transition) of a censored individual are
#       marked as 'censored' with this but that's okay for now, we just want to have some censorings in the data
patient_transitions = patient_transitions |> dplyr::mutate(to_num = dplyr::case_when(
    censored ~ 0,
    TRUE ~ states_id[to]
))

patient_transitions = patient_transitions |> dplyr::mutate(to_num = as.factor(to_num))

# cf. https://stats.stackexchange.com/questions/548018/multi-state-cox-models-different-formulas-for-different-transitions
cph2 = coxph(
    formula = Surv(
        # TODO: does this use sojourn time automatically in the backend??? otherwise do as in AFT + ML
        time=tstart,
        time2=tstop,
        event=to_num,
        type='mstate'
    ) ~ age,# + strata(sex),
    data = patient_transitions,
    id = study_id
)

summary(cph2)
print(cph2)  # explains state mapping
plot(survfit(cph2))

#ndf = data.frame(age=seq(from=1,to=60), sex="male")#patient_transitions
#sf = survfit(cph2, newdata=ndf)
#head(sf) |> View()



ndf = patient_transitions |> pammtools::make_newdata(
    study_id = pammtools::seq_range(study_id, 5),
    tstart = c(3),
    tstop = c(17),
    to_num = seq(1, 5)
)
predict(cph2, newdata=patient_transitions, type='risk')


# TODO: predict on a single (manually constructed, new) observation
#       type 'risk', cf. https://cran.r-project.org/web/packages/survival/survival.pdf#page=90
# DONE: same for AFT
#       type 'hazard', cf. https://cran.r-project.org/web/packages/flexsurv/flexsurv.pdf#page=80
# TODO: same for ML
#       cf. https://mlr3.mlr-org.com/reference/Learner.html#method-predict-newdata-
# TODO: then check if those can be brought to a common format


# TODO: Diagnostics