library(survival)
library(lattice)
library(mstate)
library(ggplot2)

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
# TODO: verify transition_matrix for accuracy once data is final
states = sort(unique(c(patient_transitions$from, patient_transitions$to)))
distinct_transitions = patient_transitions |> dplyr::filter(status == 1) |> dplyr::distinct(from, to)  # don't include "artificial transitions" created by adding rows for time-varying variables (status should be 0 for them)
tmat = transMat(
    x = states |> lapply(function(state) {
        transitions_from_state = distinct_transitions[distinct_transitions['from'] == state,]
        to_indices_from_state = match(transitions_from_state$to, states) |> sort()
    }),
    names = states
)


# Use pammtools to add counterfactual transitions for every id
#   this is the same format as msprep from mstate library, which doesn't work because of cyclical transition matrix
#   cf. 'msprep' at https://cran.r-project.org/web/packages/mstate/mstate.pdf + 'Paper' at https://www.jstatsoft.org/article/view/v038i07
patient_transitions = patient_transitions |>     
    pammtools::add_counterfactual_transitions(
        from_col = "from",
        to_col = "to",
        transition_col = "transition"
    )
patient_transitions$status = as.factor(patient_transitions$status)


################################## TODO: Fit equivalent model to GAM model 
# See: S06
# NOTE: strata-syntax only neccessary for cox ph models to not fit a coefficient
# TODO: DO I need cluster()? See book p. 207
# fit as seen in example code on 'msfit', cf. https://cran.r-project.org/web/packages/mstate/mstate.pdf
cph = coxph(
    # comment strata + frailty, for some leaving those in leads to error in msfit later
    formula = Surv(tstart, tstop, status) ~ strata(transition) + 
                            # Time varying variables
                            n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + completed_mv_duration +
                            # Time constant variables
                            # strata(nutrition_route) + strata(year) + strata(primary_diagnosis) + strata(admission_type) + strata(sex) + 
                            apache_score + age + bmi,
    data = patient_transitions,
    id = id,
    method = "breslow"  # only working method for multi-state, cf. 'msfit' at https://cran.r-project.org/web/packages/mstate/mstate.pdf, also general default for multi-state, cf. https://www.rdocumentation.org/packages/survival/versions/3.8-3/topics/coxph
)
summary(cph)
frail_gauss = cph$frail
qqnorm(frail_gauss, las = 1)
qqline(frail_gauss, col = 2, lwd = 2)
##########################################################


# create newdata as seen in example code on 'msfit', cf. https://cran.r-project.org/web/packages/mstate/mstate.pdf
ndf = patient_transitions |> 
    pammtools::make_newdata(
        transition = unique(patient_transitions$transition),
        #age = seq(from = 40, to = 90, by = 1),
        #sex = c('male', 'female')
    ) |> 
    # dplyr::select('transition', 'age', 'sex') |> 
    dplyr::mutate(strata = strata(transition))

# get cumulative hazards
cumHaz = msfit(
    cph,
    newdata = ndf,
    trans = tmat
)
plot(cumHaz)

# get transition probabilities
probs = probtrans(cumHaz, predt=0)
# TODO: currently states 5 (mv:no) + 6 (mv:yes) only have transition probabilities to censored

# TODO: fix
plot(
    probs,
    type = 'separate'
)

# TODO compute hazards by taking differences
cumHaz$Haz |> View()
cumHaz$Haz |> dplyr::lag(1) |> View()

# transition hazards
haz = cumHaz$Haz |>
    dplyr::group_by(trans) |>
    dplyr::mutate(
        Haz = Haz - dplyr::lag(Haz, default = 0),
        #trans = as.factor
    ) |>
    dplyr::ungroup()

plot(
    x = haz$time,
    y = haz$Haz,
    type = 'b',
    col = haz$trans
)

ggplot(haz, aes(x = time, y = Haz)) +
    geom_line() +
    geom_point() +
    facet_wrap(~ trans, scales = "free_y") +
    theme_minimal() +
    labs(
        title = "Transition-specific hazards over time",
        x = "Time",
        y = "Hazard"
    )

ggplot(haz, aes(x = time, y = Haz, color = trans)) +
    geom_line() +
    geom_point() +
    theme_minimal() +
    labs(
        title = "Transition hazards over time",
        x = "Time",
        y = "Hazard"
    )

# TODO: Diagnostics