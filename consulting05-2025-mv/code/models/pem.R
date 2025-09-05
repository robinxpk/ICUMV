# Load libraries and functions
library(survival)
library(ggplot2)
setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_model = FALSE
model_filename = "consulting05-2025-mv/code/models/ps_pam.RDS"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions = create_model_df(patient_long) |> 
    dplyr::select(id = study_id, tstart, tstop, from = state, to = next_state, transition, age, sex, mv_duration) |> 
    dplyr::mutate(transition = as.factor(transition)) |>
    # Add censoring transition and a status flag
    dplyr::mutate(
        transition = dplyr::case_when(
            tstop > 60 ~ 'cens',
            TRUE ~ transition
        ),
        status = dplyr::case_when(
            transition == 'cens' ~ 0,
            TRUE ~ 1
        )
    ) 

# TODO: klären mit Wolfgang, wie mit diesen Cases umgegangen werden soll
patient_transitions |> dplyr::filter(tstart > tstop) |> nrow()
patient_transitions = patient_transitions |> dplyr::filter(tstart <= tstop)

# Use pammtools to add counterfactual transitions for every id 
patient_transitions = patient_transitions |>     
    pammtools::add_counterfactual_transitions(
        from_col = "from",
        to_col = "to",
        transition_col = "transition"
    )
# TODO: ISSUE --- pammtools related ---
# Internally, the package uses numbers for transitions, not the factor levels
### That is, internally something like as.numeric(transition) is used. This will produce error when applied to a factor with non-numeric levels
# Thus, map factors to integers
state_id <- c(icu_no_mv = 1, icu_with_mv = 2, icu_discharge = 3, death = 4)
state_id_inv <- setNames(names(state_id), state_id) 
### --- TODO: Mit anderen die Zahlen klären
patient_transitions = patient_transitions |> 
    tidyr::separate(transition, into = c("from_lab", "to_lab"), sep = "->", remove = FALSE) |>
    dplyr::mutate(
        transition_label = transition,
        from = state_id[from_lab],
        to   = state_id[to_lab],
        transition = paste(from, to, sep = "->")
    ) 

# TODO: For now, use subsample; remove later
# sample_ids = sample(unique(patient_transitions$id), 100)
# patient_transitions = patient_transitions |> dplyr::filter(id %in% sample_ids)

ped = pammtools::as_ped(
    data = patient_transitions,
    formula = Surv(tstart, tstop, status) ~ age + sex + mv_duration, # The usual dot-notation does not work here. Not sure why
    transition = "transition",
    id = "id",
    cut = seq(from = 0, to = 61, by = 1)
) 
ped$transition = factor(ped$transition, levels = unique(ped$transition))
head(ped)


if (refit_model) {
    pam = pammtools::pamm(
        formula = ped_status ~ s(tend) + s(tend, by = transition, bs = "ps") + transition + age + strata(sex) + mv_duration, 
        data = ped
    )
    saveRDS(pam, file = model_filename)
}
pam = readRDS(file = model_filename)
summary(pam)

# Visualization
# Generate new data for plotting / prediction
mv_dur_alpha = 0.025
gender = "male" # gender: male, female, c(male, female)
# NOTE: Viz separately for sex to reduce number of plots (for now, focus on males)
ndf = pammtools::make_newdata(
        ped, 
        tend = unique(ped$tend), 
        transition = unique(ped$transition),
        age = mean(ped$age),
        mv_duration = c(quantile(ped$mv_duration, prob = mv_dur_alpha), median(ped$mv_duration), quantile(ped$mv_duration, prob = 1 - mv_dur_alpha)),
        sex = gender
    ) |> 
    dplyr::arrange(sex, mv_duration, transition, tend) 

ndf_tp = ndf |> 
    dplyr::group_by(mv_duration, transition) |> 
    dplyr::arrange(mv_duration, transition, tend) |>
    pammtools::add_trans_prob(
        pam, 
        #ci = TRUE
    ) 

ndf_tp |> 
    dplyr::mutate(mv_duration = as.factor(mv_duration)) |> 
    tidyr::separate(transition, into = c("from", "to"), sep = "->", remove = FALSE) |>
    dplyr::mutate(
        from_lab = state_id_inv[from],
        to_lab   = state_id_inv[to],
        transition_lab = paste(from_lab, "->", to_lab)
    ) |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = trans_prob, group = mv_duration, color = mv_duration)) + 
    # geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower, group = mv_duration, fill = mv_duration, color = mv_duration), xmin = 0, xmax = 61, alpha = 0.2, fill = "blue") +
    facet_wrap(~transition_lab, ncol = 3) 

# Checking if risk set is small towards the end to justify the wiggle in the plots
ped |> 
    dplyr::ungroup() |>
    dplyr::filter(
        mv_duration == quantile(ped$mv_duration, prob = mv_dur_alpha)
        #mv_duration == median(ped$mv_duration)
        #mv_duration == quantile(ped$mv_duration, prob = 1 - mv_dur_alpha)
    ) |>
    dplyr::summarise(
        .by = c(tend, transition),
        n = dplyr::n(),
        cens = sum(ped_status == 0),
        events = sum(ped_status == 1),
        frac = events / n
    ) 
    # dplyr::filter(tend > 50) |> 
    # ggplot(
    #     aes(x = tend, y = frac)
    # ) + 
    # geom_line() + 
    # facet_wrap(~transition, ncol = 3)

