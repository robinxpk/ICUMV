library(survival)
library(lattice)
library(mstate)
library(ggplot2)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")


patient = readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions = create_model_df(
    patient_long,
    rename_mapping = list(
            "study_id" = "id", 
            "state" = "from",
            "next_state" = "to"
        )
    ) 







# transition matrix for illness-death model
zzz_tmat <- trans.illdeath()
# data in wide format, for transition 1 this is dataset E1 of
# Therneau & Grambsch (2000)
zzz_tg <- data.frame(illt=c(1,1,6,6,8,9),ills=c(1,0,1,1,0,1),
dt=c(5,1,9,7,8,12),ds=c(1,1,1,1,1,1),
x1=c(1,1,1,0,0,0),x2=c(6:1))
# data in long format using msprep
zzz_tglong <- msprep(time=c(NA,"illt","dt"),status=c(NA,"ills","ds"),
data=zzz_tg,keep=c("x1","x2"),trans=zzz_tmat)
# events
events(zzz_tglong)
table(zzz_tglong$status,zzz_tglong$to,zzz_tglong$from)
# expanded covariates
zzz_tglong <- expand.covs(zzz_tglong,c("x1","x2"))
# Cox model with different covariate
zzz_cx <- coxph(Surv(Tstart,Tstop,status)~x1.1+x2.2+strata(trans),
data=zzz_tglong,method="breslow")
summary(zzz_cx)
# new data, to check whether results are the same for transition 1 as
# those in appendix E.1 of Therneau & Grambsch (2000)
zzz_newdata <- data.frame(trans=1:3,x1.1=c(0,0,0),x2.2=c(0,1,0),strata=1:3)
msfit(zzz_cx,zzz_newdata,trans=zzz_tmat)
probtrans(msfit(zzz_cx,zzz_newdata,trans=zzz_tmat), predt=0)



# Same thing in etm format
zzz_tra <- trans2tra(zzz_tmat)
zzz_tgetm <- msdata2etm(zzz_tglong, id="id")
zzz_tgetm <- msdata2etm(zzz_tglong, id="id", covs=c("x1", "x2")) # with covariates
# And back
etm2msdata(zzz_tgetm, id="id", tra=zzz_tra)
etm2msdata(zzz_tgetm, id="id", tra=zzz_tra, covs=c("x1", "x2")) # with covariates








# Example from Chapter 2 + 3
data("ebmt4")
yyy_ebmt <- ebmt4
head(yyy_ebmt)

yyy_tmat <- transMat(
    x = list(c(2, 3, 5, 6), c(4, 5, 6), c(4, 5, 6), c(5, 6), c(), c()),
    names = c("Tx", "Rec", "AE", "Rec+AE", "Rel", "Death")
)
yyy_tmat

yyy_msebmt <- msprep(
    data = yyy_ebmt,
    trans = yyy_tmat,
    time = c(NA, "rec", "ae", "recae", "rel", "srv"),
    status = c(NA, "rec.s", "ae.s", "recae.s", "rel.s", "srv.s"),
    keep = c("match", "proph", "year", "agecl")
)
yyy_msebmt[yyy_msebmt$id == 1, c(1:8, 10:12)]

events(yyy_msebmt)

# yyy_covs <- c("match", "proph", "year", "agecl")
# yyy_msebmt <- expand.covs(yyy_msebmt, yyy_covs, longnames = FALSE)
# yyy_msebmt[yyy_msebmt$id == 1, -c(9, 10, 12:48, 61:84)]

yyy_msebmt[, c("Tstart", "Tstop", "time")] <- yyy_msebmt[, c("Tstart", "Tstop", "time")]/365.25

yyy_c0 <- coxph(
    Surv(Tstart, Tstop, status) ~ strata(trans),
    data = yyy_msebmt,
    method = "breslow"
)

yyy_msf0 <- msfit(
    object = yyy_c0,
    vartype = "greenwood",
    trans = yyy_tmat
)

head(yyy_msf0$Haz)
tail(yyy_msf0$Haz)

head(yyy_msf0$varHaz)
tail(yyy_msf0$varHaz)

plot(yyy_msf0, las = 1, lty = rep(1:2, c(8, 4)), xlab = "Years since transplantation")

yyy_msf0a <- msfit(
    object = yyy_c0,
    vartype = "aalen",
    trans = yyy_tmat
)

head(yyy_msf0a$varHaz)
tail(yyy_msf0a$varHaz)

yyy_pt0 <- probtrans(yyy_msf0, predt = 0, method = "greenwood")
yyy_pt0a <- probtrans(yyy_msf0a, predt = 0, method = "aalen")

summary(yyy_pt0, from = 1)

summary(yyy_pt0a, from = 1)

library("colorspace")
yyy_statecols <- heat_hcl(6, c = c(80, 30), l = c(30, 90), power = c(1/5, 2))[c(6, 5, 3, 4, 2, 1)]
yyy_ord <- c(2, 4, 3, 5, 6, 1)
plot(yyy_pt0, ord = yyy_ord, xlab = "Years since transplantation", las = 1, type = "filled", col = yyy_statecols[yyy_ord])

yyy_pt100 <- probtrans(yyy_msf0, predt = 100/365.25, method = "greenwood")
plot(
    yyy_pt100,
    ord = c(2, 4, 3, 5, 6, 1),
    xlab = "Years since transplantation",
    main = "Starting from transplant",
    xlim = c(0, 10),
    las = 1,
    type = "filled",
    col = yyy_statecols[yyy_ord]
)
plot(
    yyy_pt100,
    from = 3,
    ord = c(2, 4, 3, 5, 6, 1),
    xlab = "Years since transplantation",
    main = "Starting from AE",
    xlim = c(0, 10),
    las = 1,
    type = "filled",
    col = yyy_statecols[yyy_ord]
)

# yyy_ebmt |> dplyr::select(id, rec, rec.s, ae, ae.s, recae, recae.s, rel, rel.s, srv, srv.s) |> View()
yyy_msebmt |> dplyr::select(id, from, to, trans, Tstart, Tstop, time, status) |> View()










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



# state_id = setNames(seq_along(states), states)
# state_id_inv <- setNames(names(state_id), state_id)
# patient_transitions = patient_transitions |> dplyr::mutate(
#     from = state_id[from],
#     to = state_id[to]
# )

# patient_transitions = patient_transitions |> dplyr::mutate(
#     transition_str = transition,
#     transition = tmat[from, to]
# )

# Use pammtools to add counterfactual transitions for every id
#   this is the same format as msprep from mstate library, which doesn't work because of cyclical transition matrix
#   cf. 'msprep' at https://cran.r-project.org/web/packages/mstate/mstate.pdf + 'Paper' at https://www.jstatsoft.org/article/view/v038i07
patient_transitions_cf = patient_transitions |>     
    pammtools::add_counterfactual_transitions(
        from_col = "from",
        to_col = "to",
        transition_col = "transition"
    )

class(patient_transitions_cf$transition_str)
class(patient_transitions_cf$transition)
class(patient_transitions_cf$status)




# patient_transitions_etm = patient_transitions |> dplyr::mutate(
#     entry = tstart,
#     exit = tstop
# ) |> dplyr::select(id, entry, exit, from, to)
# tra <- trans2tra(tmat)

# patient_transitions |> head(10) |> View()
# patient_transitions_etm |> head(10) |> View()

# data.frame(
#     #id = rep(patient_transitions_etm[, 'id'], nout[patient_transitions_etm$from]),
#     from = rep(patient_transitions_etm$from, nout[patient_transitions_etm$from]),
#     to = unlist(lapply(patient_transitions_etm$from, function(x) to[[x]])),
#     #trans = unlist(lapply(patient_transitions_etm$from, function(x) tmat[[x]])),
#     Tstart = rep(patient_transitions_etm$entry, nout[patient_transitions_etm$from]),
#     Tstop = rep(patient_transitions_etm$exit, nout[patient_transitions_etm$from]), 
#     time = NA,
#     status = rep(patient_transitions_etm$to, nout[patient_transitions_etm$from])
# )

# etm2msdata(patient_transitions_etm, id="id", tra=tra)




# taken from etm2msdata.R (everything before in the function is not really necessary because our data is already in the format)
class(patient_transitions_cf) <- c("msdata", "data.frame")
attr(patient_transitions_cf, "trans") <- tmat




class(patient_transitions)
class(patient_transitions_cf)

events(patient_transitions_cf)


patient_transitions |> dplyr::filter(id == '2007_10001') |> dplyr::select(id, from, to, transition, tstart, tstop, status) |> View()
patient_transitions_cf |> dplyr::filter(id == '2007_10001') |> dplyr::select(id, from, to, transition, tstart, tstop, status) |> View()


class(yyy_msebmt$Tstart) == class(patient_transitions_cf$tstart)
class(yyy_msebmt$Tstop) == class(patient_transitions_cf$tstop)
class(yyy_msebmt$status) == class(patient_transitions_cf$status)
class(yyy_msebmt$status)
class(patient_transitions_cf$status)
class(yyy_msebmt$trans) == class(patient_transitions_cf$transition)
class(yyy_msebmt$trans)
class(patient_transitions_cf$transition)


coxph(
    Surv(Tstart, Tstop, status) ~ strata(trans),
    data = yyy_msebmt,
    method = "breslow"
)
cph = coxph(
    # comment strata + frailty, for some leaving those in leads to error in msfit later
    formula = Surv(tstart, tstop, status) ~ strata(transition) + 
                            # Time varying variables
                            #n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + completed_mv_duration +
                            # Time constant variables
                            # strata(nutrition_route) + strata(year) + strata(primary_diagnosis) + strata(admission_type) + strata(sex) + 
                            apache_score + age + bmi,
    data = patient_transitions_cf,
    method = "breslow"  # only working method for multi-state, cf. 'msfit' at https://cran.r-project.org/web/packages/mstate/mstate.pdf, also general default for multi-state, cf. https://www.rdocumentation.org/packages/survival/versions/3.8-3/topics/coxph
)
summary(cph)
