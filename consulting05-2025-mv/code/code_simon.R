setwd("/home/icuanalyses")

patient = readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long_robin = readRDS("consulting05-2025-mv/data/patient_long.Rds") |> dplyr::select(study_id, time, event_type)

# only select a small subset of columns for first model fitting
patient = patient |> dplyr::select(
    combined_id,
    hospital_admission_date,
    icu_admission_date,
    mv_start_date,
    mv_discontinued_date,
    icu_discharge_date,
    hospital_discharge_date,
    death_date,
    has_died,
    has_died_in_icu,
    icu_days,
    #sex,
    #age,
    #height,
    #weight,
    #bmi,
)





# -----+++++----- VERIFICATIONS -----+++++-----

# --------------- (1) verify has_died is correctly set up ---------------
# death date NA (i.e. didn't die), but has_died -> should be 0
patient |> dplyr::filter(is.na(death_date), has_died) |> nrow()
# looks good

# death date exists (i.e. died), but has_died not TRUE -> should be 0
patient |> dplyr::filter(!is.na(death_date), !has_died) |> nrow()
# looks good
# --------------- (1) verify has_died is correctly set up ---------------



# --------------- (2) verify has_died_in_icu is correctly set up ---------------
# text-book-definition of has_died_in_icu
# death date exists (i.e. died), was not discharged from ICU
patient |> dplyr::filter(!is.na(death_date), is.na(icu_discharge_date)) |> nrow()                           # A
patient |> dplyr::filter(has_died_in_icu) |> nrow()                                                         # B
# nrows are off by 3 -> investigate A \ B
test_1 = patient |> dplyr::filter((!is.na(death_date) & is.na(icu_discharge_date)), !has_died_in_icu)       # A \ B
View(test_1)
# contains 28 rows, i.e. some overlap between the previous two lines' contents
# only contains patients with icu_days > 60 -> censorings -> this is fine
# looks good

# text-book-definition of has_died_in_icu, test now in direct conjunction with has_died_in_icu
# death date exists, was not discharged from ICU, and has_died_in_icu, should be same as has_died_in_icu
patient |> dplyr::filter(!is.na(death_date), is.na(icu_discharge_date), has_died_in_icu) |> nrow()                          # A
patient |> dplyr::filter(has_died_in_icu) |> nrow()                                                                         # B
# is off by 25 -> investigate B \ A
test_2 = patient |> dplyr::filter(has_died_in_icu, !(!is.na(death_date) & is.na(icu_discharge_date) & has_died_in_icu))     # B \ A
View(test_2)
# icu_days ranging from 5.2 to 50.5, which initially looks strange
# but turns out that for all instances in test_2 icu_discharge_date == death_date
# looks good
# TODO: discuss whether to make this consistent with the other has_died_in_icu cases, where icu_discharge_date is NA
#       alternatively, if we're only using icu_days in our models, this shouldn't be an issue

# died in hospital
# death date exists, was discharged from ICU, and has_died_in_icu -> should be 0
patient |> dplyr::filter(!is.na(death_date), !is.na(icu_discharge_date), has_died_in_icu) |> nrow()
# TODO: is off by 25
test_3 = patient |> dplyr::filter(!is.na(death_date), !is.na(icu_discharge_date), has_died_in_icu)
View(test_3)
# same as (2) test_2, TODO: discuss whether to resolve this to make consistent
# looks good

# TODO: if resolving the inconsistency detected in (2) test_2 and test_3, run the below again to see if those are still 0, as they rely on NAs in icu_discharge_date

# censored case, never died, never discharged from ICU
# death date NA, icu_discharge_date NA, and has_died_in_icu -> should be 0
patient |> dplyr::filter(is.na(death_date), is.na(icu_discharge_date), has_died_in_icu) |> nrow()
# looks good

# alive patient, never died, was discharged from ICU
# death date NA, was discharged from ICU, and has_died_in_icu -> should be 0
patient |> dplyr::filter(is.na(death_date), !is.na(icu_discharge_date), has_died_in_icu) |> nrow()
# looks good
# --------------- (2) verify has_died_in_icu is correctly set up ---------------



# --------------- (3) verify confusion matrix of has_died, has_died_in_icu is correct ---------------
# only verify has_died + has_died_in_icu, as general set up has already been verified in (1) + (2)

# didn't die, and didn't die in ICU -> should be same as didn't die
patient |> dplyr::filter(!has_died, !has_died_in_icu) |> nrow()
patient |> dplyr::filter(!has_died) |> nrow()
# looks good

# didn't die, but died in ICU -> should be 0
patient |> dplyr::filter(!has_died, has_died_in_icu) |> nrow()
# looks good

# died, but didn't die in ICU -> should be same as died minus died in ICU
patient |> dplyr::filter(has_died, !has_died_in_icu) |> nrow()
(patient |> dplyr::filter(has_died) |> nrow()) - (patient |> dplyr::filter(has_died_in_icu) |> nrow())
# looks good

# died, and died in ICU -> should be same as died in ICU
patient |> dplyr::filter(has_died, has_died_in_icu) |> nrow()
patient |> dplyr::filter(has_died_in_icu) |> nrow()
# looks good
# --------------- (3) verify confusion matrix of has_died, has_died_in_icu is correct ---------------






# TODO: make anew + then compare to Robin's long format data
# create long format
patient_long = patient |> dplyr::mutate(
    # copy this as reference as t0 time
    t0 = hospital_admission_date
) |> tidyr::pivot_longer(
    # here, the columns in "cols" are combined into two new columns "state_change" and "transition_time"
    # each patient record will be duplicated the amount of times the 6 columns in "cols" are not NA
    # "state_change" will be taking as value the initial admission / discharge (needs to be transformed to a nicer looking state value afterwards) column name
    # "transition_time" will be taking the respective time (i.e. initial value at the respective column) as value 
    cols = c(
        hospital_admission_date,
        icu_admission_date,
        mv_start_date,
        mv_discontinued_date,
        icu_discharge_date,
        hospital_discharge_date,
        death_date,
    ),
    names_to = 'state_change',
    values_to = 'transition_time',
    values_drop_na = TRUE,
) |> dplyr::mutate(
    # create "from", "to", and "transition" columns
    from = dplyr::case_when(
        state_change == "hospital_admission_date" ~ "alive",
        state_change == "icu_admission_date" ~ "hospital",
        state_change == "mv_start_date" ~ "icu",
        state_change == "mv_discontinued_date" ~ "mv",
        state_change == "icu_discharge_date" ~ "icu",
        state_change == "hospital_discharge_date" ~ "hospital",
        state_change == "death_date" ~ "tbd",
    ),
    to = dplyr::case_when(
        state_change == "hospital_admission_date" ~ "hospital",
        state_change == "icu_admission_date" ~ "icu",
        state_change == "mv_start_date" ~ "mv",
        state_change == "mv_discontinued_date" ~ "icu",
        state_change == "icu_discharge_date" ~ "hospital",
        state_change == "hospital_discharge_date" ~ "alive",
        state_change == "death_date" ~ "death",
    ),
    from = dplyr::case_when(
        from != 'tbd' ~ from,
        TRUE ~ dplyr::lag(to)
    ),
    transition = paste0(from, "->", to),
) |> dplyr::mutate(
    # transform datetime to *seconds since hospital admission*
    t_secs = transition_time - t0
) |> dplyr::select(!c(state_change, t0))#, transition_time))  # discard irrelevant information


# loosely based on exercise 3 from sa_ex_w14_we_sol
patient_long_mvna = patient_long |> dplyr::rename(id = combined_id, time = t_secs) |> dplyr::select(c(id, from, to, time))

state.names = sort(unique(patient_long_mvna[['to']]))
# TODO: verify transition matrix -> is it necessary to set diagonal to TRUE? exercise does not do that
# TODO: this transition matrix does not exactly correspond to the state diagram in the docx provided (matrix is more granular) -> ok?
tra = matrix(FALSE, length(state.names), length(state.names), dimnames = list(state.names, state.names))

unique(patient_long_mvna[c('from', 'to')])

tra["alive", "hospital"] = TRUE
tra["hospital", "alive"] = TRUE
tra["hospital", "death"] = TRUE
tra["hospital", "icu"] = TRUE
tra["icu", "death"] = TRUE
tra["icu", "hospital"] = TRUE
tra["icu", "mv"] = TRUE
tra["mv", "death"] = TRUE
tra["mv", "icu"] = TRUE

# TODO: remove
tra["alive", "death"] = TRUE
# TODO: handle alive->death transition in data, cf. patient_long |> dplyr::filter(from == 'alive', to == 'death')
# this happens (e.g. for combined_id "200713304") e.g. if patient dies during MV but the data records an icu_discharge + hospital_discharge, and shortly after a death date, but no mv_discontinued_date
# then my heuristic for creating the long format data fails

mvna::mvna(
    data = patient_long_mvna,
    state.names = state.names,
    tra,
    cens.name = NULL  # TODO: handle censorings here or before?, cf. https://cran.r-project.org/web/packages/mvna/mvna.pdf#page=4
)
# error comes from cases where e.g. hospital admission == icu admission and/or icu admission == mv start
# TODO: how to handle in data? just 1 second offset?