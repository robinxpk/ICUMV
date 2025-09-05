setwd("/home/icuanalyses")

patient = readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long_robin = readRDS("consulting05-2025-mv/data/patient_long.Rds") |> dplyr::select(study_id, time, event_type)

# only select a small subset of columns for first model fitting
patient = patient |> dplyr::select(
    combined_id,
    #hospital_admission_date,
    icu_admission_date,
    mv_start_date,
    mv_discontinued_date,
    icu_discharge_date,
    #hospital_discharge_date,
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



# TODO: compare to Robin's long format data
# create long format
patient_long = patient |> dplyr::mutate(
    # copy this as reference as t0 time
    t0 = icu_admission_date
) |> tidyr::pivot_longer(
    # here, the columns in "cols" are combined into two new columns "state_change" and "transition_time"
    # each patient record will be duplicated the amount of times the 5 columns in "cols" are not NA
    # "state_change" will be taking as value the initial admission / discharge (needs to be transformed to a nicer looking state value afterwards) column name
    # "transition_time" will be taking the respective time (i.e. initial value at the respective column) as value 
    cols = c(
        icu_admission_date,
        mv_start_date,
        mv_discontinued_date,
        icu_discharge_date,
        death_date,
    ),
    names_to = 'state_change',
    values_to = 'transition_time',
    values_drop_na = TRUE,
) |> dplyr::mutate(
    # create "from", "to", and "transition" columns
    to = dplyr::case_when(
        state_change == "icu_admission_date" ~ "mv_no",
        state_change == "mv_start_date" ~ "mv_yes",
        state_change == "mv_discontinued_date" ~ "mv_no",
        state_change == "icu_discharge_date" ~ "alive",
        state_change == "death_date" ~ "death",
    )
) |> dplyr::group_by(combined_id) |> dplyr::mutate(
    from = dplyr::lag(to, order_by=combined_id),  # both group_by and order_by are necessary, cf. https://stackoverflow.com/a/29394538
    from = dplyr::case_when(
        is.na(from) ~ "alive",
        TRUE ~ from,
    ),
    transition = paste0(from, "->", to)
) |> dplyr::mutate(
    # transform datetime to *seconds since hospital admission*
    t_secs = transition_time - t0
) |> dplyr::select(!c(state_change, t0))#, transition_time))  # discard irrelevant information



# loosely based on exercise 3 from sa_ex_w14_we_sol
patient_long_mvna = patient_long |> dplyr::rename(id = combined_id, time = t_secs) |> dplyr::select(c(id, from, to, time))



patient_long_robin = patient_long_robin |> dplyr::filter(
    event_type != 'hospital_admission' & event_type != 'hospital_discharge'
) |> dplyr::mutate(
    to = dplyr::case_when(
        event_type == "icu_admission" ~ "mv_no",
        event_type == "mv_start" ~ "mv_yes",
        event_type == "mv_discontinued" ~ "mv_no",
        event_type == "icu_discharge" ~ "alive",
        event_type == "death" ~ "death",
    )
) |> dplyr::select(
    !event_type
) |> dplyr::group_by(study_id) |> dplyr::mutate(
    from = dplyr::lag(to, order_by=study_id),  # both group_by and order_by are necessary, cf. https://stackoverflow.com/a/29394538
    from = dplyr::case_when(
        is.na(from) ~ "alive",
        TRUE ~ from,
    )
)
patient_long_robin_mvna = patient_long_robin |> dplyr::rename(id = study_id) |> dplyr::select(c(id, from, to, time))
patient_long_mvna = patient_long_robin_mvna



# quick + dirty way of handling cases where two consecutive events have same time
# TODO: remove + handle properly, this happens 13,375 times
patient_long_mvna = patient_long_mvna |> dplyr::group_by(id) |> dplyr::mutate(
    time_lag = dplyr::lag(time, order_by=id),  # both group_by and order_by are necessary, cf. https://stackoverflow.com/a/29394538
    time = dplyr::case_when(
        time == time_lag ~ time + 0.0001,
        TRUE ~ time
    )
) |> dplyr::select(!time_lag)



state.names = sort(unique(patient_long_mvna[['to']]))
# TODO: verify transition matrix -> is it necessary to set diagonal to TRUE? exercise does not do that
tra = matrix(FALSE, length(state.names), length(state.names), dimnames = list(state.names, state.names))

unique(patient_long_mvna[c('from', 'to')])

tra["alive", "mv_no"] = TRUE
#tra["alive", "mv_yes"] = TRUE  # not in data, but legal transition
tra["mv_no", "alive"] = TRUE
tra["mv_no", "death"] = TRUE
tra["mv_no", "mv_yes"] = TRUE
#tra["mv_yes", "death"] = TRUE    # not in data, but legal transition
tra["mv_yes", "mv_no"] = TRUE

tra["alive", "death"] = TRUE  # TODO: remove
# TODO: handle alive->death transition in data, cf. alive_to_death_ids
# happens if !is.na(icu_discharge_date) and !is.na(death_date)
#   can be legal (if death long after icu discharge, where we don't care about it anymore)
#   or admin error (where death_date ~== icu_discharge_date, in which case we do care and should set icu_discharge_date NA)
alive_to_death_ids = patient_long |> dplyr::filter(from == 'alive', to == 'death') |> dplyr::select(combined_id)
alive_to_death = patient |> dplyr::filter(!is.na(icu_discharge_date), !is.na(death_date))

mvna::mvna(
    data = patient_long_mvna,
    state.names = state.names,
    tra,
    cens.name = NULL  # TODO: handle censorings here or before?, cf. https://cran.r-project.org/web/packages/mvna/mvna.pdf#page=4
)
# TODO: es gibt immer noch entry > exit errors

patient_long_mvna |> 
    dplyr::ungroup()|> 
    dplyr::summarise(
         count = dplyr::n(),
        .by = c(id, time)
    ) 
