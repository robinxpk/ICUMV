 library(tidyverse)
 library(lattice)
 library(etm)
 library(mvna)
 library(lubridate)
 library(survival)
 library(lme4)

patient <- readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds")

#######################################################################
### outdated code using old version of the dataset is commented out ###
#######################################################################

# sum(is.na(patient$mv_start_date))
# patient |>
#   dplyr::filter(is.na(mv_duration)) |>
#   nrow()
# patient |>
#   dplyr::filter(mv_duration == 0) |>
#   nrow()
# test <- patient |>
#   dplyr::filter(mv_duration == 0) |>
#   dplyr::select(
#     mv_start_date, mv_discontinued_date, icu_discharge_date,
#     death_date, hospital_discharge_date, icu_days, has_mv_before_icu
#   )

# patient |>
#   dplyr::filter(has_mv_before_icu == FALSE) |>
#   nrow()
# patient |>
#   dplyr::filter(has_mv_before_icu == FALSE) |>
#   dplyr::filter(mv_start_date > icu_admission_date) |>
#   nrow()
# patient |>
#   dplyr::filter(has_mv_before_icu == FALSE) |>
#   dplyr::filter(mv_start_date == icu_admission_date) |>
#   nrow()
# patient |>
#   dplyr::filter(has_mv_before_icu == FALSE) |>
#   dplyr::filter(mv_start_date < icu_admission_date) |>
#   nrow()

# # alle um exakt 12 Uhr am gleichen Tag, wahrscheinlich administrativ und eigentlich gleichzeitig
# patient |>
#   dplyr::filter(has_mv_before_icu == FALSE) |>
#   dplyr::filter(mv_start_date < icu_admission_date) |>
#   dplyr::select(mv_start_date, icu_admission_date)

# # to do:
# # - ueberpruefen ob leute die nicht gestorben sind aber kein hospital discharge date haben censored sind
# # - anzahl has_died = false und NA bei death_date stimmt nicht ueberein
# # 2657 Patienten sind nicht gestorben aber haben kein hospital discharge date
# # Solution:
# # -> No hospital discharge AND not censored is all right, bc we care about icu discharge.
# # That is, someone may still be in hospital and alive, but discharged from icu and thus not censored for our purpose
# # Added to load_data function: check that !has_died & is.na(icu_discharge_date) --> censored
# patient |>
#   dplyr::filter(has_died == FALSE) |>
#   nrow()
# patient |>
#   dplyr::filter(has_died == FALSE & is.na(hospital_discharge_date)) |>
#   nrow()
# patient |>
#   dplyr::filter(is.na(death_date) & is.na(hospital_discharge_date)) |>
#   nrow()

# # 936 Patienten sind nicht gestorben aber haben kein icu discharge date
# patient |>
#   dplyr::filter(has_died == FALSE & is.na(icu_discharge_date)) |>
#   nrow()
# patient |>
#   dplyr::filter(is.na(death_date) & is.na(icu_discharge_date)) |>
#   nrow()

# # to do:
# # 10 patients mit hospital discharge date obwohl has_died = true -> now 21
# # Solution:
# # Weird shit :D
# # Filter these?
# patient |>
#   dplyr::filter(has_died == TRUE & !is.na(hospital_discharge_date)) |>
#   nrow()
# patient |>
#   dplyr::filter(has_died == TRUE & !is.na(hospital_discharge_date)) |>
#   dplyr::select(hospital_discharge_date, death_date, icu_discharge_date) |>
#   print(n = 50)

# # to do
# # 35 patients mit einem death date obwohl has_died = flase
# # Solution: solved
# patient |>
#   dplyr::filter(!is.na(death_date) & has_died == FALSE) |>
#   nrow()
# test <- patient |>
#   dplyr::filter(!is.na(death_date) & has_died == FALSE) |>
#   dplyr::select(death_date, icu_discharge_date, hospital_discharge_date)

# # 0 patients ohne death date wenn has_dies = true
# patient |>
#   dplyr::filter(is.na(death_date) & has_died == TRUE) |>
#   nrow()

# ############################################################################
# ### Erstellen der Indikatorvariablen für die möglichen state-uebergaenge ###
# ############################################################################

# # not relevant anymore so commented out!!

# ### Indikator fuer death ###
# # has_died hat keine NAs und kann benutzt werden, nur das Problem mit has_died = false aber existierendem death_date muss behoben werden
# # falls uns nur Tode in der icu interessieren muss die variable neu erstellt werden

# ### Indikator fuer ICU, no MV ###
# # to do:
# # viele NAs in has_mv_discontinued_in_icu, kann nicht ohne weiteres für den Uebergang von icu mit mv zu icu ohne mv benutzt werden
# # Solution:
# # Variable giga useless IMO; dropped it, but check this:
# # patient |> dplyr::filter(is.na(mv_discontinued_date), mv_duration > 0) |> nrow()
# # patient |> dplyr::filter(is.na(has_mv_discontinued_in_icu)) |> nrow()

# # stattdessen erstellen von neuer Variable:

# # patient |> dplyr::filter(is.na(mv_discontinued_date)) |> nrow()
# # patient |> dplyr::filter(is.na(mv_discontinued_date) & is.na(death_date) & is.na(icu_discharge_date)) |> nrow()
# # patient |> dplyr::filter(is.na(mv_discontinued_date) & is.na(death_date) & is.na(icu_discharge_date) & is.na(hospital_discharge_date)) |> nrow()

# # mv_discontinued_date muss zuerst repariert werden. vorerst setzte mv_discontinued_date auf icu_discharge_date bzw death_date um NAs zu verringern.
# # Nachtrag: nicht relevant, da es fuer den uebergang nur von interesse ist ob mv vor icu discharge oder death eingestellt wird

# # patient <- patient |> dplyr::mutate(
# #    mv_discontinued_date = dplyr::coalesce(
# #      mv_discontinued_date,
# #      icu_discharge_date,
# #      death_date
# #    )
# # )

# # to do: warum nicht gleich mit alter variable
# # patient <- patient |> dplyr::mutate(has_mv_discontinued_in_icu_2 = ifelse(
# #    !is.na(mv_discontinued_date) & !is.na(icu_discharge_date) & mv_discontinued_date < icu_discharge_date, TRUE, FALSE
# # ))

# # table(patient$has_mv_discontinued_in_icu_2)
# # sum(is.na(patient$has_mv_discontinued_in_icu_2))
# # table(patient$has_mv_discontinued_in_icu)

# # unstimmigkeiten mit alter variable
# # patient |> dplyr::filter(has_mv_discontinued_in_icu_2 == TRUE & has_mv_discontinued_in_icu == FALSE) |> nrow()
# # patient |> dplyr::filter(has_mv_discontinued_in_icu_2 == FALSE & has_mv_discontinued_in_icu == TRUE) |> nrow()

# # ueberpruefen ob icu_discharge_date NA ist wenn patient in icu stirbt. vielleicht erklaert das unstimmigkeiten?
# # test <- patient |> dplyr::filter(is.na(icu_discharge_date)) |> dplyr::select(icu_discharge_date, death_date, hospital_discharge_date, mv_discontinued_date)
# # test |> nrow()
# # test |> dplyr::filter(is.na(hospital_discharge_date)) |> nrow() #alle
# # test |> dplyr::filter(is.na(death_date)) |> nrow()
# # test |> dplyr::filter(is.na(mv_discontinued_date)) |> nrow()

# # neue variable:
# # patient <- patient |> mutate(icu_discharge_or_death_date = coalesce(
# #    icu_discharge_date,
# #    death_date
# # ))

# # patient <- patient |> dplyr::mutate(has_mv_discontinued_in_icu_3 = ifelse(
# #    !is.na(mv_discontinued_date) & !is.na(icu_discharge_or_death_date) & mv_discontinued_date < icu_discharge_or_death_date, TRUE, FALSE
# # ))

# # table(patient$has_mv_discontinued_in_icu_3)
# # sum(is.na(patient$has_mv_discontinued_in_icu_3))
# # table(patient$has_mv_discontinued_in_icu)

# # unstimmigkeiten mit alter variable nur marginal verringert
# # trotzdem erstmal diese variable verwenden
# # patient |> dplyr::filter(has_mv_discontinued_in_icu_3 == TRUE & has_mv_discontinued_in_icu == FALSE) |> nrow()
# # patient |> dplyr::filter(has_mv_discontinued_in_icu_3 == FALSE & has_mv_discontinued_in_icu == TRUE) |> nrow()

# # test <- patient |> dplyr::filter(has_mv_discontinued_in_icu_3 == TRUE & has_mv_discontinued_in_icu == FALSE) |> dplyr::select(mv_discontinued_date, icu_discharge_date, death_date)
# # test <- patient |> dplyr::filter(has_mv_discontinued_in_icu_3 == FALSE & has_mv_discontinued_in_icu == TRUE) |> dplyr::select(mv_discontinued_date, icu_discharge_date, death_date)

# ### Indikator fuer ICU, MV ###
# # patient <- patient |> dplyr::mutate(has_mv_start_after_icu = ifelse(
# #    mv_start_date > icu_admission_date, TRUE, FALSE
# # ))

# # table(patient$has_mv_start_after_icu)
# # sum(is.na(patient$has_mv_before_icu))

# ### Indikator fuer icu discharge ###

# # to do:
# # NAs vorhanden
# # patient |> dplyr::filter(is.na(has_icu_discharge_in_60_days)) |> nrow()

# # sollten wir auch nach 60 Tagen censoren? Was genau bedeutet das fuer uns? Hier erstmal nicht gemacht fuer neue variable

# # patient <- patient |> dplyr::mutate(has_icu_discharge = ifelse(
# #   !is.na(icu_discharge_date), TRUE, FALSE
# # ))

# # patient |> dplyr::pull(has_icu_discharge) |> table()

# ### erstmal nur diese states benutzen wie in diagramm von wolfgang ###

# #####################################
# ### Transformation in long format ###
# #####################################

# # patient_long <- patient |>
# #  mutate(
# #    t0 = icu_admission_date,
# #    t_mv_start = as.numeric(difftime(mv_start_date, t0, units = "days")),
# #    t_mv_stop = as.numeric(difftime(mv_discontinued_date, t0, units = "days")),
# #    t_death = as.numeric(difftime(death_date, t0, units = "days")),
# #    t_discharge = as.numeric(difftime(icu_discharge_date, t0, units = "days")),
# #    initial_state = case_when(
# #      !is.na(t_mv_start) & t_mv_start == 0 ~ "icu_mv",
# #      TRUE ~ "icu_nomv"
# #    )
# #  ) |>
# #  select(combined_id, starts_with("t_"), initial_state,
# #         has_died, has_mv_discontinued_in_icu_3,
# #         has_mv_start_after_icu, has_icu_discharge) |>
# #  rowwise() |>
# #  do({
# #
# #    row <- .
# #
# #    transitions <- list()
# #
# #    # Initialize
# #    current_state <- row$initial_state
# #    current_time <- 0
# #
# # Helper: is death valid (i.e. before discharge)?
# #    valid_death <- !is.na(row$t_death) && (is.na(row$t_discharge) || row$t_death < row$t_discharge)
# #
# # Step 1: Start in icu_nomv
# #    if (current_state == "icu_nomv") {
# #      if (!is.na(row$t_mv_start) && row$t_mv_start > current_time) {
# #        transitions[[length(transitions) + 1]] <- tibble(
# #          from = "icu_nomv",
# #          to = "icu_mv",
# #          entry = current_time,
# #          exit = row$t_mv_start,
# #          status = 1
# #        )
# #        current_state <- "icu_mv"
# #        current_time <- row$t_mv_start
# #      } else if (valid_death && row$t_death > current_time) {
# #        transitions[[length(transitions) + 1]] <- tibble(
# #          from = "icu_nomv",
# #          to = "death",
# #         entry = current_time,
# #          exit = row$t_death,
# #          status = 1
# #        )
# #        current_state <- "death"
# #        current_time <- row$t_death
# #      } else if (!is.na(row$t_discharge) && row$t_discharge > current_time) {
# #        transitions[[length(transitions) + 1]] <- tibble(
# #          from = "icu_nomv",
# #          to = "icu_discharge",
# #          entry = current_time,
# #          exit = row$t_discharge,
# #          status = 1
# #        )
# #        current_state <- "icu_discharge"
# #        current_time <- row$t_discharge
# #      }
# #    }
# #
# # Step 2: icu_mv → icu_nomv
# #    if (current_state == "icu_mv" && !is.na(row$t_mv_stop) && row$t_mv_stop > current_time) {
# #      transitions[[length(transitions) + 1]] <- tibble(
# #        from = "icu_mv",
# #        to = "icu_nomv",
# #        entry = current_time,
# #        exit = row$t_mv_stop,
# #        status = 1
# #      )
# #      current_state <- "icu_nomv"
# #      current_time <- row$t_mv_stop
# #    }
# #
# # Step 3: icu_mv → death (only if no mv_stop or death < mv_stop)
# #    if (current_state == "icu_mv" &&
# #        valid_death &&
# #        (is.na(row$t_mv_stop) || row$t_death < row$t_mv_stop)) {
# #      transitions[[length(transitions) + 1]] <- tibble(
# #        from = "icu_mv",
# #        to = "death",
# #        entry = current_time,
# #        exit = row$t_death,
# #        status = 1
# #      )
# #      current_state <- "death"
# #      current_time <- row$t_death
# #    }
# #
# # Step 4: post-MV icu_nomv → death or discharge
# #    if (current_state == "icu_nomv") {
# #      if (valid_death && row$t_death > current_time) {
# #        transitions[[length(transitions) + 1]] <- tibble(
# #          from = "icu_nomv",
# #          to = "death",
# #          entry = current_time,
# #          exit = row$t_death,
# #          status = 1
# #       )
# #        current_state <- "death"
# #        current_time <- row$t_death
# #      } else if (!is.na(row$t_discharge) && row$t_discharge > current_time) {
# #        transitions[[length(transitions) + 1]] <- tibble(
# #          from = "icu_nomv",
# #          to = "icu_discharge",
# #          entry = current_time,
# #          exit = row$t_discharge,
# #          status = 1
# #        )
# #        current_state <- "icu_discharge"
# #        current_time <- row$t_discharge
# #      }
# #    }
# #
# # Finalize and filter
# #    if (length(transitions) > 0) {
# #  bind_rows(transitions) |>
# #    mutate(combined_id = row$combined_id) |>
# #    group_by(combined_id, entry) |>
# #    arrange(exit) |>
# #    slice(1) |>
# #    ungroup()
# # } else {
# #  tibble(
# #    combined_id = character(),
# #    from = character(),
# #    to = character(),
# #    entry = numeric(),
# #    exit = numeric(),
# #    status = integer()
# #  )
# # }
# #  }) |>
# #  ungroup() |>
# #  select(combined_id, from, to, entry, exit, status) |>
# #  rename(id = combined_id)

# # no NAs
# # patient_long |> dplyr::filter(is.na(entry)) |> nrow()
# # patient_long |> dplyr::filter(is.na(exit)) |> nrow()
# # patient_long |> dplyr::filter(is.na(from)) |> nrow()
# # patient_long |> dplyr::filter(is.na(to)) |> nrow()
# # table(patient_long$from)

# ### transition matrix ###

# # state_names <- c("icu_nomv", "icu_mv", "death", "icu_discharge")

# # trans_mat <- matrix(FALSE, nrow = 4, ncol = 4,
# #                    dimnames = list(state_names, state_names))

# # Allow transitions
# # trans_mat["icu_nomv", "icu_mv"] <- TRUE
# # trans_mat["icu_nomv", "death"] <- TRUE
# # trans_mat["icu_nomv", "icu_discharge"] <- TRUE
# # trans_mat["icu_mv", "icu_nomv"] <- TRUE
# # trans_mat["icu_mv", "death"] <- TRUE
# # trans_mat


# ### etm ###

# # etm_fit <- etm(
# #  data = patient_long,
# #  state.names = state_names,
# #  tra = trans_mat,
# #  s = 0,  # starting time
# #  cens.name = NULL,  # all transitions are observed
# # )
# # xyplot(etm_fit)

# # mvna_fit <- mvna(patient_long, state_names, trans_mat, NULL)
# # xyplot(mvna_fit)

# ###############################################################################
# ######## reshaping long formsat to br usable with multi-state models ##########
# ###############################################################################

# patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds")
# sapply(patient_long, anyNA)

# patient_long_reduced <- patient_long |> dplyr::select(study_id, time, event_type)
# sapply(patient_long_reduced, anyNA)

# ### check if any patients only had mv after death ###
# # get the time of death per patient
# death_time <- patient_long_reduced |>
#   filter(event_type == "death") |>
#   group_by(study_id) |>
#   summarise(death_time = min(time), .groups = "drop")
# # get all mv_start events and join death_time
# mv_after_death <- patient_long_reduced |>
#   filter(event_type == "mv_start") |>
#   left_join(death_time, by = "study_id") |>
#   filter(!is.na(death_time), time > death_time)
# # 0
# mv_after_death |> nrow()


# ######## transform dataset into one transition per row ########

# # 1: remove hospital_admission events and remove patients that never had mv
# patients_with_mv <- patient_long_reduced |>
#   filter(event_type == "mv_start") |>
#   pull(study_id) |>
#   unique()

# patient_cleaned <- patient_long_reduced |>
#   filter(
#     event_type != "hospital_admission",
#     study_id %in% patients_with_mv
#   ) |>
#   arrange(study_id, time)


# # 2: create initial state per patient
# initial_state <- patient_cleaned |>
#   filter(event_type == "mv_start") |>
#   group_by(study_id) |>
#   summarise(mv_start_time = min(time), .groups = "drop") |>
#   mutate(init_state = if_else(mv_start_time == 0, "icu_mv", "icu_no_mv")) |>
#   select(study_id, init_state)


# # 3: prepare for constuctions of transitions
# patient_transitions <- patient_cleaned |>
#   # add the initial state for each patient
#   left_join(initial_state, by = "study_id") |>
#   # sort each patients event by time so that they are in chronological order
#   arrange(study_id, time) |>
#   # treat each patient separately
#   group_by(study_id) |>
#   # create empty columns for later use
#   mutate(
#     from = NA_character_,
#     to = NA_character_,
#     tstart = NA_real_,
#     tstop = NA_real_,
#     state = NA_character_,
#     .before = 1
#   ) |>
#   # create list of tibbles (one per patient)
#   group_split()

# # 4: state transitions
# # iterate over list of tibbles and combine into one in the end
# transitions <- map_dfr(patient_transitions, function(df) {
#   id <- df$study_id[1]
#   events <- df |> arrange(time)

#   # initialize state, skip patient if initial state is inconsistent or NA
#   current_state <- unique(events$init_state)
#   if (length(current_state) != 1 || is.na(current_state)) {
#     return(tibble())
#   }

#   tstart <- 0
#   transitions <- list()

#   # loop through each event (for each patient)
#   for (i in seq_len(nrow(events))) {
#     event <- events$event_type[i]
#     time <- events$time[i]

#     new_state <- case_when(
#       current_state == "icu_no_mv" & event == "mv_start" ~ "icu_mv",
#       current_state == "icu_mv" & event == "mv_discontinued" ~ "icu_no_mv",
#       event == "icu_discharge" ~ "icu_discharge",
#       event == "death" ~ "death",
#       event == "hospital_discharge" ~ "hospital_discharge",
#       TRUE ~ NA_character_
#     )

#     # save transition if valid
#     if (!is.na(new_state) && new_state != current_state) {
#       transitions[[length(transitions) + 1]] <- tibble(
#         id = id,
#         tstart = tstart,
#         tstop = time,
#         from = current_state,
#         to = new_state,
#         transition = paste0(current_state, "->", new_state),
#         status = ifelse(time > 60, 0, 1)
#       )
#       tstart <- time
#       current_state <- new_state

#       # Stop after absorbing state
#       if (new_state %in% c("death", "hospital_discharge")) break
#     }
#   }

#   bind_rows(transitions)
# })


# # no missing values
# sapply(transitions, anyNA)

# # 3724 transitions with same start and stop, all to hospital_discharge correctly start from icu_discharge
# transitions |>
#   dplyr::filter(tstart == tstop) |>
#   nrow()
# # transitions |> dplyr::filter(tstart == tstop, to == "hospital_discharge") |> nrow()
# # transitions |> dplyr::filter(tstart == tstop, to == "hospital_discharge", from == "icu_discharge") |> nrow()

# # if transition to hospital_discharge add 0.04 (roughly one hour) to tstop
# # to do: discuss this!!
# # transitions <- transitions |> mutate(tstop = case_when(
# #  tstart == tstop & to == "hospital_discharge" ~ tstop + 0.04,
# #  TRUE ~ tstop
# # ))

# # 2384 left, no more to hospital_discharge
# # transitions |> dplyr::filter(tstart == tstop) |> nrow()
# # transitions |> dplyr::filter(tstart == tstop & to == "hospital_discharge") |> nrow()
# # transitions |> dplyr::filter(tstart == tstop & to == "icu_discharge") |> nrow()

# # check if people immediately stopped mv -> 7 removed
# transitions |> dplyr::filter(tstop == 0 & to == "icu_no_mv")
# ids_nomv <- transitions |>
#   dplyr::filter(tstop == 0 & to == "icu_no_mv") |>
#   dplyr::pull(id) |>
#   unique()
# transitions <- transitions |> dplyr::filter(!(id %in% ids_nomv))


# # fix transitions with tstart = tstop
# fix_zero_length_transitions <- function(data, adjustment = 0.04) {
#   data |>
#     # split the dataset by id
#     dplyr::group_by(id) |>
#     dplyr::group_split() |>
#     purrr::map_dfr(function(df) {
#       # continue until there are no zero-length transitions
#       while (any(df$tstart == df$tstop)) {
#         i <- which(df$tstart == df$tstop)[1] # take the first zero-length transition

#         # case 1: transition to death -> delete transition and change previous transition to death
#         if (df$to[i] == "death") {
#           if (i == 1) {
#             # can't merge backwards if it's the first transition —> drop it
#             df <- df[-i, ]
#           } else {
#             # merge death into previous row
#             df$to[i - 1] <- "death"
#             df$transition[i - 1] <- paste0(df$from[i - 1], "->death")
#             df$status[i - 1] <- df$status[i] # Use status from removed death row
#             df$tstop[i - 1] <- df$tstop[i] # Extend previous row to this time
#             df <- df[-i, ] # Remove the now redundant death row
#           }
#         } else {
#           # case 2: transition to anything else
#           # extend tstop by adjustment (0.04)
#           df$tstop[i] <- df$tstop[i] + adjustment

#           # for all following rows, shift their tstart and tstop forward by 0.04  !! to do: check if we should also shift tstop of following events!!
#           if (i < nrow(df)) {
#             df[(i + 1):nrow(df), c("tstart", "tstop")] <-
#               df[(i + 1):nrow(df), c("tstart", "tstop")] + adjustment
#           }
#         }
#       }
#       df
#     }) |>
#     dplyr::ungroup()
# }

# transitions <- fix_zero_length_transitions(transitions)

# # no more rows with tstart = tstop
# transitions |>
#   dplyr::filter(tstart == tstop) |>
#   nrow()

# ### build transition matrix ###
# state_names <- c("icu_no_mv", "icu_mv", "death", "icu_discharge", "hospital_discharge")

# trans_mat <- matrix(FALSE,
#   nrow = 5, ncol = 5,
#   dimnames = list(state_names, state_names)
# )

# # allow transitions
# trans_mat["icu_no_mv", "icu_mv"] <- TRUE
# trans_mat["icu_no_mv", "death"] <- TRUE
# trans_mat["icu_no_mv", "icu_discharge"] <- TRUE
# trans_mat["icu_mv", "icu_no_mv"] <- TRUE
# trans_mat["icu_mv", "death"] <- TRUE
# trans_mat["icu_discharge", "death"] <- TRUE
# trans_mat["icu_discharge", "hospital_discharge"] <- TRUE
# trans_mat


# # check for transitions that should not be allowed
# transitions |>
#   dplyr::filter(from == "icu_mv" & to == "icu_discharge") |>
#   nrow() # 202
# transitions |>
#   dplyr::filter(from == "icu_mv" & to == "hospital_discharge") |>
#   nrow() # 0
# transitions |>
#   dplyr::filter(from == "icu_no_mv" & to == "hospital_discharge") |>
#   nrow() # 2
# transitions |>
#   dplyr::filter(from == "death") |>
#   nrow() # 0
# transitions |>
#   dplyr::filter(from == "hospital_discharge") |>
#   nrow() # 0
# transitions |>
#   dplyr::filter(from == "icu_discharge" & to == "icu_mv") |>
#   nrow() # 0
# transitions |>
#   dplyr::filter(from == "icu_discharge" & to == "icu_no_mv") |>
#   nrow() # 0
# transitions |>
#   dplyr::filter(from == to) |>
#   nrow() # 0

# # for now: remove these patients
# # to do: !!! come back to this and discuss with team !!!
# ids_badtrans <- transitions |>
#   dplyr::filter(from == "icu_mv" & to == "icu_discharge") |>
#   pull(id) |>
#   unique()
# ids_badtrans <- transitions |>
#   dplyr::filter(from == "icu_no_mv" & to == "hospital_discharge") |>
#   pull(id) |>
#   unique() |>
#   vctrs::vec_c(ids_badtrans) |>
#   unique()
# transitions <- transitions |> dplyr::filter(!(id %in% ids_badtrans))

# ### minor changes to calculate nelson aalen and aalen johansen estimator ###
# transitions_etm <- transitions |>
#   mutate(
#     to = ifelse(status == 0, "cens", as.character(to)),
#     from = as.character(from)
#   ) |>
#   rename(entry = tstart, exit = tstop) |>
#   select(-c(transition))

# # nelson aalen
# nelaal <- mvna(transitions_etm, state_names, trans_mat, "cens")
# xyplot(nelaal)

# # aalen johansen
# aj <- etm(transitions_etm, state_names, trans_mat, "cens", s = 0)
# xyplot(aj)


# ################################
# ##### Sensitivity Analysis #####
# ################################

# library(tidyverse)
# library(survival)
# library(lattice)

# setwd("/home/icuanalyses")
# source("consulting05-2025-mv/code/models/function.R")

# patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds")
# patient_transitions <- create_model_df(patient_long)
# patient_transitions <- patient_transitions |>
#   dplyr::mutate(
#     from = state,
#     to = next_state
#   ) |>
#   dplyr::select(study_id, tstart, tstop, from, to, transition, censored, age, sex)

# # 1304 rows with tstart == tstop   only 933 now???
# patient_transitions |>
#   filter(tstart == tstop) |>
#   nrow()
# # remove these patients
# remove_id <- patient_transitions |>
#   filter(tstart == tstop) |>
#   pull(study_id) |>
#   unique()
# patient_transitions <- patient_transitions |> filter(!(study_id %in% remove_id))


# # calculate time being mechanically ventilated for each row
# patient_transitions <- patient_transitions |>
#   group_by(study_id) |>
#   arrange(tstart, tstop, .by_group = TRUE) |>
#   mutate(
#     # flag if ventilated during this interval
#     mv_on = ifelse(from == "mv:yes", TRUE, FALSE),

#     # interval length
#     interval = tstop - tstart,

#     # cumulative ventilation time up to each row
#     cum_mv = cumsum(ifelse(mv_on, interval, 0)),

#     # freeze the clock once MV stops
#     time_mv = cummax(ifelse(mv_on, cum_mv, lag(cum_mv, default = 0)))
#   ) |>
#   select(-mv_on, -interval, -cum_mv) |>
#   ungroup()


# ### no cutoff ###
# # set status to 0 for everything except transitions to death
# patient_transitions_cens <- patient_transitions |> mutate(
#   status = case_when(
#     censored == TRUE ~ 0,
#     to != "death" ~ 0,
#     TRUE ~ 1
#   )
# )

# # cox model
# cph_no_cutoff <- coxph(
#   formula = Surv(
#     time = tstart,
#     time2 = tstop,
#     event = status
#   ) ~ time_mv + age,
#   data = patient_transitions_cens,
#   id = study_id
# )

# cph_no_cutoff


# ### different cutoffs ###
# # create time_since_intub variable to determine cutoffs

# patient_trans_intub <- patient_transitions |>
#   group_by(study_id) |>
#   arrange(tstart, tstop, .by_group = TRUE) |>
#   mutate(
#     # Find the first tstart where MV begins, safely
#     intubation_time = if (any(from == "mv:yes")) {
#       min(tstart[from == "mv:yes"])
#     } else {
#       NA_real_
#     },

#     # Time since intubation = tstop - time MV started
#     time_since_intub = ifelse(!is.na(intubation_time),
#       tstop - intubation_time,
#       NA_real_
#     )
#   ) |>
#   select(-intubation_time) |>
#   ungroup()


# sum(is.na(patient_trans_intub$time_since_intub))

# no_mv_id <- patient_trans_intub |>
#   filter(is.na(time_since_intub)) |>
#   pull(study_id) |>
#   unique()
# test <- patient_trans_intub |> filter(study_id %in% no_mv_id)
# # patients who have mv_start and mv_discontinued at time 0. trnsitions dont show in patient_transitions
# # mv duration is set to 1 so they arent filtered out
# # TODO: how to deal with them
# # for now: remove
# patient_trans_intub <- patient_trans_intub |> filter(!(study_id %in% no_mv_id))


# # function to split death at specified cutoff
# split_death_events <- function(df, cutoff) {
#   df |>
#     mutate(
#       # classify death
#       to = case_when(
#         to == "death" & time_since_intub <= cutoff ~ "illness_death",
#         to == "death" & time_since_intub > cutoff ~ "ventilator_death",
#         TRUE ~ to
#       ),
#       # update transition
#       transition = paste(from, "->", to)
#     )
# }


# ### cutoff 2 days ###
# patient_trans_2 <- split_death_events(patient_trans_intub, cutoff = 2)

# # set status to 0 for everything except transitions to ventilator_death
# patient_trans_cens_2 <- patient_trans_2 |> mutate(
#   status = case_when(
#     censored == TRUE ~ 0,
#     to != "ventilator_death" ~ 0,
#     TRUE ~ 1
#   )
# )

# # only 4 people below threshold -> set higher
# patient_trans_cens_2 |>
#   filter(to == "illness_death") |>
#   nrow()


# ### cutoff 5 days ###
# patient_trans_5 <- split_death_events(patient_trans_intub, cutoff = 5)

# # set status to 0 for everything except transitions to ventilator_death
# patient_trans_cens_5 <- patient_trans_5 |> mutate(
#   status = case_when(
#     censored == TRUE ~ 0,
#     to != "ventilator_death" ~ 0,
#     TRUE ~ 1
#   )
# )

# # cox model
# cph_5 <- coxph(
#   formula = Surv(
#     time = tstart,
#     time2 = tstop,
#     event = status
#   ) ~ time_mv + age,
#   data = patient_trans_cens_5,
#   id = study_id
# )

# cph_5


# ### cutoff 10 days ###
# patient_trans_10 <- split_death_events(patient_trans_intub, cutoff = 10)

# # set status to 0 for everything except transitions to ventilator_death
# patient_trans_cens_10 <- patient_trans_10 |> mutate(
#   status = case_when(
#     censored == TRUE ~ 0,
#     to != "ventilator_death" ~ 0,
#     TRUE ~ 1
#   )
# )

# # cox model
# cph_10 <- coxph(
#   formula = Surv(
#     time = tstart,
#     time2 = tstop,
#     event = status
#   ) ~ time_mv + age,
#   data = patient_trans_cens_10,
#   id = study_id
# )

# cph_10




# ####################
# ####### test #######
# ####################

# impute_possible_mvno_transition <- function(patient) {
#   # This function imputes the date of mv_discontinued in case a patient has no mv_discontinued_date, but remains in the hospital
#   # i.e. has no instant discharge and is thus not moved to another hospital or smth.
#   # NOTE: This may cause instant transitions.

#   # TODO: Check how I calculated duration and all that
#   browser()
#   type3_censored_patients <- patient |>
#     dplyr::filter(censored_type3) |>
#     dplyr::summarise(.by = instant_discharge, n = dplyr::n())

#   # Some have died in hospital, some are discharged, and some have both NA --> umkodieren auf consored_type1
#   patient |>
#     dplyr::filter(censored_type3, !instant_discharge)




#   patient |>
#     dplyr::filter(censored_type3, !instant_discharge) |>
#     dplyr::mutate(
#       hospital_days = difftime(hospital_discharge_date, icu_admission_date, units = "days"),
#       test_days = difftime(death_date, icu_admission_date, units = "days")
#     ) |>
#     as.data.frame() |>
#     dplyr::summarise(.by = c(hospital_days, test_days), n = dplyr::n()) |>
#     dplyr::arrange(hospital_days, test_days)

#   message(
#     paste0(
#       "=== Imputation message:\n",
#       "Total of ",
#       sum(type3_censored_patients$n),
#       " patients are type3 censored. Of these, ",
#       type3_censored_patients |>
#         dplyr::filter(instant_discharge) |>
#         dplyr::pull(n),
#       " have an instant discharge and are thus assumed to be moved to another hospital. These cannot be imputed. The remaining ",
#       type3_censored_patients |> dplyr::filter(!instant_discharge) |> dplyr::pull(n),
#       ""
#     )
#   )
# }




# patient |>
#   filter(death_date == 1 + icu_discharge_date) |>
#   nrow()
# patient |>
#   filter(is.na(mv_discontinued_date)) |>
#   nrow()
# patient |>
#   filter(death_date == 1 + icu_discharge_date, is.na(mv_discontinued_date)) |>
#   nrow()


# load_data()

# View(patient)






# ####################################################



# impute_possible_mvno_transition(patient)


# test <- impute_possible_mvno_transition(patient)
# test |> dplyr::filter(has_mv, is.na(mv_discontinued_date), !is.na(icu_discharge_date), !instant_discharge) |> nrow()


# test_old <- read.csv2("consulting05-2025-mv/data/unittests/input_test_impute_mv_discontinued_date.csv") |>
#   dplyr::mutate(
#             year = as.factor(year), 
#             icu_id = as.factor(icu_id), 
#             combined_icu_id = as.factor(combined_icu_id), 
#             study_id = as.factor(study_id), 
#             sistersite = as.factor(sistersite), 
#             sex = as.factor(sex), 
#             age = as.numeric(age), 
#             hospital_admission_date = as.Date(hospital_admission_date), 
#             icu_admission_date = as.Date(icu_admission_date), 
#             mv_discontinued_date = as.Date(mv_discontinued_date), 
#             mv_start_date = as.Date(mv_start_date), 
#             admission_type = as.factor(admission_type), 
#             primary_diagnosis = as.factor(primary_diagnosis), 
#             apache_score = as.numeric(apache_score), 
#             sofa_pf_ratio = as.numeric(sofa_pf_ratio), 
#             sofa_score = as.numeric(sofa_score), 
#             assessment_date = as.Date(assessment_date), 
#             en_date = as.Date(en_date), 
#             pn_date = as.Date(pn_date), 
#             death_date = as.Date(death_date), 
#             icu_discharge_date = as.Date(icu_discharge_date), 
#             hospital_discharge_date = as.Date(hospital_discharge_date), 
#             end_of_obs_event = as.factor(end_of_obs_event), 
#             end_of_icu_event = as.factor(end_of_icu_event), 
#             end_of_obs_date = as.Date(end_of_obs_date), 
#             end_of_icu_date = as.Date(end_of_icu_date), 
#             hospital_days = as.numeric(hospital_days), 
#             icu_days = as.numeric(icu_days), 
#             mv_duration = as.numeric(mv_duration)
#         )

# test_new <- read.csv2("consulting05-2025-mv/data/unittests/output_test_impute_mv_discontinued_date.csv") |> 
#   dplyr::mutate(
#             year = as.factor(year), 
#             icu_id = as.factor(icu_id), 
#             combined_icu_id = as.factor(combined_icu_id), 
#             study_id = as.factor(study_id), 
#             sistersite = as.factor(sistersite), 
#             sex = as.factor(sex), 
#             age = as.numeric(age), 
#             hospital_admission_date = as.Date(hospital_admission_date, format = "%d.%m.%Y"), 
#             icu_admission_date = as.Date(icu_admission_date, format = "%d.%m.%Y"), 
#             mv_discontinued_date = as.Date(mv_discontinued_date, format = "%d.%m.%Y"), 
#             mv_start_date = as.Date(mv_start_date, format = "%d.%m.%Y"), 
#             admission_type = as.factor(admission_type), 
#             primary_diagnosis = as.factor(primary_diagnosis), 
#             apache_score = as.numeric(apache_score), 
#             sofa_pf_ratio = as.numeric(sofa_pf_ratio), 
#             sofa_score = as.numeric(sofa_score), 
#             assessment_date = as.Date(assessment_date, format = "%d.%m.%Y"), 
#             en_date = as.Date(en_date, format = "%d.%m.%Y"), 
#             pn_date = as.Date(pn_date, format = "%d.%m.%Y"), 
#             death_date = as.Date(death_date, format = "%d.%m.%Y"), 
#             icu_discharge_date = as.Date(icu_discharge_date, format = "%d.%m.%Y"), 
#             hospital_discharge_date = as.Date(hospital_discharge_date, format = "%d.%m.%Y"), 
#             end_of_obs_event = as.factor(end_of_obs_event), 
#             end_of_icu_event = as.factor(end_of_icu_event), 
#             end_of_obs_date = as.Date(end_of_obs_date, format = "%d.%m.%Y"), 
#             end_of_icu_date = as.Date(end_of_icu_date, format = "%d.%m.%Y"), 
#             hospital_days = as.numeric(hospital_days), 
#             icu_days = as.numeric(icu_days), 
#             mv_duration = as.numeric(mv_duration)
#         ) |>
#         dplyr::rename_with(~ paste0("true_", .x), -study_id)


# test_imp <- impute_possible_mvno_transition(test_old)

# test_final <- test_imp |>
#         dplyr::left_join(
#             test_new,
#             by = "study_id"
#         )

# test_final |> dplyr::select(mv_discontinued_date, true_mv_discontinued_date) # mv_discontinued drinnen lassen?
# test_final |> dplyr::select(icu_discharge_date, true_icu_discharge_date)
# test_final |> dplyr::select(end_of_obs_event, true_end_of_obs_event)
# test_final |> dplyr::select(end_of_icu_event, true_end_of_icu_event)
# test_final |> dplyr::select(censored, true_censored)
# test_final |> dplyr::select(censored_type1, true_censored_type1)
# test_final |> dplyr::select(censored_type3, true_censored_type3)
# test_final |> dplyr::select(icu_censored, true_icu_censored)
# test_final |> dplyr::select(end_of_obs_date, true_end_of_obs_date) # +60 oder + 59 für end_of_obs_date??
# test_final |> dplyr::select(end_of_icu_date, true_end_of_icu_date)
# test_final |> dplyr::select(hospital_days, true_hospital_days)
# test_final |> dplyr::select(icu_days, true_icu_days)
# test_final |> dplyr::select(mv_duration, true_mv_duration) 
# test_final |> dplyr::select(has_died, true_has_died)
# test_final |> dplyr::select(has_died_in_icu, true_has_died_in_icu)



# plot_dir = "consulting05-2025-mv/code/models/dumps/"
# baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
# model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"

# mdl_base <- readRDS(baseline_filename)
# mdl_mgcv <- readRDS(model_mgcv_filename)

# summary(mdl_base)
# summary(mdl_mgcv)

# # Get the 7th smooth (ICU random effect)
# re_smooth <- mdl_base$smooth[[7]]

# # Extract corresponding coefficients
# re_values <- coef(mdl_base)[re_smooth$first.para:re_smooth$last.para]

# # Create a dataframe
# re_df <- data.frame(
#   icu_id = re_smooth$term,  # may just be a single name like "icu_id"
#   effect = re_values
# )

# # Quick plot
# library(ggplot2)
# ggplot(re_df, aes(x = reorder(seq_along(effect), effect), y = effect)) +
#   geom_point() +
#   labs(
#     x = "ICU (index)",
#     y = "Random effect (log-odds)",
#     title = "ICU-level random intercepts from GAM"
#   ) +
#   theme_minimal()


# re <- coef(mdl_base)[mdl_base$smooth[[7]]$first.para:mdl_base$smooth[[7]]$last.para]
# sd_re <- sd(re)
# exp(sd_re)



# plot_data <- data.frame(
#   icu_id = as.factor(unique(patient$icu_id)),
#   effect = coef(mdl_base)[mdl_base$smooth[[7]]$first.para:mdl_base$smooth[[7]]$last.para]
# )

# plot_data$odds_ratio <- exp(plot_data$effect)
# summary(plot_data$odds_ratio)


# ggplot(plot_data, aes(x = effect)) +
#   geom_histogram(bins = 30) +
#   labs(x = "Random effect (log-odds)", y = "Count of ICUs") +
#   theme_minimal()

##########################################
### information about removed patients ###
##########################################

removed_patient <- readRDS("consulting05-2025-mv/data/removed_patient.Rds")

table(removed_patient$comment)
table(removed_patient$cause)
sum(is.na(removed_patient$cause))

nrow(patient)
# 21357, this is more than the 21100 we expected
nrow(patient) + nrow(removed_patient) 


all_ids <- c(removed_patient$study_id, patient$study_id)
length(all_ids) #21357
# 21100 unique ids, so some duplicates
all_ids |> unique() |> length()


nrow(removed_patient) #5262
removed_patient |> pull(study_id) |> unique() |> length() #5005
# some patients included multiple times in removed_patients (they fulfill multiple exclusion criteria)
nrow(patient) + 5005 

# find them
duplicate_ids <- table(as.character(removed_patient$study_id))
duplicate_ids <- dup_ids[dup_ids > 1]  
duplicate_ids
length(duplicate_ids)
sum(duplicate_ids)
max(duplicate_ids)

removed_patient |> filter(study_id == "2014_154208")
removed_patient |> filter(study_id == "2010_1927")

# get detailed reasons for each cause
removed_patient |> filter(cause == "excluded") |> pull(comment) |> table()
removed_patient |> filter(cause == "incomplete") |> pull(comment) |> table()
removed_patient |> filter(cause == "inconsistent") |> pull(comment) |> table()
removed_patient |> filter(cause == "missing values") |> pull(comment) |> table()
removed_patient |> filter(cause == "unrealistic") |> pull(comment) |> table()


# function to keep only one row/cause per patient
remove_duplicate_id <- function(data, id_col = "study_id", 
                                  cause_col = "cause", 
                                  cause_priority) {
  
  # convert column names to symbols
  id <- rlang::sym(id_col)
  cause <- rlang::sym(cause_col)
  
  data |>
    mutate(
      cause_rank = match(!!cause, cause_priority)
    ) |>
    arrange(!!id, cause_rank) |>       # sort by id and best-ranked cause
    group_by(!!id) |>
    slice(1) |>                        # keep only first per id
    ungroup() |>
    select(-cause_rank)              
}

cause_priority <- c("excluded", "missing values", "incomplete", "inconsistent", "unrealistic")

removed_pat_clean <- remove_duplicate_id(
    removed_patient, cause_priority = cause_priority
)

# everything seems in order now
nrow(removed_pat_clean)
removed_pat_clean |> pull(study_id) |> unique() |> length()


removed_pat_clean |> pull(cause) |> table()

removed_pat_clean |> filter(cause == "excluded") |> pull(comment) |> table()
removed_pat_clean |> filter(cause == "incomplete") |> pull(comment) |> table()
removed_pat_clean |> filter(cause == "inconsistent") |> pull(comment) |> table()
removed_pat_clean |> filter(cause == "missing values") |> pull(comment) |> table()
removed_pat_clean |> filter(cause == "unrealistic") |> pull(comment) |> table()


#########################
### original datasets ###
#########################

patient_sas <- haven::read_sas("sasdata/patientinfo.sas7bdat", encoding = "latin1")

# unique icu ids in original and final version of dataset
patient_sas |> pull(icuid) |> unique() |> length()
patient |> pull(icu_id) |> unique() |> length()

# unique combined icu ids (consistent over years)
patient_sas |> pull(combinedicuid) |> unique() |> length()
patient |> pull(combined_icu_id) |> unique() |> length()
# -> 10 ICUs are removed in the final dataset

# icu dataset
icu_sas <- haven::read_sas("sasdata/icuinfo.sas7bdat", encoding = "latin1")
icu_sas |> pull(icuid) |> unique() |> length() # same as patient_sas
# number of countries
icu_sas |> pull(countryid) |> unique() |> length()
patient |> pull(country_id) |> unique() |> length()
# -> all countries stay in dataset


# daily dataset
daily_sas <- haven::read_sas("sasdata/obsinfo.sas7bdat", encoding = "latin1")
