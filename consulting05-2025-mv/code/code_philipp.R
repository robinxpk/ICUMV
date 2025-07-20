library(tidyverse)
library(lattice)
library(etm)
library(mvna)
library(lubridate) 

patient <- readRDS("consulting05-2025-mv/data/patient.Rds")

sum(is.na(patient$mv_start_date))
patient |> dplyr::filter(is.na(mv_duration)) |> nrow()
patient |> dplyr::filter(mv_duration == 0) |> nrow()
test <- patient |> dplyr::filter(mv_duration == 0) |> 
    dplyr::select(mv_start_date, mv_discontinued_date, icu_discharge_date, 
                  death_date, hospital_discharge_date, icu_days, has_mv_before_icu)

patient |> dplyr::filter(has_mv_before_icu == FALSE) |> nrow()
patient |> dplyr::filter(has_mv_before_icu == FALSE) |> 
    dplyr::filter(mv_start_date > icu_admission_date) |> nrow()
patient |> dplyr::filter(has_mv_before_icu == FALSE) |> 
    dplyr::filter(mv_start_date == icu_admission_date) |> nrow()
patient |> dplyr::filter(has_mv_before_icu == FALSE) |> 
    dplyr::filter(mv_start_date < icu_admission_date) |> nrow()

# alle um exakt 12 Uhr am gleichen Tag, wahrscheinlich administrativ und eigentlich gleichzeitig
patient |> dplyr::filter(has_mv_before_icu == FALSE) |> 
    dplyr::filter(mv_start_date < icu_admission_date) |> 
    dplyr::select(mv_start_date, icu_admission_date)

# to do:
# - ueberpruefen ob leute die nicht gestorben sind aber kein hospital discharge date haben censored sind
# - anzahl has_dies = false und NA bei death_date stimmt nicht ueberein
# 2657 Patienten sind nicht gestorben aber haben kein hospital discharge date
  # Solution:
  # -> No hospital discharge AND not censored is all right, bc we care about icu discharge. 
  # That is, someone may still be in hospital and alive, but discharged from icu and thus not censored for our purpose
  # Added to load_data function: check that !has_died & is.na(icu_discharge_date) --> censored
patient |> dplyr::filter(has_died == FALSE) |> nrow()
patient |> dplyr::filter(has_died == FALSE & is.na(hospital_discharge_date)) |> nrow()
patient |> dplyr::filter(is.na(death_date) & is.na(hospital_discharge_date)) |> nrow()

# 936 Patienten sind nicht gestorben aber haben kein icu discharge date
patient |> dplyr::filter(has_died == FALSE & is.na(icu_discharge_date)) |> nrow()
patient |> dplyr::filter(is.na(death_date) & is.na(icu_discharge_date)) |> nrow()

# to do:
# 10 patients mit hospital discharge date obwohl has_died = true -> now 21
  # Solution:
  # Weird shit :D 
  # Filter these? 
patient |> dplyr::filter(has_died == TRUE & !is.na(hospital_discharge_date)) |> nrow()
patient |> dplyr::filter(has_died == TRUE & !is.na(hospital_discharge_date)) |> dplyr::select(hospital_discharge_date, death_date, icu_discharge_date) |> print(n = 50)

# to do 
# 35 patients mit einem death date obwohl has_died = flase
  # Solution: solved
patient |> dplyr::filter(!is.na(death_date) & has_died == FALSE) |> nrow()
test <- patient |> dplyr::filter(!is.na(death_date) & has_died == FALSE) |> dplyr::select(death_date, icu_discharge_date, hospital_discharge_date)

# 0 patients ohne death date wenn has_dies = true
patient |> dplyr::filter(is.na(death_date) & has_died == TRUE) |> nrow()

############################################################################
### Erstellen der Indikatorvariablen für die möglichen state-uebergaenge ###
############################################################################

### Indikator fuer death ###
# has_died hat keine NAs und kann benutzt werden, nur das Problem mit has_died = false aber existierendem death_date muss behoben werden
# falls uns nur Tode in der icu interessieren muss die variable neu erstellt werden

### Indikator fuer ICU, no MV ###
# to do:
# viele NAs in has_mv_discontinued_in_icu, kann nicht ohne weiteres für den Uebergang von icu mit mv zu icu ohne mv benutzt werden
  # Solution: 
  # Variable giga useless IMO; dropped it, but check this:
  # patient |> dplyr::filter(is.na(mv_discontinued_date), mv_duration > 0) |> nrow()
patient |> dplyr::filter(is.na(has_mv_discontinued_in_icu)) |> nrow()

# stattdessen erstellen von neuer Variable: 

patient |> dplyr::filter(is.na(mv_discontinued_date)) |> nrow()
patient |> dplyr::filter(is.na(mv_discontinued_date) & is.na(death_date) & is.na(icu_discharge_date)) |> nrow()
patient |> dplyr::filter(is.na(mv_discontinued_date) & is.na(death_date) & is.na(icu_discharge_date) & is.na(hospital_discharge_date)) |> nrow()

# mv_discontinued_date muss zuerst repariert werden. vorerst setzte mv_discontinued_date auf icu_discharge_date bzw death_date um NAs zu verringern. 
# Nachtrag: nicht relevant, da es fuer den uebergang nur von interesse ist ob mv vor icu discharge oder death eingestellt wird

#patient <- patient |> dplyr::mutate(
#    mv_discontinued_date = dplyr::coalesce(
#      mv_discontinued_date,
#      icu_discharge_date,
#      death_date
#    )
#)

# to do: warum nicht gleich mit alter variable
patient <- patient |> dplyr::mutate(has_mv_discontinued_in_icu_2 = ifelse(
    !is.na(mv_discontinued_date) & !is.na(icu_discharge_date) & mv_discontinued_date < icu_discharge_date, TRUE, FALSE
))

table(patient$has_mv_discontinued_in_icu_2)
sum(is.na(patient$has_mv_discontinued_in_icu_2))
table(patient$has_mv_discontinued_in_icu)

# unstimmigkeiten mit alter variable
patient |> dplyr::filter(has_mv_discontinued_in_icu_2 == TRUE & has_mv_discontinued_in_icu == FALSE) |> nrow()
patient |> dplyr::filter(has_mv_discontinued_in_icu_2 == FALSE & has_mv_discontinued_in_icu == TRUE) |> nrow()

# ueberpruefen ob icu_discharge_date NA ist wenn patient in icu stirbt. vielleicht erklaert das unstimmigkeiten?
test <- patient |> dplyr::filter(is.na(icu_discharge_date)) |> dplyr::select(icu_discharge_date, death_date, hospital_discharge_date, mv_discontinued_date)
test |> nrow()
test |> dplyr::filter(is.na(hospital_discharge_date)) |> nrow() #alle
test |> dplyr::filter(is.na(death_date)) |> nrow()
test |> dplyr::filter(is.na(mv_discontinued_date)) |> nrow()

# neue variable: 
patient <- patient |> mutate(icu_discharge_or_death_date = coalesce(
    icu_discharge_date,
    death_date
))

patient <- patient |> dplyr::mutate(has_mv_discontinued_in_icu_3 = ifelse(
    !is.na(mv_discontinued_date) & !is.na(icu_discharge_or_death_date) & mv_discontinued_date < icu_discharge_or_death_date, TRUE, FALSE
))

table(patient$has_mv_discontinued_in_icu_3)
sum(is.na(patient$has_mv_discontinued_in_icu_3))
table(patient$has_mv_discontinued_in_icu)

# unstimmigkeiten mit alter variable nur marginal verringert
# trotzdem erstmal diese variable verwenden
patient |> dplyr::filter(has_mv_discontinued_in_icu_3 == TRUE & has_mv_discontinued_in_icu == FALSE) |> nrow()
patient |> dplyr::filter(has_mv_discontinued_in_icu_3 == FALSE & has_mv_discontinued_in_icu == TRUE) |> nrow()

test <- patient |> dplyr::filter(has_mv_discontinued_in_icu_3 == TRUE & has_mv_discontinued_in_icu == FALSE) |> dplyr::select(mv_discontinued_date, icu_discharge_date, death_date)
test <- patient |> dplyr::filter(has_mv_discontinued_in_icu_3 == FALSE & has_mv_discontinued_in_icu == TRUE) |> dplyr::select(mv_discontinued_date, icu_discharge_date, death_date)

### Indikator fuer ICU, MV ###
patient <- patient |> dplyr::mutate(has_mv_start_after_icu = ifelse(
    mv_start_date > icu_admission_date, TRUE, FALSE
))

table(patient$has_mv_start_after_icu)
sum(is.na(patient$has_mv_before_icu))

### Indikator fuer icu discharge ###

# to do:
# NAs vorhanden
patient |> dplyr::filter(is.na(has_icu_discharge_in_60_days)) |> nrow()

# sollten wir auch nach 60 Tagen censoren? Was genau bedeutet das fuer uns? Hier erstmal nicht gemacht fuer neue variable

patient <- patient |> dplyr::mutate(has_icu_discharge = ifelse(
    !is.na(icu_discharge_date), TRUE, FALSE
))

patient |> dplyr::pull(has_icu_discharge) |> table()

### erstmal nur diese states benutzen wie in diagramm von wolfgang ###

#####################################
### Transformation in long format ###
#####################################

patient_long <- patient |>
  mutate(
    t0 = icu_admission_date,
    t_mv_start = as.numeric(difftime(mv_start_date, t0, units = "days")),
    t_mv_stop = as.numeric(difftime(mv_discontinued_date, t0, units = "days")),
    t_death = as.numeric(difftime(death_date, t0, units = "days")),
    t_discharge = as.numeric(difftime(icu_discharge_date, t0, units = "days")),
    initial_state = case_when(
      !is.na(t_mv_start) & t_mv_start == 0 ~ "icu_mv",
      TRUE ~ "icu_nomv"
    )
  ) |>
  select(combined_id, starts_with("t_"), initial_state,
         has_died, has_mv_discontinued_in_icu_3,
         has_mv_start_after_icu, has_icu_discharge) |>
  rowwise() |>
  do({

    row <- .

    transitions <- list()

    # Initialize
    current_state <- row$initial_state
    current_time <- 0

    # Helper: is death valid (i.e. before discharge)?
    valid_death <- !is.na(row$t_death) && (is.na(row$t_discharge) || row$t_death < row$t_discharge)

    # Step 1: Start in icu_nomv
    if (current_state == "icu_nomv") {
      if (!is.na(row$t_mv_start) && row$t_mv_start > current_time) {
        transitions[[length(transitions) + 1]] <- tibble(
          from = "icu_nomv",
          to = "icu_mv",
          entry = current_time,
          exit = row$t_mv_start,
          status = 1
        )
        current_state <- "icu_mv"
        current_time <- row$t_mv_start
      } else if (valid_death && row$t_death > current_time) {
        transitions[[length(transitions) + 1]] <- tibble(
          from = "icu_nomv",
          to = "death",
          entry = current_time,
          exit = row$t_death,
          status = 1
        )
        current_state <- "death"
        current_time <- row$t_death
      } else if (!is.na(row$t_discharge) && row$t_discharge > current_time) {
        transitions[[length(transitions) + 1]] <- tibble(
          from = "icu_nomv",
          to = "icu_discharge",
          entry = current_time,
          exit = row$t_discharge,
          status = 1
        )
        current_state <- "icu_discharge"
        current_time <- row$t_discharge
      }
    }

    # Step 2: icu_mv → icu_nomv
    if (current_state == "icu_mv" && !is.na(row$t_mv_stop) && row$t_mv_stop > current_time) {
      transitions[[length(transitions) + 1]] <- tibble(
        from = "icu_mv",
        to = "icu_nomv",
        entry = current_time,
        exit = row$t_mv_stop,
        status = 1
      )
      current_state <- "icu_nomv"
      current_time <- row$t_mv_stop
    }

    # Step 3: icu_mv → death (only if no mv_stop or death < mv_stop)
    if (current_state == "icu_mv" &&
        valid_death &&
        (is.na(row$t_mv_stop) || row$t_death < row$t_mv_stop)) {
      transitions[[length(transitions) + 1]] <- tibble(
        from = "icu_mv",
        to = "death",
        entry = current_time,
        exit = row$t_death,
        status = 1
      )
      current_state <- "death"
      current_time <- row$t_death
    }

    # Step 4: post-MV icu_nomv → death or discharge
    if (current_state == "icu_nomv") {
      if (valid_death && row$t_death > current_time) {
        transitions[[length(transitions) + 1]] <- tibble(
          from = "icu_nomv",
          to = "death",
          entry = current_time,
          exit = row$t_death,
          status = 1
        )
        current_state <- "death"
        current_time <- row$t_death
      } else if (!is.na(row$t_discharge) && row$t_discharge > current_time) {
        transitions[[length(transitions) + 1]] <- tibble(
          from = "icu_nomv",
          to = "icu_discharge",
          entry = current_time,
          exit = row$t_discharge,
          status = 1
        )
        current_state <- "icu_discharge"
        current_time <- row$t_discharge
      }
    }

    # Finalize and filter
    if (length(transitions) > 0) {
  bind_rows(transitions) |>
    mutate(combined_id = row$combined_id) |>
    group_by(combined_id, entry) |>
    arrange(exit) |>
    slice(1) |>
    ungroup()
} else {
  tibble(
    combined_id = character(),
    from = character(),
    to = character(),
    entry = numeric(),
    exit = numeric(),
    status = integer()
  )
}
  }) |>
  ungroup() |>
  select(combined_id, from, to, entry, exit, status) |>
  rename(id = combined_id)

# no NAs
patient_long |> dplyr::filter(is.na(entry)) |> nrow()
patient_long |> dplyr::filter(is.na(exit)) |> nrow()
patient_long |> dplyr::filter(is.na(from)) |> nrow()
patient_long |> dplyr::filter(is.na(to)) |> nrow()
table(patient_long$from)

### transition matrix ###

state_names <- c("icu_nomv", "icu_mv", "death", "icu_discharge")

trans_mat <- matrix(FALSE, nrow = 4, ncol = 4,
                    dimnames = list(state_names, state_names))

# Allow transitions
trans_mat["icu_nomv", "icu_mv"] <- TRUE
trans_mat["icu_nomv", "death"] <- TRUE
trans_mat["icu_nomv", "icu_discharge"] <- TRUE
trans_mat["icu_mv", "icu_nomv"] <- TRUE
trans_mat["icu_mv", "death"] <- TRUE
trans_mat


### etm ###

etm_fit <- etm(
  data = patient_long,
  state.names = state_names,
  tra = trans_mat,
  s = 0,  # starting time
  cens.name = NULL,  # all transitions are observed
)
xyplot(etm_fit)

mvna_fit <- mvna(patient_long, state_names, trans_mat, NULL)
xyplot(mvna_fit)

##############################
######## 20.07.2025 ##########
##############################

patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds")

patient_long <- patient_long |> dplyr::select(study_id, time, event_type)

# test fuer git
