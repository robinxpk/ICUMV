source("consulting05-2025-mv/code/models/function.R")
patient <- readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds")

test_create_start_stop_format <- function(patient_long) {
    # 0.a) Add person with same event times as death time --> should crash function
    death_id <- patient_long |>
        dplyr::filter(has_died) |>
        head(1) |>
        dplyr::pull(study_id)
    death_time <- patient_long |>
        dplyr::filter(study_id == death_id, event_type == "death") |>
        dplyr::pull(time)
    error_death_patient_long <- patient_long |>
        dplyr::mutate(time = dplyr::if_else(study_id == death_id, death_time, time))
    testthat::expect_error(create_start_stop_format(error_death_patient_long), regexp = "ERROR: Some patients seem to have events at the same time as they die.")

    # 0.b) Add person with same event times as censoring time --> should crash function
    censored_id <- patient_long |>
        dplyr::filter(censored) |>
        head(1) |>
        dplyr::pull(study_id)
    censored_time <- patient_long |>
        dplyr::filter(study_id == censored_id, event_type == "censored") |>
        dplyr::pull(time)
    error_censored_patient_long <- patient_long |>
        dplyr::mutate(time = dplyr::if_else(study_id == censored_id, censored_time, time))
    testthat::expect_error(create_start_stop_format(error_censored_patient_long), regexp = "ERROR: Some patients seem to have events at the same time as they are censored.")

    # 0.c) Add people with instant transitions
    # testthat::expect_error(create_start_stop_format(error_censored_patient_long), regexp = "ERROR: There remain instant transitions in the data frame.")

    # 0.d)
    # "ERROR: There are transitions from censored state. This should not happen."

    # 0.e) Add unallowed transitions

    # 1) Check if start stop format works properly for patients:
    result <- patient_long |> create_start_stop_format(
        state_mapping = list(
            "icu_admission" = "mv:no",
            "mv_start" = "mv:yes",
            "mv_discontinued" = "mv:no",
            "icu_discharge" = "hospital",
            "hospital_discharge" = "discharge",
            "death" = "death",
            "censored" = "censored"
        ),
        debug = FALSE
    )


    ### Select ids from data that I use to compare the results of the function with the ground truth
    ## Uncensored - hospital
    # (mv:no ->) mv:yes -> mv:no -> hospital -> discharge
    id_hosp_discharge <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), !is.na(icu_discharge_time), !is.na(hospital_discharge_time)
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_hosp_discharge)
    # (mv:no ->) mv:yes -> mv:no -> hospital -> death
    id_hosp_death <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), !is.na(icu_discharge_time), !is.na(death_time)
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_hosp_death)
    ## Censored - hospital (censored type1 - there is no censored type3 in hospital bc type3 only occurs for those that have odd behavior on icu)
    # (mv:no ->) mv:yes -> mv:no -> hospital -> censored
    id_hosp_cens_type1 <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), !is.na(icu_discharge_time), !is.na(censored_time), censored_type1
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_hosp_cens_type1)
    ###
    ###
    ## Uncensored - ICU
    # (mv:no ->) mv:yes -> mv:no -> death
    id_icu_death <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), is.na(icu_discharge_time), !is.na(death_time)
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_icu_death)
    # (mv:no ->) mv:yes -> death
    id_icu_death_with_mv <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), is.na(mv_discontinued_time), is.na(icu_discharge_time), !is.na(death_time)
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_icu_death_with_mv)
    ## Censored - ICU
    # mv:yes -> mv:no -> hospital -> censored
    id_icu_cens_type1 <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), !is.na(censored_time), censored_type1,
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_icu_cens_type1)
    id_icu_cens_type3 <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), !is.na(censored_time), censored_type3,
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_icu_cens_type3)

    ids <- c(
        # (mv:no ->) mv:yes -> mv:no -> hospital -> discharge
        id_hosp_discharge,
        # (mv:no ->) mv:yes -> mv:no -> hospital -> death
        id_hosp_death,
        # (mv:no ->) mv:yes -> mv:no -> hospital -> censored
        id_hosp_cens_type1,
        # (mv:no ->) mv:yes -> mv:no -> death
        id_icu_death,
        # (mv:no ->) mv:yes -> death
        id_icu_death_with_mv,
        # mv:yes -> mv:no -> hospital -> censored_type1
        id_icu_cens_type1,
        # mv:yes -> mv:no -> hospital -> censored_type3
        id_icu_cens_type3
    )


    # Use external .csv-file because it's easier to keep the ground truth ordered in a file easily viewed
    ground_truth <- read.csv2("consulting05-2025-mv/data/unittest_ground_truth_create_start_stop_format.csv") |>
        dplyr::mutate(
            merge_col = paste0(id, true_transition)
        )
    # Check that all ids are in data
    assertthat::assert_that(all(ids %in% ground_truth$id), msg = "ERROR: No ground truth for all selected IDs")

    compare <- result |>
        dplyr::mutate(merge_col = paste0(id, transition)) |>
        dplyr::select(dplyr::all_of(gsub("true_", "", names(ground_truth))), merge_col) |>
        dplyr::left_join(
            ground_truth |> dplyr::select(-id),
            by = "merge_col"
        ) |>
        dplyr::filter(id %in% ids)


    testthat::test_that(
        "TSTART works properly",
        {
            testthat::expect_true(all(compare$tstart == compare$true_tstart))
        }
    )

    testthat::test_that(
        "TSTOP works properly",
        {
            testthat::expect_true(all(compare$tstop == compare$true_tstop))
        }
    )


    testthat::test_that(
        "FROM works properly",
        {
            testthat::expect_true(all(compare$from == compare$true_from))
        }
    )


    testthat::test_that(
        "TO works properly",
        {
            testthat::expect_true(all(compare$to == compare$true_to))
        }
    )


    testthat::test_that(
        "TRANSITION works properly",
        {
            testthat::expect_true(all(compare$transition == compare$true_transition))
        }
    )


    # Check that all true_ columns I expect in the ground truth to be present so I can compare values

    # Compare result to ground_truth



    # Check that rename mapping worked too
    # Check that mv_duration time varying thing works correctly
}

test_augment_data <- function(patient_long) {
    # Test: All allowed transitions contained?
    result <- patient_long |>
        create_start_stop_format(
            state_mapping = list(
                "icu_admission" = "mv:no",
                "mv_start" = "mv:yes",
                "mv_discontinued" = "mv:no",
                "icu_discharge" = "hospital",
                "hospital_discharge" = "discharge",
                "death" = "death",
                "censored" = "censored"
            ),
            debug = FALSE
        ) |>
        augment_data()

    ### Select ids from data that I use to compare the results of the function with the ground truth
    ## Uncensored - hospital
    # (mv:no ->) mv:yes -> mv:no -> hospital -> discharge
    id_hosp_discharge <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), !is.na(icu_discharge_time), !is.na(hospital_discharge_time)
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_hosp_discharge)
    # (mv:no ->) mv:yes -> mv:no -> hospital -> death
    id_hosp_death <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), !is.na(icu_discharge_time), !is.na(death_time)
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_hosp_death)
    ## Censored - hospital (censored type1 - there is no censored type3 in hospital bc type3 only occurs for those that have odd behavior on icu)
    # (mv:no ->) mv:yes -> mv:no -> hospital -> censored
    id_hosp_cens_type1 <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), !is.na(icu_discharge_time), !is.na(censored_time), censored_type1
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_hosp_cens_type1)
    ###
    ###
    ## Uncensored - ICU
    # (mv:no ->) mv:yes -> mv:no -> death
    id_icu_death <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), is.na(icu_discharge_time), !is.na(death_time)
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_icu_death)
    # (mv:no ->) mv:yes -> death
    id_icu_death_with_mv <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), is.na(mv_discontinued_time), is.na(icu_discharge_time), !is.na(death_time)
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_icu_death_with_mv)
    ## Censored - ICU
    # mv:yes -> mv:no -> hospital -> censored
    id_icu_cens_type1 <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), !is.na(censored_time), censored_type1,
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_icu_cens_type1)
    id_icu_cens_type3 <- patient |>
        dplyr::filter(
            !is.na(mv_start_time), !is.na(mv_discontinued_time), !is.na(censored_time), censored_type3,
        ) |>
        dplyr::summarise(.by = study_id) |>
        head(1) |>
        dplyr::pull(study_id) |>
        as.character()
    result |> dplyr::filter(id == id_icu_cens_type3)

    ids <- c(
        # (mv:no ->) mv:yes -> mv:no -> hospital -> discharge
        id_hosp_discharge,
        # (mv:no ->) mv:yes -> mv:no -> hospital -> death
        id_hosp_death,
        # (mv:no ->) mv:yes -> mv:no -> hospital -> censored
        id_hosp_cens_type1,
        # (mv:no ->) mv:yes -> mv:no -> death
        id_icu_death,
        # (mv:no ->) mv:yes -> death
        id_icu_death_with_mv,
        # mv:yes -> mv:no -> hospital -> censored_type1
        id_icu_cens_type1,
        # mv:yes -> mv:no -> hospital -> censored_type3
        id_icu_cens_type3
    )

    ground_truth <- read.csv2("consulting05-2025-mv/data/unittest_ground_truth_augment_data.csv") |>
        dplyr::mutate(
            merge_col = paste0(id, true_transition)
        )

    # Check that all ids are in data
    assertthat::assert_that(all(ids %in% ground_truth$id), msg = "ERROR: No ground truth for all selected IDs")

    compare <- result |>
        dplyr::mutate(merge_col = paste0(id, transition_label)) |>
        dplyr::select(dplyr::all_of(gsub("true_", "", names(ground_truth))), merge_col, transition_label, from_lab, to_lab) |>
        dplyr::filter(id %in% ids) |>
        dplyr::left_join(
            ground_truth |> dplyr::select(-id),
            by = "merge_col"
        )

    testthat::test_that(
        "TSTART works properly",
        {
            testthat::expect_true(all(compare$tstart == compare$true_tstart))
        }
    )

    testthat::test_that(
        "TSTOP works properly",
        {
            testthat::expect_true(all(compare$tstop == compare$true_tstop))
        }
    )

    testthat::test_that(
        "FROM works properly",
        {
            testthat::expect_true(all(compare$from_lab == compare$true_from))
        }
    )


    testthat::test_that(
        "TO works properly",
        {
            testthat::expect_true(all(compare$to_lab == compare$true_to))
        }
    )


    testthat::test_that(
        "TRANSITION works properly",
        {
            testthat::expect_true(all(compare$transition_label == compare$true_transition))
        }
    )

    testthat::test_that(
        "STATUS works properly",
        {
            testthat::expect_true(all(compare$status == compare$true_status))
        }
    )
}

test_bias <- function() {
    # Check data adjustment to correct for potential palliative bias
    # If patient dies 2 days after mv_discontinued, consider these as died with mv
    # -- Here, mv_discontinued not due to improvement in clinical status
    # Relevant cases: patient |> dplyr::filter(death_time <= mv_discontinued_time + 2)
}


test_create_start_stop_format(patient_long)
test_augment_data(patient_long)
