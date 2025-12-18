# Modeling Transitions of Critically Ill Patients admitted to the ICU with Multi-State Models #

This repository contains the full analysis workflow for the study on mechanical ventilation (MV) in the ICU. 
The goal of the project is to quantify how the exposure variable `completed_MV_duration` is associated with patient survival during intubation and after extubation. 
To do so, the project uses a multi-state framework with transition-specific hazards. 

This repository is structured in: 
1. Data pipeline: The `load_data`-function in `load_data.R` which contains the whole logic to transform the raw data into data frames one can work with. This function uses `load_data_config.R` and `load_data_functions.R` to work properly.
2. Model fitting: Code to fit the GAMM specified in the report in `pem_fit_mgcv.R` and the code to fit the palliative-extubation-model examined in our sensitivity analysis. The latter is found in `pem_fit_palliative_extubation.R`
3. Plots and outputs: Reproducible code to generate all figures and tables we presented in our report. For descriptive plots, see `plot_helper.R` and `descriptives.R`. For all model results, see `pem_results_analysis.R` and `functions.R`.

The following describes the data pipeline in detail. 

## Data Pipeline ##

As mentioned above, all logic for the data pipeline is contained in `load_data.R`, `load_data_functions.R` and `load_data_config.R`. 
The user can then import the `load_data` file which contains the `load_data`-function. 
This function allows for additional arguments and then saves the produced data frame in a specified data folder.

We first explain the `load_data_config.R` file and then the main `load_data.R` file and reference any helper function in `load_data_functions.R` when necessary. 

## The Data Config ##

This file contains all rather large objects that we moved into an external file to improve the readability in the `load_data.R` file. 

| Name                            | Use case                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   | 
|:--------------------------------|:-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `sistersite_codes`              | Mapping of country names to indices contained in the data.                                                                                                                                                                                                                                                                                                                                                                                                                                 | 
| `primary diagnosis_codes`       | Mapping of primary diagnosis names to indices contained in the data                                                                                                                                                                                                                                                                                                                                                                                                                        | 
| `patient_rename_list`           | Mapping of old patient names and new patient names. Used to standardize the variable names.                                                                                                                                                                                                                                                                                                                                                                                                | 
| `excluded_cols_for_orig_prefix` | The initial data contains a multitude of variables. Far more than needed for our analysis. Thus, we introduced the prefix `orig` for all original variables. The user can decide if those variables are removed when loading the data or not. Removing all those variables has the upside of less clutter when getting started with the data.                                                                                                                                              | 
| `patient_encoding_triplets`     | This is a list of lists which are used to format the columns. In each list, the `col` value refers to the variable name. Here, use the updated names from `patient_rename_list` in case you changed those. `type` refers to the  type the variable is supposed to be. `lookup_list` is either `NULL` or denotes a list in which the observed values are mapped values the user wants to work with. `default` allows to specify a default value in case the entry in the column is missing. | 
| `daily_rename_list`             | See `patient_rename_list`, but it applies to the `daily` data set.                                                                                                                                                                                                                                                                                                                                                                                                                         | 
| `relevant_variabes_daily`       | These are the variable the `daily` data set may be reduced to for our analysis.                                                                                                                                                                                                                                                                                                                                                                                                            | 
| `daily_encoding_triplet`        | See `patient_encoding_triplets`.                                                                                                                                                                                                                                                                                                                                                                                                                                                           | 
| `country_mapping`               | Mapping of country names to indices contained in the data. Difference to `sistersite_codes` is that the variable `country` in the data contains a lot more different indices than `sistersite`.                                                                                                                                                                                                                                                                                            | 
| `icu_rename_list`       | See `patient_rename_list`.       | 
| `icu_encoding_triplets` | See `patient_encoding_triplets`. | 


## `load_data()` ## 

When loading the data, the user imports the R-file `load_data.R` using `source("consulting05-2025-mv/code/models/function.R")` and then calls `load_data()`. 

The function accepts the following arguments: 

| Name                    | Default | Use case                                                                                                                       | 
|:------------------------|:--------|:-------------------------------------------------------------------------------------------------------------------------------|
| `mindays_surv`          | $5$     | Minimal number of days after ICU admission that a patient has to survive. Any patient below this threshold is filtered out.    | 
| `mindays_icu`           | $4$     | Minimal number of days after ICU admission that a patient has to stay on the ICU. Any patient below this threshold is removed. | 
| `filter_orig_variables` | `TRUE`  | Flag if those variables with the `orig`-prefix are filtered out or not (see Data Config section)                                                    | 
| `error_date_flag`             | 1111-01-01 | `load_data` frequently replaces dates. Because it is valid for a date to be NA, the `error_date_flag` is used to signal that something went wrong during date-handling. This is the flag the `assert`-cases check for. | 
| `censor_horizon`              | $60$       | The study period after which observations are right-censored.                                                                                                                                                          | 
| `impute`                      | TRUE       | According to our project partner, certain observation dates may be imputed. Read the corresponding section below.                                                                                                      | 
| `bias_correction_threshold`   | NA         | This is the number of days to which the palliative care correction applies to. If NA, no correction is applied. More details below.                                                                                    | 
| `low_protein_threshold`       | $0.8$      | Threshold for the protein intake per day. If a patient is below this threshold, he consumed too little protein for that day.                                                                                           | 
| `low_calorie_ratio_threshold` | $0.7$      | Threshold to identify if the caloric intake of a patient is low relative to the prescribed caloric intake.                                                                                                             | 
| `sas_data_path`               | "sasdata/" | Where `load_data` looks for the input files.                                                                                                                                                                           | 
| `sas_encoding`                | latin1       | Encoding of the SAS files.                                                                                                                                                                                             | 
| `out_data_path`               | "consulting05-2025-mv/data/"     | Where `load_data` stores the final data frames.| 


We now run through the code of the `load_data`-function explaining each section. 

### Loading SAS-Data ###
The final data frame is based on three different data sets: `icu`, `daily` and `patient`. 

For our analysis, only `daily` and `patient` are relevant. The `icu` data frame only contains information on the country. We will not further discuss it. 
- The `patient` data set contains the majority of the relevant data. We have one row per subject.
- The `daily` data set contains information on the first $12$ days after ICU admission, mainly of nutritional nature. 

Here a brief overview of the variable we use and their origin:

| Variable                     | Origin             | 
|:-----------------------------|:-------------------|
| Year of therapy              | `patient`          | 
| Apache II score at admission | `patient`          | 
| Admission category           | `patient`          | 
| Age                          | `patient`          | 
| Sex                          | `patient`          | 
| BMI                          | `patient`          | 
| ICU ID                       | `patient`          | 
| MV duration                  | based on `patient` | 
| Number of days with protein intake $< 0.8 \frac{g}{kg day}$ between days $1-4$.| `daily`| 
| Number of days with calorie intake $> 70\%$ of target between days $1-4$. | `daily`| 
| Number of days with propofol therapy between days $1-4$. | `daily`| 
| Number of days with oral nutrition between days $1-4$. | `daily`| 

After loading both data sets, the `orig`- filter is applied to the `patient` data set if desired and time is discretized. 

### Keeping Track of removed Patients ###
To be able to fully track the removed patients, we create a `tibble` in which we save all patients we removed. We save an identifier, `study_id`, the reason / cause for removing the patient, `cause`, and a `comment` which we can use to make arbitrary notes. 
The `add_to_removed`-function is merely a clean way to keep adding more entries to the `removed_patient` data frame. 

### Palliative Bias Correction ###

### Variable Creation ###
    # Create own new variables
    # NOTE: ALL durations are (date_end - date_start + 1) because we consider a state to occur at 00:00Uhr and go until 23:59. Thus, sames dates --> 1 day of duration

    # Create own new variables
    # NOTE: ALL durations are (date_end - date_start + 1) because we consider a state to occur at 00:00Uhr and go until 23:59. Thus, sames dates --> 1 day of duration

    # The View() function may display NAs as "Invalid Number". This is supposed to be due to how View displays values
    # However, "Invalid Number"-values may be NAs, NaNs, or Infs. To Ensure we just have one type of missingness, run Check
    # NOTE: ALL durations are (date_end - date_start + 1) because we consider a state to occur at 00:00Uhr and go until 23:59. Thus, sames dates --> 1 day of duration

### Data Imputation ###

Following the data imputation, a brief second filter step follows. This filter is run only now as it requires newly created variables. 
Then, we also included a bunch of `assert`-cases. These turned out to be extremely useful. 

### Creation of Time Variable ###
So far, the data still contains exact event times. We are only interested in the days after ICU admission as our time variable. 

By design, we set the `icu_admission_time = 0` as this corresponds to day $1$. Then, any further time period is obtained by building the difference between the dates. Note that all date-differences require an additional `+1` to be correct, *except* for the MV start date where we assume patients may be immediately ventilated. 

For those patients who are considered to be type-$3$-censored, we also remove all times following after the censoring day. Then, the censoring time is implicitly accounted for in the next code section. 

### Long Data Format ###
The long data format is required to build our start-stop format on. In essence, it is a data long-format of the `patient` data set where each patient now has multiple rows, one for each transition the subject experienced. 
Note that some variables are only contained in the long format, e.g. `completed_MV_duration`. Since this is a time varying variable, it does not make sense to add it to the wide data format. Also, only `patient_long` contains the nutritional information from `daily`. The wide format does not. 

See the section on output shapes for more details. 

## Output Shapes ##
Finally, all data frames are saved. Consider this exemplarity extraction to aid understanding of look and shape of the created data frames. 

## `patient` ##
| row | study_id   | icu_admission_time | mv_start_time | mv_discontinued_time | icu_discharge_time | death_time | hospital_...   | censored... | time_unt... | mv_dura... |
| --: | ---------- | -----------------: | ------------: | -------------------: | -----------------: | :--------- | :------------- | :---------- | ----------: | ---------: |
|   1 | 1 |                  0 |             0 |                   10 |                 18 | NA         | 29             | NA          |           0 |         10 |
|   2 | 2|                  0 |             0 |                    4 |                  8 | NA         | 19             | NA          |           0 |          4 |
|   3 | 3 |                  0 |             0 |                   14 |                 21 | 27         | NA | NA          |           0 |         14 |
|   4 | 4 |                  0 |             0 |                    4 |                 18 | NA         | 53             | NA          |           6 |          4 |
|   5 | 5 |                  0 |             0 |                    4 |     NA | NA         | NA | 8           |           0 |          4 |


## `patient_long` ##

| study_id   | time | time_event_type    | completed_mv_duration |
| ---------- | ---: | ------------------ | --------------------: |
|  1 |    0 | icu_admission      |                     0 |
|  1 |    0 | mv_start           |                     0 |
|  1 |   10 | mv_discontinued    |                    10 |
|  1 |   18 | icu_discharge      |                    10 |
|  1 |   29 | hospital_discharge |                    10 |
| 2  |    0 | icu_admission      |                     0 |
| 2  |    0 | mv_start           |                     0 |
| 2  |    4 | mv_discontinued    |                     4 |
| 2  |    8 | icu_discharge      |                     4 |
| 2  |   19 | hospital_discharge |                     4 |

    

