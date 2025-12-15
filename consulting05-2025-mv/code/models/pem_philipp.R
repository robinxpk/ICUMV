library(survival)
library(ggplot2)
library(pammtools)
library(mgcv)
source("consulting05-2025-mv/code/models/function.R")

patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds")

patient_transitions <- create_model_df(
    patient_long,
    rename_mapping = list(
        "study_id" = "id",
        "state" = "from",
        "next_state" = "to"
    )
)

ped <- create_ped_data(patient_transitions)

model_1 <- mgcv::bam(
    formula = ped_status ~ transition +
        s(tend, by = transition, bs = "cr") +
        # Time varying variables
        completed_mv_duration +
        # Time constant variables
        ## -- Summary of first 4 days info (all numerical - discrete)
        n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 +
        ## -- Variables at admission
        apache_score + age + bmi + # Numerical
        year + primary_diagnosis + admission_type + sex + # Factor / Categorical
        # Random ICU Effect (frailty)
        s(icu_id, bs = "re"),
    discrete = TRUE,
    family = binomial(),
    # Gompertz:
    # family = binomial(link = "cloglog"),
    data = ped,
    method = "fREML"
)

summary(model_1)

# include sofa score
model_2 <- mgcv::bam(
    formula = ped_status ~ transition +
        s(tend, by = transition, bs = "cr") +
        # Time varying variables
        completed_mv_duration +
        # Time constant variables
        ## -- Summary of first 4 days info (all numerical - discrete)
        n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 +
        ## -- Variables at admission
        apache_score + age + bmi + sofa_score + # Numerical
        year + primary_diagnosis + admission_type + sex + # Factor / Categorical
        # Random ICU Effect (frailty)
        s(icu_id, bs = "re"),
    discrete = TRUE,
    family = binomial(),
    # Gompertz:
    # family = binomial(link = "cloglog"),
    data = ped,
    method = "fREML"
)

summary(model_2)

AIC(model_1)
AIC(model_2)




# stuff
baseline <- readRDS(file = "consulting05-2025-mv/code/models/dumps/baseline_model.Rds")
summary(baseline)


patient_sas <- read_sas("sasdata/patientinfo.sas7bdat", encoding = "latin1")

str(patient_sas$sofa_score)


load_data()
patient <- readRDS("consulting05-2025-mv/data/patient.Rds")

patient$sofa_score |> table()
patient$sofa_score |>
    is.na() |>
    sum()
patient$sofa_score |>
    is.na() |>
    sum()

patient_sas$sofa_score |> table()

patient_sas$sofa_pf_ratio |> table()
patient_sas$sofa_pf_ratio |>
    is.na() |>
    sum()

str(patient$sofa_pf_ratio)
