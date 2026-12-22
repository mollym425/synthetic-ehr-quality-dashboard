# packages
library(tidyverse)
library(lubridate)

# load data
patients <- read.csv("../data/raw/patients.csv")
encounters <- read.csv("../data/raw/encounters.csv")
observations <- read.csv("../data/raw/observations.csv")

# processing patients 
# only keep Id, BIRTHDATE, RACE, ETHNICITY, GENDER; change names
patients <- patients %>% 
  transmute(
    patient_id = Id,
    birthdate = as.Date(BIRTHDATE),
    race = RACE,
    ethnicity = ETHNICITY,
    gender = GENDER
  )

  
# processing encounters
# make variable names clearer
encounters <- encounters %>%
  transmute(
    encounter_id = Id,
    patient_id = PATIENT,
    encounter_start = ymd_hms(START),
    encounter_stop = ymd_hms(STOP),
    encounter_date = as.Date(encounter_start),
    year = year(encounter_date)
  )

# make one row per patient per year
encounters <- encounters %>%
  group_by(patient_id, year) %>%
  summarise(
    num_encounters = n(),
    first_encounter_date = min(encounter_date),
    last_encounter_date = max(encounter_date),
    active_patient_year = TRUE,
    .groups = "drop"
  )


# processing observations
# keeping bp, a1c, depression screening, bmi
bp_descriptions <- c("Systolic Blood Pressure", "Diastolic Blood Pressure")
a1c_description <- "Hemoglobin A1c/Hemoglobin.total in Blood"
depression_descriptions <- c(
  "Patient Health Questionnaire 2 item (PHQ-2) total score [Reported]",
  "Patient Health Questionnaire 9 item (PHQ-9) total score [Reported]"
)
bmi_description <- "Body Mass Index"

needed_descriptions <- c(
  bp_descriptions,
  a1c_description,
  depression_descriptions,
  bmi_description
)

observations_clean <- observations %>%
  transmute(
    patient_id = PATIENT,
    date = as.Date(ymd_hms(DATE)),
    year = year(date),
    description = DESCRIPTION,
    value = as.numeric(VALUE),
    units = UNITS
  ) %>%
  filter(
    description %in% needed_descriptions,
    !is.na(patient_id),
    !is.na(year)
  )

# keep latest value in a year for a1c, bp, bmi
latest_observations <- observations_clean %>%
  filter(
    description %in% c(
      "Systolic Blood Pressure",
      "Diastolic Blood Pressure",
      "Hemoglobin A1c/Hemoglobin.total in Blood",
      "Body Mass Index"
    )
  ) %>%
  filter(!is.na(value)) %>%
  group_by(patient_id, year, description) %>%
  slice_max(order_by = date, n = 1, with_ties = FALSE) %>%
  ungroup()

# pivot wider to turn metrics into columns
metric_observations <- latest_observations %>%
  select(patient_id, year, description, value) %>%
  mutate(
    metric = case_when(
      description == "Systolic Blood Pressure" ~ "systolic_bp",
      description == "Diastolic Blood Pressure" ~ "diastolic_bp",
      description == "Hemoglobin A1c/Hemoglobin.total in Blood" ~ "a1c",
      description == "Body Mass Index" ~ "bmi",
      TRUE ~ NA_character_
    )
  ) %>%
  select(patient_id, year, metric, value) %>%
  pivot_wider(
    names_from = metric,
    values_from = value
  )

# add bmi, a1c, bp flags
metric_observations <- metric_observations %>%
  mutate(
    bp_controlled = case_when(
      !is.na(systolic_bp) & !is.na(diastolic_bp) ~ systolic_bp < 130 & diastolic_bp < 80,
      TRUE ~ NA
    ),
    a1c_poor_control = case_when(
      !is.na(a1c) ~ a1c > 6.5,
      TRUE ~ NA
    ),
    obese = case_when(
      !is.na(bmi) ~ bmi >= 30,
      TRUE ~ NA
    )
  )

# make elevated phq9 and phq2 (depression) flag 
phq_patient_year <- observations_clean %>%
  filter(description %in% depression_descriptions) %>%
  filter(!is.na(value)) %>%
  group_by(patient_id, year, description) %>%
  slice_max(order_by = date, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(
    phq_type = case_when(
      str_detect(description, "PHQ-2") ~ "phq2",
      str_detect(description, "PHQ-9") ~ "phq9",
      TRUE ~ NA_character_
    )
  ) %>%
  select(patient_id, year, phq_type, value) %>%
  pivot_wider(
    names_from = phq_type,
    values_from = value
  ) %>%
  mutate(
    elevated_phq = case_when(
      !is.na(phq9) ~ phq9 >= 10,
      !is.na(phq2) ~ phq2 >= 3,
      TRUE ~ NA
    )
  )

# combine all added flags
observations <- metric_observations %>%
  full_join(phq_patient_year, by = c("patient_id", "year"))

# combine patients, encounters, and observations for dashboard data set
# one row per patient per year
dashboard_patient_year <- encounters%>%
  left_join(patients, by = "patient_id") %>%
  left_join(observations, by = c("patient_id", "year"))

# add age and age ranges
dashboard_patient_year <- dashboard_patient_year %>%
  mutate(
    age = year - year(birthdate),
    age_group = case_when(
      age < 18 ~ "0-17",
      age >= 18 & age < 35 ~ "18-34",
      age >= 35 & age < 50 ~ "35-49",
      age >= 50 & age < 65 ~ "50-64",
      age >= 65 ~ "65+",
      TRUE ~ NA_character_
    )
  )

# save csv
write_csv(dashboard_patient_year, "../data/processed/dashboard_patient_year.csv")
