
library(tidyverse)
library(janitor)
library(table1)


# Read and clean the data
Demographics_raw <- read_csv("data/raw/responses_1Demographics.csv") %>%
  filter(database_id != "xxxxx", !is.na(database_id)) %>%
  clean_names()

# Define age levels for consistent ordering
age_levels <- c(
  "no response",
  "younger than six months",
  "6 months - 1 year",
  "1 year",
  "2 years",
  "3 years",
  "4 years",
  "5 years",
  "6 years",
  "7 years",
  "8 years",
  "9 years",
  "10 years",
  "11 years",
  "12 years",
  "13 years",
  "14 years",
  "15 years",
  "16 years",
  "17 years",
  "18 years or older"
)

age_map <- c(
  "younger than six months" = 0.25,
  "6 months - 1 year" = 0.75,
  "1 year" = 1.5,
  "2 years" = 2.5,
  "3 years" = 3.5,
  "4 years" = 4.5,
  "5 years" = 5.5,
  "6 years" = 6.5,
  "7 years" = 7.5,
  "8 years" = 8.5,
  "9 years" = 9.5,
  "10 years" = 10.5,
  "11 years" = 11.5,
  "12 years" = 12.5,
  "13 years" = 13.5,
  "14 years" = 14.5,
  "15 years" = 15.5,
  "16 years" = 16.5,
  "17 years" = 17.5,
  "18 years or older" = 20
)

education_levels <- c(
  "Did not complete high school",
  "High School Diploma or equivalent",
  "Some college",
  "Associate's degree",
  "Bachelor's degree",
  "Master's degree",
  "Doctorate or professional degree"
)

race_cols <- c(
  "asian_or_pacific_islander",
  "black_or_african_american",
  "native_american_american_indian_or_alaska_native",
  "native_hawaiian_or_other_pacific_islander",
  "white"
)


parent_data <- Demographics_raw %>%
  select(
    submit_date_utc,
    database_id,
    gender = what_is_your_gender,
    state = `which_state_do_you_and_your_family_live_in`,
    caregiver_education = `what_is_the_highest_level_of_education_you_have_completed`,
    future_contact = `would_you_like_the_research_team_to_contact_you_about_future_research_studies_you_might_be_eligible_for`,
    `asian_or_pacific_islander`:white,
    ethnicity = which_ethnicity_best_describes_you
  ) %>%
  distinct(database_id, submit_date_utc, .keep_all = TRUE) %>%
  mutate(across(all_of(race_cols), ~ na_if(as.character(.x), ""))) %>%
  rowwise() %>%
  mutate(
    selected_races = list(na.omit(c_across(all_of(
      race_cols
    )))),
    n_races = length(selected_races),
    race = case_when(
      n_races == 0 ~ "Unknown",
      n_races == 1 ~ selected_races[1],
      n_races > 1  ~ "Multiracial"
    ) %>% as.character()
  ) %>%
  ungroup() %>%
  select(-selected_races,
         -n_races,
         -(asian_or_pacific_islander:white)) %>%
  mutate(caregiver_education = factor(
    caregiver_education, levels = education_levels,
    ordered = TRUE)) %>%
  mutate(caregiver_education_ordinal = case_when(
    caregiver_education == "Did not complete high school" ~ 1,
    caregiver_education == "High School Diploma or equivalent" ~ 2,
    caregiver_education == "Some college" ~ 3,
    caregiver_education == "Associate's degree" ~ 3,
    caregiver_education == "Bachelor's degree" ~ 4,
    caregiver_education == "Master's degree" ~ 5,
    caregiver_education == "Doctorate or professional degree" ~ 6,
    caregiver_education == "Unknowm" ~ NA ))


# Create child-level dataset
child_names <- Demographics_raw %>%
  select(
    database_id,
    submit_date_utc,
    # These are the exact column names from the CSV
    child1_name = what_is_your_childs_name_if_you_have_multiple_children_start_with_your_oldest_deaf_hard_of_hearing_child,
    child2_name = what_is_your_second_deaf_hard_of_hearing_childs_name,
    child3_name = what_is_your_third_deaf_hard_of_hearing_childs_name,
    child4_name = what_is_your_fourth_deaf_hard_of_hearing_childs_name,
    child5_name = what_is_your_fifth_deaf_hard_of_hearing_childs_name
  ) %>%
  pivot_longer(
    cols = starts_with("child"),
    names_to = "child_number_str",
    values_to = "child_name",
    names_pattern = "child(\\d)_name"
  ) %>%
  mutate(child_number = as.integer(child_number_str)) %>%
  select(-child_number_str) %>%
  # Remove empty child names
  filter(
    !is.na(child_name) &
      child_name != "" &
      !child_name %in% c("___", "____", "_____", "no response")
  )


child_related_columns <- names(Demographics_raw)[
  str_detect(
    names(Demographics_raw),
    "how_old|autism_|blind_low_vision_|language_related|learning_related|mental_health|intellectual_disability"
  )
]


all_child_data <- Demographics_raw %>%
  select(database_id, submit_date_utc, all_of(child_related_columns)) %>%
  pivot_longer(
    cols = -c(database_id, submit_date_utc),
    names_to = "question",
    values_to = "response"
  ) %>%
  filter(!is.na(response) & response != "") %>%
  # Extract child number from question names
  mutate(
    child_number = case_when(
      str_detect(question, "field_bf01c1c2") ~ 1,
      str_detect(question, "field_b66a8972") ~ 2,
      str_detect(question, "field_c8389149") ~ 3,
      str_detect(question, "field_5607f66f") ~ 4,
      str_detect(question, "field_a8fb4b30") ~ 5,
      # For diagnosis columns with numbers
      str_detect(
        question,
        "autism_19|vision_20|disorder_21|dyscalculia_22|ptsd_23|delay_24"
      ) ~ 1,
      str_detect(
        question,
        "autism_27|vision_28|disorder_29|dyscalculia_30|ptsd_31|delay_32"
      ) ~ 2,
      str_detect(
        question,
        "autism_35|vision_36|disorder_37|dyscalculia_38|ptsd_39|delay_40"
      ) ~ 3,
      str_detect(
        question,
        "autism_43|vision_44|disorder_45|dyscalculia_46|ptsd_47|delay_48"
      ) ~ 4,
      str_detect(
        question,
        "autism_51|vision_52|disorder_53|dyscalculia_54|ptsd_55|delay_56"
      ) ~ 5,
      TRUE ~ NA_real_
    ),
    question_type = case_when(
      str_detect(question, "how_old_is") ~ "current_age",
      str_detect(question, "how_old_was") ~ "identified_age",
      str_detect(question, "^autism_") ~ "autism",
      str_detect(question, "^blind_low_vision_") ~ "blind_low_vision",
      str_detect(question, "^language_related_diagnosis_") ~ "language_disorder",
      str_detect(question, "^learning_related_diagnosis_") ~ "learning_disorder",
      str_detect(question, "^mental_health_related_diagnosis_") ~ "mental_health",
      str_detect(
        question,
        "^intellectual_disability_global_developmental_delay_"
      ) ~ "intellectual_disability",
      TRUE ~ "other"
    )
  ) %>%
  filter(!is.na(child_number)) %>%
  # Remove duplicates
  distinct(database_id,
           submit_date_utc,
           child_number,
           question_type,
           .keep_all = TRUE) %>%
  select(-question) %>%
  # Pivot wider to get one row per child
  pivot_wider(
    id_cols = c(database_id, submit_date_utc, child_number),
    names_from = question_type,
    values_from = response
  ) %>%
  mutate(
    language_disorder = ifelse(!is.na(language_disorder) &
                                 language_disorder != "", 1, 0),
    autism = ifelse(!is.na(autism) & autism != "", 1, 0),
    mental_health = ifelse(!is.na(mental_health) &
                             mental_health != "", 1, 0),
    intellectual_disability = ifelse(
      !is.na(intellectual_disability) &
        intellectual_disability != "",
      1,
      0
    ),
    learning_disorder = ifelse(!is.na(learning_disorder) &
                                 learning_disorder != "", 1, 0),
    blind_low_vision = ifelse(!is.na(blind_low_vision) &
                                blind_low_vision != "", 1, 0)
  ) %>%
  mutate(
    has_other_diagnosis = as.factor(if_else(
      rowSums(across(c(
            language_disorder,
            autism,
            mental_health,
            intellectual_disability,
            learning_disorder,
            blind_low_vision)),
        na.rm = TRUE) > 0,
      0,
      1
    )
  )) %>%
  mutate( # order the age columns
    current_age = factor(current_age, levels = age_levels),
    identified_age = factor(identified_age, levels = age_levels),
    age_years_approx = age_map[current_age] |> as.numeric(),
    diagnosis_years_approx = age_map[identified_age] |> as.numeric()
  ) %>%
  left_join(child_names,
            by = c("database_id", "submit_date_utc", "child_number")) 

demographics_data <- parent_data %>%
  left_join(all_child_data,by = join_by(submit_date_utc, database_id)) %>%
  filter(!is.na(database_id)) 

write_csv(demographics_data, "data/wrangled/demographics_data.csv")







