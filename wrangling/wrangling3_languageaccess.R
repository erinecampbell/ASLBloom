library(tidyverse)
library(janitor)

# Read and clean the data
LanguageAccess <- read_csv("data/raw/responses_3LanguageAccess.csv") %>%
  filter(database_id != "xxxxx", !is.na(database_id)) %>%
  clean_names()


# defining factor levels for later
age_levels <- c("no response", "younger than six months", "6 months - 1 year", "1 year", 
                "2 years", "3 years", "4 years", "5 years", "6 years", "7 years",
                "8 years", "9 years", "10 years", "11 years", "13 years",  "14 years",
                "15 years",  "16 years",  "17 years","18 years or older")
age_numerics <- c(NA, .25, .75, 1.5,
                  2.5, 3.5, 4.5, 5.5, 6.5, 7.5,
                  8.5, 9.5, 10.5, 11.5, 12.5, 13.5, 14.5,
                  15.5, 16.5, 17.5, 20)
age_map <- setNames(age_numerics, age_levels)

age_columns <- c(
  "parent_learning_age",
  "child_learning_age",
  "hearing_aids_age",
  "cochlear_implants_age"
)

modalities <- c(
  "sign_language",
  "spoken_language",
  "spoken_language_and_sign_language_at_the_same_time",
  "cued_speech",
  "manually_coded_english",
  "other"
)


# functions
rename_language_block <- function(df, prefix, max_children = 5) {
  
  cols <- names(df)[str_detect(names(df), paste0("^", prefix, "_\\d+$"))]
  
  new_names <- expand_grid(
    child = 1:max_children,
    age_window = c("birthtofive", "current"),
    context = c("home", "school")
  ) %>%
    mutate(
      name = paste0(
        prefix,
        "_child", child, "_",
        age_window, "_",
        context
      )
    ) %>%
    pull(name)
  
  df %>%
    rename_with(
      ~ new_names[seq_along(.)],
      all_of(cols)
    )
}

child_data <- reduce(
  modalities,
  ~ rename_language_block(.x, .y),
  .init = LanguageAccess
) %>%
  select(database_id, submit_date_utc, num_children, 
         # Child names and ages
         matches("child\\d_name$"), matches("child\\d_age$"),
         matches("how_old_was_hidden_child\\d_name_when_you_first_started_learning_sign_language"),
         matches("how_old_was_hidden_child\\d_name_when_they_first_started_learning_sign_language"),
         matches("who_did_hidden_child\\d_name_first_see_sign_language_from"),
         matches("does_hidden_child\\d_name_wear_hearing_aids_or_bah_as"),
         matches("how_old_was_hidden_child\\d_name_when_they_first_received_hearing_aids_or_bah_as"),
         matches("of_the_time_hidden_child\\d_name_is_awake_what_percentage_of_the_time_do_they_wear_their_hearing_aids_or_bah_as"),
         matches("does_hidden_child\\d_name_wear_cochlear_implants"),
         matches("how_old_was_hidden_child\\d_name_when_they_first_received_cochlear_implants"),
         matches("of_the_time_hidden_child\\d_name_is_awake_what_percentage_of_the_time_do_they_wear_their_cochlear_implants"),
         matches("how_old_was_hidden_child\\d_name_when_they_stopped_wearing_cochlear_implants"),
         matches("why_did_hidden_child\\d_name_stop_wearing_cochlear_implants"),
         matches("is_there_anything_you_wish_could_have_been_done_differently_with_respect_to_hidden_child\\d_name_s_language_learning"),
         matches("to_what_extent_can_hidden_child\\d_name_hear_spoken_language_in_noisy_environments"),
         matches("to_what_extent_can_hidden_child\\d_name_hear_spoken_language_in_one_on_one_conversations"),
         matches("to_what_extent_can_hidden_child\\d_name_hear_spoken_language_when_not_wearing_their_hearing_aids_cochlear_implants"),
         matches("overall_to_what_extent_can_hidden_child\\d_name_hear_spoken_language_when_wearing_their_hearing_aids_cochlear_implants"),
         matches("^spoken_language_"),
         matches("^sign_language_"),
         matches("^spoken_language_and_sign_language_at_the_same_time_"),
         matches("^cued_speech_"),
         matches("^manually_coded_english_"),
         matches("^other_")
  ) %>%
  # Pivot longer to create one row per child
  pivot_longer(
    cols = -c(database_id, submit_date_utc, num_children),
    names_to = "question",
    values_to = "response",
    values_transform = list(response = as.character)
  ) %>%
  filter(!is.na(response), response != "") %>%
  # Extract child number and question type
  mutate(
    child_number = str_extract(question, "child\\d") %>% 
      str_remove("child") %>% 
      as.integer(),
    # Categorize the question type
    question_type = case_when(
      str_detect(question, "_name$") ~ "child_name",
      str_detect(question, "_age$") ~ "child_age",
      str_detect(question, "_could_have_been_done_differently") ~ "wish_done_differently",
      str_detect(question, "how_old.*when_you.*") ~ "parent_learning_age",
      str_detect(question, "how_old.*when_they.*") ~ "child_learning_age",
      str_detect(question, "who_did.*first_see.*") ~ "first_sign_exposure",
      str_detect(question, "_wear_hearing_aids_or_bah_as") ~ "hearing_aids_use",
      str_detect(question, "how_old.*received_hearing_aids") ~ "hearing_aids_age",
      str_detect(question, "percentage_of_the_time_do_they_wear_their_hearing_aids") ~ "hearing_aids_percent_time",
      str_detect(question, "does.*wear_cochlear_implants") ~ "cochlear_implants_use",
      str_detect(question, "how_old.*received_cochlear_implants") ~ "cochlear_implants_age",
      str_detect(question, "percentage_of_the_time_do_they_wear_their_cochlear_implants") ~ "cochlear_implants_percent_time",
      str_detect(question, "stopped") ~ "cochlear_implants_stopped_age",
      str_detect(question, "stop_wearing") ~ "cochlear_implants_stopped_why",
      str_detect(question, "in_noisy_environments") ~ "hearing_in_noisy_environments",
      str_detect(question, "in_one_on_one_conversations") ~ "hearing_in_1on1_conversations",
      str_detect(question, "when_wearing_their_hearing_aids_cochlear_implants") ~ "hearing_when_wearing_device",
      str_detect(question, "when_not_wearing_their_hearing_aids_cochlear_implants") ~ "hearing_when_not_wearing_device",
      str_detect(question, "^spoken_language_child\\d+_birthtofive_home$") ~ "spoken_home_birthtofive",
      str_detect(question, "^spoken_language_child\\d+_birthtofive_school$") ~   "spoken_school_birthtofive",
      str_detect(question, "^spoken_language_child\\d+_current_home$") ~  "spoken_home_current",
      str_detect(question, "^spoken_language_child\\d+_current_school$") ~  "spoken_school_current",
      str_detect(question, "^sign_language_child\\d+_birthtofive_home$") ~  "sign_home_birthtofive",
      str_detect(question, "^sign_language_child\\d+_birthtofive_school$") ~  "sign_school_birthtofive",
      str_detect(question, "^sign_language_child\\d+_current_home$") ~  "sign_home_current",
      str_detect(question, "^sign_language_child\\d+_current_school$") ~  "sign_school_current",
      str_detect(question, "^spoken_language_and_sign_language_at_the_same_time_child\\d+_birthtofive_home$") ~     "simcom_home_birthtofive",
      str_detect(question, "^spoken_language_and_sign_language_at_the_same_time_child\\d+_birthtofive_school$") ~     "simcom_school_birthtofive",
      str_detect(question, "^spoken_language_and_sign_language_at_the_same_time_child\\d+_current_home$") ~     "simcom_home_current",
      str_detect(question, "^spoken_language_and_sign_language_at_the_same_time_child\\d+_current_school$") ~     "simcom_school_current",
      str_detect(question, "^cued_speech_child\\d+_birthtofive_home$") ~  "cued_home_birthtofive",
      str_detect(question, "^cued_speech_child\\d+_birthtofive_school$") ~  "cued_school_birthtofive",
      str_detect(question, "^cued_speech_child\\d+_current_home$") ~  "cued_home_current",
      str_detect(question, "^cued_speech_child\\d+_current_school$") ~  "cued_school_current",
      str_detect(question, "^manually_coded_english_child\\d+_birthtofive_home$") ~     "manuallycodedenglish_home_birthtofive",
      str_detect(question, "^manually_coded_english_child\\d+_birthtofive_school$") ~     "manuallycodedenglish_school_birthtofive",
      str_detect(question, "^manually_coded_english_child\\d+_current_home$") ~     "manuallycodedenglish_home_current",
      str_detect(question, "^manually_coded_english_child\\d+_current_school$") ~     "manuallycodedenglish_school_current",
      str_detect(question, "^other_child\\d+_birthtofive_home$") ~  "othercommunication_home_birthtofive",
      str_detect(question, "^other_child\\d+_birthtofive_school$") ~  "othercommunication_school_birthtofive",
      str_detect(question, "^other_child\\d+_current_home$") ~  "othercommunication_home_current",
      str_detect(question, "^other_child\\d+_current_school$") ~  "othercommunication_school_current",
      TRUE ~ "other"
    )
  ) %>%
  pivot_wider(
    id_cols = c(database_id, submit_date_utc, num_children, child_number),
    names_from = question_type,
    values_from = response,
    values_fn = ~paste(.x, collapse = "; ")  # Handle cases with multiple responses
  ) %>% # FILTER OUT BLANK CHILD NAMES 
  filter(!is.na(child_name) & 
           child_name != "" & 
           !child_name %in% c("___", "____", "_____", "no response")) %>%
  mutate(
    across(
      all_of(intersect(age_columns, names(.))),
      ~ factor(
        dplyr::if_else(is.na(.x), "no response", as.character(.x)),
        levels = age_levels,
        ordered = TRUE
      )
    ),
    across(
      all_of(intersect(age_columns, names(.))),
      ~ unname(age_map[as.character(.x)]),
      .names = "{.col}_approx"
    )
  ) %>%
  mutate(hearing_aids_percent_time = as.numeric(hearing_aids_percent_time) * 10,
         cochlear_implants_percent_time = as.numeric(cochlear_implants_percent_time) * 10,
         hearingaids_yn = as.factor(case_when(hearing_aids_use == "Yes" ~ "Yes",
                                               hearing_aids_use == "No, not anymore" ~ "No",
                                               hearing_aids_use == "No, never" ~ "No",
                                               TRUE ~ NA)),
         cochlearimplants_yn = as.factor(case_when(cochlear_implants_use == "Yes" ~ "Yes",
                                               cochlear_implants_use == "No, not anymore" ~ "No",
                                               cochlear_implants_use == "No, they were not a candidate for cochlear implants" ~ "No",
                                               cochlear_implants_use == "No, we decided not to use cochlear implants" ~ "No",
                                               TRUE ~ NA)),
         hearingdevices_yn = as.factor(case_when(hearing_aids_use == "Yes" | cochlear_implants_use == "Yes" ~ "Yes",
                                                 hearingaids_yn == "No" & cochlearimplants_yn == "No" ~ "No",
                                                 TRUE ~ NA)))

# Now join with the non-child-specific information from the original dataset
non_child_cols <- LanguageAccess %>%
  select(database_id, submit_date_utc, why_are_you_choosing_to_learn_asl_through_this_app_now) %>%
  distinct(database_id, submit_date_utc, .keep_all = TRUE)

languageaccess_dataset <- child_data %>%
  left_join(non_child_cols, by = c("database_id", "submit_date_utc"))
View(languageaccess_dataset)

write_csv(languageaccess_dataset, "data/wrangled/language_access_data.csv")

