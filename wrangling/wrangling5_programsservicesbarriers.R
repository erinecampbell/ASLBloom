library(tidyverse)
library(janitor)

# Read and clean the data
ProgramsServices_raw <- read_csv("data/raw/responses_5ProgramsServicesBarriers.csv") %>%
  #filter(database_id != "xxxxx", !is.na(database_id)) %>%
  clean_names()

# Function to process each child with consistent data types
process_child_data <- function(child_num) {
  # Define column mappings for each child
  if (child_num == 1) {
    child_df <- ProgramsServices_raw %>% 
      select(database_id,
             submit_date_utc,
             network_id,
             child_name = child1_name,
             child_age = child1_age,
             deaf_mentor = deaf_mentor_2,
             speech_therapy = speech_therapy_3,
             hearing_testing = hearing_testing_4,
             hearing_aid_cochlear_implant_fitting = hearing_aid_cochlear_implant_fitting_5,
             currently_attending_school = is_hidden_child1_name_currently_attending_school,
             uses_interpreter_at_school = at_school_does_hidden_child1_name_use_an_interpreter_to_interact_with_their_teacher_or_peers,
             peers_hearing_status = at_school_what_is_the_hearing_status_of_hidden_child1_name_s_peers,
             english = english_9,
             other_spoken_language = other_spoken_language_10,
             american_sign_language = american_sign_language_11,
             sim_com = sim_com_speech_and_sign_at_the_same_time_12,
             other_visual_communication = other_visual_communication_method_ex_cued_speech_mce_see_13)
  } else if (child_num == 2) {
    child_df <- ProgramsServices_raw %>% 
      select(database_id,
             submit_date_utc,
             child_name = child2_name,
             child_age = child2_age,
             deaf_mentor = deaf_mentor_14,
             speech_therapy = speech_therapy_15,
             hearing_testing = hearing_testing_16,
             hearing_aid_cochlear_implant_fitting = hearing_aid_cochlear_implant_fitting_17,
             currently_attending_school = is_hidden_child2_name_currently_attending_school,
             uses_interpreter_at_school = at_school_does_hidden_child2_name_use_an_interpreter_to_interact_with_their_teacher_or_peers,
             peers_hearing_status = at_school_what_is_the_hearing_status_of_hidden_child2_name_s_peers,
             english = english_21,
             other_spoken_language = other_spoken_language_22,
             american_sign_language = american_sign_language_23,
             sim_com = sim_com_speech_and_sign_at_the_same_time_24,
             other_visual_communication = other_visual_communication_method_ex_cued_speech_mce_see_25)
  } else if (child_num == 3) {
    child_df <- ProgramsServices_raw %>% 
      select(database_id,
             submit_date_utc,
             child_name = child3_name,
             child_age = child3_age,
             deaf_mentor = deaf_mentor_26,
             speech_therapy = speech_therapy_27,
             hearing_testing = hearing_testing_28,
             hearing_aid_cochlear_implant_fitting = hearing_aid_cochlear_implant_fitting_29,
             currently_attending_school = is_hidden_child3_name_currently_attending_school,
             uses_interpreter_at_school = at_school_does_hidden_child3_name_use_an_interpreter_to_interact_with_their_teacher_or_peers,
             peers_hearing_status = at_school_what_is_the_hearing_status_of_hidden_child3_name_s_peers,
             english = english_33,
             other_spoken_language = other_spoken_language_34,
             american_sign_language = american_sign_language_35,
             sim_com = sim_com_speech_and_sign_at_the_same_time_36,
             other_visual_communication = other_visual_communication_method_ex_cued_speech_mce_see_37)
  } else if (child_num == 4) {
    child_df <- ProgramsServices_raw %>% 
      select(database_id,
             submit_date_utc,
             child_name = child4_name,
             child_age = child4_age,
             deaf_mentor = deaf_mentor_38,
             speech_therapy = speech_therapy_39,
             hearing_testing = hearing_testing_40,
             hearing_aid_cochlear_implant_fitting = hearing_aid_cochlear_implant_fitting_41,
             currently_attending_school = is_hidden_child4_name_currently_attending_school,
             uses_interpreter_at_school = at_school_does_hidden_child4_name_use_an_interpreter_to_interact_with_their_teacher_or_peers,
             peers_hearing_status = at_school_what_is_the_hearing_status_of_hidden_child4_name_s_peers,
             english = english_45,
             other_spoken_language = other_spoken_language_46,
             american_sign_language = american_sign_language_47,
             sim_com = sim_com_speech_and_sign_at_the_same_time_48,
             other_visual_communication = other_visual_communication_method_ex_cued_speech_mce_see_49)
  } else if (child_num == 5) {
    child_df <- ProgramsServices_raw %>% 
      select(database_id,
             submit_date_utc,
             child_name = child5_name,
             child_age = child5_age,
             deaf_mentor = deaf_mentor_50,
             speech_therapy = speech_therapy_51,
             hearing_testing = hearing_testing_52,
             hearing_aid_cochlear_implant_fitting = hearing_aid_cochlear_implant_fitting_53,
             currently_attending_school = is_hidden_child5_name_currently_attending_school,
             uses_interpreter_at_school = at_school_does_hidden_child5_name_use_an_interpreter_to_interact_with_their_teacher_or_peers,
             peers_hearing_status = at_school_what_is_the_hearing_status_of_hidden_child5_name_s_peers,
             english = english_57,
             other_spoken_language = other_spoken_language_58,
             american_sign_language = american_sign_language_59,
             sim_com = sim_com_speech_and_sign_at_the_same_time_60,
             other_visual_communication = other_visual_communication_method_ex_cued_speech_mce_see_61)
  }
  
  # Process the data with consistent data types
  child_df %>%
    mutate(child_number = child_num) %>%
    # Filter out blank child names
    filter(!is.na(child_name) & 
             child_name != "" & 
             !child_name %in% c("___", "____", "_____", "no response")) %>%
    # Convert ALL columns to character first to ensure consistency
    mutate(across(everything(), as.character)) %>%
    # Now convert specific columns to their appropriate types
    mutate(
      # Keep database_id and submit_date_utc as character
      database_id = database_id,
      submit_date_utc = submit_date_utc,
      # Services to logical
      across(c(deaf_mentor, speech_therapy, hearing_testing, hearing_aid_cochlear_implant_fitting),
             ~ !is.na(.) & . != ""),
      # Communication methods to logical
      across(c(english, other_spoken_language, american_sign_language, sim_com, other_visual_communication),
             ~ !is.na(.) & . != ""),
      # School columns to logical
      currently_attending_school = case_when(
        currently_attending_school == "1" ~ TRUE,
        currently_attending_school == "0" ~ FALSE,
        TRUE ~ NA
      ),
      uses_interpreter_at_school = case_when(
        uses_interpreter_at_school == "1" ~ TRUE,
        uses_interpreter_at_school == "0" ~ FALSE,
        TRUE ~ NA
      ),
      # Keep peers_hearing_status as character (it contains text values like "Majority hearing")
      peers_hearing_status = peers_hearing_status,
      # Keep child_age as character
      child_age = child_age
    )
}

# Process each child and combine
child_data_list <- map(1:5, process_child_data)
programs_services_data <- bind_rows(child_data_list)

# Create barriers dataset - ensure database_id and submit_date_utc are character
barriers_data <- ProgramsServices_raw %>%
  select(
    database_id,
    network_id,
    submit_date_utc,
    
    # Parent barriers
    not_enough_time = not_enough_time_62,
    too_expensive = too_expensive_63,
    can_t_find_classes_resources = can_t_find_classes_resources_64,
    # Use the new column names for these barriers
    Resources_far_away = classes_resources_are_too_far_away_65,
    `Resources_don't_fit` = classes_resources_don_t_fit_my_schedule,
    resources_unwanted_teaching_content = classes_resources_dont_teach_the_content_that_i_want_to_learn,
    lack_of_childcare = lack_of_childcare_providers_so_i_could_spend_time_learning_sign_language,
    # Rename these columns as requested
    learn_relevant_content = what_sort_of_content_would_be_more_relevant_for_you_what_do_you_want_to_learn,
    barriers_elaborate = thinking_about_barriers_for_you_learning_sign_language_are_there_any_barriers_we_missed_would_you_like_to_elaborate_on_any_barriers_you_encountered,
    # Child barriers - use new column names
    not_enough_time_child = not_enough_time_71,
    too_expensive_child = too_expensive_72,
    can_t_find_classes_resources_child = can_t_find_classes_resources_73,
    resources_far_child = classes_resources_are_too_far_away_74,
    resources_dont_fit_child = classes_resources_don_t_fit_my_childs_schedule,
    Resources_wrong_for_child = classes_resources_not_appropriate_for_my_childs_age,
    resources_unwanted_teaching_content_child = classes_resources_dont_teach_content_relevant_for_my_child,
    lack_of_signing_childcare = lack_of_childcare_providers_who_could_teach_my_child_sign_language,
    # Rename this column as requested
    family_barriers = thinking_about_barriers_for_your_child_learning_sign_language_are_there_any_barriers_we_missed_would_you_like_to_elaborate_on_any_barriers_your_family_encountered,
    # Learning preferences
    deaf_mentor_pref = deaf_mentor_80,
    in_person_classes = in_person_classes,
    online_classes = online_classes_with_a_live_teacher_on_zoom_or_other_video_chat,
    books = books,
    youtube_or_videos_from_other_websites = youtube_or_videos_from_other_websites,
    another_app = another_app,
    other = other
  ) %>%
  # Convert database_id and submit_date_utc to character to match child data
  mutate(
    database_id = as.character(database_id),
    submit_date_utc = as.character(submit_date_utc)
  )

# Combine all data and convert TRUE/FALSE to 1/0
programsservicesbarriers_data <- programs_services_data %>%
  left_join(barriers_data, by = c("database_id", "submit_date_utc")) %>%
  # Convert all logical columns to 1 for TRUE and 0 for FALSE
  mutate(
    across(
      where(is.logical),
      ~ as.integer(.x)
    ),
    # Also convert the preference columns (which may be character) to 1/0
    across(
      c(deaf_mentor_pref, in_person_classes, online_classes,
        books, youtube_or_videos_from_other_websites, another_app, other),
      ~ case_when(
        is.na(.) | . == "" ~ 0L,
        TRUE ~ 1L
      )
    ),
    # Convert barrier columns (parent and child) to 1/0
    across(
      c(not_enough_time, too_expensive, can_t_find_classes_resources,
        Resources_far_away, `Resources_don't_fit`,
        resources_unwanted_teaching_content, lack_of_childcare,
        not_enough_time_child, too_expensive_child, can_t_find_classes_resources_child,
        resources_far_child, resources_dont_fit_child,
        Resources_wrong_for_child, resources_unwanted_teaching_content_child,
        lack_of_signing_childcare),
      ~ case_when(
        is.na(.) | . == "" ~ 0L,
        TRUE ~ 1L
      )
    )
  )

write_csv(programsservicesbarriers_data,"data/wrangled/programsservicesbarriers_data.csv")
