
library(tidyverse)
library(janitor)

importance_levels <- c(
  "highly important NOT",
  "fairly important NOT",
  "not important",
  "fairly important",
  "highly important"
)

# Read and clean the data
ABG <- read_csv("data/raw/responses_4AttitudesBeliefsGoals.csv") %>%
  filter(database_id != "xxxxx", !is.na(database_id)) %>%
  clean_names()

# Process attitudes data to create one row per named child
attitudes_data <- bind_rows(
  # Child 1
  ABG %>% 
    select(database_id, submit_date_utc, network_id, num_children,
           child_age = child1_age, 
           child_name = child1_name,
           spoken_english_importance = spoken_english_2, 
           other_spoken_importance = another_spoken_language_besides_english_3,
           written_english_importance = written_english_4, 
           asl_importance = american_sign_language_5,
           decision_process = how_did_you_make_decisions_about_hidden_child1_name_s_language_path,
           spoken_language_change = spoken_language_7, 
           written_language_change = written_language_8, 
           sign_language_change = sign_language_9,
           my_attitude_toward_deaf_people_who_primarily_use_sign_language_is,
           my_attitude_toward_learning_sign_language_is,
           my_desire_become_fluent_in_sign_language_is,
           my_desire_to_learn_enough_sign_language_for_practical_purposes_such_as_to_communicate_with_my_child_is,
           my_anxiety_about_signing_with_my_child_is,
           my_anxiety_about_signing_with_deaf_adults_is,
           i_would_describe_how_hard_i_work_at_learning_sign_language_as,
           i_believe_that_ideally_all_deaf_children_should_learn_spoken_language,
           i_believe_that_sign_language_is_a_fallback_option_if_spoken_language_doesnt_develop_as_expected,
           i_believe_deaf_children_should_learn_sign_language_regardless_of_their_spoken_language_proficiency) %>%
    mutate(child_number = 1),
  
  # Child 2
  ABG %>% 
    select(database_id, submit_date_utc, network_id, num_children,
           child_age = child2_age, 
           child_name = child2_name,
           spoken_english_importance = spoken_english_10, 
           other_spoken_importance = another_spoken_language_besides_english_11,
           written_english_importance = written_english_12, 
           asl_importance = american_sign_language_13,
           decision_process = how_did_you_make_decisions_about_hidden_child2_name_s_language_path,
           spoken_language_change = spoken_language_15, 
           written_language_change = written_language_16, 
           sign_language_change = sign_language_17,
           my_attitude_toward_deaf_people_who_primarily_use_sign_language_is,
           my_attitude_toward_learning_sign_language_is,
           my_desire_become_fluent_in_sign_language_is,
           my_desire_to_learn_enough_sign_language_for_practical_purposes_such_as_to_communicate_with_my_child_is,
           my_anxiety_about_signing_with_my_child_is,
           my_anxiety_about_signing_with_deaf_adults_is,
           i_would_describe_how_hard_i_work_at_learning_sign_language_as,
           i_believe_that_ideally_all_deaf_children_should_learn_spoken_language,
           i_believe_that_sign_language_is_a_fallback_option_if_spoken_language_doesnt_develop_as_expected,
           i_believe_deaf_children_should_learn_sign_language_regardless_of_their_spoken_language_proficiency) %>%
    mutate(child_number = 2),
  
  # Child 3
  ABG %>% 
    select(database_id, submit_date_utc, network_id, num_children,
           child_age = child3_age, 
           child_name = child3_name,
           spoken_english_importance = spoken_english_18, 
           other_spoken_importance = another_spoken_language_besides_english_19,
           written_english_importance = written_english_20, 
           asl_importance = american_sign_language_21,
           decision_process = how_did_you_make_decisions_about_hidden_child3_name_s_language_path,
           spoken_language_change = spoken_language_23, 
           written_language_change = written_language_24, 
           sign_language_change = sign_language_25,
           my_attitude_toward_deaf_people_who_primarily_use_sign_language_is,
           my_attitude_toward_learning_sign_language_is,
           my_desire_become_fluent_in_sign_language_is,
           my_desire_to_learn_enough_sign_language_for_practical_purposes_such_as_to_communicate_with_my_child_is,
           my_anxiety_about_signing_with_my_child_is,
           my_anxiety_about_signing_with_deaf_adults_is,
           i_would_describe_how_hard_i_work_at_learning_sign_language_as,
           i_believe_that_ideally_all_deaf_children_should_learn_spoken_language,
           i_believe_that_sign_language_is_a_fallback_option_if_spoken_language_doesnt_develop_as_expected,
           i_believe_deaf_children_should_learn_sign_language_regardless_of_their_spoken_language_proficiency) %>%
    mutate(child_number = 3),
  
  # Child 4
  ABG %>% 
    select(database_id, submit_date_utc, network_id, num_children,
           child_age = child4_age, 
           child_name = child4_name,
           spoken_english_importance = spoken_english_26, 
           other_spoken_importance = another_spoken_language_besides_english_27,
           written_english_importance = written_english_28, 
           asl_importance = american_sign_language_29,
           decision_process = how_did_you_make_decisions_about_hidden_child4_name_s_language_path,
           spoken_language_change = spoken_language_31, 
           written_language_change = written_language_32, 
           sign_language_change = sign_language_33,
           my_attitude_toward_deaf_people_who_primarily_use_sign_language_is,
           my_attitude_toward_learning_sign_language_is,
           my_desire_become_fluent_in_sign_language_is,
           my_desire_to_learn_enough_sign_language_for_practical_purposes_such_as_to_communicate_with_my_child_is,
           my_anxiety_about_signing_with_my_child_is,
           my_anxiety_about_signing_with_deaf_adults_is,
           i_would_describe_how_hard_i_work_at_learning_sign_language_as,
           i_believe_that_ideally_all_deaf_children_should_learn_spoken_language,
           i_believe_that_sign_language_is_a_fallback_option_if_spoken_language_doesnt_develop_as_expected,
           i_believe_deaf_children_should_learn_sign_language_regardless_of_their_spoken_language_proficiency) %>%
    mutate(child_number = 4),
  
  # Child 5
  ABG %>% 
    select(database_id, submit_date_utc, network_id, num_children,
           child_age = child5_age, 
           child_name = child5_name,
           spoken_english_importance = spoken_english_34, 
           other_spoken_importance = another_spoken_language_besides_english_35,
           written_english_importance = written_english_36, 
           asl_importance = american_sign_language_37,
           decision_process = how_did_you_make_decisions_about_hidden_child5_name_s_language_path,
           spoken_language_change = spoken_language_39, 
           written_language_change = written_language_40, 
           sign_language_change = sign_language_41,
           my_attitude_toward_deaf_people_who_primarily_use_sign_language_is,
           my_attitude_toward_learning_sign_language_is,
           my_desire_become_fluent_in_sign_language_is,
           my_desire_to_learn_enough_sign_language_for_practical_purposes_such_as_to_communicate_with_my_child_is,
           my_anxiety_about_signing_with_my_child_is,
           my_anxiety_about_signing_with_deaf_adults_is,
           i_would_describe_how_hard_i_work_at_learning_sign_language_as,
           i_believe_that_ideally_all_deaf_children_should_learn_spoken_language,
           i_believe_that_sign_language_is_a_fallback_option_if_spoken_language_doesnt_develop_as_expected,
           i_believe_deaf_children_should_learn_sign_language_regardless_of_their_spoken_language_proficiency) %>%
    mutate(child_number = 5)
) %>%
  # FILTER OUT BLANK CHILD NAMES AND REMOVE N/A INFORMATION
  filter(!is.na(child_name) & 
           child_name != "" & 
           !child_name %in% c("___", "____", "_____", "no response", "n/a", "na")) %>%
  # Clean up N/A responses in individual columns
  mutate(across(where(is.character), 
                ~ifelse(.x %in% c("n/a", "na", "___", "____", "NA - We did not consider another spoken language"), NA, .x))) %>%
  # Remove columns that are entirely NA
  select(where(~!all(is.na(.)))) %>%
  # Rename the attitude and belief columns
  rename(
    attitude_to_sign_users = my_attitude_toward_deaf_people_who_primarily_use_sign_language_is,
    attitude_sign_learn = my_attitude_toward_learning_sign_language_is,
    desire_fluent = my_desire_become_fluent_in_sign_language_is,
    desire_practical = my_desire_to_learn_enough_sign_language_for_practical_purposes_such_as_to_communicate_with_my_child_is,
    anxiety_sign_child = my_anxiety_about_signing_with_my_child_is,
    anxiety_sign_adults = my_anxiety_about_signing_with_deaf_adults_is,
    effort = i_would_describe_how_hard_i_work_at_learning_sign_language_as,
    believe_spoken = i_believe_that_ideally_all_deaf_children_should_learn_spoken_language,
    believe_fallback = i_believe_that_sign_language_is_a_fallback_option_if_spoken_language_doesnt_develop_as_expected,
    believe_regardless_spoken_proficient = i_believe_deaf_children_should_learn_sign_language_regardless_of_their_spoken_language_proficiency
  ) %>%
  mutate(
    spoken_english_importance = as.factor(
      case_when(
        spoken_english_importance == "It was fairly important that my child learn to speak English" ~ "fairly important",
        spoken_english_importance == "It was highly important that my child learn to speak English" ~ "highly important",
        spoken_english_importance == "It was fairly important that my child NOT learn to speak English" ~ "fairly important NOT",
        spoken_english_importance == "It was highly important that my child NOT learn to speak English" ~ "highly important NOT",
        spoken_english_importance == "It was not important whether or not my child learn to speak English" ~ "not important",
        TRUE ~ spoken_english_importance
      )
    ),
    other_spoken_importance = as.factor(
      case_when(
        other_spoken_importance == "It was fairly important that my child learn another spoken language" ~ "fairly important",
        other_spoken_importance == "It was fairly important that my child NOT learn another spoken language" ~ "fairly important NOT",
        other_spoken_importance == "It was highly important that my child learn another spoken language" ~ "highly important",
        other_spoken_importance == "It was highly important that my child NOT learn another spoken language" ~ "highly important NOT",
        other_spoken_importance == "It was not important whether or not my child learned another spoken language" ~ "not important",
        TRUE ~ other_spoken_importance
      )
    ), written_english_importance = as.factor(
      case_when(
        written_english_importance == "It was highly important that my child learn written English" ~ "highly important",
        written_english_importance == "It was fairly important that my child learn written English" ~ "fairly important",
        written_english_importance == "It was highly important that my child NOT learn written English" ~ "highly important NOT",
        written_english_importance == "It was fairly important that my child NOT learn written English" ~ "fairly important NOT",
        written_english_importance == "It was not important whether or not my child learned written English" ~ "not important",
        TRUE ~ written_english_importance
      )
    ), asl_importance = as.factor(
      case_when(
        asl_importance == "It was fairly important that my child learn to sign" ~ "fairly important",
        asl_importance == "It was highly important that my child to sign" ~ "highly important",
        asl_importance == "It was highly important that my child NOT learn to sign" ~ "highly important NOT",
        asl_importance == "It was fairly important that my child NOT learn to sign" ~ "fairly important NOT",
        asl_importance == "It was not important whether or not my child learn to sign" ~ "not important",
        TRUE ~ asl_importance
      )
    )
  ) %>%
  mutate(
    spoken_english_importance = factor(spoken_english_importance,
                                       levels = importance_levels,
                                       ordered = TRUE),
    other_spoken_importance = factor(other_spoken_importance,
                                     levels = importance_levels,
                                     ordered = TRUE),
    written_english_importance = factor(written_english_importance,
                                        levels = importance_levels,
                                        ordered = TRUE),
    asl_importance = factor(asl_importance,
                            levels = importance_levels,
                            ordered = TRUE)
  )

view(attitudes_data)


write_csv(attitudes_data, "data/wrangled/responses_4AttitudesBeliefsGoals_wrangled.csv")
