library(tidyverse)
library(janitor)

# Read and clean the data
LanguageAccess <- read_csv("data/raw/responses_3LanguageAccess.csv") %>%
  # ec2js: try to switch to using relative paths
  filter(database_id != "xxxxx", !is.na(database_id)) %>%
  clean_names()
View(LanguageAccess)

# Apply transformation to "How old was" columns with you/they distinction
# ec2js: let's also split this by which child it is. I'm going to add a new one that will give us both
how_old_columns_old_version <- LanguageAccess %>%
  select(database_id, number, contains("how_old_was")) %>%
  mutate(across(contains("how_old_was"), as.character)) %>%
  pivot_longer(cols = -c(database_id, number),
               names_to = "age_question",
               values_to = "age_response") %>%
  mutate(
    question_type = case_when( # ec2js: nice job with this mutate!
      str_detect(age_question, "you_") ~ "parent_learning_age",
      str_detect(age_question, "they_") ~ "child_learning_age",
      TRUE ~ "other_age_question"
    ),
    age_response = if_else(is.na(age_response), "no response", age_response) # this if_else to replace NAs is good
    #before though, you had if_else(is.na(age_response), "no response", "provided age")
    # "provided age" isn't too informative. we want the response itself.
    # we can do that by just specifying the column to pull that info from
  ) %>% # ec2js: adding a column to specify which child
  pivot_wider(names_from = age_question, values_from = age_response)
View(how_old_columns_old_version)


how_old_columns <- LanguageAccess %>%
  select(database_id, submit_date_utc, contains("how_old_was")) %>%
  mutate(across(contains("how_old_was"), as.character)) %>%
  pivot_longer(
    cols = c(-database_id, -submit_date_utc),
    names_to = c("child_number", "whose_age", "event"),
    names_pattern = "child(\\d+).*when_(you|they)_(.*)$",
    values_to = "age_response"
  ) %>%
  mutate(
    child_number = as.integer(child_number),
    whose_age = recode(whose_age,
                       "you" = "parent",
                       "they" = "child"),
    event = str_replace_all(event, "_+", "_"), # there's definitely an easier / prettier way to tidy this event column. I was lazy. want to make this code better?
    event = str_remove(event, "^first_"),
    event = case_when(
      str_detect(event, "learning_sign_language") ~ "ASL",
      str_detect(event, "hearing_aids") ~ "hearingaids",
      str_detect(event, "cochlear_implants") & 
        !str_detect(event, "stopped") ~ "cochlearimplants",
      str_detect(event, "stopped_wearing_cochlear_implants") ~ "stopped_cochlearimplants",
      TRUE ~ "other" # there shouldn't be anything "other", but I want to have something in here so that I can easily identify if my assumptions are wrong
    ),
    age_response = if_else(is.na(age_response), "no response", age_response) # stole this from u
  ) %>%
  pivot_wider( # goin wide this time so that I can have columns for parent and a child for child for each event.
    names_from = c(whose_age, event),
    names_prefix = "when_", 
    values_from = age_response
  ) %>%
  #filter out rows where all the cols are blank (non-existent siblings)
  filter(!if_all(starts_with("when_"), ~ .x == "no response"))

view(how_old_columns)  # now, each row contains child-level data (rather than individual-level data)
# ec2js: okay, now I'm happy with how the df looks, but the way that the age responses are set up, it's a character string (annoying!!)
# can you change the age_response column from a character to an ordered factor, so that it's in age order. 
# I would recommend doing this above where it's all in the age_response column, before the pivot_wider
# doesn't make a big difference now, but it will be necessary for stats & figures

# ec2js: and then next steps..... let's get the rest of the data from this survey into this same df. 
# add who the child first learned sign from? 
# add whether / how much the child uses HAs / CIs? 
# why kids stopped wearing their CI?
# etc. etc.







# Create belief questions using the same pattern
# ec2js: this code will not run anymore because of the changes I made above (sry), but I ran it *before* making any changes, and the code and output do not make sense to me
belief_questions_you <- how_old_columns %>%
  filter(question_type == "parent_learning_age") %>%
  mutate(belief_question_you = paste("extent_belief_early_parent_asl_learning", age_question, sep = "_"))

belief_questions_they <- how_old_columns %>%
  filter(question_type == "child_learning_age") %>%
  mutate(belief_question_they = paste("extent_belief_early_child_asl_learning", age_question, sep = "_"))
# it looks like you're essentially making 2 new dataframes, split into parent or child
# and then appending a string to it using paste?
view(belief_questions_you)
view(belief_questions_they)
# so then you end up with cells like "extent_belief_early_parent_asl_learning_how_old_was_hidden_child1_name_when_you_first_started_learning_sign_language", etc.
# I'm not sure where you were going with this


advice_and_ASLage <- left_join(advice_received_wide, how_old_columns) %>%
  mutate(when_parent_ASL = as.numeric(case_when(when_parent_ASL == "younger than six months" ~ 0,
                                                when_parent_ASL == "6 months - 1 year" ~ .5,
                                                when_parent_ASL == "1 year" ~ 1,
                                                when_parent_ASL == "2 years" ~ 2,
                                                when_parent_ASL == "3 years" ~ 3,
                                                when_parent_ASL == "4 years" ~ 4,
                                                when_parent_ASL == "5 years" ~ 5,
                                                when_parent_ASL == "6 years" ~ 6,
                                                when_parent_ASL == "7 years" ~ 7,
                                                when_parent_ASL == "8 years" ~ 8,
                                                when_parent_ASL == "9 years" ~ 9,
                                                when_parent_ASL == "10 years" ~ 10,
                                                when_parent_ASL == "11 years" ~ 11,
                                                when_parent_ASL == "12 years" ~ 12,
                                                when_parent_ASL == "13 years" ~ 13,
                                                when_parent_ASL == "18 years or older" ~ 18)),
                 when_child_ASL = as.numeric(case_when(when_child_ASL == "younger than six months" ~ 0,
                                                           when_child_ASL == "6 months - 1 year" ~ .5,
                                                           when_child_ASL == "1 year" ~ 1,
                                                           when_child_ASL == "2 years" ~ 2,
                                                           when_child_ASL == "3 years" ~ 3,
                                                           when_child_ASL == "4 years" ~ 4,
                                                           when_child_ASL == "5 years" ~ 5,
                                                           when_child_ASL == "6 years" ~ 6,
                                                           when_child_ASL == "7 years" ~ 7,
                                                           when_child_ASL == "8 years" ~ 8,
                                                           when_child_ASL == "9 years" ~ 9,
                                                           when_child_ASL == "10 years" ~ 10,
                                                           when_child_ASL == "11 years" ~ 11,
                                                           when_child_ASL == "12 years" ~ 12,
                                                           when_child_ASL == "13 years" ~ 13,
                                                           when_child_ASL == "18 years or older" ~ 18)))
ggplot(advice_and_ASLage, aes(x = learning_sign_language_can_impede_your_child_s_spoken_language_development, 
                              y = when_child_ASL, 
                              color = learning_sign_language_can_impede_your_child_s_spoken_language_development,
                              fill = learning_sign_language_can_impede_your_child_s_spoken_language_development)) +
  geom_jitter() +
  geom_violin(alpha=.3) +
  theme_classic() +
  stat_summary(color = "black")

ggplot(advice_and_ASLage, aes(x = learning_sign_language_can_impede_your_child_s_spoken_language_development, 
                              y = when_child_ASL, 
                              color = learning_sign_language_can_impede_your_child_s_spoken_language_development,
                              fill = learning_sign_language_can_impede_your_child_s_spoken_language_development)) +
  geom_jitter() +
  geom_violin(alpha=.3) +
  theme_classic() +
  stat_summary(color = "black")
                                    

ggplot(advice_and_ASLage, aes(x = your_child_can_wait_to_learn_sign_language, 
                              y = when_child_ASL, 
                              color = your_child_can_wait_to_learn_sign_language,
                              fill = your_child_can_wait_to_learn_sign_language)) +
  geom_jitter() +
  geom_violin(alpha=.3) +
  theme_classic() +
  stat_summary(color = "black")  

ggplot(advice_and_ASLage, aes(x = it_is_risky_for_your_child_to_learn_more_than_one_language, 
                              y = when_child_ASL, 
                              color = it_is_risky_for_your_child_to_learn_more_than_one_language,
                              fill = it_is_risky_for_your_child_to_learn_more_than_one_language)) +
  geom_jitter() +
  geom_violin(alpha=.3) +
  theme_classic() +
  stat_summary(color = "black") 



