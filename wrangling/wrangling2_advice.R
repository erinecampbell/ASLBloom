library(tidyverse)
library(janitor)
library(lme4)
library(ggridges)

antiASL_advice <- c(
  "Learning sign language can impede your child's spoken language development",
  "It is risky for your child to learn more than one language",
  "Your child can wait to learn sign language",
  "You will not be able to learn sign language well enough to support your child in learning sign language")

proASL_advice <- c(
  "Learning sign language can benefit your child's spoken language development",
  "Learning sign language will support strong academic outcomes",
  "Learning sign language will support your child's cognitive development",
  "Learning sign language will support your child's social emotional development",
  "Learning sign language early is crucial"
)

neutralASL_advice <- c(
  "Learning spoken language will support strong academic outcomes",
  "Learning spoken language will support your child's cognitive development",
  "Your child can wait to learn spoken language",
  "You should provide sign language at the beginning but you can stop once your child learns spoken language",
  "You should start with spoken language and only use sign language if your child'struggles to learn spoken language",
  "Learning spoken language will support your child's social emotional development",
  "Learning spoken language will support your child's cognitive development",
  "Learning spoken language will support your child's social emotional development",
  "Learning spoken language early is crucial",
  "It doesn't matter which language s they learn as long as the language input is accessible to them"
)


timing_color <- "#1e4d59"
antiASL_color <- "#cc0000"
proASL_color <- "#3b9ab2"
prospeech_color <- "#ebcc2a"
neutral_color <- "#d4d4d4"

category_colors <- c(
  "Anti-ASL advice"   = antiASL_color,
  "Pro-ASL advice"    = proASL_color,
  "ASL-Neutral advice" = neutral_color
)

AdviceFromProfessionals <- read_csv("data/raw/responses_2AdviceFromProfessionals.csv") %>%
  filter(database_id != "xxxxx", !is.na(database_id)) %>%
  clean_names()
advice_names <- tibble(
  advice_number = 1:17,
  advice_type = colnames(AdviceFromProfessionals)[2:18]
)


advice_received <- AdviceFromProfessionals %>%
  select(database_id, number, starts_with("learning_"), starts_with("your_"), starts_with("it_"), starts_with("you_")) %>%
  pivot_longer(cols = -c(database_id, number),
               names_to = "advice_type",
               values_to = "advice_received") %>%
  mutate(advice_received = as.factor(if_else(is.na(advice_received), "did not receive advice", "received this advice")))
advice_received_wide <- advice_received %>%
  pivot_wider(names_from = advice_type, 
              values_from = advice_received)
  
  

advice_beliefs <- AdviceFromProfessionals %>%
  select(database_id, number, starts_with("to_what_extent_did_you_believe_this_advice")) %>%
  pivot_longer(cols = -c(database_id, number),
               names_to = "belief_question",
               values_to = "belief_level") %>%
  mutate(advice_type = str_remove(belief_question, "^to_what_extent_did_you_believe_this_advice_"))


advice_sources <- AdviceFromProfessionals %>%
  select(database_id, starts_with("teacher_"), starts_with("audiologist_"), starts_with("pediatrician_"),
         starts_with("speech_language_pathologist_"), starts_with("early_interventionist_"), starts_with("friends_family_"))%>%
  pivot_longer(cols = -database_id, 
               names_to = "source_column", 
               values_to = "source_value") %>%
  mutate(source_type = case_when(
    str_starts(source_column, "teacher") ~ "Teacher",
    str_starts(source_column, "audiologist") ~ "Audiologist",
    str_starts(source_column, "pediatrician") ~ "Pediatrician/Primary Care Physician",
    str_starts(source_column, "speech_language_pathologist") ~ "Speech-Language Pathologist",
    str_starts(source_column, "early_interventionist") ~ "Early Interventionist",
    str_starts(source_column, "friends_family") ~ "Friends/Family"
  ),
  source_number = as.numeric(str_extract(source_column, "\\d+$"))) %>%  # Grabs the trailing number (19, 36, etc.)
  group_by(database_id, source_type) %>%
  arrange(source_number, .by_group = TRUE) %>%
  mutate(advice_number = row_number()) %>%
  ungroup() %>%
  left_join(advice_names, by = "advice_number") %>%
  select(database_id, advice_type, source_type, source_value) %>%
  mutate(
    advice_category = case_when(
      advice_type %in% antiASL_advice   ~ "Anti-ASL advice",
      advice_type %in% proASL_advice    ~ "Pro-ASL advice",
      advice_type %in% neutralASL_advice ~ "ASL-Neutral advice",
      # advice_type %in% timing_advice    ~ "Timing advice",
      TRUE ~ "Other"
    )
  ) 


advice_full <- advice_received %>%
  left_join(advice_beliefs, by = c("database_id", "number", "advice_type")) %>%
  left_join(advice_sources, by = c("database_id", "advice_type")) %>%
  mutate(source_value = case_when(
    advice_received == "did not receive advice" ~ NA_character_,
    !is.na(source_value) ~ "Yes",
    TRUE ~ "No"
  ),
  advice_type = str_replace_all(advice_type, "_", " "),
  advice_type = str_replace_all(advice_type, "child s", "child's"),
  advice_type = str_replace_all(advice_type, "doesn t", "doesn't"),
  advice_type = str_to_sentence(advice_type)) %>%
  pivot_wider(names_from = source_type, values_from = source_value) %>%
  mutate(across(Audiologist:Teacher, as.factor)) %>%
  mutate(
    advice_category = case_when(
      advice_type %in% antiASL_advice   ~ "Anti-ASL advice",
      advice_type %in% proASL_advice    ~ "Pro-ASL advice",
      advice_type %in% neutralASL_advice ~ "ASL-Neutral advice",
      # advice_type %in% timing_advice    ~ "Timing advice",
      TRUE ~ "Other"
    )
  ) %>%
  mutate(
    number_sources = rowSums(across(
        c(
          Teacher,
          Audiologist,
          `Pediatrician/Primary Care Physician`,
          `Speech-Language Pathologist`,
          `Early Interventionist`,
          `Friends/Family`),
        ~ .x == "Yes"), na.rm = TRUE)) %>%
  left_join((AdviceFromProfessionals %>% select(database_id, is_there_anything_else_you_would_like_to_share_about_your_experiences)), by=c("database_id")) 
  
write_csv(advice_full, "data/wrangled/advice_full.csv")



advice_received_summary <- advice_full %>%
  filter(advice_received == "received this advice") %>%
  count(advice_type) %>%
  mutate(
    percentage = (n / n_distinct(advice_full$database_id)) * 100) %>%
  arrange(desc(percentage)) %>%
  mutate(
    advice_category = case_when(
      advice_type %in% antiASL_advice   ~ "Anti-ASL advice",
      advice_type %in% proASL_advice    ~ "Pro-ASL advice",
      # advice_type %in% prospeech_advice ~ "Pro-Speech advice",
      # advice_type %in% timing_advice    ~ "Timing advice",
      TRUE ~ "Other"
    )
  )

advice_order <- advice_received_summary %>%
  arrange(percentage) %>%
  pull(advice_type)



advice_colors <- setNames(
  case_when(
    advice_received_summary$advice_type %in% antiASL_advice   ~ antiASL_color,
    advice_received_summary$advice_type %in% proASL_advice    ~ proASL_color,
    advice_received_summary$advice_type %in% neutralASL_advice    ~ neutral_color
    # advice_received_summary$advice_type %in% prospeech_advice ~ prospeech_color,
    # advice_received_summary$advice_type %in% timing_advice ~ timing_color,
  ),
  advice_received_summary$advice_type
)


advice_sources <- advice_full %>%
  filter(advice_received == "received this advice") %>%
  pivot_longer(cols = Audiologist:Teacher, names_to = "advice_source", values_to = "gave_advice")

advice_source_percentages <- advice_sources %>%
  filter(gave_advice == "Yes") %>%
  group_by(advice_category, advice_type) %>%
  mutate(n_parents_received = n_distinct(database_id)) %>%  # Total parents who received this advice
  group_by(advice_type, advice_source, n_parents_received) %>%
  summarise(n = n_distinct(database_id), .groups = "drop") %>%
  mutate(percentage = (n / n_parents_received) * 100) %>%
  mutate(
    advice_category = case_when(
      advice_type %in% antiASL_advice   ~ "Anti-ASL advice",
      advice_type %in% proASL_advice    ~ "Pro-ASL advice",
      advice_type %in% neutralASL_advice ~ "ASL-Neutral advice",
      # advice_type %in% timing_advice    ~ "Timing advice",
      TRUE ~ "Other"
    )
  ) 
advice_source_summary <- advice_source_percentages %>%
  group_by(advice_category, advice_source) %>%
  summarise(
    mean_percentage = mean(percentage, na.rm = TRUE),
    sd_percentage   = sd(percentage, na.rm = TRUE),
    .groups = "drop"
  )





source_to_belief <- lm(belief_level ~ Audiologist + `Early Interventionist` + `Friends/Family` + `Pediatrician/Primary Care Physician` + `Speech-Language Pathologist` + Teacher + advice_category,
                       data = (advice_full %>% filter(!is.na(belief_level))))
summary(source_to_belief)
source_to_belief_random <- lmer(belief_level ~ Audiologist + `Early Interventionist` + `Friends/Family` + `Pediatrician/Primary Care Physician` + `Speech-Language Pathologist` + Teacher + advice_category + (1|advice_type),
   data = (advice_full %>% filter(!is.na(belief_level))))
summary(source_to_belief_random)

advice_parentlevel <- advice_full %>% 
  select(-belief_question, -belief_level, -number_sources, -advice_category,
         -Audiologist, -`Early Interventionist`, -`Friends/Family`, -`Pediatrician/Primary Care Physician`, -`Speech-Language Pathologist`, -Teacher) %>%
  distinct(database_id, advice_type, .keep_all = TRUE) %>%
  pivot_wider(names_from = advice_type, 
              values_from = advice_received) %>%
  mutate(any_antiASL = as.factor(case_when(`Learning sign language can impede your child's spoken language development` == "received this advice" |
                                             `It is risky for your child to learn more than one language` == "received this advice" |
                                             `You will not be able to learn sign language well enough to support your child in learning sign language` == "received this advice" ~ TRUE,
                                           TRUE ~ FALSE)))
write_csv(advice_parentlevel, "data/wrangled/advice_parentlevel.csv")  
