library(tidyverse)

# load data
demographics_data <- read_csv("data/wrangled/demographics_data.csv")
advice_full <- read_csv("data/wrangled/advice_full.csv")
language_access_data <- read_csv("data/wrangled/language_access_data.csv")
attitudes_data <- read_csv("data/wrangled/responses_4AttitudesBeliefsGoals_wrangled.csv")

ASLBloom_advicelevel <- left_join(demographics_data, advice_full) %>%
  left_join(language_access_data, by = c("database_id", "child_number", "child_name")) %>%
  left_join(attitudes_data, by="database_id") 


summary(lm(belief_level ~ Audiologist + `Early Interventionist` + `Friends/Family` + `Pediatrician/Primary Care Physician` + `Speech-Language Pathologist` + Teacher + 
             advice_category + has_other_diagnosis,
                       data = (ASLBloom_advicelevel %>% filter(!is.na(belief_level)))))


summary(glm(advice_received ~   blind_low_vision* advice_category, 
            family = binomial(link = "logit"),
           data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type)))))


parent_cant_sign <- ASLBloom_advicelevel %>% 
  filter(advice_type == "You will not be able to learn sign language well enough to support your child in learning sign language")

summary(lm(believe_fallback ~ advice_received,
           data = (ASLBloom_advicelevel)))
summary(lm(desire_practical ~ advice_received,
           data = (ASLBloom_advicelevel)))
summary(lm(attitude_sign_learn~ advice_received,
           data = (ASLBloom_advicelevel)))
summary(lm(believe_regardless_spoken_proficient~ advice_received,
           data = (ASLBloom_advicelevel)))
summary(lm(attitude_sign_learn~ advice_received,
           data = (ASLBloom_advicelevel)))       
summary(lm(parent_learning_age_approx~ advice_received,
           data = (ASLBloom_advicelevel)))   

