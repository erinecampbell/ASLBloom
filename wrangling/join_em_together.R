library(tidyverse)

# load data
demographics_data <- read_csv("data/wrangled/demographics_data.csv")
advice_full <- read_csv("data/wrangled/advice_full.csv")
language_access_data <- read_csv("data/wrangled/language_access_data.csv")
attitudes_data <- read_csv("data/wrangled/responses_4AttitudesBeliefsGoals_wrangled.csv")
advice_parentlevel <- read_csv("data/wrangled/advice_parentlevel.csv")

ASLBloom_advicelevel <- left_join(demographics_data, advice_full) %>%
  left_join(language_access_data, by = c("database_id", "child_number", "child_name")) %>%
  left_join(attitudes_data, by="database_id") %>%
  filter(advice_category == "Anti-ASL advice") %>% 
  mutate(advice_received = as.factor(advice_received))

ASLBloom_parentlevel <- left_join(demographics_data, advice_parentlevel) %>%
  left_join(language_access_data, by = c("database_id", "child_number", "child_name")) %>%
  left_join(attitudes_data, by="database_id") 

parent_cant_sign <- ASLBloom_advicelevel %>% 
  filter(advice_type == "You will not be able to learn sign language well enough to support your child in learning sign language")
sign_impede_speech <- ASLBloom_advicelevel %>% 
  filter(advice_type == "Learning sign language can impede your child's spoken language development")
cant_multilingual <- ASLBloom_advicelevel %>% 
  filter(advice_type == "It is risky for your child to learn more than one language")



# advice likelihood

advice_likelihood_diagnoses <- glm(advice_received ~   autism + intellectual_disability + blind_low_vision + learning_disorder + mental_health + language_disorder, 
            family = binomial(link = "logit"),
            data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type))))
summary(glm(advice_received ~   race, 
            family = binomial(link = "logit"),
            data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type)))))
summary(glm(advice_received ~   ethnicity, 
            family = binomial(link = "logit"),
            data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type)))))
summary(glm(advice_received ~   caregiver_education_ordinal, 
            family = binomial(link = "logit"),
            data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type)))))



# belief levels
summary(lm(belief_level ~ Audiologist + `Early Interventionist` + `Friends/Family` + `Pediatrician/Primary Care Physician` + `Speech-Language Pathologist` + Teacher,
                       data = (ASLBloom_advicelevel %>% filter(!is.na(belief_level)))))

summary(lm(belief_level ~   autism + intellectual_disability + blind_low_vision + learning_disorder + mental_health + language_disorder, 
            family = binomial(link = "logit"),
            data = (ASLBloom_advicelevel)))

summary(lm(belief_level ~   caregiver_education_ordinal, 
           family = binomial(link = "logit"),
           data = (ASLBloom_advicelevel)))


summary(lm(desire_practical ~ advice_received,
           data = parent_cant_sign)) #ns
summary(lm(desire_fluent ~ advice_received,
           data = parent_cant_sign)) #ns
summary(lm(attitude_sign_learn~ advice_received,
           data = (parent_cant_sign )))
summary(lm(anxiety_sign_child~ advice_received,
           data = (parent_cant_sign )))  # ns
summary(lm(anxiety_sign_adults~ advice_received,
           data = (parent_cant_sign )))  



summary(lm(desire_practical ~ advice_received,
           data = sign_impede_speech)) 
summary(lm(attitude_sign_learn~ advice_received,
           data = sign_impede_speech)) 
summary(lm(anxiety_sign_child~ advice_received,
           data = sign_impede_speech))  #ns
summary(lm(anxiety_sign_adults~ advice_received,
           data = sign_impede_speech))  #ns



summary(lm(desire_practical ~ advice_received,
           data = (cant_multilingual))) # ns
summary(lm(attitude_sign_learn~ advice_received,
           data = (cant_multilingual))) # ns
summary(lm(anxiety_sign_child~ advice_received,
           data = cant_multilingual))  #ns
summary(lm(anxiety_sign_adults~ advice_received,
           data = cant_multilingual))  #ns



