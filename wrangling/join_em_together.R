library(tidyverse)
library(lmerTest)


# load data
demographics_data <- read_csv("data/wrangled/demographics_data.csv")
advice_full <- read_csv("data/wrangled/advice_full.csv")
advice_parentlevel <- read_csv("data/wrangled/advice_parentlevel.csv")
language_access_data <- read_csv("data/wrangled/language_access_data.csv")
attitudes_data <- read_csv("data/wrangled/responses_4AttitudesBeliefsGoals_wrangled.csv")
programsservicesbarriers_data <- read_csv("data/wrangled/programsservicesbarriers_data.csv") %>%
  select(-database_id)

ASLBloom_advicelevel <- left_join(demographics_data, advice_full) %>%
  left_join(language_access_data, by = c("database_id", "child_number", "child_name")) %>%
  left_join(attitudes_data, by="database_id") %>%
  mutate(advice_received = as.factor(advice_received),
         advice_category = factor(advice_category, levels= c("ASL-Neutral advice", "Pro-ASL advice","Anti-ASL advice"))) %>%
  mutate(
    across(
      c(
        autism,
        intellectual_disability,
        blind_low_vision,
        learning_disorder,
        mental_health,
        language_disorder
      ),
      ~ factor(.x, levels = c(0, 1), labels = c("No", "Yes"))
    )
  )

ASLBloom_parentlevel <- left_join(demographics_data, advice_parentlevel, by =c("database_id")) %>%
  left_join(language_access_data, by = c("database_id", "child_number", "child_name")) %>%
  left_join(attitudes_data, by=c("database_id", "child_number", "child_name"))%>%
  left_join(programsservicesbarriers_data, by=c("child_number", "child_name", "network_id"="network_id.x")) %>%
  distinct(database_id, network_id, child_number, .keep_all = TRUE) 
write_csv(ASLBloom_parentlevel, "data/wrangled/ASLBloom_parentlevel.csv")

parent_cant_sign <- ASLBloom_advicelevel %>% 
  filter(advice_type == "You will not be able to learn sign language well enough to support your child in learning sign language")
sign_impede_speech <- ASLBloom_advicelevel %>% 
  filter(advice_type == "Learning sign language can impede your child's spoken language development")
cant_multilingual <- ASLBloom_advicelevel %>% 
  filter(advice_type == "It is risky for your child to learn more than one language")



# advice likelihood
likelihood_by_type <- glm(advice_received ~   advice_category, 
            family = binomial(link = "logit"),
            data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type))))
likelihood_by_type_diagnosis <- glm(advice_received ~   (autism + intellectual_disability + blind_low_vision + learning_disorder + mental_health + language_disorder)*advice_category, 
            family = binomial(link = "logit"),
            data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type))))
likelihood_by_type_race <- glm(advice_received ~   (race)*advice_category, 
                                    family = binomial(link = "logit"),
                                    data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type))))
likelihood_by_type_ethnicity <- glm(advice_received ~   (ethnicity)*advice_category, 
                               family = binomial(link = "logit"),
                               data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type))))
likelihood_by_type_education <- glm(advice_received ~   (caregiver_education_ordinal)*advice_category, 
                                    family = binomial(link = "logit"),
                                    data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type))))
likelihood_by_type_hearing1on1 <- glm(advice_received ~   (hearing_in_1on1_conversations)*advice_category, 
                                  family = binomial(link = "logit"),
                                  data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type))))
likelihood_by_type_hearingnoisy <- glm(advice_received ~   (hearing_in_noisy_environments)*advice_category, 
                                    family = binomial(link = "logit"),
                                    data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type))))
likelihood_by_type_device <- glm(advice_received ~   (cochlearimplants_yn + hearingaids_yn)*advice_category, 
                                       family = binomial(link = "logit"),
                                       data = (ASLBloom_advicelevel %>% filter(!is.na(advice_type))))



# belief levels
belief_by_source <- summary(lmer(belief_level ~ Audiologist + `Early Interventionist` + `Friends/Family` + `Pediatrician/Primary Care Physician` + `Speech-Language Pathologist` + Teacher + 
               advice_category +
               (1|database_id) + (1|advice_type),
                       data = (ASLBloom_advicelevel %>% filter(!is.na(belief_level)))))

belief_by_diagnosis <- lmer(belief_level ~   autism + intellectual_disability + blind_low_vision + learning_disorder + mental_health + language_disorder + 
             advice_category +
             (1|database_id) + (1|advice_type), 
            data = (ASLBloom_advicelevel))

belief_by_education <- lmer(belief_level ~   caregiver_education_ordinal+ 
               advice_category +
               (1|database_id) + (1|advice_type), 
           data = (ASLBloom_advicelevel))

belief_by_race <- lmer(belief_level ~   race+ 
               advice_category +
               (1|database_id) + (1|advice_type), 
             data = (ASLBloom_advicelevel))

belief_by_ethnicity <- lmer(belief_level ~   ethnicity+ 
               advice_category +
               (1|database_id) + (1|advice_type), 
             data = (ASLBloom_advicelevel))

belief_by_hearing1on1 <- lmer(belief_level ~   hearing_in_1on1_conversations+ 
                              advice_category +
                              (1|database_id) + (1|advice_type), 
                            data = (ASLBloom_advicelevel))

belief_by_hearingnoisy <- lmer(belief_level ~   hearing_in_noisy_environments+ 
                              advice_category +
                              (1|database_id) + (1|advice_type), 
                            data = (ASLBloom_advicelevel))

belief_by_HA <- lmer(belief_level ~  hearingaids_yn + 
                              advice_category +
                              (1|database_id) + (1|advice_type), 
                            data = (ASLBloom_advicelevel))

belief_by_CI <- lmer(belief_level ~   cochlearimplants_yn + 
                       advice_category +
                       (1|database_id) + (1|advice_type), 
                     data = (ASLBloom_advicelevel))


# effects on attitudes

effect_desirepractical<- lm(desire_practical ~ advice_received*advice_category,
           data = ASLBloom_advicelevel) 
effect_desirefluent <-lm(desire_fluent ~ advice_received*advice_category,
           data = ASLBloom_advicelevel) # did not account for significant variance in parent's desire to become fluent in ASL
effect_attitudelearn <- lm(attitude_sign_learn~ advice_received*advice_category,
           data = (ASLBloom_advicelevel ))
effect_anxietychild <- lm(anxiety_sign_child~ advice_received*advice_category,
           data = (ASLBloom_advicelevel ))
effect_anxietyadult <-lm(anxiety_sign_adults~ advice_received*advice_category,
           data = (ASLBloom_advicelevel ))

summary(lm(parent_learning_age_approx~ advice_received*advice_category,
           data = (ASLBloom_advicelevel )))  
summary(lm(child_learning_age_approx~ advice_received*advice_category,
           data = (ASLBloom_advicelevel )))  # did not account for significant variance
effect_attitudesigners <-lm(attitude_to_sign_users~ advice_received*advice_category,
           data = (ASLBloom_advicelevel ))  
effect_effort <-lm(effort~ advice_received*advice_category,
           data = (ASLBloom_advicelevel ))  # did not account for significant variance in the amount of effort parents reported towards learning ASL
## connect this to the SPECIFIC advice that they heard





