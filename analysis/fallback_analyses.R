library(tidyverse)
library(ggalluvial)

# load data
demographics_data <- read_csv("data/wrangled/demographics_data.csv")
advice_full <- read_csv("data/wrangled/advice_full.csv")
advice_parentlevel <- read_csv("data/wrangled/advice_parentlevel.csv")
language_access_data <- read_csv("data/wrangled/language_access_data.csv")
attitudes_data <- read_csv("data/wrangled/responses_4AttitudesBeliefsGoals_wrangled.csv")

fallback_advice_types <- c("You should provide sign language at the beginning but you can stop once your child learns spoken language",
                           "You should start with spoken language and only use sign language if your child'struggles to learn spoken language",
                           "Your child can wait to learn spoken language",
                           "Your child can wait to learn sign language",
                           "Learning spoken language early is crucial",
                           "Learning sign language early is crucial")

ASLBloom_advicelevel_fallback <- left_join(demographics_data, advice_full) %>%
  left_join(language_access_data, by = c("database_id", "child_number", "child_name")) %>%
  left_join(attitudes_data, by="database_id") %>%
  mutate(advice_received = as.factor(advice_received)) %>%
  filter(advice_type %in% fallback_advice_types)

advice_received_summary_fallback <- advice_received_summary %>%
  filter(advice_type %in% fallback_advice_types)

prevalence_plot_fallback <- ggplot((advice_received_summary_fallback),
                          aes(x = reorder(advice_type, percentage),
                              y = percentage)) +
  geom_col() +
  coord_flip(ylim = c(0,100)) +
  labs(x = NULL,
       y = "Percentage of Parents") +
  theme_minimal(base_size = 10) +
  theme(axis.text.y = element_text(hjust = 1),
        legend.position = "none") +
  ggtitle("  ")
prevalence_plot_fallback


hist(ASLBloom_parentlevel$believe_spoken) # I believe that ideally, all deaf children should learn spoken language: 
hist(ASLBloom_parentlevel$believe_fallback) # I believe that sign language is a fallback option if spoken language doesn't develop as expected:
hist(ASLBloom_parentlevel$believe_regardless_spoken_proficient) # I believe deaf children should learn sign language regardless of their spoken language proficiency:



start_but_stop <- ASLBloom_advicelevel %>% 
  filter(advice_type == "You should provide sign language at the beginning but you can stop once your child learns spoken language")
summary(lm(believe_spoken ~ advice_received,
           data = start_but_stop))
summary(lm(believe_fallback ~ advice_received,
           data = start_but_stop))
summary(lm(believe_regardless_spoken_proficient ~ advice_received,
           data = start_but_stop))

start_if_struggles <- ASLBloom_advicelevel %>% 
  filter(advice_type == "You should start with spoken language and only use sign language if your child'struggles to learn spoken language")
summary(lm(believe_spoken ~ advice_received,
           data = start_if_struggles))
summary(lm(believe_fallback ~ advice_received,
           data = start_if_struggles))
summary(lm(believe_regardless_spoken_proficient ~ advice_received,
           data = start_if_struggles))

canwait_spoken <- ASLBloom_advicelevel %>% 
  filter(advice_type == "Your child can wait to learn spoken language")
summary(lm(believe_spoken ~ advice_received,
           data = canwait_spoken))
summary(lm(believe_fallback ~ advice_received,
           data = canwait_spoken))
summary(lm(believe_regardless_spoken_proficient ~ advice_received,
           data = canwait_spoken))

canwait_sign <- ASLBloom_advicelevel %>% 
  filter(advice_type == "Your child can wait to learn sign language")
summary(lm(believe_spoken ~ advice_received,
           data = canwait_sign))
summary(lm(believe_fallback ~ advice_received,
           data = canwait_sign))
summary(lm(believe_regardless_spoken_proficient ~ advice_received,
           data = canwait_sign))

crucialearly_spoken <- ASLBloom_advicelevel %>% 
  filter(advice_type == "Learning spoken language early is crucial")
summary(lm(believe_spoken ~ advice_received,
           data = crucialearly_spoken))
summary(lm(believe_fallback ~ advice_received,
           data = crucialearly_spoken))
summary(lm(believe_regardless_spoken_proficient ~ advice_received,
           data = crucialearly_spoken))

crucialearly_sign <- ASLBloom_advicelevel %>% 
  filter(advice_type == "Learning sign language early is crucial")
summary(lm(believe_spoken ~ advice_received,
           data = crucialearly_sign))
summary(lm(believe_fallback ~ advice_received,
           data = crucialearly_sign))
summary(lm(believe_regardless_spoken_proficient ~ advice_received,
           data = crucialearly_sign))

importance_colors <- c(
  "highly important NOT" = "#2166AC",
  "fairly important NOT" = "#67A9CF",
  "not important"        = "grey60",
  "fairly important"     = "#EF8A62",
  "highly important"     = "#B2182B"
)


signlanguage_importance_data <- ASLBloom_parentlevel %>%
  filter(!is.na(asl_importance),
         !is.na(sign_language_change)) %>%
  mutate(
    asl_importance = factor(
      asl_importance,
      levels = c("highly important NOT",
                 "fairly important NOT",
                 "not important",
                 "fairly important",
                 "highly important")
    ),
    
    sign_language_change = factor(
      sign_language_change,
      levels = c("Less important to us",
                 "Stayed the same",
                 "More important to us"))) %>%
  count(asl_importance, sign_language_change)

spokenlanguage_importance_data <- ASLBloom_parentlevel %>%
  filter(!is.na(asl_importance),
         !is.na(sign_language_change)) %>%
  mutate(
    spoken_english_importance = factor(
      spoken_english_importance,
      levels = c("highly important NOT",
                 "fairly important NOT",
                 "not important",
                 "fairly important",
                 "highly important")),
    
    spoken_language_change = factor(
      spoken_language_change,
      levels = c("Less important to us",
                 "Stayed the same",
                 "More important to us"))) %>%
  count(spoken_english_importance, spoken_language_change)


ggplot(signlanguage_importance_data,
       aes(axis1 = fct_rev(asl_importance),
           axis2 = fct_rev(sign_language_change),
           y = n)) +
  geom_alluvium(aes(fill = asl_importance),
                width = 0.25,
                alpha = 0.85) +
  geom_stratum(width = 0.25,
               fill = "grey90",
               color = "black") +
  geom_text(stat = "stratum",
            aes(label = after_stat(stratum)),
            size = 3) +
  scale_x_discrete(limits = c("ASL Importance",
                              "Change in Sign Importance"),
                   expand = c(.05, .05)) +
  scale_fill_manual(
    values = importance_colors,
    drop = FALSE
  ) +
  labs(y = "Number of Parents",
       x = NULL,
       fill = "ASL Importance") +
  theme_classic() +
  ggtitle("Sign")

ggplot(spokenlanguage_importance_data,
       aes(axis1 = fct_rev(spoken_english_importance),
           axis2 = fct_rev(spoken_language_change),
           y = n)) +
  geom_alluvium(aes(fill = spoken_english_importance),
                width = 0.25,
                alpha = 0.85) +
  geom_stratum(width = 0.25,
               fill = "grey90",
               color = "black") +
  geom_text(stat = "stratum",
            aes(label = after_stat(stratum)),
            size = 3) +
  scale_x_discrete(limits = c("Spoken English Importance",
                              "Change in Spoken Importance"),
                   expand = c(.05, .05)) +
  scale_fill_manual(
    values = importance_colors,
    drop = FALSE
  ) +
  labs(y = "Number of Parents",
       x = NULL,
       fill = "Speech Importance") +
  theme_classic() +
  ggtitle("Speech")



importance_table <- ASLBloom_parentlevel %>%
  filter(!is.na(asl_importance),
         !is.na(spoken_english_importance)) %>%
  mutate(
    asl_importance = factor(asl_importance,
                            levels = c("highly important NOT",
                                       "fairly important NOT",
                                       "not important",
                                       "fairly important",
                                       "highly important")),
    
    spoken_english_importance = factor(spoken_english_importance,
                                       levels = c("highly important NOT",
                                                  "fairly important NOT",
                                                  "not important",
                                                  "fairly important",
                                                  "highly important"))
  ) %>%
  count(asl_importance, spoken_english_importance) %>%
  pivot_wider(names_from = spoken_english_importance,
              values_from = n,
              values_fill = 0) %>%
  column_to_rownames("asl_importance") %>%
  as.matrix()
chisq.test(importance_table)


importancechange_table <- ASLBloom_parentlevel %>%
  filter(!is.na(sign_language_change),
         !is.na(spoken_language_change)) %>%
  mutate(
    sign_language_change = factor(sign_language_change,
                                  levels = c("Less important to us",
                                             "Stayed the same",
                                             "More important to us")),
    
    spoken_language_change = factor(spoken_language_change,
                                    levels = c("Less important to us",
                                               "Stayed the same",
                                               "More important to us"))
  ) %>%
  count(sign_language_change, spoken_language_change) %>%
  pivot_wider(names_from = spoken_language_change,
              values_from = n,
              values_fill = 0) %>%
  column_to_rownames("sign_language_change") %>%
  as.matrix()
chisq.test(importancechange_table)



importance_numeric <- ASLBloom_parentlevel %>%
  filter(!is.na(asl_importance),
         !is.na(spoken_english_importance)) %>%
  mutate(
    asl_score = recode(asl_importance,
                       "highly important NOT" = -2,
                       "fairly important NOT" = -1,
                       "not important" = 0,
                       "fairly important" = 1,
                       "highly important" = 2
    ) %>% as.numeric(),
    
    spoken_score = recode(spoken_english_importance,
                          "highly important NOT" = -2,
                          "fairly important NOT" = -1,
                          "not important" = 0,
                          "fairly important" = 1,
                          "highly important" = 2
    ) %>% as.numeric()
  )
importance_numeric %>%
  mutate(diff = spoken_score - asl_score) %>%
  summarise(
    mean_spoken = mean(spoken_score),
    mean_sign = mean(asl_score),
    median_difference = median(diff),
    mean_difference = mean(diff)
  )
wilcox.test(importance_numeric$asl_score,
            importance_numeric$spoken_score,
            paired = TRUE)
# parents usually valued speech (slightly) more than ASL


importancechange_numeric <- ASLBloom_parentlevel %>%
  filter(!is.na(sign_language_change),
         !is.na(spoken_language_change)) %>%
  mutate(
    sign_change_score = recode(sign_language_change,
                               "Less important to us" = -1,
                               "Stayed the same" = 0,
                               "More important to us" = 1
    ) %>% as.numeric(),
    
    spoken_change_score = recode(spoken_language_change,
                                 "Less important to us" = -1,
                                 "Stayed the same" = 0,
                                 "More important to us" = 1
    ) %>% as.numeric()
  )
wilcox.test(importancechange_numeric$sign_change_score,
            importancechange_numeric$spoken_change_score,
            paired = TRUE) 
# significant (parents tend to increase *more* in how much they value ASL relative to English)
importancechange_numeric %>%
  summarise(
    mean_spokenchange = mean(spoken_change_score), 
    mean_signchange = mean(sign_change_score)
  )
# spoken tends to stay the same / become a little less important
# sign tends to become more important



