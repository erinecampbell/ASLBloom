library(tidyverse)
library(ggplot2)
library(corrplot)
library(viridis)

# Your datasets are already loaded with these names:
programsservicesbarriers_data <- read_csv("data/wrangled/programsservicesbarriers_data.csv")
demographics_data <- read_csv("data/wrangled/demographics_data.csv")
languageaccess_dataset <- read_csv("data/wrangled/language_access_data.csv")

# Select from languageaccess_dataset
language_access_selected <- languageaccess_dataset %>%
  select(
    network_id,
    parent_learning_age_approx,
    child_learning_age_approx,
    hearingaids_yn,
    cochlearimplants_yn,
    hearingdevices_yn,
    first_sign_exposure,
    hearing_in_noisy_environments,
    hearing_in_1on1_conversations
  ) %>%
  group_by(network_id) %>%
  slice(1) %>%
  ungroup()

# Select from demographics_data
demographics_selected <- demographics_data %>%
  select(
    network_id,
    caregiver_education,
    language_disorder,
    intellectual_disability,
    learning_disorder,
    autism,
    blind_low_vision,
    mental_health,
    has_other_diagnosis,
    race,
    ethnicity
  ) %>%
  group_by(network_id) %>%
  slice(1) %>%
  ungroup()

programs_selected <- programsservicesbarriers_data %>%
  select(
    network_id,
    deaf_mentor,
    speech_therapy,
    not_enough_time,
    too_expensive,
    can_t_find_classes_resources,
    Resources_far_away,
    `Resources_don't_fit`,
    resources_unwanted_teaching_content,
    lack_of_childcare,
    learn_relevant_content,
    peers_hearing_status
  ) %>%
  group_by(network_id) %>%
  slice(1) %>%
  ungroup()


# Join attempt
access_combined <- language_access_selected %>%
  inner_join(demographics_selected, by = "network_id") %>%
  inner_join(programs_selected, by = "network_id")

# 4. Clean variables
access_clean <- access_combined %>%
  mutate(
    # Fixing y/n
    hearingaids_yn = case_when(
      hearingaids_yn == "Yes" ~ "Yes",
      hearingaids_yn %in% c("No", "No, never", "No, not anymore") ~ "No",
      TRUE ~ NA_character_
    ),
    
    cochlearimplants_yn = case_when(
      cochlearimplants_yn == "Yes" ~ "Yes",
      cochlearimplants_yn %in% c("No", "No, not anymore", "No, they were not a candidate", 
                                 "No, we decided not to use") ~ "No",
      TRUE ~ NA_character_
    ),
    
    hearingdevices_yn = case_when(
      hearingdevices_yn == "Yes" ~ "Yes",
      hearingdevices_yn == "No" ~ "No",
      TRUE ~ NA_character_
    ),
    
    # Diagnosis variables
    language_disorder = ifelse(language_disorder == 1, "Yes", "No"),
    intellectual_disability = ifelse(intellectual_disability == 1, "Yes", "No"),
    learning_disorder = ifelse(learning_disorder == 1, "Yes", "No"),
    autism = ifelse(autism == 1, "Yes", "No"),
    blind_low_vision = ifelse(blind_low_vision == 1, "Yes", "No"),
    mental_health = ifelse(mental_health == 1, "Yes", "No"),
    has_other_diagnosis = ifelse(has_other_diagnosis == 1, "Yes", "No"),
    
    # Service access variables
    deaf_mentor = ifelse(deaf_mentor == 1, "Yes", "No"),
    speech_therapy = ifelse(speech_therapy == 1, "Yes", "No"),
    
    # Barriers
    not_enough_time = ifelse(not_enough_time == 1, "Yes", "No"),
    too_expensive = ifelse(too_expensive == 1, "Yes", "No"),
    can_t_find_classes_resources = ifelse(can_t_find_classes_resources == 1, "Yes", "No"),
    Resources_far_away = ifelse(Resources_far_away == 1, "Yes", "No"),
    `Resources_don't_fit` = ifelse(`Resources_don't_fit` == 1, "Yes", "No"),
    resources_unwanted_teaching_content = ifelse(resources_unwanted_teaching_content == 1, "Yes", "No"),
    lack_of_childcare = ifelse(lack_of_childcare == 1, "Yes", "No"),
    
    # Numeric variables
    parent_learning_age_approx = as.numeric(parent_learning_age_approx),
    child_learning_age_approx = as.numeric(child_learning_age_approx),
    hearing_in_noisy_environments = as.numeric(hearing_in_noisy_environments),
    hearing_in_1on1_conversations = as.numeric(hearing_in_1on1_conversations)
  )
# 5 Race/Ethnicity by Hearing Status
# Prepare race and peers data
race_peers_data <- access_clean %>%
  select(network_id, race, ethnicity, peers_hearing_status) %>%
  # Clean race categories
  mutate(
    race_clean = case_when(
      race == "White" ~ "White",
      race == "Black or African American" ~ "Black",
      race == "Multiracial" ~ "Multiracial",
      race == "Asian or Pacific Islander" ~ "Asian/Pacific Islander",
      race == "Native American, American Indian, or Alaska Native" ~ "Native American",
      is.na(race) | race == "Unknown" ~ "Not Reported",
      TRUE ~ "Other"
    ),
    ethnicity_clean = case_when(
      ethnicity == "Hispanic or Latino" ~ "Hispanic/Latino",
      ethnicity == "Not Hispanic or Latino" ~ "Not Hispanic/Latino",
      TRUE ~ "Not Reported"
    ),
    peers_hearing_clean = case_when(
      peers_hearing_status %in% c("Majority hearing") ~ "Majority hearing",
      peers_hearing_status %in% c("Majority deaf") ~ "Majority deaf",
      peers_hearing_status %in% c("Evenly mixed deaf / hearing") ~ "Evenly mixed deaf / hearing",
      TRUE ~ "Other"
    )
  ) %>%
  filter(peers_hearing_clean != "Other",
         race_clean != "Not Reported",
         race_clean != "Other",
         ethnicity_clean != "Not Reported")

# Calculate percentages for RACE by peers' hearing status
race_summary <- race_peers_data %>%
  group_by(race_clean, peers_hearing_clean) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(race_clean) %>%
  mutate(
    total = sum(count),
    percentage = count / total * 100,
    label = paste0(count)  # Labels show count only
  ) %>%
  ungroup()

# Order races by total count
race_order <- race_summary %>%
  group_by(race_clean) %>%
  summarise(total = sum(count)) %>%
  arrange(desc(total)) %>%
  pull(race_clean)

race_summary$race_clean <- factor(race_summary$race_clean, levels = race_order)

# Order peers hearing status
peers_order <- c("Majority hearing", "Evenly mixed deaf / hearing", "Majority deaf", "Not Reported")
race_summary$peers_hearing_clean <- factor(race_summary$peers_hearing_clean, levels = peers_order)

# Create RACE stacked bar plot
ggplot(race_summary, aes(x = race_clean, y = percentage, fill = peers_hearing_clean)) +
  geom_col(position = "stack", width = 0.7, color = "white", size = 0.3) +
  geom_text(aes(label = label, group = peers_hearing_clean),
            position = position_stack(vjust = 0.5),
            size = 4,
            color = "black",
            fontface = "bold") +
  scale_fill_manual(values = c(
    "Majority hearing" = "#2c7fb8",
    "Evenly mixed deaf / hearing" = "#7fcdbb",
    "Majority deaf" = "#edf8b1",
    "Not Reported" = "#c7e9c0"
  ), name = "Peers' Hearing Status") +
  labs(
    title = "Race by Peers' Hearing Status",
    x = "Race",
    y = "Percentage (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 11),
    axis.title = element_text(size = 12),
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 10, color = "gray50"),
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  scale_y_continuous(labels = scales::percent_format(scale = 1), 
                     breaks = seq(0, 100, by = 20),
                     expand = expansion(mult = c(0, 0.05)))

# Also create ETHNICITY stacked bar plot
ethnicity_summary <- race_peers_data %>%
  filter(ethnicity_clean != "Not Reported") %>%
  group_by(ethnicity_clean, peers_hearing_clean) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(ethnicity_clean) %>%
  mutate(
    total = sum(count),
    percentage = count / total * 100,
    label = paste0(count)
  ) %>%
  ungroup()

# Order ethnicities
ethnicity_order <- ethnicity_summary %>%
  group_by(ethnicity_clean) %>%
  summarise(total = sum(count)) %>%
  arrange(desc(total)) %>%
  pull(ethnicity_clean)

ethnicity_summary$ethnicity_clean <- factor(ethnicity_summary$ethnicity_clean, levels = ethnicity_order)
ethnicity_summary$peers_hearing_clean <- factor(ethnicity_summary$peers_hearing_clean, levels = peers_order)

# Create ETHNICITY stacked bar plot
ggplot(ethnicity_summary, aes(x = ethnicity_clean, y = percentage, fill = peers_hearing_clean)) +
  geom_col(position = "stack", width = 0.7, color = "white", size = 0.3) +
  geom_text(aes(label = label, group = peers_hearing_clean),
            position = position_stack(vjust = 0.5),
            size = 4,
            color = "black",
            fontface = "bold") +
  scale_fill_manual(values = c(
    "Majority hearing" = "#2c7fb8",
    "Evenly mixed deaf / hearing" = "#7fcdbb",
    "Majority deaf" = "#edf8b1",
    "Not Reported" = "#c7e9c0"
  ), name = "Peers' Hearing Status") +
  labs(
    title = "Ethnicity by Peers' Hearing Status",
    subtitle = "Each bar sums to 100% | Labels show count",
    x = "Ethnicity",
    y = "Percentage (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 11),
    axis.title = element_text(size = 12),
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 10, color = "gray50"),
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  scale_y_continuous(labels = scales::percent_format(scale = 1), 
                     breaks = seq(0, 100, by = 20),
                     expand = expansion(mult = c(0, 0.05)))

# Optional: Pause to view plots before continuing
readline(prompt = "\nPress [Enter] to see next plot...")

# 6. BARRIERS PLOT
# Create barriers dataframe
barrier_names <- c(
  "Not Enough Time",
  "Too Expensive",
  "Can't Find Resources",
  "Resources Far Away",
  "Unwanted Teaching Content",
  "Lack of Childcare"
)
barriers_df <- data.frame(
  barrier = barrier_names,
  percent = c(
    mean(access_clean$not_enough_time == "Yes", na.rm = TRUE) * 100,
    mean(access_clean$too_expensive == "Yes", na.rm = TRUE) * 100,
    mean(access_clean$can_t_find_classes_resources == "Yes", na.rm = TRUE) * 100,
    mean(access_clean$Resources_far_away == "Yes", na.rm = TRUE) * 100,
    mean(access_clean$resources_unwanted_teaching_content == "Yes", na.rm = TRUE) * 100,
    mean(access_clean$lack_of_childcare == "Yes", na.rm = TRUE) * 100
  )
)
barriers_df <- barriers_df[order(barriers_df$percent), ]
# Plot
ggplot(barriers_df, aes(x = reorder(barrier, percent), y = percent)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Prevalence of Reported Barriers",
       x = "Barrier Type",
       y = "Percentage Reporting Barrier") +
  theme_minimal()
# 6. BARRIERS PLOT
# Create barriers dataframe
barrier_names <- c(
  "Not Enough Time",
  "Too Expensive",
  "Can't Find Resources",
  "Resources Far Away",
  "Unwanted Teaching Content",
  "Lack of Childcare"
)
barriers_df <- data.frame(
  barrier = barrier_names,
  percent = c(
    mean(access_clean$not_enough_time == "Yes", na.rm = TRUE) * 100,
    mean(access_clean$too_expensive == "Yes", na.rm = TRUE) * 100,
    mean(access_clean$can_t_find_classes_resources == "Yes", na.rm = TRUE) * 100,
    mean(access_clean$Resources_far_away == "Yes", na.rm = TRUE) * 100,
    mean(access_clean$resources_unwanted_teaching_content == "Yes", na.rm = TRUE) * 100,
    mean(access_clean$lack_of_childcare == "Yes", na.rm = TRUE) * 100
  )
)
barriers_df <- barriers_df[order(barriers_df$percent), ]
# Plot
ggplot(barriers_df, aes(x = reorder(barrier, percent), y = percent)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Prevalence of Reported Barriers",
       x = "Barrier Type",
       y = "Percentage Reporting Barrier") +
  theme_minimal()

readline(prompt = "\nPress [Enter] to see next plot...")

# 7. Does first sign exposure source relate to reporting "can't find resources"?
resources_by_exposure <- access_clean %>%
  filter(!is.na(first_sign_exposure), !is.na(can_t_find_classes_resources)) %>%
  group_by(first_sign_exposure, can_t_find_classes_resources) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(first_sign_exposure) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(can_t_find_classes_resources == "Yes") %>%
  arrange(desc(percent))

if(nrow(resources_by_exposure) > 0) {
  # Add sample sizes to labels
  exposure_counts <- access_clean %>%
    filter(!is.na(first_sign_exposure)) %>%
    group_by(first_sign_exposure) %>%
    summarise(total = n())
  
  resources_by_exposure <- resources_by_exposure %>%
    left_join(exposure_counts, by = "first_sign_exposure") %>%
    mutate(display_label = paste0(first_sign_exposure, "\n(n=", total, ")"))
  
  ggplot(resources_by_exposure, aes(x = reorder(display_label, percent), y = percent, fill = display_label)) +
    geom_col() +
    geom_text(aes(label = paste0(round(percent, 1), "%")), hjust = -0.1) +
    scale_fill_viridis(discrete = TRUE) +
    coord_flip() +
    labs(title = "Can't Find Resources by First Sign Exposure Source",
         subtitle = "Percentage reporting 'can't find classes/resources' by how they first saw sign",
         x = "First Sign Exposure Source",
         y = "Percentage Reporting Barrier") +
    theme_minimal() +
    theme(legend.position = "none")
} else {
  cat("\nNo data for Resources by Exposure plot\n")
}

readline(prompt = "\nPress [Enter] to see next plot...")


# 7.2 Hearing Ability
# Boxplot: Do people who can't find resources have different hearing levels?
resources_hearing <- access_clean %>%
  select(can_t_find_classes_resources, 
         hearing_in_noisy_environments, 
         hearing_in_1on1_conversations,
         parent_learning_age_approx) %>%
  pivot_longer(cols = c(hearing_in_noisy_environments, hearing_in_1on1_conversations, parent_learning_age_approx),
               names_to = "measure",
               values_to = "value") %>%
  mutate(measure = case_when(
    measure == "hearing_in_noisy_environments" ~ "Hearing in Noisy Environments (0-10)",
    measure == "hearing_in_1on1_conversations" ~ "Hearing in 1-on-1 (0-10)",
    measure == "parent_learning_age_approx" ~ "Parent Learning Age (years)"
  )) %>%
  filter(!is.na(can_t_find_classes_resources), !is.na(value))

if(nrow(resources_hearing) > 0) {
  ggplot(resources_hearing, aes(x = can_t_find_classes_resources, y = value, fill = can_t_find_classes_resources)) +
    geom_violin(alpha = 0.5, width = 0.8) +
    geom_boxplot(alpha = 0.7, width = 0.2, color = "black") +
    facet_wrap(~measure, scales = "free_y") +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Distribution of Hearing & Learning Measures by 'Can't Find Resources'",
         subtitle = "Comparing those who report vs don't report this barrier",
         x = "Reports 'Can't Find Resources'",
         y = "Value") +
    theme_minimal() +
    theme(legend.position = "none")
} else {
  cat("\nNo data for Resources by Hearing plot\n")
}
# 7.2.5 Hearing Ability - Comparing Hearing Aids vs Cochlear Implants
# Boxplot: Do hearing aid users and CI users have different hearing levels?
device_hearing <- access_clean %>%
  filter(!is.na(hearingaids_yn) | !is.na(cochlearimplants_yn)) %>%
  mutate(
    device_type = case_when(
      hearingaids_yn == "Yes" & cochlearimplants_yn == "Yes" ~ "Both HA and CI",
      hearingaids_yn == "Yes" & cochlearimplants_yn != "Yes" ~ "Hearing Aids Only",
      hearingaids_yn != "Yes" & cochlearimplants_yn == "Yes" ~ "Cochlear Implants Only",
      hearingaids_yn == "No" & cochlearimplants_yn == "No" ~ "No Devices",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(device_type)) %>%
  select(device_type,
         hearing_in_noisy_environments,
         hearing_in_1on1_conversations,
         parent_learning_age_approx) %>%
  pivot_longer(cols = c(hearing_in_noisy_environments, hearing_in_1on1_conversations, parent_learning_age_approx),
               names_to = "measure",
               values_to = "value") %>%
  mutate(measure = case_when(
    measure == "hearing_in_noisy_environments" ~ "Hearing in Noisy Environments (0-10)",
    measure == "hearing_in_1on1_conversations" ~ "Hearing in 1-on-1 (0-10)",
    measure == "parent_learning_age_approx" ~ "Parent Learning Age (years)"
  )) %>%
  filter(!is.na(device_type), !is.na(value))
device_hearing$device_type <- factor(device_hearing$device_type,
                                     levels = c("No Devices", "Hearing Aids Only", 
                                                "Cochlear Implants Only", "Both HA and CI"))

if(nrow(device_hearing) > 0) {
  ggplot(device_hearing, aes(x = device_type, y = value, fill = device_type)) +
    geom_violin(alpha = 0.5, width = 0.8) +
    geom_boxplot(alpha = 0.7, width = 0.2, color = "black") +
    facet_wrap(~measure, scales = "free_y") +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Distribution of Hearing & Learning Measures by Device Type",
         subtitle = "Comparing hearing abilities and learning age across device users",
         x = "Device Type",
         y = "Value") +
    theme_minimal() +
    theme(legend.position = "none",
          axis.text.x = element_text(angle = 45, hjust = 1))
} else {
  cat("\nNo data for Device by Hearing plot\n")
}
# 7.3 Diagnosis effects
# Do families with more diagnoses report more resource-finding difficulties?
resources_diagnosis <- access_clean %>%
  filter(!is.na(can_t_find_classes_resources)) %>%
  mutate(
    diagnosis_count = as.numeric(autism == "Yes") + 
      as.numeric(language_disorder == "Yes") +
      as.numeric(intellectual_disability == "Yes") +
      as.numeric(blind_low_vision == "Yes") +
      as.numeric(learning_disorder == "Yes") +
      as.numeric(mental_health == "Yes")
  ) %>%
  group_by(diagnosis_count, can_t_find_classes_resources) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(diagnosis_count) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(can_t_find_classes_resources == "Yes", diagnosis_count <= 5)  # Limit to reasonable range

if(nrow(resources_diagnosis) > 0) {
  ggplot(resources_diagnosis, aes(x = as.factor(diagnosis_count), y = percent, fill = as.factor(diagnosis_count))) +
    geom_col() +
    geom_text(aes(label = paste0(round(percent, 1), "%")), vjust = -0.5) +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Can't Find Resources by Number of Diagnoses",
         subtitle = "Does having more diagnoses make it harder to find resources?",
         x = "Number of Diagnoses",
         y = "Percentage Reporting Barrier") +
    theme_minimal() +
    theme(legend.position = "none")
} else {
  cat("\nNo data for Resources by Diagnosis Count plot\n")
}

readline(prompt = "\nPress [Enter] to see next plot...")

# 7.4 Caregiver Education 
# Does education level relate to reporting resource-finding difficulties?
resources_education <- access_clean %>%
  filter(!is.na(caregiver_education), !is.na(can_t_find_classes_resources)) %>%
  group_by(caregiver_education, can_t_find_classes_resources) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(caregiver_education) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(can_t_find_classes_resources == "Yes")

if(nrow(resources_education) > 0) {
  ggplot(resources_education, aes(x = reorder(caregiver_education, percent), y = percent, fill = caregiver_education)) +
    geom_col() +
    geom_text(aes(label = paste0(round(percent, 1), "%")), hjust = -0.1) +
    scale_fill_viridis(discrete = TRUE) +
    coord_flip() +
    labs(title = "Can't Find Resources by Caregiver Education Level",
         subtitle = "Do parents with different education levels report different barriers?",
         x = "Caregiver Education",
         y = "Percentage Reporting Barrier") +
    theme_minimal() +
    theme(legend.position = "none")
} else {
  cat("\nNo data for Resources by Education plot\n")
}

readline(prompt = "\nPress [Enter] to see next plot...")


# 7.5 Hearing aids/CI
# Do device users report different levels of resource-finding difficulties?
resources_device <- access_clean %>%
  select(can_t_find_classes_resources, hearingaids_yn, cochlearimplants_yn, hearingdevices_yn) %>%
  pivot_longer(cols = c(hearingaids_yn, cochlearimplants_yn, hearingdevices_yn),
               names_to = "device_type",
               values_to = "uses_device") %>%
  filter(!is.na(can_t_find_classes_resources), !is.na(uses_device)) %>%
  group_by(device_type, uses_device, can_t_find_classes_resources) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(device_type, uses_device) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(can_t_find_classes_resources == "Yes")

device_labels <- c(
  "hearingaids_yn" = "Hearing Aids",
  "cochlearimplants_yn" = "Cochlear Implants",
  "hearingdevices_yn" = "Any Device"
)
resources_device$device_clean <- device_labels[resources_device$device_type]

if(nrow(resources_device) > 0) {
  ggplot(resources_device, aes(x = device_clean, y = percent, fill = uses_device)) +
    geom_col(position = "dodge", width = 0.7) +
    geom_text(aes(label = paste0(round(percent, 1), "%")), 
              position = position_dodge(width = 0.7), vjust = -0.5, size = 3) +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Can't Find Resources by Device Use",
         subtitle = "Do device users report different rates of resource-finding difficulties?",
         x = "Device Type",
         y = "Percentage Reporting Barrier",
         fill = "Uses Device") +
    theme_minimal()
} else {
  cat("\nNo data for Resources by Device plot\n")
}

readline(prompt = "\nPress [Enter] to see next plot...")


# 7.6 learning age
# Is there a relationship between when parents started learning and resource difficulties?
resources_age <- access_clean %>%
  filter(!is.na(can_t_find_classes_resources), !is.na(parent_learning_age_approx)) %>%
  mutate(resources_numeric = ifelse(can_t_find_classes_resources == "Yes", 1, 0))

if(nrow(resources_age) > 10) {
  resources_age <- resources_age %>%
    mutate(age_group = case_when(
      parent_learning_age_approx < 1 ~ "< 1 year",
      parent_learning_age_approx < 3 ~ "1-3 years",
      parent_learning_age_approx < 6 ~ "3-6 years",
      parent_learning_age_approx < 12 ~ "6-12 years",
      TRUE ~ "12+ years"
    ))
  
  age_group_order <- c("< 1 year", "1-3 years", "3-6 years", "6-12 years", "12+ years")
  
  resources_by_age <- resources_age %>%
    group_by(age_group, can_t_find_classes_resources) %>%
    summarise(count = n(), .groups = 'drop') %>%
    group_by(age_group) %>%
    mutate(percent = count / sum(count) * 100) %>%
    filter(can_t_find_classes_resources == "Yes") %>%
    mutate(age_group = factor(age_group, levels = age_group_order))
  
  ggplot(resources_by_age, aes(x = age_group, y = percent, fill = age_group)) +
    geom_col() +
    geom_text(aes(label = paste0(round(percent, 1), "%")), vjust = -0.5) +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Can't Find Resources by Parent Learning Age",
         subtitle = "When parents started learning vs. resource-finding difficulties",
         x = "Parent Age When Started Learning",
         y = "Percentage Reporting Barrier") +
    theme_minimal() +
    theme(legend.position = "none")
} else {
  cat("\nNot enough data for Resources by Age plot\n")
}
#8 Diagnosis Comparisons
# 8.1 Multiple Diagnoses - Service Access Rates
diagnosis_service_data <- access_clean %>%
  select(deaf_mentor, speech_therapy, autism, language_disorder, 
         intellectual_disability, blind_low_vision) %>%
  pivot_longer(cols = c(autism, language_disorder, intellectual_disability, blind_low_vision),
               names_to = "diagnosis",
               values_to = "has_diagnosis") %>%
  filter(has_diagnosis == "Yes") %>%
  pivot_longer(cols = c(deaf_mentor, speech_therapy),
               names_to = "service",
               values_to = "service_access") %>%
  filter(!is.na(service_access)) %>%
  group_by(diagnosis, service, service_access) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(diagnosis, service) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(service_access == "Yes")
diagnosis_labels <- c(
  "autism" = "Autism",
  "language_disorder" = "Language Disorder",
  "intellectual_disability" = "Intellectual Disability",
  "blind_low_vision" = "Blind/Low Vision"
)
diagnosis_service_data$diagnosis_clean <- diagnosis_labels[diagnosis_service_data$diagnosis]
diagnosis_service_data$service_clean <- ifelse(diagnosis_service_data$service == "deaf_mentor", 
                                               "Deaf Mentor", "Speech Therapy")

if(nrow(diagnosis_service_data) > 0) {
  ggplot(diagnosis_service_data, aes(x = diagnosis_clean, y = percent, fill = service_clean)) +
    geom_col(position = "dodge", width = 0.7) +
    geom_text(aes(label = paste0(round(percent, 1), "%")), 
              position = position_dodge(width = 0.7), vjust = -0.5, size = 3) +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Service Access Rates by Diagnosis",
         subtitle = "Percentage of children with each diagnosis who have access to services",
         x = "Diagnosis",
         y = "Percentage with Service Access",
         fill = "Service Type") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
} else {
  cat("\nNo data for Diagnosis comparison plot\n")
}

# 8.2 Service access 
access_clean <- access_clean %>%
  mutate(
    diagnosis_count = as.numeric(autism == "Yes") + 
      as.numeric(language_disorder == "Yes") +
      as.numeric(intellectual_disability == "Yes") +
      as.numeric(blind_low_vision == "Yes") +
      as.numeric(learning_disorder == "Yes") +
      as.numeric(mental_health == "Yes"),
    diagnosis_count_group = case_when(
      diagnosis_count == 0 ~ "No Diagnoses",
      diagnosis_count == 1 ~ "1 Diagnosis",
      diagnosis_count == 2 ~ "2 Diagnoses",
      diagnosis_count >= 3 ~ "3+ Diagnoses"
    )
  )

count_data <- access_clean %>%
  filter(!is.na(diagnosis_count_group), !is.na(deaf_mentor)) %>%
  group_by(diagnosis_count_group, deaf_mentor) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(diagnosis_count_group) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(deaf_mentor == "Yes")

if(nrow(count_data) > 0) {
  ggplot(count_data, aes(x = diagnosis_count_group, y = percent, fill = diagnosis_count_group)) +
    geom_col() +
    geom_text(aes(label = paste0(round(percent, 1), "%")), vjust = -0.5) +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Deaf Mentor Access by Number of Diagnoses",
         subtitle = "Do children with multiple diagnoses have different access rates?",
         x = "Number of Diagnoses",
         y = "Percentage with Deaf Mentor Access") +
    theme_minimal() +
    theme(legend.position = "none")
}


# 9. Use of devices
# 9.1 Service Access by Device Type 
device_service_data <- access_clean %>%
  select(deaf_mentor, speech_therapy, hearingaids_yn, cochlearimplants_yn, hearingdevices_yn) %>%
  pivot_longer(cols = c(hearingaids_yn, cochlearimplants_yn, hearingdevices_yn),
               names_to = "device_type",
               values_to = "uses_device") %>%
  filter(uses_device == "Yes") %>%
  pivot_longer(cols = c(deaf_mentor, speech_therapy),
               names_to = "service",
               values_to = "service_access") %>%
  filter(!is.na(service_access)) %>%
  group_by(device_type, service, service_access) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(device_type, service) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(service_access == "Yes")

device_labels <- c(
  "hearingaids_yn" = "Hearing Aids",
  "cochlearimplants_yn" = "Cochlear Implants",
  "hearingdevices_yn" = "Any Device"
)
device_service_data$device_clean <- device_labels[device_service_data$device_type]
device_service_data$service_clean <- ifelse(device_service_data$service == "deaf_mentor", 
                                            "Deaf Mentor", "Speech Therapy")

if(nrow(device_service_data) > 0) {
  ggplot(device_service_data, aes(x = device_clean, y = percent, fill = service_clean)) +
    geom_col(position = "dodge", width = 0.7) +
    geom_text(aes(label = paste0(round(percent, 1), "%")), 
              position = position_dodge(width = 0.7), vjust = -0.5, size = 3) +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Service Access by Device Type",
         subtitle = "Among children who use each device type, what percentage have service access?",
         x = "Device Type",
         y = "Percentage with Service Access",
         fill = "Service Type") +
    theme_minimal()
} else {
  cat("\nNo data for Device comparison plot\n")
}

# 9.2 Device Combinations
device_combos <- access_clean %>%
  mutate(
    device_combo = case_when(
      hearingaids_yn == "Yes" & cochlearimplants_yn == "Yes" ~ "Both HA and CI",
      hearingaids_yn == "Yes" & cochlearimplants_yn != "Yes" ~ "Hearing Aids Only",
      hearingaids_yn != "Yes" & cochlearimplants_yn == "Yes" ~ "Cochlear Implants Only",
      hearingdevices_yn == "No" ~ "No Devices",
      TRUE ~ "Unknown"
    )
  ) %>%
  filter(device_combo != "Unknown") %>%
  group_by(device_combo, deaf_mentor) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(device_combo) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(deaf_mentor == "Yes")

if(nrow(device_combos) > 0) {
  ggplot(device_combos, aes(x = reorder(device_combo, percent), y = percent, fill = device_combo)) +
    geom_col() +
    geom_text(aes(label = paste0(round(percent, 1), "%")), hjust = -0.1) +
    scale_fill_viridis(discrete = TRUE) +
    coord_flip() +
    labs(title = "Deaf Mentor Access by Device Combination",
         subtitle = "How does device use pattern relate to deaf mentor access?",
         x = "",
         y = "Percentage with Deaf Mentor Access") +
    theme_minimal() +
    theme(legend.position = "none")
}

#10 Sign Exposure
# 10.1 First Sign Exposure vs Learning Ages (Boxplot)
exposure_age_data <- access_clean %>%
  filter(!is.na(first_sign_exposure), !is.na(parent_learning_age_approx)) %>%
  group_by(first_sign_exposure) %>%
  mutate(group_count = n()) %>%
  filter(group_count >= 3)  

if(nrow(exposure_age_data) > 0) {
  medians <- exposure_age_data %>%
    group_by(first_sign_exposure) %>%
    summarise(median_age = median(parent_learning_age_approx, na.rm = TRUE))
  
  exposure_age_data$first_sign_exposure <- factor(exposure_age_data$first_sign_exposure,
                                                  levels = medians$first_sign_exposure[order(medians$median_age)])
  
  ggplot(exposure_age_data, aes(x = first_sign_exposure, y = parent_learning_age_approx, fill = first_sign_exposure)) +
    geom_boxplot(alpha = 0.7) +
    geom_jitter(width = 0.2, alpha = 0.3, color = "gray30") +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Parent Learning Age by First Sign Exposure Source",
         subtitle = "How does first exposure source relate to when parents started learning?",
         x = "First Sign Exposure Source",
         y = "Parent Age When Starting to Learn (years)") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "none")
} else {
  cat("\nNot enough data for First Sign Exposure age plot\n")
}

# 10.2 First Sign Exposure - Service Access Matrix (Heatmap style)
exposure_matrix <- access_clean %>%
  filter(!is.na(first_sign_exposure)) %>%
  group_by(first_sign_exposure) %>%
  summarise(
    deaf_mentor_rate = mean(deaf_mentor == "Yes", na.rm = TRUE) * 100,
    speech_rate = mean(speech_therapy == "Yes", na.rm = TRUE) * 100,
    both_rate = mean(deaf_mentor == "Yes" & speech_therapy == "Yes", na.rm = TRUE) * 100,
    none_rate = mean(deaf_mentor == "No" & speech_therapy == "No", na.rm = TRUE) * 100,
    count = n()
  ) %>%
  filter(count >= 2) %>%
  select(first_sign_exposure, deaf_mentor_rate, speech_rate, both_rate, none_rate) %>%
  pivot_longer(cols = c(deaf_mentor_rate, speech_rate, both_rate, none_rate),
               names_to = "service_outcome",
               values_to = "percentage") %>%
  mutate(service_outcome = case_when(
    service_outcome == "deaf_mentor_rate" ~ "Deaf Mentor",
    service_outcome == "speech_rate" ~ "Speech Therapy",
    service_outcome == "both_rate" ~ "Both Services",
    service_outcome == "none_rate" ~ "No Services"
  ))

if(nrow(exposure_matrix) > 0) {
  ggplot(exposure_matrix, aes(x = first_sign_exposure, y = service_outcome, fill = percentage)) +
    geom_tile() +
    geom_text(aes(label = paste0(round(percentage, 1), "%")), color = "white", size = 3) +
    scale_fill_viridis(option = "magma") +
    labs(title = "Service Access Patterns by First Sign Exposure Source",
         subtitle = "Heatmap showing percentage of each outcome",
         x = "First Sign Exposure Source",
         y = "Service Outcome",
         fill = "Percentage") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}
# 11 Caregiver Education
# 11.1 Education Level vs Service Access (Grouped Bar)
edu_service <- access_clean %>%
  filter(!is.na(caregiver_education)) %>%
  group_by(caregiver_education) %>%
  summarise(
    deaf_mentor_pct = mean(deaf_mentor == "Yes", na.rm = TRUE) * 100,
    speech_pct = mean(speech_therapy == "Yes", na.rm = TRUE) * 100,
    count = n()
  ) %>%
  filter(count >= 2) %>%
  pivot_longer(cols = c(deaf_mentor_pct, speech_pct),
               names_to = "service",
               values_to = "percent") %>%
  mutate(service = ifelse(service == "deaf_mentor_pct", "Deaf Mentor", "Speech Therapy"))

if(nrow(edu_service) > 0) {
  ggplot(edu_service, aes(x = caregiver_education, y = percent, fill = service)) +
    geom_col(position = "dodge", width = 0.7) +
    geom_text(aes(label = paste0(round(percent, 1), "%")), 
              position = position_dodge(width = 0.7), vjust = -0.5, size = 3) +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Service Access by Caregiver Education Level",
         subtitle = "How does education level relate to service access?",
         x = "Caregiver Education",
         y = "Percentage with Access",
         fill = "Service Type") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
} else {
  cat("\nNo data for Education comparison plot\n")
}

# 11.2 Education Level vs Learning Age (Violin Plot)
edu_age <- access_clean %>%
  filter(!is.na(caregiver_education), !is.na(parent_learning_age_approx)) %>%
  group_by(caregiver_education) %>%
  mutate(group_count = n()) %>%
  filter(group_count >= 3)

if(nrow(edu_age) > 0) {
  ggplot(edu_age, aes(x = caregiver_education, y = parent_learning_age_approx, fill = caregiver_education)) +
    geom_violin(alpha = 0.5, width = 0.9) +
    geom_boxplot(alpha = 0.7, width = 0.2, color = "black") +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Parent Learning Age Distribution by Education Level",
         subtitle = "Violin plots show the full distribution of when parents started learning",
         x = "Caregiver Education",
         y = "Parent Age When Starting to Learn (years)") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "none")
}

# 12 Barriers
# 12.1 Barriers by Diagnosis 
diagnosis_barriers <- access_clean %>%
  select(autism, language_disorder, intellectual_disability, blind_low_vision,
         not_enough_time, too_expensive, can_t_find_classes_resources,
         Resources_far_away, resources_unwanted_teaching_content, lack_of_childcare) %>%
  pivot_longer(cols = c(autism, language_disorder, intellectual_disability, blind_low_vision),
               names_to = "diagnosis",
               values_to = "has_diagnosis") %>%
  filter(has_diagnosis == "Yes") %>%
  pivot_longer(cols = c(not_enough_time, too_expensive, can_t_find_classes_resources,
                        Resources_far_away, resources_unwanted_teaching_content, lack_of_childcare),
               names_to = "barrier",
               values_to = "reported") %>%
  filter(!is.na(reported)) %>%
  group_by(diagnosis, barrier, reported) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(diagnosis, barrier) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(reported == "Yes")
all_barriers <- access_clean %>%
  pivot_longer(cols = c(not_enough_time, too_expensive, can_t_find_classes_resources,
                        Resources_far_away, resources_unwanted_teaching_content, lack_of_childcare),
               names_to = "barrier",
               values_to = "reported") %>%
  filter(!is.na(reported)) %>%
  group_by(barrier, reported) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(barrier) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(reported == "Yes") %>%
  mutate(diagnosis = "all_participants")

# Combine
all_barriers_combined <- bind_rows(
  diagnosis_barriers %>% select(diagnosis, barrier, percent),
  all_barriers %>% select(diagnosis, barrier, percent)
)

# Clean labels
barrier_labels_short <- c(
  "not_enough_time" = "Not Enough Time",
  "too_expensive" = "Too Expensive",
  "can_t_find_classes_resources" = "Can't Find Resources",
  "Resources_far_away" = "Resources Far Away",
  "resources_unwanted_teaching_content" = "Unwanted Content",
  "lack_of_childcare" = "Lack of Childcare"
)
all_barriers_combined$barrier_clean <- barrier_labels_short[all_barriers_combined$barrier]

diagnosis_labels_short <- c(
  "autism" = "Autism",
  "language_disorder" = "Language Disorder",
  "intellectual_disability" = "Intellectual Disability",
  "blind_low_vision" = "Blind/Low Vision",
  "all_participants" = "All Participants"
)
all_barriers_combined$diagnosis_clean <- diagnosis_labels_short[all_barriers_combined$diagnosis]

if(nrow(all_barriers_combined) > 0) {
  ggplot(all_barriers_combined, aes(x = barrier_clean, y = percent, fill = diagnosis_clean)) +
    geom_col(position = "dodge", width = 0.7) +
    coord_flip() +
    scale_fill_viridis(discrete = TRUE) +
    labs(title = "Barrier Prevalence by Diagnosis",
         subtitle = "Comparing barrier rates across diagnostic groups",
         x = "Barrier Type",
         y = "Percentage Reporting Barrier",
         fill = "Group") +
    theme_minimal()
} else {
  cat("\nNo data for Barriers by Diagnosis plot\n")
}


# 12.2 Barriers Heatmap
barrier_heatmap <- access_clean %>%
  select(deaf_mentor, speech_therapy,
         not_enough_time, too_expensive, can_t_find_classes_resources,
         Resources_far_away, resources_unwanted_teaching_content, lack_of_childcare) %>%
  mutate(
    service_group = case_when(
      deaf_mentor == "Yes" & speech_therapy == "Yes" ~ "Both Services",
      deaf_mentor == "Yes" & speech_therapy == "No" ~ "Deaf Mentor Only",
      deaf_mentor == "No" & speech_therapy == "Yes" ~ "Speech Only",
      deaf_mentor == "No" & speech_therapy == "No" ~ "No Services"
    )
  ) %>%
  filter(!is.na(service_group)) %>%
  pivot_longer(cols = c(not_enough_time, too_expensive, can_t_find_classes_resources,
                        Resources_far_away, resources_unwanted_teaching_content, lack_of_childcare),
               names_to = "barrier",
               values_to = "reported") %>%
  filter(!is.na(reported)) %>%
  group_by(service_group, barrier, reported) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(service_group, barrier) %>%
  mutate(percent = count / sum(count) * 100) %>%
  filter(reported == "Yes")

barrier_heatmap$barrier_clean <- barrier_labels_short[barrier_heatmap$barrier]

if(nrow(barrier_heatmap) > 0) {
  ggplot(barrier_heatmap, aes(x = service_group, y = barrier_clean, fill = percent)) +
    geom_tile() +
    geom_text(aes(label = paste0(round(percent, 1), "%")), color = "white", size = 3) +
    scale_fill_viridis(option = "plasma") +
    labs(title = "Barrier Heatmap by Service Access Group",
         subtitle = "What barriers do different service groups face?",
         x = "Service Access Group",
         y = "Barrier Type",
         fill = "Percentage") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

# 13. Access to services
service_combinations <- access_clean %>%
  filter(!is.na(deaf_mentor), !is.na(speech_therapy)) %>%
  mutate(
    service_combo = case_when(
      deaf_mentor == "Yes" & speech_therapy == "Yes" ~ "Both Services",
      deaf_mentor == "Yes" & speech_therapy == "No" ~ "Deaf Mentor Only",
      deaf_mentor == "No" & speech_therapy == "Yes" ~ "Speech Therapy Only",
      deaf_mentor == "No" & speech_therapy == "No" ~ "No Services"
    )
  )

# Count combinations
combo_counts <- service_combinations %>%
  group_by(service_combo) %>%
  summarise(count = n(), .groups = 'drop') %>%
  mutate(percent = count / sum(count) * 100,
         label = paste0(service_combo, "\n", count, " (", round(percent, 1), "%)"))

# Order by count
combo_counts$service_combo <- factor(combo_counts$service_combo, 
                                     levels = combo_counts$service_combo[order(combo_counts$count)])

if(nrow(combo_counts) > 0) {
  # Bar chart of service combinations
  ggplot(combo_counts, aes(x = reorder(service_combo, count), y = count, fill = service_combo)) +
    geom_col() +
    geom_text(aes(label = paste0(round(percent, 1), "%")), hjust = -0.1) +
    scale_fill_viridis(discrete = TRUE) +
    coord_flip() +
    labs(title = "Service Access Combinations",
         subtitle = "What services do families have access to?",
         x = "",
         y = "Number of Families") +
    theme_minimal() +
    theme(legend.position = "none")
} else {
  cat("\nNo data for service combinations\n")
}

# Service combinations by diagnosis (focus on autism as example)
if(sum(!is.na(access_clean$autism)) > 0) {
  combo_by_autism <- access_clean %>%
    filter(!is.na(deaf_mentor), !is.na(speech_therapy), !is.na(autism)) %>%
    mutate(
      service_combo = case_when(
        deaf_mentor == "Yes" & speech_therapy == "Yes" ~ "Both",
        deaf_mentor == "Yes" & speech_therapy == "No" ~ "Deaf Mentor Only",
        deaf_mentor == "No" & speech_therapy == "Yes" ~ "Speech Only",
        TRUE ~ "None"
      )
    ) %>%
    group_by(autism, service_combo) %>%
    summarise(count = n(), .groups = 'drop') %>%
    group_by(autism) %>%
    mutate(percent = count / sum(count) * 100)
  
  if(nrow(combo_by_autism) > 0) {
    ggplot(combo_by_autism, aes(x = autism, y = percent, fill = service_combo)) +
      geom_col(position = "dodge") +
      scale_fill_viridis(discrete = TRUE) +
      labs(title = "Service Access Combinations by Autism Diagnosis",
           x = "Has Autism Diagnosis",
           y = "Percentage",
           fill = "Service Access") +
      theme_minimal()
  }
}


