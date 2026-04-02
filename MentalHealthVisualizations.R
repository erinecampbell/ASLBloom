library(tidyverse)
library(patchwork)
library(cowplot)
library(viridis)

# Read only the data you need
attitudes_data <- read_csv("data/wrangled/responses_4AttitudesBeliefsGoals_wrangled.csv")
demographics_data <- read_csv("data/wrangled/demographics_data.csv")

# Deduplicate attitudes to one row per parent (most recent submission)
attitudes_deduped <- attitudes_data %>%
  group_by(network_id) %>%
  arrange(desc(submit_date_utc)) %>%
  slice(1) %>%
  ungroup() %>%
  select(network_id, attitude_to_sign_users, attitude_sign_learn, effort,
         desire_fluent, desire_practical, anxiety_sign_child, anxiety_sign_adults,
         believe_spoken, believe_fallback, believe_regardless_spoken_proficient)

# Join with demographics to get mental health
analysis_clean <- demographics_data %>%
  select(network_id, mental_health) %>%
  distinct() %>%  # One row per parent for mental health
  inner_join(attitudes_deduped, by = "network_id") %>%
  filter(!is.na(mental_health)) %>%
  mutate(
    mental_health = factor(mental_health, 
                           levels = c(0, 1),
                           labels = c("No", "Yes"))
  )

# Create attitude_data for plotting
attitude_data <- analysis_clean %>%
  pivot_longer(
    cols = -c(network_id, mental_health),
    names_to = "question",
    values_to = "score"
  ) %>%
  filter(!is.na(score)) %>%
  mutate(
    question_label = case_when(
      question == "attitude_to_sign_users" ~ "Attitude to Sign Users",
      question == "attitude_sign_learn" ~ "Attitude to Learning Sign",
      question == "effort" ~ "Effort Learning Sign",
      question == "desire_fluent" ~ "Desire to be Fluent",
      question == "desire_practical" ~ "Desire for Practical Sign",
      question == "anxiety_sign_child" ~ "Anxiety Signing with Child",
      question == "anxiety_sign_adults" ~ "Anxiety Signing with Adults",
      question == "believe_spoken" ~ "Believe Should Learn Spoken",
      question == "believe_fallback" ~ "Believe Sign is Fallback",
      question == "believe_regardless_spoken_proficient" ~ "Believe Sign Regardless",
      TRUE ~ question
    ),
    group = case_when(
      question %in% c("attitude_to_sign_users", "attitude_sign_learn", "effort") ~ 
        "Social Connection & Identity",
      question %in% c("desire_fluent", "desire_practical", "anxiety_sign_child", "anxiety_sign_adults") ~ 
        "Confidence & Fluency Goals",
      question %in% c("believe_spoken", "believe_fallback", "believe_regardless_spoken_proficient") ~ 
        "Beliefs About Communication",
      TRUE ~ "Other"
    ),
    group = factor(group, levels = c("Social Connection & Identity", 
                                     "Confidence & Fluency Goals", 
                                     "Beliefs About Communication"))
  )

# Check your counts
print(paste("Unique parents:", n_distinct(attitude_data$network_id)))
print(paste("Total responses:", nrow(attitude_data)))

# Function to create a single box plot
create_single_boxplot <- function(data, question_name) {
  
  # Filter for specific question
  plot_data <- data %>% filter(question_label == question_name)
  
  # Create the plot
  p <- ggplot(plot_data, aes(x = mental_health, y = score, fill = mental_health)) +
    geom_boxplot(alpha = 0.7, outlier.shape = 21, outlier.size = 1.5, width = 0.5) +
    geom_jitter(width = 0.1, alpha = 0.2, size = 0.5, color = "gray30") +
    scale_fill_manual(values = c("No" = "#2E86AB", "Yes" = "#A23B72")) +
    labs(
      title = question_name,
      x = "",
      y = ""
    ) +
    theme_minimal(base_size = 8) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 7),
      axis.text.x = element_text(angle = 0, size = 5),
      axis.text.y = element_text(size = 5),
      legend.position = "none",
      panel.grid.minor = element_blank(),
      plot.margin = margin(2, 2, 2, 2)
    ) +
    scale_y_continuous(limits = c(0, 1.1), breaks = c(0, 0.5, 1.0))
  
  return(p)
}

# Create all 10 individual plots
p1 <- create_single_boxplot(attitude_data, "Attitude to\nSign Users")
p2 <- create_single_boxplot(attitude_data, "Attitude to\nLearning Sign")
p3 <- create_single_boxplot(attitude_data, "Effort\nLearning Sign")
p4 <- create_single_boxplot(attitude_data, "Desire to\nbe Fluent")
p5 <- create_single_boxplot(attitude_data, "Desire for\nPractical Sign")
p6 <- create_single_boxplot(attitude_data, "Anxiety Signing\nwith Child")
p7 <- create_single_boxplot(attitude_data, "Anxiety Signing\nwith Adults")
p8 <- create_single_boxplot(attitude_data, "Believe Should\nLearn Spoken")
p9 <- create_single_boxplot(attitude_data, "Believe Sign\nis Fallback")
p10 <- create_single_boxplot(attitude_data, "Believe Sign\nRegardless")

# Create legend plot
legend_plot <- ggplot(attitude_data, aes(x = mental_health, y = score, fill = mental_health)) +
  geom_boxplot() +
  scale_fill_manual(values = c("No" = "#2E86AB", "Yes" = "#A23B72"),
                    labels = c("No Mental Health Dx", "Yes Mental Health Dx"),
                    name = "Mental Health Diagnosis") +
  theme_minimal() +
  theme(legend.position = "bottom")

legend <- get_legend(legend_plot)

# Create Social Connection group (3 plots)
social_plots <- (p1 | p2 | p3) +
  plot_annotation(
    title = "Social Connection & Identity",
    theme = theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 10, color = "#2E4057")
    )
  )
print(social_plots)
# Create Confidence group (4 plots) - using wrap_plots to handle multiple plots
confidence_plots <- wrap_plots(p4, p5, p6, p7, nrow = 1) +
  plot_annotation(
    title = "Confidence & Fluency Goals",
    theme = theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 10, color = "#2E4057")
    )
  )

# Create Beliefs group (3 plots)
beliefs_plots <- (p8 | p9 | p10) +
  plot_annotation(
    title = "Beliefs About Communication",
    theme = theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 10, color = "#2E4057")
    )
  )

# Combine all groups
final_plot <- social_plots / confidence_plots / beliefs_plots

# Add overall title and legend
final_plot_with_title <- final_plot +
  plot_annotation(
    title = "Parent Attitudes by Mental Health Status",
    subtitle = paste0("All attitude measures (0-1 scale) | n = ", 
                      n_distinct(attitude_data$network_id), " parents"),
    theme = theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      plot.subtitle = element_text(hjust = 0.5, size = 10, color = "gray30"),
      plot.margin = margin(10, 10, 10, 10)
    )
  )

# Add legend at bottom
final_with_legend <- plot_grid(final_plot_with_title, legend, 
                               ncol = 1, rel_heights = c(20, 1))

print(final_with_legend)

# Calculate means and SD for each group
summary_stats <- attitude_data %>%
  group_by(question_label, mental_health) %>%
  summarise(
    mean_score = mean(score, na.rm = TRUE),
    sd_score = sd(score, na.rm = TRUE),
    n = n(),
    .groups = 'drop'
  ) %>%
  mutate(
    mental_health = factor(mental_health, levels = c("No", "Yes")),
    # Order questions by overall mean
    question_label = fct_reorder(question_label, mean_score, .fun = mean)
  )

# Create plot with mean and error bars
ggplot() +
  # Add individual points with jitter
  geom_jitter(data = attitude_data, 
              aes(x = question_label, y = score, color = mental_health),
              width = 0.2, alpha = 0.5, size = 1.5) +
  # Add mean points
  geom_point(data = summary_stats,
             aes(x = question_label, y = mean_score, group = mental_health),
             position = position_dodge(width = 0.3),
             size = 3, shape = 21, fill = "white", stroke = 1.5) +
  # Add error bars (SD)
  geom_errorbar(data = summary_stats,
                aes(x = question_label, 
                    ymin = mean_score - sd_score, 
                    ymax = mean_score + sd_score,
                    group = mental_health),
                position = position_dodge(width = 0.3),
                width = 0.2) +
  scale_color_manual(values = c("No" = "#2E86AB", "Yes" = "#A23B72")) +
  facet_wrap(~ mental_health, ncol = 1) +
  labs(
    title = "Parent Attitudes by Mental Health Status",
    subtitle = paste0("Points = individual responses | Large points = group mean | Bars = ±1 SD | n = ", 
                      n_distinct(attitude_data$network_id), " parents"),
    x = "",
    y = "Score (0-1 scale)",
    color = "Mental Health Diagnosis"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    strip.text = element_text(face = "bold", size = 10),
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 8, color = "gray30"),
    legend.position = "none"
  )
# Violin plots show distribution shape even with small samples
ggplot(attitude_data, aes(x = mental_health, y = score, fill = mental_health)) +
  geom_violin(alpha = 0.4, trim = TRUE, adjust = 1.2) +
  geom_jitter(width = 0.1, alpha = 0.6, size = 1.5, aes(color = mental_health)) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, 
               fill = "white", position = position_dodge(width = 0.9)) +
  facet_wrap(~ question_label, ncol = 2) +
  scale_fill_manual(values = c("No" = "#2E86AB", "Yes" = "#A23B72")) +
  scale_color_manual(values = c("No" = "#2E86AB", "Yes" = "#A23B72"), guide = "none") +
  labs(
    title = "Parent Attitudes by Mental Health Status",
    x = "",
    y = "Score (0-1 scale)",
    fill = "Mental Health Diagnosis"
  ) +
  theme_minimal(base_size = 9) +
  theme(
    axis.text.x = element_text(angle = 0, size = 7),
    strip.text = element_text(face = "bold", size = 8),
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 8, color = "gray30"),
    legend.position = "bottom",
    panel.spacing = unit(0.5, "lines")
  )
# Load required libraries
library(tidyverse)
library(ggplot2)
library(patchwork)

# Read the data
attitudes_data <- read_csv("data/wrangled/responses_4AttitudesBeliefsGoals_wrangled.csv")
barriers_data <- read_csv("data/wrangled/programsservicesbarriers_data.csv")
demographics_data <- read_csv("data/wrangled/demographics_data.csv")

#join
cat("\n", strrep("=", 80), "\n", sep="")
cat("STEP 2: DEDUPLICATING AND JOINING\n")
cat(strrep("=", 80), "\n\n", sep="")

# Deduplicate attitudes_data to one row per parent (keep most recent)
attitudes_deduped <- attitudes_data %>%
  group_by(network_id) %>%
  arrange(desc(submit_date_utc)) %>%
  slice(1) %>%
  ungroup() %>%
  select(-c(child_number, child_name, submit_date_utc, num_children))

cat("Attitudes after deduplication:\n")
cat("  Unique parents:", n_distinct(attitudes_deduped$network_id), "\n")
cat("  Total rows:", nrow(attitudes_deduped), "\n")

# Deduplicate barriers_data to one row per child
barriers_deduped <- barriers_data %>%
  select(network_id, child_number, deaf_mentor) %>%
  distinct()

cat("\nBarriers after deduplication:\n")
cat("  Unique children:", n_distinct(paste(barriers_deduped$network_id, barriers_deduped$child_number)), "\n")
cat("  Total rows:", nrow(barriers_deduped), "\n")

# Join datasets
analysis_data <- demographics_data %>%
  left_join(attitudes_deduped, by = "network_id") %>%
  left_join(barriers_deduped, by = c("network_id", "child_number"))

cat("\nFinal joined data:\n")
cat("  Unique children:", n_distinct(paste(analysis_data$network_id, analysis_data$child_number)), "\n")
cat("  Total rows:", nrow(analysis_data), "\n")
cat("  Rows per child ratio:", round(nrow(analysis_data) / n_distinct(paste(analysis_data$network_id, analysis_data$child_number)), 2), "\n")

# STEP 3: MENTAL HEALTH DIAGNOSIS PREVALENCE

cat("\n", strrep("=", 80), "\n", sep="")
cat("STEP 3: MENTAL HEALTH DIAGNOSIS PREVALENCE\n")
cat(strrep("=", 80), "\n\n", sep="")

# Clean and prepare data
analysis_clean <- analysis_data %>%
  filter(!is.na(mental_health)) %>%
  mutate(
    mental_health = factor(mental_health, 
                           levels = c(0, 1),
                           labels = c("No", "Yes")),
    deaf_mentor = factor(deaf_mentor,
                         levels = c(0, 1),
                         labels = c("No", "Yes")),
    # Convert attitude variables to numeric
    across(c(asl_importance, spoken_english_importance,
             written_english_importance, other_spoken_importance,
             attitude_to_sign_users, attitude_sign_learn,
             desire_fluent, desire_practical,
             anxiety_sign_child, anxiety_sign_adults,
             effort, believe_spoken, believe_fallback,
             believe_regardless_spoken_proficient),
           ~ as.numeric(as.character(.)))
  )

cat("Final analysis sample:\n")
cat("  Total children:", nrow(analysis_clean), "\n")
cat("  Mental Health distribution:\n")
print(table(analysis_clean$mental_health))

# Calculate prevalence
mh_counts <- analysis_clean %>%
  count(mental_health) %>%
  mutate(
    pct = n / sum(n) * 100,
    label = paste0(mental_health, "\n", n, " (", round(pct, 1), "%)")
  )

# VISUALIZATION 1: MENTAL HEALTH PREVALENCE


cat("\n--- DISPLAYING VISUALIZATION 1: Mental Health Prevalence ---\n")

p1 <- ggplot(mh_counts, aes(x = mental_health, y = n, fill = mental_health)) +
  geom_bar(stat = "identity", width = 0.6, alpha = 0.8) +
  geom_text(aes(label = paste0(n, " (", round(pct, 1), "%)")), 
            vjust = -0.5, size = 5, fontface = "bold") +
  scale_fill_manual(values = c("No" = "#3366CC", "Yes" = "#DC143C")) +
  labs(title = "Mental Health Diagnosis Prevalence",
       subtitle = paste("Total children:", sum(mh_counts$n)),
       x = "Mental Health Diagnosis", y = "Number of Children") +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    axis.text = element_text(size = 12)
  ) +
  scale_y_continuous(limits = c(0, max(mh_counts$n) * 1.1))

print(p1)

#===============================================================================
# VISUALIZATION 2: DEAF MENTOR ASSOCIATION
#===============================================================================

cat("\n--- DISPLAYING VISUALIZATION 2: Deaf Mentor Association ---\n")

deaf_mentor_data <- analysis_clean %>%
  filter(!is.na(deaf_mentor)) %>%
  group_by(deaf_mentor, mental_health) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(deaf_mentor) %>%
  mutate(
    total = sum(count),
    pct = count / total * 100,
    label = paste0(count, "\n(", round(pct, 1), "%)")
  )

if(nrow(deaf_mentor_data) > 0) {
  p2 <- ggplot(deaf_mentor_data, aes(x = deaf_mentor, y = count, fill = mental_health)) +
    geom_bar(stat = "identity", position = "fill", width = 0.6, alpha = 0.8) +
    geom_text(aes(label = label, y = count/total/2), 
              position = position_fill(vjust = 0.5), 
              size = 4, color = "white", fontface = "bold") +
    scale_fill_manual(values = c("No" = "#3366CC", "Yes" = "#DC143C")) +
    scale_y_continuous(labels = scales::percent_format()) +
    labs(title = "Mental Health Diagnosis by Deaf Mentor Access",
         subtitle = paste("n =", sum(deaf_mentor_data$count), "children"),
         x = "Had Deaf Mentor", y = "Percentage", fill = "Mental Health") +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      axis.text = element_text(size = 12),
      legend.position = "bottom"
    )
  print(p2)
}

#===============================================================================
# VISUALIZATION 3: AGE AT DIAGNOSIS
#===============================================================================

cat("\n--- DISPLAYING VISUALIZATION 3: Age at Diagnosis ---\n")

age_data <- analysis_clean %>%
  filter(!is.na(diagnosis_years_approx))

if(nrow(age_data) > 0) {
  # Calculate summary stats
  age_stats <- age_data %>%
    group_by(mental_health) %>%
    summarise(
      n = n(),
      mean_age = mean(diagnosis_years_approx, na.rm = TRUE),
      sd_age = sd(diagnosis_years_approx, na.rm = TRUE),
      median_age = median(diagnosis_years_approx, na.rm = TRUE),
      .groups = 'drop'
    )
  
  p3 <- ggplot(age_data, aes(x = mental_health, y = diagnosis_years_approx, fill = mental_health)) +
    geom_violin(alpha = 0.4, trim = FALSE, adjust = 1.5) +
    geom_boxplot(width = 0.2, alpha = 0.7, outlier.shape = NA) +
    geom_jitter(width = 0.1, alpha = 0.5, size = 2, aes(color = mental_health)) +
    stat_summary(fun = mean, geom = "point", shape = 18, size = 5, color = "black") +
    scale_fill_manual(values = c("No" = "#3366CC", "Yes" = "#DC143C")) +
    scale_color_manual(values = c("No" = "#3366CC", "Yes" = "#DC143C")) +
    scale_y_continuous(breaks = seq(0, 20, 2), limits = c(0, 20)) +
    labs(title = "Age at Diagnosis by Mental Health Status",
         subtitle = paste("No: n =", age_stats$n[age_stats$mental_health == "No"], 
                          "| Yes: n =", age_stats$n[age_stats$mental_health == "Yes"]),
         x = "Mental Health Diagnosis", y = "Age at Diagnosis (years)") +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "none",
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      axis.text = element_text(size = 12)
    )
  print(p3)
}

#===============================================================================
# VISUALIZATION 4: AGE DISTRIBUTION (Histogram) - FIXED COUNT ISSUE
#===============================================================================

cat("\n--- DISPLAYING VISUALIZATION 4: Age Distribution ---\n")

if(nrow(age_data) > 0) {
  # This histogram will now show correct counts because we have one row per child
  p4 <- ggplot(age_data, aes(x = diagnosis_years_approx, fill = mental_health)) +
    geom_histogram(alpha = 0.6, position = "identity", bins = 12, color = "white") +
    scale_fill_manual(values = c("No" = "#3366CC", "Yes" = "#DC143C")) +
    scale_x_continuous(breaks = seq(0, 20, 2), limits = c(0, 20)) +
    labs(title = "Distribution of Age at Diagnosis",
         subtitle = paste("Total children:", nrow(age_data)),
         x = "Age at Diagnosis (years)", y = "Count", fill = "Mental Health") +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      axis.text = element_text(size = 12),
      legend.position = "bottom"
    )
  print(p4)
  
  cat("\nAge distribution counts (should sum to", nrow(age_data), "):\n")
  age_counts <- age_data %>%
    mutate(age_bin = cut(diagnosis_years_approx, breaks = seq(0, 20, 2))) %>%
    count(age_bin, mental_health)
  print(age_counts)
}

#===============================================================================
# VISUALIZATION 5: ASL IMPORTANCE
#===============================================================================

cat("\n--- DISPLAYING VISUALIZATION 5: ASL Importance ---\n")

asl_data <- analysis_clean %>%
  filter(!is.na(asl_importance))

if(nrow(asl_data) > 0) {
  asl_stats <- asl_data %>%
    group_by(mental_health) %>%
    summarise(
      n = n(),
      mean_asl = mean(asl_importance, na.rm = TRUE),
      sd_asl = sd(asl_importance, na.rm = TRUE),
      median_asl = median(asl_importance, na.rm = TRUE),
      .groups = 'drop'
    )
  
  p5 <- ggplot(asl_data, aes(x = mental_health, y = asl_importance, fill = mental_health)) +
    geom_violin(alpha = 0.4, trim = FALSE, adjust = 1.5) +
    geom_boxplot(width = 0.2, alpha = 0.7, outlier.shape = NA) +
    geom_jitter(width = 0.1, alpha = 0.4, size = 2, aes(color = mental_health)) +
    stat_summary(fun = mean, geom = "point", shape = 18, size = 5, color = "black") +
    scale_fill_manual(values = c("No" = "#3366CC", "Yes" = "#DC143C")) +
    scale_color_manual(values = c("No" = "#3366CC", "Yes" = "#DC143C")) +
    scale_y_continuous(breaks = 1:10, limits = c(0.5, 10.5)) +
    labs(title = "Parent ASL Importance Ratings by Child's Mental Health Status",
         subtitle = paste("No: n =", asl_stats$n[asl_stats$mental_health == "No"], 
                          "| Yes: n =", asl_stats$n[asl_stats$mental_health == "Yes"]),
         x = "Mental Health Diagnosis", y = "ASL Importance Rating (1-10)") +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "none",
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      axis.text = element_text(size = 12)
    )
  print(p5)
}

#===============================================================================
# VISUALIZATION 6: ASL IMPORTANCE DISTRIBUTION
#===============================================================================

cat("\n--- DISPLAYING VISUALIZATION 6: ASL Importance Distribution ---\n")

if(nrow(asl_data) > 0) {
  p6 <- ggplot(asl_data, aes(x = asl_importance, fill = mental_health)) +
    geom_density(alpha = 0.5, adjust = 1.5) +
    scale_fill_manual(values = c("No" = "#3366CC", "Yes" = "#DC143C")) +
    scale_x_continuous(breaks = 1:10, limits = c(0.5, 10.5)) +
    labs(title = "Distribution of ASL Importance Ratings",
         subtitle = paste("No: n =", asl_stats$n[asl_stats$mental_health == "No"], 
                          "| Yes: n =", asl_stats$n[asl_stats$mental_health == "Yes"]),
         x = "ASL Importance Rating (1-10)", y = "Density", fill = "Mental Health") +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      axis.text = element_text(size = 12),
      legend.position = "bottom"
    )
  print(p6)
}

#===============================================================================
# VISUALIZATION 7: ALL ATTITUDES (Faceted) - ORGANIZED BY GROUPINGS
#===============================================================================

cat("\n--- DISPLAYING VISUALIZATION 7: All Parent Attitudes by Group ---\n")

# Define the three groups
social_vars <- c("attitude_to_sign_users", "attitude_sign_learn", "effort")
confidence_vars <- c("desire_fluent", "desire_practical", "anxiety_sign_child", "anxiety_sign_adults")
beliefs_vars <- c("believe_spoken", "believe_fallback", "believe_regardless_spoken_proficient")

# Labels for all attitude variables
attitude_labels <- c(
  "attitude_to_sign_users" = "Attitude to Sign Users",
  "attitude_sign_learn" = "Attitude to Learning Sign",
  "effort" = "Effort Learning Sign",
  "desire_fluent" = "Desire to be Fluent",
  "desire_practical" = "Desire for Practical Sign",
  "anxiety_sign_child" = "Anxiety Signing with Child",
  "anxiety_sign_adults" = "Anxiety Signing with Adults",
  "believe_spoken" = "Believe Should Learn Spoken",
  "believe_fallback" = "Believe Sign is Fallback",
  "believe_regardless_spoken_proficient" = "Believe Sign Regardless"
)

# Function to create faceted plot for a group
create_group_facet <- function(data, vars, group_title, ncol = 2) {
  # Filter to only valid variables in this group
  valid_group_vars <- vars[vars %in% names(data)]
  
  if(length(valid_group_vars) == 0) {
    return(NULL)
  }
  
  # Prepare data
  plot_data <- data %>%
    select(mental_health, all_of(valid_group_vars)) %>%
    pivot_longer(
      cols = -mental_health,
      names_to = "variable",
      values_to = "rating"
    ) %>%
    filter(!is.na(rating)) %>%
    mutate(
      attitude_label = factor(attitude_labels[variable], 
                              levels = attitude_labels[valid_group_vars])
    )
  
  # Create plot
  p <- ggplot(plot_data, aes(x = mental_health, y = rating, fill = mental_health)) +
    geom_boxplot(alpha = 0.7, outlier.shape = NA) +
    geom_jitter(width = 0.1, alpha = 0.2, size = 1) +
    facet_wrap(~ attitude_label, ncol = ncol) +
    scale_fill_manual(values = c("No" = "#2E86AB", "Yes" = "#A23B72")) +
    labs(
      title = group_title,
      x = "Mental Health Diagnosis", 
      y = "Rating (1-10)",
      fill = "Mental Health Diagnosis"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "bottom",
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14, color = "#2E4057"),
      axis.text.x = element_text(angle = 45, hjust = 1),
      strip.text = element_text(size = 10, face = "bold"),
      plot.margin = margin(10, 10, 10, 10)
    ) +
    scale_y_continuous(limits = c(0, 10), breaks = c(0, 2, 4, 6, 8, 10))
  
  return(p)
}

# Create plots for each group
p_social_facet <- create_group_facet(analysis_clean, social_vars, "Social Connection & Identity", ncol = 2)
p_confidence_facet <- create_group_facet(analysis_clean, confidence_vars, "Confidence & Fluency Goals", ncol = 2)
p_beliefs_facet <- create_group_facet(analysis_clean, beliefs_vars, "Beliefs About Communication", ncol = 2)

# Print each group
if(!is.null(p_social_facet)) print(p_social_facet)
if(!is.null(p_confidence_facet)) print(p_confidence_facet)
if(!is.null(p_beliefs_facet)) print(p_beliefs_facet)

#===============================================================================
# VISUALIZATION 8: LANGUAGE PRIORITIES (Faceted) - KEPT SEPARATE
#===============================================================================

cat("\n--- DISPLAYING VISUALIZATION 8: Language Priorities ---\n")

priority_vars <- c(
  "spoken_english_importance" = "Spoken English",
  "other_spoken_importance" = "Other Spoken Language",
  "written_english_importance" = "Written English",
  "asl_importance" = "ASL"
)

valid_priority_vars <- c()
for(var in names(priority_vars)) {
  if(var %in% names(analysis_clean) && sum(!is.na(analysis_clean[[var]])) > 0) {
    valid_priority_vars <- c(valid_priority_vars, var)
  }
}

cat("Valid priority variables with data:", paste(valid_priority_vars, collapse = ", "), "\n")

if(length(valid_priority_vars) > 0) {
  valid_priority_labels <- priority_vars[names(priority_vars) %in% valid_priority_vars]
  
  priorities_long <- analysis_clean %>%
    select(mental_health, all_of(valid_priority_vars)) %>%
    pivot_longer(
      cols = -mental_health,
      names_to = "variable",
      values_to = "rating"
    ) %>%
    filter(!is.na(rating)) %>%
    mutate(
      priority_label = factor(valid_priority_labels[variable], 
                              levels = valid_priority_labels)
    )
  
  if(nrow(priorities_long) > 0 && length(unique(priorities_long$priority_label)) > 0) {
    p8 <- ggplot(priorities_long, aes(x = mental_health, y = rating, fill = mental_health)) +
      geom_boxplot(alpha = 0.7, outlier.shape = NA) +
      geom_jitter(width = 0.1, alpha = 0.3, size = 2) +
      facet_wrap(~ priority_label, ncol = 2) +
      scale_fill_manual(values = c("No" = "#2E86AB", "Yes" = "#A23B72")) +
      scale_y_continuous(breaks = 1:5, limits = c(0.5, 5.5)) +
      labs(title = "Parent Language Priorities by Mental Health Status",
           subtitle = "Importance ratings (1-5 scale: 1=Not Important, 5=Highly Important)",
           x = "Mental Health Diagnosis", y = "Importance Rating (1-5)",
           fill = "Mental Health Diagnosis") +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "bottom",
        plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
        plot.subtitle = element_text(hjust = 0.5, size = 11),
        axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text = element_text(size = 11, face = "bold")
      )
    print(p8)
  } else {
    cat("No valid priority data to plot\n")
  }
}

#===============================================================================
# SUMMARY STATISTICS
#===============================================================================

cat("\n", strrep("=", 80), "\n", sep="")
cat("FINAL SUMMARY STATISTICS\n")
cat(strrep("=", 80), "\n\n", sep="")

cat("MENTAL HEALTH PREVALENCE:\n")
mh_counts %>%
  mutate(pct = round(pct, 1)) %>%
  print()

cat("\nDEAF MENTOR BY MENTAL HEALTH:\n")
if(exists("deaf_mentor_data") && nrow(deaf_mentor_data) > 0) {
  deaf_table <- xtabs(count ~ deaf_mentor + mental_health, data = deaf_mentor_data)
  print(deaf_table)
}

cat("\nAGE AT DIAGNOSIS:\n")
if(exists("age_stats")) {
  age_stats %>% mutate(across(where(is.numeric), ~round(., 2))) %>% print()
}

cat("\nASL IMPORTANCE:\n")
if(exists("asl_stats")) {
  asl_stats %>% mutate(across(where(is.numeric), ~round(., 2))) %>% print()
}

cat("\n", strrep("=", 80), "\n", sep="")
cat("VISUALIZATION COMPLETE\n")
cat("All plots should now display with correct counts\n")
cat(strrep("=", 80), "\n", sep="")