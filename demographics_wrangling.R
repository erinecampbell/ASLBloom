library(tidyverse)
library(maps)
library(ggplot2)
library(rnaturalearth)
library(rnaturalearthdata)
library(broom)

demographic_data <- read_csv("responses (11).csv")  

# Summarize counts per state/province
participant_counts <- demographic_data %>%
  count(state_or_province = tolower(`Which state do you and your family live in?`))  # Convert to lowercase to match map data

# Get U.S. state map data
us_map <- map_data("state")

# Get Canadian province map data
canada_map <- ne_states(country = "Canada", returnclass = "sf")  # Load Canada shapefile

# Convert province names to lowercase for merging
canada_map$region <- tolower(canada_map$name)

# Merge U.S. data
us_map_data <- left_join(us_map, participant_counts, by = c("region" = "state_or_province"))

# Merge Canada data
canada_map_data <- left_join(canada_map, participant_counts, by = c("region" = "state_or_province"))







shared_fill_limits <- range(participant_counts$n, na.rm = TRUE)

# Define color scale
color_scale <- scale_fill_gradient(
  low = "lightblue", high = "darkblue", na.value = "gray90",
  limits = shared_fill_limits  # Ensures consistent shading across maps
)



# Plot the U.S. map
us_plot <- ggplot() +
  geom_polygon(data = us_map_data, aes(x = long, y = lat, group = group, fill = n), color = "white") +
  color_scale +
  theme_void() +
  labs(fill = "Participants") +
  theme(
    panel.background = element_blank(),  # Remove panel background
    plot.background = element_rect(fill = "transparent", color = NA),  # Transparent plot
    legend.background = element_rect(fill = "transparent", color=NA),  # Transparent legend
    panel.grid = element_blank()  # Remove grid lines
  )


# Plot the Canada map
canada_plot <- ggplot() +
  geom_sf(data = canada_map_data, aes(fill = n), color = "white") +
  color_scale +
  theme_void() +
  labs(fill = "Participants")+
  theme(legend.position = "none") +
  theme(
    panel.background = element_blank(),  # Remove panel background
    plot.background = element_rect(fill = "transparent", color = NA),  # Transparent plot
    legend.background = element_rect(fill = "transparent", color=NA),  # Transparent legend
    panel.grid = element_blank()  # Remove grid lines
  )


# Display both maps
us_plot
canada_plot

# Save the U.S. map as a transparent PNG
ggsave("us_participants_map.png", us_plot, width = 11, height = 6, dpi = 300, bg = "transparent")

# Save the Canada map as a transparent PNG
ggsave("canada_participants_map.png", canada_plot, width = 8, height = 6, dpi = 300, bg = "transparent")

