library(tidyverse)
library(maps)
library(ggplot2)
library(rnaturalearth)
library(rnaturalearthdata)
library(broom)

demographic_data <- read_csv("data/raw/responses_1Demographics.csv")  

# Summarize counts per state/province
participant_counts <- demographic_data %>%
  count(state_or_province = tolower(`Which state do you and your family live in?`))  

# Get U.S. state map data
us_map <- map_data("state")
us_map_data <- left_join(us_map, participant_counts, by = c("region" = "state_or_province"))

# Get Canadian province map data
canada_map <- ne_states(country = "Canada", returnclass = "sf") %>%  # Load Canada shapefile
 mutate(region = tolower(name))
canada_map_data <- left_join(canada_map, participant_counts, by = c("region" = "state_or_province"))

shared_fill_limits <- range(participant_counts$n, na.rm = TRUE) # set to the range of participant ns



# now make geographic graphs ----
# Define color scale
color_scale <- scale_fill_gradient(
  low = "lightblue", high = "darkblue", na.value = "gray90",
  limits = shared_fill_limits  # Ensures consistent shading across maps. make sure that us and canada share a scale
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
us_plot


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
canada_plot

# Save the U.S. map as a transparent PNG
ggsave("EHDIposter/us_participants_map.png", us_plot, width = 11, height = 6, dpi = 300, bg = "transparent")

# Save the Canada map as a transparent PNG
ggsave("EHDIposter/canada_participants_map.png", canada_plot, width = 8, height = 6, dpi = 300, bg = "transparent")

