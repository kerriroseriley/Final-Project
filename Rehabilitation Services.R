#Title: Final Project
#Author: Kerri Rose Riley
#Purpose: 
#Output: Figures and Quarto Document typeset as a .pdf

# Set the working directory
setwd("~/Desktop/Current Classes/R/Final Project")

# Install Packages
install.packages(c(
  "tidyverse",
  "socviz",
  "sf",
  "statebins",
  "ggrepel",
  "maps"
))

# Import Packages
library(tidyverse)  # ggplot2, dplyr, etc.
library(socviz)   # election24, states_sf, counties_sf, opiates, %nin%, theme_map()
library(sf)     # needed for geom_sf() and the *_sf objects
library(statebins)  # geom_statebins()
library(ggrepel)   # geom_label_repel() in the opiates time-series plot
library(maps) # state outlines
library(scales) # Needed for squish function if desired





inpatient <- read_csv("~/Desktop/Current Classes/R/Problem Set 10/Data/Inpatient.csv")

# Map 10: Inpatient Healthcare Facility Distribution by State
inpatient_summary <- inpatient %>%
  group_by(State) %>%
  summarize(facility_count = n_distinct(`CMS Certification Number (CCN)`))

states_map_inpatient <- states_sf %>%
  left_join(inpatient_summary, by = c("st" = "State"))

map10 <- ggplot(states_map_inpatient) +
  geom_sf(aes(fill = facility_count),
          color = "white",
          linewidth = 0.2) +
  scale_fill_viridis_c(
    option = "mako",
    direction = -1,
    na.value = "gray90",
    name = "Total Facilities"
  ) +
  labs(
    title = "CMS Inpatient Rehabilitation Facilities by State",
    subtitle = "Geographic distribution of certified inpatient healthcare providers"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    legend.position = "bottom"
  )
map10

# Map 11: Inpatient Quality Measure (Unadjusted Readmission Rate by State)
readmission_summary <- inpatient %>%
  filter(`Measure Code` == "I_018_01_PPR_WI_OBS_RATE") %>%
  mutate(Score_num = as.numeric(Score)) %>%
  filter(!is.na(Score_num)) %>%
  group_by(State) %>%
  summarize(mean_readm_rate = mean(Score_num, na.rm = TRUE))

states_map_readm <- states_sf %>%
  left_join(readmission_summary, by = c("st" = "State"))

map11 <- ggplot(states_map_readm) +
  geom_sf(aes(fill = mean_readm_rate),
          color = "white",
          linewidth = 0.2) +
  scale_fill_viridis_c(
    option = "mako",             # Changed from "magma" to "mako" for consistency
    direction = -1,
    na.value = "gray90",
    name = "Avg Readmission Rate (%)"
  ) +
  labs(
    title = "Average Inpatient Potentially Preventable Readmission Rate by State",
    subtitle = "Lower rates indicate higher quality post-acute care transitions"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    legend.position = "bottom"
  )
map11