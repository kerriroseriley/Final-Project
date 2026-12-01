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

# Read in the Inpatient Data
inpatient <- read_csv("~/Desktop/Current Classes/R/Final Project/Data/Inpatient.csv")

# Map 1: Inpatient Healthcare Facility Distribution by State
inpatient_summary <- inpatient %>%
  group_by(State) %>%
  summarize(facility_count = n_distinct(`CMS Certification Number (CCN)`))

states_map_inpatient <- states_sf %>%
  left_join(inpatient_summary, by = c("st" = "State"))

map1 <- ggplot(states_map_inpatient) +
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
map1

# Map 2: Inpatient Quality Measure (Unadjusted Readmission Rate by State)
readmission_summary <- inpatient %>%
  filter(`Measure Code` == "I_018_01_PPR_WI_OBS_RATE") %>%
  mutate(Score_num = as.numeric(Score)) %>%
  filter(!is.na(Score_num)) %>%
  group_by(State) %>%
  summarize(mean_readm_rate = mean(Score_num, na.rm = TRUE))

states_map_readm <- states_sf %>%
  left_join(readmission_summary, by = c("st" = "State"))

map2 <- ggplot(states_map_readm) +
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
map2

# Load the CMS Doctors and Clinicians National Downloadable File
outpatient <- read_csv("~/Desktop/Current Classes/R/Final Project/Data/DAC_NationalDownloadableFile.csv")

# Filter to Physical, Occupational, and Speech-Language Therapists
outpatient_rehab_summary <- outpatient %>%
  filter(str_detect(
    pri_spec,
    regex("PHYSICAL THERAPIST|OCCUPATIONAL THERAPIST|SPEECH.?LANGUAGE PATHOLOGIST", ignore_case = TRUE)
  )) %>%
  group_by(State) %>%
  summarize(
    clinic_locations = n_distinct(adrs_id, na.rm = TRUE),
    total_clinicians = n_distinct(NPI, na.rm = TRUE),
    .groups = "drop"
  )

# Join with state spatial boundaries
states_map_outpatient <- states_sf %>%
  left_join(outpatient_rehab_summary, by = c("st" = "State"))

# Map 12: Outpatient Rehabilitation Facility Distribution by State
map3 <- ggplot(states_map_outpatient) +
  geom_sf(aes(fill = clinic_locations),
          color = "white",
          linewidth = 0.2) +
  scale_fill_viridis_c(
    option = "mako",
    direction = -1,
    na.value = "gray90",
    labels = comma,
    name = "Unique Clinic Locations"
  ) +
  labs(
    title = "CMS Outpatient Rehabilitation Clinic Locations by State",
    subtitle = "Geographic distribution of unique practice addresses for Medicare-enrolled PTs, OTs, and SLPs",
    caption = "Source: CMS Doctors and Clinicians National Downloadable File"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    plot.caption = element_text(size = 8, color = "gray40"),
    legend.position = "bottom",
    legend.key.width = unit(1.5, "cm")
  )

map3


# Join inpatient counts and 2025 population to states_sf using `st`
states_map_inpatient_per_cap <- states_sf %>%
  left_join(inpatient_summary, by = c("st" = "State")) %>%
  left_join(pop_2025, by = "st") %>%
  mutate(facilities_per_100k = (facility_count / pop_2025) * 100000)

# Map 4: Inpatient Healthcare Facilities per 100,000 Residents
map4 <- ggplot(states_map_inpatient_per_cap) +
  geom_sf(aes(fill = facilities_per_100k),
          color = "white",
          linewidth = 0.2) +
  scale_fill_viridis_c(
    option = "mako",
    direction = -1,
    na.value = "gray90",
    labels = label_number(accuracy = 0.01),
    name = "Facilities per 100k Residents"
  ) +
  labs(
    title = "CMS Inpatient Rehabilitation Facilities per 100,000 Residents",
    subtitle = "State-level facility supply adjusted for 2025 Census resident population"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    legend.position = "bottom"
  )

map4

# Join outpatient clinic counts and 2025 population to states_sf using `st`
states_map_outpatient_per_cap <- states_sf %>%
  left_join(outpatient_rehab_summary, by = c("st" = "State")) %>%
  left_join(pop_2025, by = "st") %>%
  mutate(clinics_per_100k = (clinic_locations / pop_2025) * 100000)

# Map 5: Outpatient Rehabilitation Clinic Locations per 100,000 Residents
map14 <- ggplot(states_map_outpatient_per_cap) +
  geom_sf(aes(fill = clinics_per_100k),
          color = "white",
          linewidth = 0.2) +
  scale_fill_viridis_c(
    option = "mako",
    direction = -1,
    na.value = "gray90",
    labels = comma,
    name = "Clinics per 100k Residents"
  ) +
  labs(
    title = "CMS Outpatient Rehabilitation Clinic Locations per 100,000 Residents",
    subtitle = "Unique PT, OT, and SLP practice locations adjusted for 2025 Census resident population",
    caption = "Sources: CMS Doctors and Clinicians National Downloadable File & U.S. Census Bureau (NST-EST2025-POP)"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    plot.caption = element_text(size = 8, color = "gray40"),
    legend.position = "bottom",
    legend.key.width = unit(1.5, "cm")
  )

map5



