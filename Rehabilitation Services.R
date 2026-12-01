# Title: Final Project
# Author: Kerri Rose Riley
# Purpose: Geographic and Urban/Rural Distribution of Inpatient and Outpatient Rehabilitation
# Output: Figures and Quarto Document typeset as a .pdf

# Set the working directory
setwd("~/Desktop/Current Classes/R/Final Project")

# Import Packages
library(tidyverse)  # ggplot2, dplyr, readr, stringr
library(socviz)     # states_sf
library(sf)         # geom_sf()
library(statebins)  # geom_statebins()
library(ggrepel)    # geom_label_repel()
library(maps)       # state outlines
library(scales)     # comma formatting

# ==============================================================================
# 1. LOAD DATASETS
# ==============================================================================
inpatient  <- read_csv("~/Desktop/Current Classes/R/Final Project/Data/Inpatient.csv")
outpatient <- read_csv("~/Desktop/Current Classes/R/Final Project/Data/DAC_NationalDownloadableFile.csv")
ruca       <- read_csv("~/Desktop/Current Classes/R/Final Project/Data/RUCA-codes-2020-zipcode.csv") %>%
  mutate(zip5 = str_pad(as.character(ZIPCode), width = 5, side = "left", pad = "0")) %>%
  select(zip5, PrimaryRUCA)

# ==============================================================================
# 2. INPATIENT REHABILITATION FACILITIES (IRFs) MAPS
# ==============================================================================

# Map 10: Inpatient Healthcare Facility Distribution by State
inpatient_summary <- inpatient %>%
  group_by(State) %>%
  summarize(facility_count = n_distinct(`CMS Certification Number (CCN)`), .groups = "drop")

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
  summarize(mean_readm_rate = mean(Score_num, na.rm = TRUE), .groups = "drop")

states_map_readm <- states_sf %>%
  left_join(readmission_summary, by = c("st" = "State"))

map11 <- ggplot(states_map_readm) +
  geom_sf(aes(fill = mean_readm_rate),
          color = "white",
          linewidth = 0.2) +
  scale_fill_viridis_c(
    option = "mako",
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

# ==============================================================================
# 3. OUTPATIENT REHABILITATION CLINICS MAP
# ==============================================================================

# Map 12: Outpatient Rehabilitation Facility Distribution by State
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

states_map_outpatient <- states_sf %>%
  left_join(outpatient_rehab_summary, by = c("st" = "State"))

map12 <- ggplot(states_map_outpatient) +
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

map12

# ==============================================================================
# 4. URBAN VS. RURAL BREAKDOWN (OUTPATIENT & INPATIENT)
# ==============================================================================

# Outpatient Urban vs. Rural Summary
outpatient_ruca <- outpatient %>%
  filter(str_detect(
    pri_spec,
    regex("PHYSICAL THERAPIST|OCCUPATIONAL THERAPIST|SPEECH.?LANGUAGE PATHOLOGIST", ignore_case = TRUE)
  )) %>%
  mutate(zip5 = str_sub(str_pad(as.character(`ZIP Code`), width = 5, side = "left", pad = "0"), 1, 5)) %>%
  left_join(ruca, by = "zip5") %>%
  mutate(
    area_type = case_when(
      PrimaryRUCA %in% c(1, 2, 3) ~ "Urban (Metro)",
      PrimaryRUCA %in% 4:10       ~ "Rural (Non-Metro)",
      TRUE                        ~ NA_character_
    )
  ) %>%
  filter(!is.na(area_type))

state_rural_urban <- outpatient_ruca %>%
  group_by(State, area_type) %>%
  summarize(clinic_locations = n_distinct(adrs_id, na.rm = TRUE), .groups = "drop")

top_states <- state_rural_urban %>%
  group_by(State) %>%
  summarize(total = sum(clinic_locations), .groups = "drop") %>%
  slice_max(total, n = 15) %>%
  pull(State)

bar_ruca <- state_rural_urban %>%
  filter(State %in% top_states) %>%
  ggplot(aes(x = reorder(State, clinic_locations, sum), y = clinic_locations, fill = area_type)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(
    values = c("Urban (Metro)" = "#2b5c8f", "Rural (Non-Metro)" = "#68c3a3"),
    name = "Area Classification"
  ) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Top 15 States by Outpatient Rehabilitation Clinics\n(Urban vs. Rural)",
    subtitle = "Medicare-enrolled PT, OT, and SLP locations classified by USDA RUCA codes",
    x = NULL,
    y = "Unique Clinic Locations",
    caption = "Source: CMS Doctors and Clinicians File & USDA ERS 2020 RUCA Codes"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    legend.position = "bottom"
  )

bar_ruca

# Inpatient (IRF) Urban vs. Rural Summary
inpatient_ruca <- inpatient %>%
  distinct(`CMS Certification Number (CCN)`, State, `ZIP Code`) %>%
  mutate(zip5 = str_sub(str_pad(as.character(`ZIP Code`), width = 5, side = "left", pad = "0"), 1, 5)) %>%
  left_join(ruca, by = "zip5") %>%
  mutate(
    area_type = case_when(
      PrimaryRUCA %in% c(1, 2, 3) ~ "Urban (Metro)",
      PrimaryRUCA %in% 4:10       ~ "Rural (Non-Metro)",
      TRUE                        ~ NA_character_
    )
  ) %>%
  filter(!is.na(area_type))

inpatient_rural_urban <- inpatient_ruca %>%
  group_by(State, area_type) %>%
  summarize(facility_count = n_distinct(`CMS Certification Number (CCN)`), .groups = "drop")

top_irf_states <- inpatient_rural_urban %>%
  group_by(State) %>%
  summarize(total = sum(facility_count), .groups = "drop") %>%
  slice_max(total, n = 15) %>%
  pull(State)

bar_irf_ruca <- inpatient_rural_urban %>%
  filter(State %in% top_irf_states) %>%
  ggplot(aes(x = reorder(State, facility_count, sum), y = facility_count, fill = area_type)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(
    values = c("Urban (Metro)" = "#2b5c8f", "Rural (Non-Metro)" = "#68c3a3"),
    name = "Area Classification"
  ) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Top 15 States by Inpatient Rehabilitation Facilities\n(Urban vs. Rural)",
    subtitle = "Medicare-certified IRFs classified by USDA RUCA codes",
    x = NULL,
    y = "Total Certified IRFs",
    caption = "Source: CMS IRF Provider Data & USDA ERS 2020 RUCA Codes"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    legend.position = "bottom"
  )

bar_irf_ruca



# ==============================================================================
# MAP 1: INPATIENT FACILITIES (Color = per 100k residents | Label = Total Count)
# ==============================================================================

states_map_inpatient_per_cap <- states_sf %>%
  left_join(inpatient_summary, by = c("st" = "State")) %>%
  left_join(pop_2025, by = "st") %>%
  mutate(facilities_per_100k = (facility_count / pop_2025) * 100000)

map_inpatient <- ggplot(states_map_inpatient_per_cap) +
  geom_sf(aes(fill = facilities_per_100k),
          color = "white",
          linewidth = 0.2) +
  geom_sf_text(
    aes(
      label = comma(facility_count),
      color = facilities_per_100k > (max(facilities_per_100k, na.rm = TRUE) / 2)
    ),
    size = 2.4,
    fontface = "bold",
    na.rm = TRUE,
    show.legend = FALSE
  ) +
  scale_color_manual(values = c("FALSE" = "black", "TRUE" = "white")) +
  scale_fill_viridis_c(
    option = "mako",
    direction = -1,
    na.value = "gray90",
    labels = label_number(accuracy = 0.01),
    name = "Facilities per 100k Residents"
  ) +
  labs(
    title = "CMS Inpatient Rehabilitation Facilities per 100,000 Residents",
    subtitle = "Shading shows facilities per 100k residents (2025 Census); state labels show total certified facilities",
    caption = "Sources: CMS Inpatient Rehabilitation Facility (IRF) Provider Data & U.S. Census Bureau (NST-EST2025-POP)"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    plot.caption = element_text(size = 8, color = "gray40"),
    legend.position = "bottom",
    legend.key.width = unit(1.5, "cm")
  )

map_inpatient


# ==============================================================================
# MAP 2: OUTPATIENT CLINICS (Color = per 100k residents | Label = Total Count)
# ==============================================================================

states_map_outpatient_per_cap <- states_sf %>%
  left_join(outpatient_rehab_summary, by = c("st" = "State")) %>%
  left_join(pop_2025, by = "st") %>%
  mutate(clinics_per_100k = (clinic_locations / pop_2025) * 100000)

map_outpatient <- ggplot(states_map_outpatient_per_cap) +
  geom_sf(aes(fill = clinics_per_100k),
          color = "white",
          linewidth = 0.2) +
  geom_sf_text(
    aes(
      label = comma(clinic_locations),
      color = clinics_per_100k > (max(clinics_per_100k, na.rm = TRUE) / 2)
    ),
    size = 2.2,
    fontface = "bold",
    na.rm = TRUE,
    show.legend = FALSE
  ) +
  scale_color_manual(values = c("FALSE" = "black", "TRUE" = "white")) +
  scale_fill_viridis_c(
    option = "mako",
    direction = -1,
    na.value = "gray90",
    labels = comma,
    name = "Clinics per 100k Residents"
  ) +
  labs(
    title = "CMS Outpatient Rehabilitation Clinic Locations per 100,000 Residents",
    subtitle = "Shading shows clinics per 100k residents (2025 Census); state labels show total unique clinic locations",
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

map_outpatient

