# Title: Final Project
# Author: Kerri Rose Riley
# Purpose: Urban and Rural Distribution of Inpatient and Outpatient Rehabilitation
# Output: Figures and Quarto Document typeset as a .pdf

# Set the working directory
setwd("~/Desktop/Current Classes/R/Final Project")

# Import Packages
library(tidyverse)    # ggplot2, dplyr, readr, stringr
library(sf)           # geom_sf()
library(tigris)       # NY state, county, and ZCTA shapefiles
library(tidycensus)   # NY county population & median income
library(tidygeocoder) # Census batch geocoding for exact facility coordinates
library(scales)       # Comma formatting
library(knitr)        # Clean tables for Quarto
library(broom)        # Clean regression output

options(tigris_use_cache = TRUE)
sf_use_s2(FALSE)      # Prevents geometry edge-case errors during st_intersection()

# Load Data sets
inpatient  <- read_csv("~/Desktop/Current Classes/R/Final Project/Data/Inpatient.csv")
outpatient <- read_csv("~/Desktop/Current Classes/R/Final Project/Data/DAC_NationalDownloadableFile.csv")
ruca       <- read_csv("~/Desktop/Current Classes/R/Final Project/Data/RUCA-codes-2020-zipcode.csv") %>%
  mutate(
    zip5 = str_pad(as.character(ZIPCode), width = 5, side = "left", pad = "0"),
    area_type = case_when(
      PrimaryRUCA %in% c(1, 2, 3) ~ "Urban (Metro)",
      PrimaryRUCA %in% 4:10       ~ "Rural (Non-Metro)",
      TRUE                        ~ NA_character_
    )
  ) %>%
  select(zip5, PrimaryRUCA, area_type) %>%
  distinct(zip5, .keep_all = TRUE)

# Filter & Deduplicate New York Facilities
# NY Inpatient Rehabilitation Facilities (deduplicated by CCN)
ny_inpatient <- inpatient %>%
  filter(State == "NY") %>%
  distinct(`CMS Certification Number (CCN)`, .keep_all = TRUE) %>%
  mutate(
    zip5 = str_sub(str_pad(as.character(`ZIP Code`), width = 5, side = "left", pad = "0"), 1, 5)
  ) %>%
  left_join(ruca, by = "zip5")

# NY Outpatient Rehabilitation Clinics (deduplicated by adrs_id)
ny_outpatient <- outpatient %>%
  filter(
    State == "NY",
    str_detect(
      pri_spec,
      regex("PHYSICAL THERAPIST|OCCUPATIONAL THERAPIST|SPEECH.?LANGUAGE PATHOLOGIST", ignore_case = TRUE)
    )
  ) %>%
  distinct(adrs_id, .keep_all = TRUE) %>%
  mutate(
    zip5 = str_sub(str_pad(as.character(`ZIP Code`), width = 5, side = "left", pad = "0"), 1, 5)
  ) %>%
  left_join(ruca, by = "zip5")

# Fetch NY Spatial Polygons (State, 62 Counties, and 2020 ZCTAs) & Census Data
ny_state    <- states(cb = TRUE, year = 2023) %>% filter(STUSPS == "NY") %>% st_transform(4326)
ny_counties <- counties(state = "NY", cb = TRUE, year = 2023) %>% st_transform(4326)

ny_zctas <- zctas(cb = TRUE, year = 2020, starts_with = c("005", "063", "10", "11", "12", "13", "14")) %>%
  st_transform(4326) %>%
  st_intersection(st_geometry(ny_state))

ny_zctas_ruca <- ny_zctas %>%
  left_join(ruca, by = c("ZCTA5CE20" = "zip5")) %>%
  mutate(area_type = replace_na(area_type, "Rural (Non-Metro)"))

ny_acs <- get_acs(
  geography = "county",
  state = "NY",
  variables = c(total_pop = "B01003_001", med_income = "B19013_001"),
  year = 2023,
  output = "wide"
) %>%
  mutate(GEOID = as.character(GEOID))

# Geocode Facility Locations (Exact Address Match + ZCTA Centroid Fallback)
zcta_centroids <- ny_zctas %>%
  st_centroid() %>%
  mutate(
    cent_lon = st_coordinates(.)[, 1],
    cent_lat = st_coordinates(.)[, 2]
  ) %>%
  st_drop_geometry() %>%
  select(ZCTA5CE20, cent_lon, cent_lat)

geocode_ny_facilities <- function(df, jitter_deg = 0.005) {
  set.seed(42)
  
  addr_col <- intersect(c("Address Line 1", "adr_ln_1", "Address"), names(df))[1]
  city_col <- intersect(c("City/Town", "City", "cty"), names(df))[1]
  
  if (!is.na(addr_col) && !is.na(city_col)) {
    df_geocoded <- df %>%
      mutate(full_addr = paste(.data[[addr_col]], .data[[city_col]], "NY", zip5, sep = ", ")) %>%
      geocode(address = full_addr, method = "census", lat = lat, long = lon, quiet = TRUE)
  } else {
    df_geocoded <- df %>% mutate(lat = NA_real_, lon = NA_real_)
  }
  
  df_geocoded %>%
    left_join(zcta_centroids, by = c("zip5" = "ZCTA5CE20")) %>%
    mutate(
      final_lon = ifelse(!is.na(lon), lon, cent_lon + runif(n(), -jitter_deg, jitter_deg)),
      final_lat = ifelse(!is.na(lat), lat, cent_lat + runif(n(), -jitter_deg, jitter_deg))
    ) %>%
    filter(!is.na(final_lon) & !is.na(final_lat)) %>%
    st_as_sf(coords = c("final_lon", "final_lat"), crs = 4326)
}

ny_inpatient_sf  <- geocode_ny_facilities(ny_inpatient, jitter_deg = 0.002)
ny_outpatient_sf <- geocode_ny_facilities(ny_outpatient, jitter_deg = 0.008)

# Match county data to facility counts and RUCA classifications with join
irf_by_county <- ny_counties %>%
  st_join(ny_inpatient_sf) %>%
  st_drop_geometry() %>%
  group_by(GEOID, NAME) %>%
  summarize(irf_count = sum(!is.na(zip5)), .groups = "drop")

outp_by_county <- ny_counties %>%
  st_join(ny_outpatient_sf) %>%
  st_drop_geometry() %>%
  group_by(GEOID, NAME) %>%
  summarize(outp_count = sum(!is.na(zip5)), .groups = "drop")

county_ruca_class <- ny_zctas_ruca %>%
  st_centroid() %>%
  st_join(ny_counties %>% select(GEOID)) %>%
  st_drop_geometry() %>%
  filter(!is.na(GEOID)) %>%
  group_by(GEOID) %>%
  summarize(
    pct_urban_zctas = mean(area_type == "Urban (Metro)", na.rm = TRUE),
    county_type = ifelse(pct_urban_zctas >= 0.5, "Urban (Metro) County", "Rural (Non-Metro) County"),
    .groups = "drop"
  )

ny_county_df <- ny_acs %>%
  left_join(irf_by_county, by = "GEOID") %>%
  left_join(outp_by_county, by = "GEOID") %>%
  left_join(county_ruca_class, by = "GEOID") %>%
  mutate(
    irf_per_100k  = (irf_count / total_popE) * 100000,
    outp_per_100k = (outp_count / total_popE) * 100000,
    has_irf       = ifelse(irf_count > 0, "Has >=1 IRF", "Zero IRFs (Inpatient Desert)")
  )

# Map 1: NY Inpatient Rehabilitation Facilities
map1 <- ggplot() +
  geom_sf(
    data = ny_zctas_ruca,
    aes(fill = area_type),
    color = NA,
    alpha = 0.85
  ) +
  geom_sf(
    data = ny_counties,
    fill = NA,
    color = "white",
    linewidth = 0.2
  ) +
  geom_sf(
    data = ny_inpatient_sf,
    fill = "white",
    color = "#0b0405",
    shape = 21,
    size = 2.6,
    stroke = 0.85
  ) +
  scale_fill_viridis_d(
    option = "mako",
    direction = -1,
    begin = 0.25,
    end = 0.75,
    name = "Area Classification (USDA RUCA)"
  ) +
  labs(
    title = "CMS Inpatient Rehabilitation Facilities in New York State",
    subtitle = paste0("Certified inpatient healthcare providers across Urban and Rural ZIP areas (N = ", nrow(ny_inpatient_sf), ")"),
    caption = "Sources: CMS Inpatient Rehabilitation Facility (IRF) Provider Data & USDA ERS 2020 RUCA Codes"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    legend.position = "bottom"
  )
map1

# Map 2: NY Outpatient Clinic Density
ny_counties_labeled <- ny_counties %>%
  left_join(ny_county_df %>% select(GEOID, outp_per_100k), by = "GEOID") %>%
  filter(!NAME %in% c("New York", "Kings", "Queens", "Bronx", "Richmond"))

map2 <- ggplot() +
  geom_sf(
    data = ny_zctas_ruca,
    aes(fill = area_type),
    color = NA,
    alpha = 0.85
  ) +
  geom_sf(
    data = ny_counties,
    fill = NA,
    color = "white",
    linewidth = 0.2
  ) +
  geom_sf_text(
    data = ny_counties_labeled,
    aes(label = round(outp_per_100k)),
    color = "#0b0405",
    size = 2.5,
    fontface = "bold"
  ) +
  scale_fill_viridis_d(
    option = "mako",
    direction = -1,
    begin = 0.25,
    end = 0.75,
    name = "Area Classification (USDA RUCA)"
  ) +
  labs(
    title = "CMS Outpatient Rehabilitation Clinic Density in New York State",
    subtitle = paste0("Unique clinics per 100,000 residents by county (Total N = ", comma(nrow(ny_outpatient_sf)), ")"),
    caption = "Sources: CMS Doctors & Clinicians File, U.S. Census ACS (2023), & USDA ERS 2020 RUCA Codes"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    legend.position = "bottom"
  )
map2

# Figure 3: County-Level Per-Capita Comparison (62 NY Counties)
set.seed(42)
fig3 <- ggplot(ny_county_df, aes(x = county_type, y = outp_per_100k, fill = county_type)) +
  geom_boxplot(
    width = 0.42,
    alpha = 0.85,
    outlier.shape = NA,
    color = "#0b0405",
    linewidth = 0.4
  ) +
  geom_jitter(
    width = 0.12,
    size = 2.1,
    alpha = 0.75,
    color = "#0b0405"
  ) +
  scale_fill_viridis_d(
    option = "mako",
    direction = -1,
    begin = 0.25,
    end = 0.75
  ) +
  labs(
    title = "Outpatient Rehabilitation Clinics per 100,000 Residents (NY Counties)",
    subtitle = "Distribution across New York's 62 counties classified by majority USDA RUCA status",
    x = NULL,
    y = "Clinics per 100k Residents",
    caption = "Sources: CMS Doctors & Clinicians File, U.S. Census ACS (2023), & USDA ERS 2020 RUCA Codes"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )
fig3

# Figure 4: Inpatient Rehabilitation Deserts Across NY Counties
fig4 <- ny_county_df %>%
  count(county_type, has_irf) %>%
  group_by(county_type) %>%
  mutate(pct = n / sum(n)) %>%
  ggplot(aes(x = county_type, y = pct, fill = has_irf)) +
  geom_col(
    width = 0.45,
    alpha = 0.9,
    color = "#0b0405",
    linewidth = 0.35
  ) +
  geom_text(
    aes(label = paste0(round(pct * 100), "% (", n, ")")),
    position = position_stack(vjust = 0.5),
    size = 3.3,
    fontface = "bold",
    color = "white"
  ) +
  scale_y_continuous(labels = percent) +
  scale_fill_viridis_d(
    option = "mako",
    direction = -1,
    begin = 0.25,
    end = 0.65,
    name = "Inpatient Access Status"
  ) +
  labs(
    title = "Inpatient Rehabilitation Deserts Across New York Counties",
    subtitle = "Share of Urban vs. Rural counties with zero Medicare-certified IRFs",
    x = NULL,
    y = "Share of Counties",
    caption = "Sources: CMS IRF Provider Data & USDA ERS 2020 RUCA Codes"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    legend.position = "bottom",
    panel.grid.major.x = element_blank()
  )
fig4

# Table and Statistical Analysis
summary_table <- ny_county_df %>%
  group_by(county_type) %>%
  summarize(
    Counties = n(),
    `Total Population` = comma(sum(total_popE)),
    `Total IRFs` = sum(irf_count),
    `Counties w/ Zero IRFs (%)` = round(mean(irf_count == 0) * 100, 1),
    `Mean IRFs / 100k` = round(mean(irf_per_100k), 2),
    `Total Outpatient Clinics` = comma(sum(outp_count)),
    `Mean Outpatient / 100k` = round(mean(outp_per_100k), 2),
    `Median Outpatient / 100k` = round(median(outp_per_100k), 2),
    .groups = "drop"
  )

kable(summary_table, caption = "Table 1: Inpatient and Outpatient Rehabilitation Supply Across NY Counties")

# Statistical Test 1: Difference in Means & Medians (Outpatient Clinics per 100k)
t.test(outp_per_100k ~ county_type, data = ny_county_df)
wilcox.test(outp_per_100k ~ county_type, data = ny_county_df)

# Statistical Test 2: Difference in Proportions (Inpatient Rehab Deserts)
irf_desert_tab <- table(ny_county_df$county_type, ny_county_df$has_irf)
irf_desert_tab
fisher.test(irf_desert_tab)

# Statistical Test 3: OLS Regression controlling for Income & Population Size
ols_ny <- lm(outp_per_100k ~ pct_urban_zctas + I(med_incomeE / 10000) + log(total_popE), data = ny_county_df)
summary(ols_ny)

# Save the figures
ggsave("Figures/map1.png", plot = map1, width = 8, height = 5, dpi = 300, bg = "white")
ggsave("Figures/map2.png", plot = map2, width = 8, height = 5, dpi = 300, bg = "white")
ggsave("Figures/fig3.png", plot = fig3, width = 8, height = 5, dpi = 300, bg = "white")
ggsave("Figures/fig4.png", plot = fig4, width = 8, height = 5, dpi = 300, bg = "white")