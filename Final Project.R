# Title: Final Project
# Author: Kerri Rose Riley
# Purpose: Urban and Rural Distribution of Inpatient and Outpatient Rehabilitation
# Output: Figures and Quarto Document typeset as a .pdf

# Set the working directory to the Final Project folder
setwd("~/Desktop/Current Classes/R/Final Project")

# Import Packages
library(tidyverse)    # Core data wrangling and plotting (ggplot2, dplyr, readr, stringr)
library(sf)           # Spatial data handling and geom_sf() mapping
library(tigris)       # Download U.S. Census NY state, county, and ZCTA shapefiles
library(tidycensus)   # Fetch NY county population and median household income from ACS
library(tidygeocoder) # Batch geocode street addresses into latitude/longitude coordinates
library(scales)       # Format numbers with commas and percentages
library(knitr)        # Render clean summary tables in Quarto
library(broom)        # Tidy statistical and regression outputs
library(modelsummary)

# Cache downloaded Census shapefiles locally so they don't re-download every run
options(tigris_use_cache = TRUE)
# Disable spherical geometry (s2) to prevent edge-case topology errors during st_intersection()
sf_use_s2(FALSE)

# Load Data sets
# Read CMS Inpatient Rehabilitation Facility (IRF) provider dataset
inpatient  <- read_csv("Data/Inpatient.csv")
# Read CMS Doctors and Clinicians (DAC) national dataset for outpatient providers
outpatient <- read_csv("Data/DAC_NationalDownloadableFile.csv")
# Read USDA 2020 RUCA ZIP code classifications and clean into Urban vs. Rural categories
ruca       <- read_csv("Data/RUCA-codes-2020-zipcode.csv") %>%
  mutate(
    # Pad ZIP codes with leading zeros to ensure 5-character strings
    zip5 = str_pad(as.character(ZIPCode), width = 5, side = "left", pad = "0"),
    # Classify RUCA codes 1-3 as Urban (Metro) and 4-10 as Rural (Non-Metro)
    area_type = case_when(
      PrimaryRUCA %in% c(1, 2, 3) ~ "Urban (Metro)",
      PrimaryRUCA %in% 4:10       ~ "Rural (Non-Metro)",
      TRUE                        ~ NA_character_
    )
  ) %>%
  # Keep only the cleaned ZIP code, primary RUCA score, and urban/rural label
  select(zip5, PrimaryRUCA, area_type) %>%
  # Remove duplicate ZIP codes so joins do not multiply facility rows
  distinct(zip5, .keep_all = TRUE)

# Filter & Deduplicate New York Facilities
# Filter inpatient dataset to NY and deduplicate by unique CMS Certification Number (CCN)
ny_inpatient <- inpatient %>%
  filter(State == "NY") %>%
  distinct(`CMS Certification Number (CCN)`, .keep_all = TRUE) %>%
  mutate(
    # Standardize facility ZIP codes to 5 digits
    zip5 = str_sub(str_pad(as.character(`ZIP Code`), width = 5, side = "left", pad = "0"), 1, 5)
  ) %>%
  # Attach Urban/Rural RUCA classification to each inpatient facility
  left_join(ruca, by = "zip5")

# Filter outpatient dataset to NY physical, occupational, and speech therapy clinics
ny_outpatient <- outpatient %>%
  filter(
    State == "NY",
    # Match PT, OT, and SLP primary specialties (case-insensitive)
    str_detect(
      pri_spec,
      regex("PHYSICAL THERAPIST|OCCUPATIONAL THERAPIST|SPEECH.?LANGUAGE PATHOLOGIST", ignore_case = TRUE)
    )
  ) %>%
  # Deduplicate by unique clinic address ID so multi-clinician offices count once
  distinct(adrs_id, .keep_all = TRUE) %>%
  mutate(
    # Standardize clinic ZIP codes to 5 digits
    zip5 = str_sub(str_pad(as.character(`ZIP Code`), width = 5, side = "left", pad = "0"), 1, 5)
  ) %>%
  # Attach Urban/Rural RUCA classification to each outpatient clinic
  left_join(ruca, by = "zip5")

# Fetch NY Spatial Polygons (State, 62 Counties, and 2020 ZCTAs) & Census Data
# Download NY state boundary polygon and reproject to WGS84 (EPSG:4326)
ny_state    <- states(cb = TRUE, year = 2023) %>% filter(STUSPS == "NY") %>% st_transform(4326)
# Download all 62 NY county boundary polygons and reproject to WGS84
ny_counties <- counties(state = "NY", cb = TRUE, year = 2023) %>% st_transform(4326)

# Download 2020 ZCTA polygons covering NY ZIP prefixes and clip strictly to NY state borders
ny_zctas <- zctas(cb = TRUE, year = 2020, starts_with = c("005", "063", "10", "11", "12", "13", "14")) %>%
  st_transform(4326) %>%
  st_intersection(st_geometry(ny_state))

# Join RUCA classifications to ZCTA polygons and label unmatched ZCTAs as Rural
ny_zctas_ruca <- ny_zctas %>%
  left_join(ruca, by = c("ZCTA5CE20" = "zip5")) %>%
  mutate(area_type = replace_na(area_type, "Rural (Non-Metro)"))

# Pull 2023 5-year ACS county population and median household income for NY
ny_acs <- get_acs(
  geography = "county",
  state = "NY",
  variables = c(total_pop = "B01003_001", med_income = "B19013_001"),
  year = 2023,
  output = "wide"
) %>%
  # Ensure GEOID is stored as character for clean joins
  mutate(GEOID = as.character(GEOID))

# Geocode Facility Locations (Exact Address Match + ZCTA Centroid Fallback)
# Calculate geographic center (centroid) coordinates for every NY ZCTA as a fallback
zcta_centroids <- ny_zctas %>%
  st_centroid() %>%
  mutate(
    cent_lon = st_coordinates(.)[, 1],
    cent_lat = st_coordinates(.)[, 2]
  ) %>%
  st_drop_geometry() %>%
  select(ZCTA5CE20, cent_lon, cent_lat)

# Define a helper function to batch geocode facility street addresses and convert to spatial points
geocode_ny_facilities <- function(df, jitter_deg = 0.005) {
  # Set random seed so centroid jitter offsets are reproducible
  set.seed(42)
  
  # Detect street address and city column names automatically across datasets
  addr_col <- intersect(c("Address Line 1", "adr_ln_1", "Address"), names(df))[1]
  city_col <- intersect(c("City/Town", "City", "cty"), names(df))[1]
  
  # Build full street address string and run U.S. Census batch geocoder
  if (!is.na(addr_col) && !is.na(city_col)) {
    df_geocoded <- df %>%
      mutate(full_addr = paste(.data[[addr_col]], .data[[city_col]], "NY", zip5, sep = ", ")) %>%
      geocode(address = full_addr, method = "census", lat = lat, long = lon, quiet = TRUE)
  } else {
    df_geocoded <- df %>% mutate(lat = NA_real_, lon = NA_real_)
  }
  
  # Fall back to jittered ZCTA centroid coordinates when exact street geocoding fails
  df_geocoded %>%
    left_join(zcta_centroids, by = c("zip5" = "ZCTA5CE20")) %>%
    mutate(
      final_lon = ifelse(!is.na(lon), lon, cent_lon + runif(n(), -jitter_deg, jitter_deg)),
      final_lat = ifelse(!is.na(lat), lat, cent_lat + runif(n(), -jitter_deg, jitter_deg))
    ) %>%
    # Drop any rows still missing coordinates and convert dataframe into an sf point layer
    filter(!is.na(final_lon) & !is.na(final_lat)) %>%
    st_as_sf(coords = c("final_lon", "final_lat"), crs = 4326)
}

# Geocode inpatient and outpatient facilities into spatial point objects
ny_inpatient_sf  <- geocode_ny_facilities(ny_inpatient, jitter_deg = 0.002)
ny_outpatient_sf <- geocode_ny_facilities(ny_outpatient, jitter_deg = 0.008)

# Match county data to facility counts and RUCA classifications with join
# Spatially join inpatient facilities to counties and count total IRFs per county
irf_by_county <- ny_counties %>%
  st_join(ny_inpatient_sf) %>%
  st_drop_geometry() %>%
  group_by(GEOID, NAME) %>%
  summarize(irf_count = sum(!is.na(zip5)), .groups = "drop")

# Spatially join outpatient clinics to counties and count total clinics per county
outp_by_county <- ny_counties %>%
  st_join(ny_outpatient_sf) %>%
  st_drop_geometry() %>%
  group_by(GEOID, NAME) %>%
  summarize(outp_count = sum(!is.na(zip5)), .groups = "drop")

# Classify each of the 62 NY counties as Urban or Rural based on majority Urban ZCTAs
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

# Combine ACS demographics, facility counts, and county RUCA status into one analytical dataset
ny_county_df <- ny_acs %>%
  left_join(irf_by_county, by = "GEOID") %>%
  left_join(outp_by_county, by = "GEOID") %>%
  left_join(county_ruca_class, by = "GEOID") %>%
  mutate(
    # Calculate per-capita facility rates per 100,000 county residents
    irf_per_100k  = (irf_count / total_popE) * 100000,
    outp_per_100k = (outp_count / total_popE) * 100000,
    # Flag counties with zero inpatient facilities as Inpatient Deserts
    has_irf       = ifelse(irf_count > 0, "Has >=1 IRF", "Zero IRFs (Inpatient Desert)")
  )

# Figure 1: NY Inpatient Rehabilitation Facilities
fig1 <- ggplot() +
  # Shade ZCTA polygons by Urban vs. Rural classification
  geom_sf(
    data = ny_zctas_ruca,
    aes(fill = area_type),
    color = NA,
    alpha = 0.85
  ) +
  # Overlay thin white county boundary outlines
  geom_sf(
    data = ny_counties,
    fill = NA,
    color = "white",
    linewidth = 0.25
  ) +
  # Plot individual inpatient facilities as white dots with dark borders
  geom_sf(
    data = ny_inpatient_sf,
    fill = "white",
    color = "#0b0405",
    shape = 21,
    size = 2.6,
    stroke = 0.85
  ) +
  # Apply custom Muted Steel Blue (#4A607A) for Urban and Soft Sage Green (#A7C4A0) for Rural
  scale_fill_manual(
    values = c(
      "Urban (Metro)"     = "#4A607A",
      "Rural (Non-Metro)" = "#A7C4A0"
    ),
    name = "Area Classification (USDA RUCA)"
  ) +
  # Add plot title, dynamic facility count subtitle, and data source caption
  labs(
    title = "CMS Inpatient Rehabilitation Facilities in New York State",
    subtitle = paste0("Certified inpatient healthcare providers across Urban and Rural ZIP areas (N = ", nrow(ny_inpatient_sf), ")"),
    caption = "Sources: CMS Inpatient Rehabilitation Facility (IRF) Provider Data & USDA ERS 2020 RUCA Codes"
  ) +
  # Strip gridlines/axes and style title and bottom legend per Healy guidelines
  theme_void() +
  theme(
    plot.title = element_text(size = 11.5, face = "bold"),
    plot.subtitle = element_text(size = 8.5),
    plot.caption = element_text(size = 7.5, color = "gray40", hjust = 0),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(t = 8, r = 14, b = 12, l = 18),
    legend.position = c(0.18, 0.82)
  )
# Render Map 1
fig1


# Figure 2: Inpatient Rehabilitation Deserts Across NY Counties
fig2 <- ny_county_df %>%
  # Count Urban vs. Rural counties with and without at least one IRF
  count(county_type, has_irf) %>%
  group_by(county_type) %>%
  # Calculate share (percentage) of counties in each group and set contrasting text colors
  mutate(
    pct = n / sum(n),
    label_color = ifelse(has_irf == "Has >=1 IRF", "white", "#0b0405")
  ) %>%
  ggplot(aes(x = county_type, y = pct, fill = has_irf)) +
  # Draw 100% stacked bars comparing Urban and Rural inpatient access
  geom_col(
    width = 0.45,
    alpha = 0.92,
    color = "#0b0405",
    linewidth = 0.35
  ) +
  # Add centered percentage and county count labels aligned to each stacked bar segment
  geom_text(
    aes(
      label = paste0(round(pct * 100), "% (", n, ")"),
      color = label_color,
      group = has_irf
    ),
    position = position_stack(vjust = 0.5),
    size = 3.3,
    fontface = "bold",
    show.legend = FALSE
  ) +
  # Use exact hex/named colors specified in label_color
  scale_color_identity() +
  # Format y-axis ticks as percentages
  scale_y_continuous(labels = percent) +
  # Distinct palette (Deep Muted Teal & Warm Terracotta) so access status isn't confused with Urban/Rural colors
  scale_fill_manual(
    values = c(
      "Has >=1 IRF"                  = "#3B7A8C",
      "Zero IRFs (Inpatient Desert)" = "#D97757"
    ),
    name = "Inpatient Access Status"
  ) +
  # Add plot title, subtitle, axis labels, and source caption
  labs(
    title = "Inpatient Rehabilitation Deserts Across New York Counties",
    subtitle = "Share of Urban vs. Rural counties with zero Medicare-certified IRFs",
    x = NULL,
    y = "Share of Counties",
    caption = "Sources: CMS IRF Provider Data & USDA ERS 2020 RUCA Codes"
  ) +
  # Use minimal theme with bottom legend and clean horizontal gridlines
  theme_minimal() +
  theme(
    plot.title = element_text(size = 11.5, face = "bold"),
    plot.subtitle = element_text(size = 8.5),
    plot.caption = element_text(size = 7.5, color = "gray40", hjust = 0),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(t = 8, r = 12, b = 8, l = 12),
    legend.position = "bottom",
    panel.grid.major.x = element_blank()
  )
# Render Figure 2 in the output
fig2


# Figure 3: NY Outpatient Clinic Density
# Join per-capita outpatient rates to county shapes and exclude NYC boroughs to prevent label overlap
ny_counties_labeled <- ny_counties %>%
  left_join(ny_county_df %>% select(GEOID, outp_per_100k), by = "GEOID") %>%
  filter(!NAME %in% c("New York", "Kings", "Queens", "Bronx", "Richmond"))

fig3 <- ggplot() +
  # Shade ZCTA polygons by Urban vs. Rural classification
  geom_sf(
    data = ny_zctas_ruca,
    aes(fill = area_type),
    color = NA,
    alpha = 0.85
  ) +
  # Overlay thin white county boundary outlines
  geom_sf(
    data = ny_counties,
    fill = NA,
    color = "white",
    linewidth = 0.25
  ) +
  # Print rounded outpatient clinics per 100k inside each upstate/Long Island county
  geom_sf_text(
    data = ny_counties_labeled,
    aes(label = round(outp_per_100k)),
    color = "#0b0405",
    size = 2.5,
    fontface = "bold"
  ) +
  # Apply custom Muted Steel Blue (#4A607A) for Urban and Soft Sage Green (#A7C4A0) for Rural
  scale_fill_manual(
    values = c(
      "Urban (Metro)"     = "#4A607A",
      "Rural (Non-Metro)" = "#A7C4A0"
    ),
    name = "Area Classification (USDA RUCA)"
  ) +
  # Add plot title, dynamic clinic count subtitle, and data source caption
  labs(
    title = "CMS Outpatient Rehabilitation Clinic Density in New York State",
    subtitle = paste0("Unique clinics per 100,000 residents by county (Total N = ", comma(sum(ny_county_df$outp_count)), ")"),
    caption = "Sources: CMS Doctors & Clinicians File, U.S. Census ACS (2023), & USDA ERS 2020 RUCA Codes"
  ) +
  # Strip gridlines/axes and style title and bottom legend
  theme_void() +
  theme(
    plot.title = element_text(size = 11.5, face = "bold"),
    plot.subtitle = element_text(size = 8.5),
    plot.caption = element_text(size = 7.5, color = "gray40", hjust = 0),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(t = 8, r = 14, b = 12, l = 18),
    legend.position = c(0.18, 0.82),
  )
# Render Map 2 in the output
fig3


# Figure 4: County-Level Per-Capita Comparison (62 NY Counties)
# Set seed so jittered county points remain in fixed horizontal positions
set.seed(42)

fig4 <- ggplot(ny_county_df, aes(x = county_type, y = outp_per_100k, fill = county_type)) +
  # Draw boxplots showing median and interquartile range (hiding duplicate outlier dots)
  geom_boxplot(
    width = 0.42,
    alpha = 0.9,
    outlier.shape = NA,
    color = "#0b0405",
    linewidth = 0.4
  ) +
  # Overlay individual county observations as jittered points
  geom_jitter(
    width = 0.12,
    size = 2.1,
    alpha = 0.75,
    color = "#0b0405"
  ) +
  # Apply custom Muted Steel Blue (#4A607A) for Urban and Soft Sage Green (#A7C4A0) for Rural
  scale_fill_manual(
    values = c(
      "Urban (Metro) County"     = "#4A607A",
      "Rural (Non-Metro) County" = "#A7C4A0"
    )
  ) +
  # Add plot title, subtitle, axis labels, and source caption
  labs(
    title = "Outpatient Rehabilitation Clinics per 100,000 Residents (NY Counties)",
    subtitle = "Distribution across New York's 62 counties classified by majority USDA RUCA status",
    x = NULL,
    y = "Clinics per 100k Residents",
    caption = "Sources: CMS Doctors & Clinicians File, U.S. Census ACS (2023), & USDA ERS 2020 RUCA Codes"
  ) +
  # Use minimal theme, hide redundant fill legend, and remove vertical gridlines
  theme_minimal() +
  theme(
    plot.title = element_text(size = 11.5, face = "bold"),
    plot.subtitle = element_text(size = 8.5),
    plot.caption = element_text(size = 7.5, color = "gray40", hjust = 0),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(t = 8, r = 12, b = 8, l = 12),
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )
# Render Figure 3 in the output
fig4


# Table and Statistical Analysis
# Build a clean, vertical summary table using only base tidyverse + knitr::kable()
summary_table <- tibble(
  Metric = c(
    "Number of Counties",
    "Total Population",
    "Total Inpatient Facilities (IRFs)",
    "Counties with Zero IRFs (Inpatient Deserts)",
    "Mean IRFs per 100,000 Residents",
    "Total Outpatient Clinics",
    "Mean Outpatient Clinics per 100,000 Residents",
    "Median Outpatient Clinics per 100,000 Residents"
  ),
  `Rural (Non-Metro)` = c(
    sum(ny_county_df$county_type == "Rural (Non-Metro) County"),
    comma(sum(ny_county_df$total_popE[ny_county_df$county_type == "Rural (Non-Metro) County"])),
    sum(ny_county_df$irf_count[ny_county_df$county_type == "Rural (Non-Metro) County"]),
    paste0(round(mean(ny_county_df$irf_count[ny_county_df$county_type == "Rural (Non-Metro) County"] == 0) * 100, 1), "%"),
    sprintf("%.2f", mean(ny_county_df$irf_per_100k[ny_county_df$county_type == "Rural (Non-Metro) County"])),
    comma(sum(ny_county_df$outp_count[ny_county_df$county_type == "Rural (Non-Metro) County"])),
    sprintf("%.2f", mean(ny_county_df$outp_per_100k[ny_county_df$county_type == "Rural (Non-Metro) County"])),
    sprintf("%.2f", median(ny_county_df$outp_per_100k[ny_county_df$county_type == "Rural (Non-Metro) County"]))
  ),
  `Urban (Metro)` = c(
    sum(ny_county_df$county_type == "Urban (Metro) County"),
    comma(sum(ny_county_df$total_popE[ny_county_df$county_type == "Urban (Metro) County"])),
    sum(ny_county_df$irf_count[ny_county_df$county_type == "Urban (Metro) County"]),
    paste0(round(mean(ny_county_df$irf_count[ny_county_df$county_type == "Urban (Metro) County"] == 0) * 100, 1), "%"),
    sprintf("%.2f", mean(ny_county_df$irf_per_100k[ny_county_df$county_type == "Urban (Metro) County"])),
    comma(sum(ny_county_df$outp_count[ny_county_df$county_type == "Urban (Metro) County"])),
    sprintf("%.2f", mean(ny_county_df$outp_per_100k[ny_county_df$county_type == "Urban (Metro) County"])),
    sprintf("%.2f", median(ny_county_df$outp_per_100k[ny_county_df$county_type == "Urban (Metro) County"]))
  )
)

# Format Table 1 cleanly for Quarto PDF rendering
kable(
  summary_table,
  align = c("l", "r", "r"),
  caption = "Inpatient and Outpatient Rehabilitation Supply Across NY Counties"
)

# Combine both t-tests into Table 2 for Quarto PDF
t_tests_table <- bind_rows(
  tidy(t.test(outp_per_100k ~ county_type, data = ny_county_df)) %>%
    mutate(Outcome = "Outpatient Clinics per 100k"),
  tidy(t.test(I(irf_count == 0) ~ county_type, data = ny_county_df)) %>%
    mutate(Outcome = "Share of Counties w/ Zero IRFs")
) %>%
  transmute(
    Outcome,
    `Rural Mean`  = round(estimate1, 2),
    `Urban Mean`  = round(estimate2, 2),
    `Difference`  = round(estimate, 2),
    `t-statistic` = round(statistic, 2),
    `p-value`     = ifelse(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value))
  )

kable(t_tests_table, caption = "Two-Sample Welch t-Tests Comparing Rural and Urban NY Counties")

# Statistical Test 3: OLS Regression controlling for Income & Population Size
ols_ny <- lm(outp_per_100k ~ pct_urban_zctas + I(med_incomeE / 10000) + log(total_popE), data = ny_county_df)

modelsummary(
  list("Outpatient Clinics / 100k" = ols_ny),
  coef_rename = c(
    "(Intercept)"          = "Intercept",
    "pct_urban_zctas"      = "Urban ZCTA Share (0 to 1)",
    "I(med_incomeE/10000)" = "Median Household Income ($10k)",
    "log(total_popE)"      = "Log Total Population"
  ),
  stars = TRUE,
  gof_omit = "IC|Log|RMSE",
  title = "OLS Regression Predicting Outpatient Rehabilitation Clinic Density"
)

# Graph OLS Regression Line
# Extract tidy coefficients and 95% confidence intervals (excluding intercept)
ols_coefs <- tidy(ols_ny, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    term_clean = case_when(
      term == "pct_urban_zctas"       ~ "Urban ZCTA Share (0 to 1)",
      term == "I(med_incomeE/10000)"  ~ "Median Income ($10k)",
      term == "log(total_popE)"       ~ "Log Total Population",
      TRUE ~ term
    )
  )

fig5 <- ggplot(ols_coefs, aes(x = estimate, y = reorder(term_clean, estimate))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#D97757", linewidth = 0.7) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2, color = "#4A607A", linewidth = 0.8) +
  geom_point(size = 3, color = "#0b0405") +
  labs(
    title = "OLS Regression Predictors of Outpatient Clinic Density",
    subtitle = "Point estimates and 95% confidence intervals across New York counties (N = 62)",
    x = "Estimated Change in Clinics per 100k Residents",
    y = NULL,
    caption = "Sources: CMS Doctors & Clinicians File, U.S. Census ACS (2023), & USDA ERS 2020 RUCA Codes"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 11.5, face = "bold"),
    plot.subtitle = element_text(size = 8.5),
    plot.caption = element_text(size = 7.5, color = "gray40", hjust = 0),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(t = 8, r = 14, b = 12, l = 18),
    panel.grid.major.y = element_blank()
  )

fig5

# Save the figures
ggsave("Figures/fig1.png", plot = fig1, width = 6.5, height = 4.3, dpi = 300, bg = "white")
ggsave("Figures/fig3.png", plot = fig3, width = 6.5, height = 4.3, dpi = 300, bg = "white")

ggsave("Figures/fig2.png", plot = fig2, width = 6.5, height = 3.4, dpi = 300, bg = "white")
ggsave("Figures/fig4.png", plot = fig4, width = 6.5, height = 3.4, dpi = 300, bg = "white")
ggsave("Figures/fig5.png", plot = fig5, width = 6.5, height = 3.2, dpi = 300, bg = "white")

# Save table objects for Quarto PDF rendering
save(summary_table, t_tests_table, ols_ny, file = "Data/project_tables.RData")
