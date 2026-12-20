# The Geography of Solar Energy
# Final project - Stages 1-4: Data preparation, EDA, and modeling
#
# Research question: How do solar tracking systems, panel technology,
# and geographic location relate to solar energy performance in 2025?
#
# Study area: 48 contiguous states and Washington, DC.
# Unit of analysis: a photovoltaic power plant.
# Stage 1 prepares the generator, plant and generation tables.
# Stage 2 aggregates, joins, and calculates performance metrics.
# Stage 3 creates descriptive summaries and exploratory figures.
# Stage 4 fits regression models and checks their suitability.
#
# SETUP: Open the RStudio project (or set the working directory) at
# the project root. Place the original Excel workbooks in data/raw/.
# Run this script section by section, or source("Final_Project_Code.R").
# Install packages once if needed:
# install.packages(c("readxl", "dplyr", "tidyr", "ggplot2", "sandwich"))

# 01. Load packages and set file paths -------------------------------------

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

study_year <- 2025
contiguous_states <- c(setdiff(state.abb, c("AK", "HI")), "DC")
raw_dir <- "data/raw"

solar_file <- file.path(raw_dir, "3_3_Solar_Y2025.xlsx")
plant_file <- file.path(raw_dir, "2___Plant_Y2025.xlsx")
generation_file <- file.path(
  raw_dir, "EIA923_Schedules_2_3_4_5_M_12_2025_Final.xlsx"
)

# Check that the files are in the expected folder before importing.
generator_file <- file.path(raw_dir, "3_1_Generator_Y2025.xlsx")
input_files <- c(solar_file, plant_file, generation_file, generator_file)
if (any(!file.exists(input_files))) {
  stop("Missing input file(s): ",
       paste(input_files[!file.exists(input_files)], collapse = ", "),
       "\nOpen the project root and put the workbooks in data/raw/.")
}

# 02. Import raw data ------------------------------------------------------
# EIA-860 has its column headings in Excel row 2.
# EIA-923 Page 1 Generation and Fuel Data has headings in row 6.
# Read as text first so plant IDs and generator IDs are preserved.
# Treat blank cells and periods as missing, not zero.

solar_raw <- read_excel(
  solar_file, sheet = "Operable", skip = 1,
  col_types = "text", na = c("", ".", " "), trim_ws = TRUE
)

plant_raw <- read_excel(
  plant_file, sheet = "Plant", skip = 1,
  col_types = "text", na = c("", ".", " "), trim_ws = TRUE
)

generation_raw <- read_excel(
  generation_file, sheet = "Page 1 Generation and Fuel Data", skip = 5,
  col_types = "text", na = c("", ".", " "), trim_ws = TRUE
)

# Supporting worksheet in the same solar workbook: retired generators
# can contribute generation in 2025 even though they are not operable
# at year end.
solar_retired_raw <- read_excel(
  solar_file, sheet = "Retired and Canceled", skip = 1,
  col_types = "text", na = c("", ".", " "), trim_ws = TRUE
)

# 03. Inspect original data ------------------------------------------------
# Expected dimensions from the supplied main worksheets:
# solar_raw: 8,011 x 41; plant_raw: 17,349 x 42;
# generation_raw: 18,889 x 97.
# A row is a generator, a plant, or a plant/fuel/prime-mover record,
# respectively. Generation also contains aggregate reporting records.

raw_dimensions <- tibble(
  dataset = c("Solar technology", "Plant geography", "Generation",
              "Solar retired and canceled"),
  rows = c(nrow(solar_raw), nrow(plant_raw), nrow(generation_raw),
           nrow(solar_retired_raw)),
  columns = c(ncol(solar_raw), ncol(plant_raw), ncol(generation_raw),
              ncol(solar_retired_raw))
)
print(raw_dimensions)

print(names(solar_raw))
print(names(plant_raw))
print(names(generation_raw))
glimpse(solar_raw)
glimpse(plant_raw)
glimpse(generation_raw)

# Optional: open any worksheet in RStudio's data viewer.
# View(solar_raw)
# View(plant_raw)
# View(generation_raw)

# A small reusable function to summarize missing data in any table.
# The raw tables remain unchanged throughout the script.
missing_summary <- function(data) {
  tibble(
    variable = names(data),
    missing_count = colSums(is.na(data)),
    missing_percent = round(100 * missing_count / nrow(data), 2)
  ) %>%
    arrange(desc(missing_percent))
}

# 04. Select and clean photovoltaic generator data --------------------------
# Use the actual Excel column names (checked against the workbook),
# rather than relying on guessing how a name-cleaning package renames them.

solar_selected <- solar_raw %>%
  select(
    plant_id = `Plant Code`,
    plant_name = `Plant Name`,
    generator_id = `Generator ID`,
    state = State,
    status = Status,
    technology = Technology,
    prime_mover = `Prime Mover`,
    capacity_mw = `Nameplate Capacity (MW)`,
    dc_capacity_mw = `DC Net Capacity (MW)`,
    operating_month = `Operating Month`,
    operating_year = `Operating Year`,
    single_axis = `Single-Axis Tracking?`,
    dual_axis = `Dual-Axis Tracking?`,
    fixed_tilt = `Fixed Tilt?`,
    east_west = `East West Fixed Tilt?`,
    bifacial = `Bifacial?`,
    crystalline = `Crystalline Silicon?`,
    cdte = `Thin-Film (CdTe)?`,
    asi = `Thin-Film (A-Si)?`,
    cigs = `Thin-Film (CIGS)?`,
    other_thin_film = `Thin-Film (Other)?`,
    other_material = `Other Materials?`,
    azimuth = `Azimuth Angle`,
    tilt = `Tilt Angle`
  ) %>%
  mutate(across(
    c(capacity_mw, dc_capacity_mw, operating_month, operating_year,
      azimuth, tilt),
    as.numeric
  ))

# AC and DC capacity are measured in MW; tilt and azimuth are in degrees.
# Identity fields stay character strings. Review any numeric-conversion
# warnings before proceeding.

print(solar_selected %>% count(status, prime_mover, sort = TRUE))
print(solar_selected %>% count(technology, sort = TRUE))
print(solar_selected %>% count(state, sort = TRUE))
print(solar_selected %>% count(operating_year, sort = TRUE), n = Inf)

# Retain conventional PV and exclude solar thermal generation.
solar_pv_all <- solar_selected %>%
  filter(technology == "Solar Photovoltaic", prime_mover == "PV")

# Restrict to the study area and records with an identifiable plant.
solar_pv <- solar_pv_all %>%
  filter(state %in% contiguous_states, !is.na(plant_id))

# Generator IDs are unique within a plant, not necessarily nationwide.
# Check duplicate keys before aggregating; do not automatically drop them.
solar_duplicates <- solar_pv %>%
  count(plant_id, generator_id) %>%
  filter(n > 1)
print(solar_duplicates)

# Flag missing or invalid AC nameplate capacity for review.
solar_capacity_issues <- solar_pv %>%
  filter(is.na(capacity_mw) | !is.finite(capacity_mw) | capacity_mw <= 0)
print(solar_capacity_issues)

# Screen out entire plants with potentially partial-year operation.
# Do NOT simply discard a generator added during 2025 and keep the
# entire plant's generation: that would understate its capacity.
# OP = operating, per the EIA-860 LayoutY2025 reference tables.
# Record each reason separately (one plant can have multiple reasons).
operable_flags <- bind_rows(
  solar_pv %>%
    filter(is.na(operating_year) | operating_year >= study_year) %>%
    transmute(plant_id, reason = "New or unknown operating year"),
  solar_pv %>%
    filter(is.na(status) | status != "OP") %>%
    transmute(plant_id, reason = "Non-operating or unknown status"),
  solar_capacity_issues %>%
    transmute(plant_id, reason = "Invalid or missing AC capacity"),
  solar_pv %>%
    filter(is.na(generator_id)) %>%
    transmute(plant_id, reason = "Missing generator ID")
) %>%
  distinct()

# RE = retired, CN = canceled. Only retired PV generators with a
# retirement in 2025 (or an unknown retirement year) are flagged.
# Canceled proposals were not in service and are not flagged.
retired_pv <- solar_retired_raw %>%
  select(
    plant_id = `Plant Code`,
    generator_id = `Generator ID`,
    state = State,
    status = Status,
    technology = Technology,
    prime_mover = `Prime Mover`,
    retirement_year = `Retirement Year`
  ) %>%
  mutate(retirement_year = as.numeric(retirement_year)) %>%
  filter(technology == "Solar Photovoltaic", prime_mover == "PV",
         state %in% contiguous_states, !is.na(plant_id))

retirement_flags <- retired_pv %>%
  filter(status == "RE",
         retirement_year == study_year | is.na(retirement_year)) %>%
  transmute(plant_id, reason = "Retired in 2025 or retirement year unknown") %>%
  distinct()

# Keep only exclusion flags that affect plants in the operable PV sample.
solar_exclusion_reasons <- bind_rows(operable_flags, retirement_flags) %>%
  distinct() %>%
  filter(plant_id %in% solar_pv$plant_id)

flagged_plants <- solar_exclusion_reasons %>%
  distinct(plant_id)

print(solar_exclusion_reasons %>% count(reason, name = "plants"))
print(nrow(flagged_plants))

# anti_join keeps records whose plant ID does not appear in flagged_plants.
solar_clean <- solar_pv %>%
  anti_join(flagged_plants, by = "plant_id")

# These checks reduce partial-year inconsistencies but cannot prove that
# capacity was constant all year. Uprates/derates, outages and repowering
# may need review using the general generator data in a later stage.

# Classify tracking systems using affirmative Y indicators.
# Blank or missing fields are NOT treated as explicit N responses.
# If more than one indicator is Y, label the generator Mixed; if none,
# label it Unknown. We will assess plant-level mixtures after aggregation.

solar_clean <- solar_clean %>%
  mutate(
    tracking_count = rowSums(across(
      c(single_axis, dual_axis, fixed_tilt, east_west),
      ~ .x %in% "Y"
    )),
    tracking_type = case_when(
      tracking_count > 1 ~ "Mixed",
      single_axis == "Y" ~ "Single-axis",
      dual_axis == "Y" ~ "Dual-axis",
      fixed_tilt == "Y" ~ "Fixed tilt",
      east_west == "Y" ~ "East-west fixed tilt",
      TRUE ~ "Unknown"
    ),
    material_count = rowSums(across(
      c(crystalline, cdte, asi, cigs, other_thin_film, other_material),
      ~ .x %in% "Y"
    )),
    panel_material = case_when(
      material_count > 1 ~ "Mixed",
      crystalline == "Y" ~ "Crystalline silicon",
      cdte == "Y" ~ "Cadmium telluride",
      asi == "Y" ~ "Amorphous silicon",
      cigs == "Y" ~ "CIGS",
      other_thin_film == "Y" ~ "Other thin-film",
      other_material == "Y" ~ "Other",
      TRUE ~ "Unknown"
    ),
    generator_age = study_year - operating_year
  )

# Inspect classifications. These are generator counts, not plant counts.
print(solar_clean %>% count(tracking_type, sort = TRUE), n = Inf)
print(solar_clean %>% count(panel_material, sort = TRUE), n = Inf)
print(solar_clean %>% count(tracking_type, panel_material, sort = TRUE),
      n = Inf)

# Bifacial is retained as reported; do not assume blanks mean monofacial.
print(solar_clean %>% count(bifacial, sort = TRUE))
solar_missing <- missing_summary(solar_clean)
print(solar_missing, n = Inf)

print(summary(solar_clean %>%
  select(capacity_mw, dc_capacity_mw, generator_age, tilt, azimuth)))

# Nonpositive/missing DC capacity is flagged, not removed: AC capacity
# is sufficient for annual capacity factor. DC/AC ratio will require DC.
solar_dc_issues <- solar_clean %>%
  filter(is.na(dc_capacity_mw) | !is.finite(dc_capacity_mw) |
           dc_capacity_mw <= 0)
print(solar_dc_issues)

# 05. Select and clean plant geography data --------------------------------
# One row should represent one plant; latitude/longitude are decimal degrees.

plant_selected <- plant_raw %>%
  select(
    plant_id = `Plant Code`,
    plant_name = `Plant Name`,
    state = State,
    county = County,
    city = City,
    latitude = Latitude,
    longitude = Longitude,
    nerc_region = `NERC Region`,
    sector = `Sector Name`,
    energy_storage = `Energy Storage`
  ) %>%
  mutate(across(c(latitude, longitude), as.numeric))

# Retain all plant types for now. The solar-only match happens next stage.
plant_clean <- plant_selected %>%
  filter(state %in% contiguous_states, !is.na(plant_id))

plant_duplicates <- plant_clean %>%
  count(plant_id) %>%
  filter(n > 1)
print(plant_duplicates)

# Approximate coordinate bounds for the contiguous US.
# Flag records for review instead of treating this box as an exact border.
plant_coordinate_issues <- plant_clean %>%
  filter(is.na(latitude) | is.na(longitude) |
           !between(latitude, 24, 50) | !between(longitude, -125, -66))
print(plant_coordinate_issues)
print(summary(plant_clean %>% select(latitude, longitude)))

plant_missing <- missing_summary(plant_clean)
print(plant_missing, n = Inf)

# 06. Select and clean electricity generation data --------------------------
# EIA-923 headers contain embedded line breaks. Replace whitespace with
# a single space in a copy, then select exact, checked column names.
generation <- generation_raw
names(generation) <- gsub("[[:space:]]+", " ", names(generation))

generation_selected <- generation %>%
  select(
    plant_id = `Plant Id`,
    plant_name = `Plant Name`,
    state = `Plant State`,
    census_region = `Census Region`,
    prime_mover = `Reported Prime Mover`,
    fuel_type = `Reported Fuel Type Code`,
    reporting_frequency = `Respondent Frequency`,
    year = YEAR,
    annual_generation_mwh = `Net Generation (Megawatthours)`,
    gen_jan = `Netgen January`,
    gen_feb = `Netgen February`,
    gen_mar = `Netgen March`,
    gen_apr = `Netgen April`,
    gen_may = `Netgen May`,
    gen_jun = `Netgen June`,
    gen_jul = `Netgen July`,
    gen_aug = `Netgen August`,
    gen_sep = `Netgen September`,
    gen_oct = `Netgen October`,
    gen_nov = `Netgen November`,
    gen_dec = `Netgen December`
  ) %>%
  mutate(across(c(year, annual_generation_mwh, starts_with("gen_")),
                as.numeric))

# PV = photovoltaic; SUN = solar energy. Net generation is in MWh.
generation_pv <- generation_selected %>%
  filter(prime_mover == "PV", fuel_type == "SUN", year == study_year)

print(nrow(generation_pv))
print(generation_pv %>% count(reporting_frequency, sort = TRUE))

# Plant ID 99999 identifies state-fuel aggregate records in this file,
# not a physical plant. Exclude them from the plant-level analysis.
generation_clean <- generation_pv %>%
  filter(!is.na(plant_id), plant_id != "99999",
         is.na(plant_name) | plant_name != "State-Fuel Level Increment",
         state %in% contiguous_states)

# Review reporting frequency. Do not assume all annual respondents
# have independently measured monthly generation. Keep reporting
# frequencies for evaluating seasonal analyses in a later stage.
print(generation_clean %>% count(reporting_frequency, sort = TRUE))

# Zero and negative net generation can be real observations (station
# service/consumption); they are flagged but not discarded here.
print(summary(generation_clean$annual_generation_mwh))
generation_issues <- generation_clean %>%
  filter(is.na(annual_generation_mwh) | annual_generation_mwh <= 0)
print(generation_issues)

# Count available months and compare their sum to the annual total.
# Missing months must remain NA (not zero); only full rows are compared.
generation_clean <- generation_clean %>%
  mutate(
    months_available = rowSums(across(starts_with("gen_"), ~ !is.na(.x))),
    monthly_total_mwh = rowSums(across(starts_with("gen_")), na.rm = FALSE),
    generation_difference = annual_generation_mwh - monthly_total_mwh
  )

print(generation_clean %>% count(months_available, sort = TRUE))
print(summary(generation_clean$generation_difference))

# A 1 MWh tolerance is a screening choice, not an EIA reporting standard.
generation_discrepancies <- generation_clean %>%
  filter(months_available == 12, abs(generation_difference) > 1)
print(generation_discrepancies)

# Unlike the plant table, repeated plant IDs may be valid generation
# records. Investigate before aggregation; do not discard these rows.
generation_duplicates <- generation_clean %>%
  count(plant_id) %>%
  filter(n > 1)
print(generation_duplicates)

generation_missing <- missing_summary(generation_clean)
print(generation_missing, n = Inf)

# 07. Summarize cleaning and check the three prepared tables ----------------
# Counts refer to the original unit of observation for each table.
# They are not counts of the final matched sample.
# Independent checks of these exact workbooks predict:
# solar_clean: 7,173 generators / 6,572 distinct plants
# plant_clean: 17,096 distinct plants (all technologies)
# generation_clean: 7,155 PV generation records
# solar plant IDs present in both other tables: 6,426
# These are validation benchmarks before aggregation, not final results.

cleaning_summary <- tibble(
  dataset = c("Solar technology", "Plant geography", "PV generation"),
  original_rows = c(nrow(solar_raw), nrow(plant_raw), nrow(generation_raw)),
  original_columns = c(ncol(solar_raw), ncol(plant_raw), ncol(generation_raw)),
  cleaned_rows = c(nrow(solar_clean), nrow(plant_clean), nrow(generation_clean)),
  cleaned_columns = c(ncol(solar_clean), ncol(plant_clean),
                      ncol(generation_clean)),
  unique_plant_ids = c(n_distinct(solar_clean$plant_id),
                       n_distinct(plant_clean$plant_id),
                       n_distinct(generation_clean$plant_id))
) %>%
  mutate(
    rows_removed = original_rows - cleaned_rows,
    percent_retained = round(100 * cleaned_rows / original_rows, 2)
  )
print(cleaning_summary)

# This gives a more detailed record of the sequential filtering steps.
filtering_summary <- tibble(
  dataset = c(rep("Solar", 4), rep("Plant", 2), rep("Generation", 3)),
  step = c("Original operable worksheet", "Photovoltaic only",
           "Contiguous US with plant ID", "After plant-level exclusions",
           "Original worksheet", "Contiguous US with plant ID",
           "Original worksheet", "PV/SUN in 2025",
           "Contiguous US physical plants"),
  records = c(nrow(solar_raw), nrow(solar_pv_all), nrow(solar_pv),
              nrow(solar_clean), nrow(plant_raw), nrow(plant_clean),
              nrow(generation_raw), nrow(generation_pv), nrow(generation_clean))
)
print(filtering_summary, n = Inf)

glimpse(solar_clean)
glimpse(plant_clean)
glimpse(generation_clean)

# Preliminary ID coverage only - no analytical joins yet.
# The solar table still contains multiple rows per plant.
solar_plant_ids <- unique(solar_clean$plant_id)
id_coverage <- tibble(
  check = c("Solar plants after exclusions",
            "Solar IDs present in plant geography",
            "Solar IDs present in PV generation",
            "Solar IDs present in both"),
  plants = c(length(solar_plant_ids),
             sum(solar_plant_ids %in% plant_clean$plant_id),
             sum(solar_plant_ids %in% generation_clean$plant_id),
             sum(solar_plant_ids %in% plant_clean$plant_id &
                   solar_plant_ids %in% generation_clean$plant_id))
)
print(id_coverage)

# 08. Optional: export the intermediate tables -----------------------------
# Change to TRUE to save CSVs. The original Excel data are never altered.
# Write IDs as text; if reimporting these CSVs later, specify IDs as
# character so identifiers are not converted to numbers.

export_cleaned <- FALSE

if (export_cleaned) {
  dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
  write.csv(solar_clean, "data/processed/solar_clean.csv",
            row.names = FALSE, na = "")
  write.csv(plant_clean, "data/processed/plant_clean.csv",
            row.names = FALSE, na = "")
  write.csv(generation_clean, "data/processed/generation_clean.csv",
            row.names = FALSE, na = "")
  write.csv(cleaning_summary, "data/processed/cleaning_summary.csv",
            row.names = FALSE, na = "")
  write.csv(filtering_summary, "data/processed/filtering_summary.csv",
            row.names = FALSE, na = "")
  write.csv(solar_exclusion_reasons,
            "data/processed/solar_exclusion_reasons.csv",
            row.names = FALSE, na = "")
}

# =========================================================================
# STAGE 2. DATA AGGREGATION, COMBINATION, AND PERFORMANCE METRICS
# =========================================================================

# 09. Check reported changes in generating capacity -----------------------
# EIA-860's general generator workbook includes reported uprates/derates.
# Use it as a supporting check on the solar technology workbook; it does
# not replace the three primary datasets.
# A plant with a reported 2025 change is excluded from annual analysis
# because year-end AC capacity may not represent its full-year capacity.

generator_check <- read_excel(
  generator_file, sheet = "Operable", skip = 1,
  col_types = "text", na = c("", ".", " "), trim_ws = TRUE
) %>%
  select(
    plant_id = `Plant Code`,
    generator_id = `Generator ID`,
    technology = Technology,
    prime_mover = `Prime Mover`,
    capacity_check_mw = `Nameplate Capacity (MW)`,
    capacity_change = `Uprate or Derate Completed During Year`,
    change_year = `Year Uprate or Derate Completed`
  ) %>%
  filter(technology == "Solar Photovoltaic", prime_mover == "PV",
         plant_id %in% solar_clean$plant_id) %>%
  mutate(across(c(capacity_check_mw, change_year), as.numeric))

# Validate matching generator IDs in BOTH directions before using this
# check. Generator IDs must be paired with plant IDs.
generator_keys <- c("plant_id", "generator_id")
if (anyDuplicated(solar_clean[generator_keys]) > 0 ||
    anyDuplicated(generator_check[generator_keys]) > 0) {
  stop("Repeated generator IDs: review before aggregating capacity.")
}

missing_generator_checks <- anti_join(
  solar_clean, generator_check, by = generator_keys
)
extra_generator_checks <- anti_join(
  generator_check, solar_clean, by = generator_keys
)
if (nrow(missing_generator_checks) > 0 || nrow(extra_generator_checks) > 0) {
  stop("Generator worksheets do not describe the same PV units. Review IDs.")
}

# Confirm that both EIA-860 worksheets agree on AC capacity.
capacity_mismatch <- solar_clean %>%
  select(plant_id, generator_id, capacity_mw) %>%
  inner_join(generator_check, by = generator_keys) %>%
  filter(is.na(capacity_check_mw) |
           abs(capacity_mw - capacity_check_mw) > 1e-6)
stopifnot(nrow(capacity_mismatch) == 0)

# Treat unknown change indicators conservatively. Planned future changes
# are not evidence that capacity actually changed in 2025.
capacity_change_plants <- generator_check %>%
  filter(is.na(capacity_change) | capacity_change != "N" |
           (!is.na(change_year) & change_year == study_year)) %>%
  distinct(plant_id)

print(capacity_change_plants)

solar_stable <- solar_clean %>%
  anti_join(capacity_change_plants, by = "plant_id")

# No reported change is not proof of continuous operation: outages,
# unreported changes, or curtailment may still affect annual generation.

# 10. Aggregate generator characteristics to plant level ------------------
# One plant may contain several generators. Generation in EIA-923 is
# reported at plant/technology level, so sum the corresponding AC
# capacities BEFORE joining; otherwise generation can be duplicated.

# A plant is uniform only when all generators have the same known type.
# Explicit mixed indicators take precedence; unknown classifications are
# kept separate rather than treated as a confirmed technology.
classify_plant <- function(types) {
  if ("Mixed" %in% types) {
    return("Mixed")
  }
  if (any(is.na(types) | types == "Unknown")) {
    return("Unknown")
  }
  if (n_distinct(types) > 1) {
    return("Mixed")
  }
  return(first(types))
}

solar_plant <- solar_stable %>%
  group_by(plant_id) %>%
  summarise(
    solar_state = if (n_distinct(state) == 1) first(state) else NA_character_,
    generator_count = n(),
    # Calculate age before capacity_mw is replaced by the plant total.
    plant_age = weighted.mean(generator_age, w = capacity_mw),
    capacity_mw = sum(capacity_mw),
    # Do not sum incomplete DC capacities as if missing generators had 0 MW.
    dc_capacity_mw = if (all(is.finite(dc_capacity_mw) &
                              dc_capacity_mw > 0)) {
      sum(dc_capacity_mw)
    } else {
      NA_real_
    },
    tracking_type = classify_plant(tracking_type),
    panel_material = classify_plant(panel_material),
    .groups = "drop"
  )

# The plant table should contain exactly one record per plant.
stopifnot(!anyDuplicated(solar_plant$plant_id))
stopifnot(isTRUE(all.equal(sum(solar_plant$capacity_mw),
                          sum(solar_stable$capacity_mw))))
print(solar_plant %>% count(tracking_type, panel_material, sort = TRUE),
      n = Inf)

# 11. Prepare one generation record per plant -----------------------------
# These files contain no repeated plant IDs after the PV/SUN filter.
# If a different version contains repeated IDs, inspect and resolve them
# before summing; a duplicate report must not be counted twice.

if (anyDuplicated(generation_clean$plant_id) > 0) {
  stop("Repeated PV generation plant IDs: review before aggregating.")
}
if (anyDuplicated(plant_clean$plant_id) > 0) {
  stop("Repeated IDs in the geography table: review before joining.")
}

month_columns <- paste0("gen_", tolower(month.abb))

generation_plant <- generation_clean %>%
  group_by(plant_id) %>%
  summarise(
    generation_state = first(state),
    census_region = first(census_region),
    reporting_frequency = first(reporting_frequency),
    year = first(year),
    annual_generation_mwh = sum(annual_generation_mwh),
    across(all_of(month_columns), sum),
    generation_records = n(),
    .groups = "drop"
  ) %>%
  mutate(
    months_available = rowSums(across(all_of(month_columns), ~ !is.na(.x))),
    monthly_total_mwh = rowSums(across(all_of(month_columns))),
    generation_difference = annual_generation_mwh - monthly_total_mwh
  )

# sum() preserves NA by default, preventing missing generation from
# being incorrectly converted to zero.
stopifnot(!anyDuplicated(generation_plant$plant_id))

# 12. Join the three primary tables ---------------------------------------
# All three tables now have one row per plant, so plant_id is a
# valid one-to-one join key. Record unmatched IDs before joining.

unmatched_geography <- anti_join(solar_plant, plant_clean, by = "plant_id")
unmatched_generation <- anti_join(solar_plant, generation_plant, by = "plant_id")

solar_with_geography <- solar_plant %>%
  inner_join(plant_clean, by = "plant_id")

solar_joined <- solar_with_geography %>%
  inner_join(generation_plant, by = "plant_id")

stopifnot(!anyDuplicated(solar_joined$plant_id))
stopifnot(nrow(solar_joined) ==
            sum(solar_plant$plant_id %in% plant_clean$plant_id &
                  solar_plant$plant_id %in% generation_plant$plant_id))

join_summary <- tibble(
  step = c("Stage 1 eligible solar plants",
           "After capacity-change exclusions",
           "Matched to plant geography",
           "Matched to both geography and generation"),
  plants = c(n_distinct(solar_clean$plant_id), nrow(solar_plant),
             nrow(solar_with_geography), nrow(solar_joined))
) %>%
  mutate(plants_removed_from_previous_step = c(NA_integer_, -diff(plants)))

print(join_summary)
print(unmatched_geography)
print(unmatched_generation)

# 13. Calculate annual capacity factor and DC/AC ratio --------------------
# Annual capacity factor is the percentage of potential AC electricity
# generation actually delivered, using nameplate MW and calendar hours.
# The denominator assumes constant nameplate capacity during the year.
# This is capacity utilization, not physical panel conversion efficiency.

year_start <- as.Date(paste0(study_year, "-01-01"))
year_end <- as.Date(paste0(study_year + 1, "-01-01"))
annual_hours <- as.numeric(year_end - year_start) * 24

solar_joined <- solar_joined %>%
  mutate(
    capacity_factor = 100 * annual_generation_mwh /
      (capacity_mw * annual_hours),
    dc_ac_ratio = dc_capacity_mw / capacity_mw,
    # Broad bounds are a coordinate quality check, not an exact boundary.
    coordinate_ok = is.finite(latitude) & is.finite(longitude) &
      between(latitude, 24, 50) & between(longitude, -125, -66),
    state_match = !is.na(solar_state) & !is.na(generation_state) &
      state == solar_state & state == generation_state,
    annual_status = case_when(
      !coordinate_ok ~ "Missing or unusual coordinates",
      !state_match ~ "Inconsistent state",
      !is.finite(capacity_factor) ~ "Missing or nonfinite capacity factor",
      capacity_factor < 0 ~ "Negative annual net generation",
      capacity_factor > 100 ~ "Capacity factor above 100 percent",
      TRUE ~ "Eligible"
    ),
    # Screening flags, not official EIA thresholds or automatic exclusions.
    # Zero generation is retained; a high CF or unusual DC/AC ratio
    # merits review and a sensitivity check during statistical analysis.
    zero_generation = !is.na(capacity_factor) & capacity_factor == 0,
    high_capacity_factor = !is.na(capacity_factor) & capacity_factor > 50,
    unusual_dc_ac_ratio = !is.finite(dc_ac_ratio) |
      dc_ac_ratio < 0.5 | dc_ac_ratio > 3
  )

print(solar_joined %>% count(annual_status))

annual_quality_review <- solar_joined %>%
  filter(annual_status != "Eligible" | zero_generation |
           high_capacity_factor | unusual_dc_ac_ratio) %>%
  select(plant_id, plant_name, state, tracking_type, panel_material,
         annual_generation_mwh, capacity_mw, capacity_factor, dc_ac_ratio,
         annual_status, zero_generation, high_capacity_factor,
         unusual_dc_ac_ratio)

# solar_final is the broad annual dataset: one row per eligible plant.
# Unusual observations remain available in solar_joined for audit.
solar_final <- solar_joined %>%
  filter(annual_status == "Eligible")

# solar_analysis is the proposed main comparison of the two prevalent
# tracking systems and two prevalent materials. Other types are preserved
# in solar_final for descriptions and potential supplementary comparisons.
solar_analysis <- solar_final %>%
  filter(tracking_type %in% c("Fixed tilt", "Single-axis"),
         panel_material %in% c("Crystalline silicon", "Cadmium telluride"))

print(summary(solar_final %>%
                select(capacity_factor, capacity_mw, dc_ac_ratio, plant_age)))
print(annual_quality_review, n = 20)
print(solar_analysis %>% count(tracking_type, panel_material, sort = TRUE))

# 14. Prepare monthly capacity factors (secondary analysis) ----------------
# The supplied EIA-923 layout explicitly identifies M as monthly reporting;
# AM is not defined there. Use only confirmed monthly reporters for the
# seasonal comparison, without claiming AM records are inaccurate.
# Require 12 reported months and agreement with annual generation within
# 1 MWh (a project screening choice). Do not fill missing months with zero.

monthly_candidates <- solar_final %>%
  filter(reporting_frequency == "M", months_available == 12,
         is.finite(generation_difference), abs(generation_difference) <= 1)

# Calculate calendar hours: February has fewer hours than other months.
month_starts <- seq(year_start, year_end, by = "month")
month_lookup <- tibble(
  month_code = month_columns,
  month = factor(month.abb, levels = month.abb),
  hours_in_month = as.numeric(diff(month_starts)) * 24
)

solar_monthly_review <- monthly_candidates %>%
  select(plant_id, state, census_region, latitude, longitude,
         tracking_type, panel_material, capacity_mw, all_of(month_columns)) %>%
  pivot_longer(
    cols = all_of(month_columns),
    names_to = "month_code",
    values_to = "monthly_generation_mwh"
  ) %>%
  left_join(month_lookup, by = "month_code") %>%
  mutate(monthly_cf = 100 * monthly_generation_mwh /
           (capacity_mw * hours_in_month))

# Use all 12 months of each plant or none, so the set of plants does not
# vary seasonally. Exclude plants with invalid monthly CF, but preserve
# them in the review table. A negative net value can be a real observation;
# it is excluded here only for the conventional utilization comparison.
monthly_flagged_plants <- solar_monthly_review %>%
  filter(!is.finite(monthly_cf) | monthly_cf < 0 | monthly_cf > 100) %>%
  distinct(plant_id)

solar_monthly <- solar_monthly_review %>%
  anti_join(monthly_flagged_plants, by = "plant_id") %>%
  select(-month_code) %>%
  arrange(plant_id, month)

# Match the annual study's main technology comparison for seasonal EDA.
solar_monthly_analysis <- solar_monthly %>%
  semi_join(solar_analysis, by = "plant_id")

stopifnot(!anyDuplicated(solar_monthly[c("plant_id", "month")]))
stopifnot(all((solar_monthly %>% count(plant_id))$n == 12))

monthly_summary <- tibble(
  step = c("Annual eligible plants", "Confirmed monthly reporters",
           "12 months and annual total reconciled", "Valid monthly CF"),
  plants = c(nrow(solar_final),
             sum(solar_final$reporting_frequency == "M", na.rm = TRUE),
             nrow(monthly_candidates), n_distinct(solar_monthly$plant_id))
)
print(monthly_summary)

# 15. Final sample counts and data outputs ---------------------------------
# Independent checks of the supplied workbooks predict these plant counts:
# 6,572 stage 1 -> 6,567 after capacity-change check -> 6,421 matched
# -> 6,420 eligible annual -> 6,133 main technology comparison.
# Monthly dataset: 950 eligible plants, 11,400 plant-month rows.
# R may differ if the source file versions or cleaning choices change.

analysis_summary <- tibble(
  dataset = c("solar_plant", "solar_joined", "solar_final", "solar_analysis",
              "solar_monthly", "solar_monthly_analysis"),
  rows = c(nrow(solar_plant), nrow(solar_joined), nrow(solar_final),
           nrow(solar_analysis), nrow(solar_monthly), nrow(solar_monthly_analysis)),
  plants = c(nrow(solar_plant), nrow(solar_joined), nrow(solar_final),
             nrow(solar_analysis), n_distinct(solar_monthly$plant_id),
             n_distinct(solar_monthly_analysis$plant_id))
)
print(analysis_summary)

final_missing <- missing_summary(solar_analysis)
print(final_missing, n = Inf)

# Save the analytical tables and compact audit summaries to disk.
# Disabling this switch still leaves all data frames available in R.
export_analysis <- TRUE

if (export_analysis) {
  dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
  write.csv(solar_final, "data/processed/solar_final.csv", row.names = FALSE)
  write.csv(solar_analysis, "data/processed/solar_analysis.csv", row.names = FALSE)
  write.csv(solar_monthly, "data/processed/solar_monthly.csv", row.names = FALSE)
  write.csv(solar_monthly_analysis, "data/processed/solar_monthly_analysis.csv",
            row.names = FALSE)
  write.csv(analysis_summary, "data/processed/analysis_summary.csv", row.names = FALSE)
  write.csv(join_summary, "data/processed/join_summary.csv", row.names = FALSE)
  write.csv(monthly_summary, "data/processed/monthly_summary.csv", row.names = FALSE)
  write.csv(annual_quality_review, "data/processed/annual_quality_review.csv",
            row.names = FALSE)
  write.csv(capacity_change_plants, "data/processed/capacity_change_plants.csv",
            row.names = FALSE)
  write.csv(unmatched_generation, "data/processed/unmatched_generation.csv",
            row.names = FALSE)
  write.csv(unmatched_geography, "data/processed/unmatched_geography.csv",
            row.names = FALSE)
}

# =========================================================================
# STAGE 3. EXPLORATORY DATA ANALYSIS AND VISUALIZATION
# =========================================================================
# The main annual comparison uses solar_analysis: fixed tilt and single-
# axis tracking, with crystalline silicon or CdTe panels. The geographic,
# technology, and latitude plots all use this same sample.
# The monthly plot uses solar_monthly_analysis, a smaller balanced sample.
# These descriptions are unadjusted relationships, not causal effects.
# Independent workbook checks predict 6,133 annual plants and 887
# monthly-analysis plants (166 fixed tilt, 721 single-axis).
# Expected mean CF by material and tracking (percentage):
# Crystalline silicon: fixed tilt 16.85, single-axis 21.59.
# Cadmium telluride: fixed tilt 19.89, single-axis 23.24.

# 16. Prepare plotting data and descriptive summaries ---------------------
tracking_levels <- c("Fixed tilt", "Single-axis")
material_levels <- c("Crystalline silicon", "Cadmium telluride")

# Keep the original analytical tables unchanged. Factor levels set the
# order of groups in plots and can later be used as model reference levels.
solar_eda <- solar_analysis %>%
  mutate(
    tracking_type = factor(tracking_type, levels = tracking_levels),
    panel_material = factor(panel_material, levels = material_levels)
  )

monthly_eda <- solar_monthly_analysis %>%
  mutate(
    tracking_type = factor(tracking_type, levels = tracking_levels),
    panel_material = factor(panel_material, levels = material_levels),
    month = factor(as.character(month), levels = month.abb)
  )

# Describe the numerical variables that will appear in the regression.
# Capacity factor is stored on the 0-100 percentage scale (not 0-1).
descriptive_summary <- solar_eda %>%
  select(capacity_factor, capacity_mw, dc_ac_ratio, plant_age,
         latitude, longitude, annual_generation_mwh) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  mutate(value = if_else(is.finite(value), value, NA_real_)) %>%
  group_by(variable) %>%
  summarise(
    n = sum(!is.na(value)),
    missing = sum(is.na(value)),
    mean = mean(value, na.rm = TRUE),
    median = median(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    minimum = min(value, na.rm = TRUE),
    maximum = max(value, na.rm = TRUE),
    .groups = "drop"
  )

# Each plant contributes equally to the ordinary mean; the capacity-
# weighted mean describes the utilization of the combined MW capacity.
# Keep the two measures separate when interpreting results.
technology_summary <- solar_eda %>%
  group_by(tracking_type, panel_material) %>%
  summarise(
    plants = n(),
    total_capacity_mw = sum(capacity_mw),
    total_generation_mwh = sum(annual_generation_mwh),
    mean_cf = mean(capacity_factor),
    median_cf = median(capacity_factor),
    sd_cf = sd(capacity_factor),
    q1_cf = quantile(capacity_factor, 0.25),
    q3_cf = quantile(capacity_factor, 0.75),
    capacity_weighted_cf = weighted.mean(capacity_factor, capacity_mw),
    .groups = "drop"
  )

# Use state and the EIA-reported Census Region field for additional
# geographic summaries. Small groups can be unstable; retain counts.
state_tracking_summary <- solar_eda %>%
  group_by(state, tracking_type) %>%
  summarise(
    plants = n(),
    mean_cf = mean(capacity_factor),
    median_cf = median(capacity_factor),
    total_capacity_mw = sum(capacity_mw),
    capacity_weighted_cf = weighted.mean(capacity_factor, capacity_mw),
    .groups = "drop"
  ) %>%
  arrange(state, tracking_type)

region_tracking_summary <- solar_eda %>%
  group_by(census_region, tracking_type) %>%
  summarise(
    plants = n(),
    mean_cf = mean(capacity_factor),
    median_cf = median(capacity_factor),
    .groups = "drop"
  ) %>%
  arrange(census_region, tracking_type)

# Round only the console displays. Export numerical results at full precision.
print(descriptive_summary %>% mutate(across(where(is.numeric), ~ round(.x, 2))),
      n = Inf)
print(technology_summary %>% mutate(across(where(is.numeric), ~ round(.x, 2))),
      n = Inf)
print(state_tracking_summary, n = 20)
print(region_tracking_summary, n = Inf)

# Check unusual but retained values in the main sample before plotting or
# modeling. They will be considered in Stage 4 sensitivity analysis.
eda_quality_review <- solar_eda %>%
  filter(zero_generation | high_capacity_factor | unusual_dc_ac_ratio) %>%
  select(plant_id, plant_name, state, tracking_type, panel_material,
         capacity_mw, capacity_factor, dc_ac_ratio,
         zero_generation, high_capacity_factor, unusual_dc_ac_ratio)
print(eda_quality_review, n = 20)

# 17. Shared graph formatting --------------------------------------------
# Consistent colors help identify each technology across figures.
tracking_colors <- c("Fixed tilt" = "#B97818", "Single-axis" = "#167D9A")

# A compact and readable theme suitable for the six-page report.
solar_theme <- theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    plot.subtitle = element_text(size = 9.5, color = "grey30"),
    plot.caption = element_text(size = 8, hjust = 0, color = "grey30"),
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 9),
    plot.margin = margin(6, 8, 8, 8)
  )

# 18. Figure 1: Geographic distribution of annual capacity factor ---------
# Plot the actual EIA longitude and latitude coordinates. Both tracking
# panels use the same geographic extent and the same capacity factor
# color scale. The 50% display cap keeps rare high values from dominating
# the palette; the underlying capacity factors are not altered.
# A coordinate map requires no additional boundary dataset. The fixed
# aspect ratio approximates geographic proportions at 37 degrees N.

solar_map_data <- solar_eda %>%
  mutate(map_cf = pmin(capacity_factor, 50))

fig_map <- ggplot(solar_map_data, aes(x = longitude, y = latitude, color = map_cf)) +
  geom_point(size = 0.85, alpha = 0.80) +
  facet_wrap(~ tracking_type, nrow = 1) +
  coord_fixed(
    ratio = 1 / cos(37 * pi / 180),
    xlim = c(-125, -66), ylim = c(24, 50), expand = FALSE
  ) +
  scale_x_continuous(breaks = c(-120, -105, -90, -75)) +
  scale_y_continuous(breaks = c(25, 35, 45)) +
  scale_color_viridis_c(
    option = "D", limits = c(0, 50),
    breaks = c(0, 10, 20, 30, 40, 50),
    labels = c("0", "10", "20", "30", "40", "50+"),
    name = "Annual CF (%)"
  ) +
  labs(
    title = "Geographic variation in photovoltaic performance",
    subtitle = paste(format(nrow(solar_eda), big.mark = ","),
                     "plants | contiguous United States, 2025"),
    x = "Longitude (degrees west; negative)",
    y = "Latitude (degrees north)",
    caption = "Each point is a plant. Color is capped at 50%; actual values are retained."
  ) +
  solar_theme +
  theme(
    panel.grid.major = element_line(color = "grey90", linewidth = 0.25),
    legend.key.width = grid::unit(1.2, "cm")
  )

print(fig_map)

# 19. Figure 2: Annual capacity factor by tracking and panel material -----
# Boxplots show medians, quartiles, and variation among plants. Individual
# outlying observations remain visible; they are not automatically deleted.
# Put the sample size above each group for context.

box_labels <- technology_summary %>%
  mutate(
    label_y = max(solar_eda$capacity_factor) + 3,
    sample_label = paste0("n = ", format(plants, big.mark = ",", trim = TRUE))
  )

fig_technology <- ggplot(
  solar_eda,
  aes(x = tracking_type, y = capacity_factor, fill = tracking_type)
) +
  geom_boxplot(
    width = 0.58, alpha = 0.80, color = "grey25",
    outlier.size = 0.8, outlier.alpha = 0.45
  ) +
  geom_text(
    data = box_labels,
    aes(x = tracking_type, y = label_y, label = sample_label),
    inherit.aes = FALSE, size = 3.1, color = "grey25"
  ) +
  facet_wrap(~ panel_material, nrow = 1) +
  scale_fill_manual(values = tracking_colors, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.07))) +
  labs(
    title = "Solar performance by tracking system and panel material",
    x = NULL,
    y = "Annual AC capacity factor (%)",
    caption = "Boxes show the median and interquartile range; each plant has equal weight."
  ) +
  solar_theme

print(fig_technology)

# 20. Figure 3: Latitude and annual capacity factor -----------------------
# Points show individual plants. Separate linear trend lines describe
# the unadjusted latitude relationship for each tracking category.
# These are descriptive trends, not causal estimates or the final model.
# A transparent point layer reduces overplotting.

fig_latitude <- ggplot(
  solar_eda,
  aes(x = latitude, y = capacity_factor, color = tracking_type)
) +
  geom_point(size = 0.8, alpha = 0.16) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 1) +
  scale_color_manual(values = tracking_colors, name = "Tracking system") +
  labs(
    title = "Latitude and photovoltaic capacity utilization",
    x = "Latitude (degrees north)",
    y = "Annual AC capacity factor (%)",
    caption = "Lines are unadjusted linear trends; panel material and other factors are not controlled."
  ) +
  solar_theme +
  guides(color = guide_legend(override.aes = list(alpha = 1, size = 2)))

print(fig_latitude)

# Optional numerical summary of the descriptive latitude relationship.
# The slope is in capacity-factor percentage points per degree latitude.
# No p-values or adjusted results are interpreted at this stage.
latitude_summary <- solar_eda %>%
  group_by(tracking_type) %>%
  summarise(
    plants = n(),
    correlation = cor(latitude, capacity_factor),
    slope_pp_per_degree = unname(coef(lm(capacity_factor ~ latitude))[2]),
    .groups = "drop"
  )
print(latitude_summary)

# 21. Figure 4 (optional): Seasonal pattern by tracking type ---------------
# The monthly data are a smaller set of confirmed monthly reporters.
# Every included plant contributes all 12 months. The line shows the
# ordinary mean of plant-level monthly capacity factors, not total MWh,
# so different month lengths and plant sizes are accounted for.

monthly_performance_summary <- monthly_eda %>%
  group_by(month, tracking_type) %>%
  summarise(
    plants = n_distinct(plant_id),
    mean_monthly_cf = mean(monthly_cf),
    median_monthly_cf = median(monthly_cf),
    capacity_weighted_cf = weighted.mean(monthly_cf, capacity_mw),
    .groups = "drop"
  )

# Verify each tracking group has the same set size in every month.
monthly_counts_check <- monthly_performance_summary %>%
  group_by(tracking_type) %>%
  summarise(number_of_months = n(), distinct_sample_sizes = n_distinct(plants),
            .groups = "drop")
stopifnot(all(monthly_counts_check$number_of_months == 12),
          all(monthly_counts_check$distinct_sample_sizes == 1))

monthly_group_counts <- monthly_eda %>%
  distinct(plant_id, tracking_type) %>%
  count(tracking_type, name = "plants")
print(monthly_group_counts)
print(monthly_performance_summary, n = Inf)

fig_seasonal <- ggplot(
  monthly_performance_summary,
  aes(x = month, y = mean_monthly_cf,
      color = tracking_type, group = tracking_type)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  scale_color_manual(values = tracking_colors, name = "Tracking system") +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.08))) +
  labs(
    title = "Seasonal patterns in photovoltaic performance",
    subtitle = paste(format(n_distinct(monthly_eda$plant_id), big.mark = ","),
                     "plants with complete confirmed monthly reports"),
    x = NULL,
    y = "Mean monthly AC capacity factor (%)",
    caption = "Each plant has equal weight. The monthly sample differs from the annual sample."
  ) +
  solar_theme

print(fig_seasonal)

# 22. Save the figures and EDA summaries ----------------------------------
# These figures are intended for the report at approximately 7 inches
# wide. Export PNGs at 300 dpi. Figures 1-3 are the core report visuals;
# Figure 4 is optional if it fits within the six-page limit.

export_eda <- TRUE

if (export_eda) {
  dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
  dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

  ggsave("outputs/figures/figure_1_geographic_performance.png",
         plot = fig_map, width = 7.2, height = 3.5, units = "in", dpi = 300,
         bg = "white")
  ggsave("outputs/figures/figure_2_tracking_and_material.png",
         plot = fig_technology, width = 7.2, height = 3.6, units = "in",
         dpi = 300, bg = "white")
  ggsave("outputs/figures/figure_3_latitude_performance.png",
         plot = fig_latitude, width = 7.2, height = 3.4, units = "in",
         dpi = 300, bg = "white")
  ggsave("outputs/figures/figure_4_seasonal_performance.png",
         plot = fig_seasonal, width = 7.2, height = 3.2, units = "in",
         dpi = 300, bg = "white")

  write.csv(descriptive_summary, "outputs/tables/descriptive_summary.csv",
            row.names = FALSE)
  write.csv(technology_summary, "outputs/tables/technology_summary.csv",
            row.names = FALSE)
  write.csv(state_tracking_summary, "outputs/tables/state_tracking_summary.csv",
            row.names = FALSE)
  write.csv(region_tracking_summary, "outputs/tables/region_tracking_summary.csv",
            row.names = FALSE)
  write.csv(latitude_summary, "outputs/tables/latitude_summary.csv",
            row.names = FALSE)
  write.csv(monthly_performance_summary, "outputs/tables/monthly_performance_summary.csv",
            row.names = FALSE)
  write.csv(eda_quality_review, "outputs/tables/eda_quality_review.csv",
            row.names = FALSE)
}

# =========================================================================
# STAGE 4. STATISTICAL MODELING, DIAGNOSTICS, AND SENSITIVITY ANALYSIS
# =========================================================================
# Outcome: annual AC capacity factor (%).
# Unit of analysis: one photovoltaic power plant.
# Fit ordinary least squares (OLS) models with lm(). Their coefficients
# describe adjusted associations, not causal impacts. Plant-level OLS
# gives every plant equal weight, rather than weighting by MW capacity.
# Independent workbook checks predict N = 6,133 and 48 state clusters.
# Model 3: adjusted R-squared approximately 0.319; RMSE about 4.76 pp.
# Adjusted tracking estimate +2.35 pp; CdTe estimate +0.89 pp.
# These benchmarks are checks, not substitutes for the R results.

if (!requireNamespace("sandwich", quietly = TRUE)) {
  stop("Stage 4 needs the sandwich package. Run install.packages('sandwich').")
}

# 23. Prepare a common regression sample ----------------------------------
# Use complete, finite observations of ALL model predictors before
# fitting any models, so differences in fit do not reflect sample changes.
# The same sample is used for the technology-only and expanded models.

model_data <- solar_eda %>%
  filter(
    !is.na(tracking_type), !is.na(panel_material), !is.na(state),
    is.finite(capacity_factor), is.finite(latitude), is.finite(longitude),
    is.finite(plant_age), is.finite(dc_ac_ratio), dc_ac_ratio > 0,
    is.finite(capacity_mw), capacity_mw > 0
  ) %>%
  mutate(
    # Fixed tilt and crystalline silicon are the reference categories.
    tracking_type = factor(tracking_type, levels = tracking_levels),
    panel_material = factor(panel_material, levels = material_levels),

    # Scale continuous variables to units that are easier to interpret.
    # Center latitude at 37 N, longitude at 95 W, and the DC/AC ratio at
    # 1.2. Centering also makes the interaction coefficient meaningful.
    latitude_10 = (latitude - 37) / 10,
    longitude_10 = (longitude + 95) / 10,
    age_10 = plant_age / 10,
    dc_ac_01 = (dc_ac_ratio - 1.2) / 0.1,
    log10_capacity = log10(capacity_mw)
  )

model_sample_summary <- tibble(
  annual_comparison_plants = nrow(solar_eda),
  complete_case_plants = nrow(model_data),
  excluded_missing_or_invalid = nrow(solar_eda) - nrow(model_data),
  states = n_distinct(model_data$state)
)
print(model_sample_summary)

# 24. Fit the regression models -------------------------------------------
# Model 1: unadjusted for geography and plant characteristics.
# Model 2: add geographic coordinates.
# Model 3 (primary): adjust for technology, geography, age, DC/AC, size.
# Model 4 (optional): does the tracking association change with latitude?

model1 <- lm(
  capacity_factor ~ tracking_type + panel_material,
  data = model_data, na.action = na.fail
)

model2 <- lm(
  capacity_factor ~ tracking_type + panel_material +
    latitude_10 + longitude_10,
  data = model_data, na.action = na.fail
)

model3 <- lm(
  capacity_factor ~ tracking_type + panel_material +
    latitude_10 + longitude_10 + age_10 + dc_ac_01 + log10_capacity,
  data = model_data, na.action = na.fail
)

model4 <- lm(
  capacity_factor ~ tracking_type * latitude_10 + panel_material +
    longitude_10 + age_10 + dc_ac_01 + log10_capacity,
  data = model_data, na.action = na.fail
)

stopifnot(nobs(model1) == nrow(model_data),
          nobs(model2) == nrow(model_data),
          nobs(model3) == nrow(model_data),
          nobs(model4) == nrow(model_data))

# Model 3 is the primary model because it directly addresses the question
# with available control variables and an interpretable additive structure.
# Model 4 is exploratory; its tracking coefficient is the adjusted
# difference at 37 degrees N, and its interaction is the change in that
# difference per 10 degrees of latitude.

# 25. Compare model fit and estimate uncertainty --------------------------
# R-squared and RMSE describe in-sample fit, not performance on unseen data.
# Adjusted R-squared accounts for the additional predictors.

model_fit_summary <- function(fitted_model, label) {
  model_info <- summary(fitted_model)
  tibble(
    model = label,
    plants = nobs(fitted_model),
    r_squared = model_info$r.squared,
    adjusted_r_squared = model_info$adj.r.squared,
    rmse_pp = sqrt(mean(residuals(fitted_model)^2))
  )
}

model_comparison <- bind_rows(
  model_fit_summary(model1, "1: Technology"),
  model_fit_summary(model2, "2: Technology and geography"),
  model_fit_summary(model3, "3: Full additive (primary)"),
  model_fit_summary(model4, "4: Tracking-latitude interaction")
)
print(model_comparison)

# Plants in the same state may experience shared environmental, market,
# or policy conditions, and residual variances may be unequal. Use
# state-clustered standard errors for inference in all four models.
# This leaves OLS coefficient estimates unchanged, but permits correlated
# errors within states and heteroskedasticity. It does not correct omitted
# variables or guarantee spatial independence across state boundaries.
# Requires the sandwich package:
# install.packages("sandwich")

coefficient_table <- function(fitted_model, data, label) {
  stopifnot(nobs(fitted_model) == nrow(data))
  estimates <- coef(fitted_model)
  if (anyNA(estimates)) stop("Model has aliased coefficients; check predictors.")

  robust_cov <- sandwich::vcovCL(fitted_model, cluster = data$state,
                                 type = "HC1", cadjust = TRUE)
  standard_errors <- sqrt(diag(robust_cov))[names(estimates)]

  # Use number of state clusters minus one for t-based uncertainty.
  clusters <- n_distinct(data$state)
  degrees_freedom <- clusters - 1
  critical_value <- qt(0.975, df = degrees_freedom)
  t_statistic <- estimates / standard_errors

  tibble(
    model = label,
    term = names(estimates),
    estimate_pp = unname(estimates),
    std_error = unname(standard_errors),
    conf_low = unname(estimates - critical_value * standard_errors),
    conf_high = unname(estimates + critical_value * standard_errors),
    p_value = unname(2 * pt(-abs(t_statistic), df = degrees_freedom)),
    plants = nobs(fitted_model),
    state_clusters = clusters
  )
}

# Readable labels for the report; all estimates are percentage points.
coefficient_labels <- c(
  "(Intercept)" = "Intercept",
  "tracking_typeSingle-axis" = "Single-axis vs. fixed tilt",
  "panel_materialCadmium telluride" = "CdTe vs. crystalline silicon",
  "latitude_10" = "Latitude (+10 degrees north)",
  "longitude_10" = "Longitude (+10 degrees east)",
  "age_10" = "Plant age (+10 years)",
  "dc_ac_01" = "DC/AC ratio (+0.1)",
  "log10_capacity" = "AC capacity (10-fold increase)",
  "tracking_typeSingle-axis:latitude_10" = "Tracking x latitude (+10 degrees)"
)

all_model_coefficients <- bind_rows(
  coefficient_table(model1, model_data, "1: Technology"),
  coefficient_table(model2, model_data, "2: Technology and geography"),
  coefficient_table(model3, model_data, "3: Full additive (primary)"),
  coefficient_table(model4, model_data, "4: Tracking-latitude interaction")
) %>%
  mutate(predictor = coalesce(unname(coefficient_labels[term]), term))

# This is the main regression table for the report. State-clustered
# confidence intervals are more appropriate than the conventional
# independent-error intervals when there is within-state dependence.
primary_regression_results <- all_model_coefficients %>%
  filter(model == "3: Full additive (primary)") %>%
  select(predictor, term, estimate_pp, std_error, conf_low, conf_high,
         p_value, plants, state_clusters)

print(primary_regression_results, n = Inf)

# Focused interaction result. A CI excluding zero is evidence of a
# different linear latitude association by tracking system under Model 4.
# Do not interpret an inconclusive interval as proof of no interaction.
interaction_result <- all_model_coefficients %>%
  filter(model == "4: Tracking-latitude interaction",
         term == "tracking_typeSingle-axis:latitude_10")
print(interaction_result)

# 26. Diagnose the primary model ------------------------------------------
# Residuals = observed CF minus fitted CF. Inspect the residual-vs-fitted
# plot for curvature and changing spread, and the Q-Q plot for departures
# from the normal approximation. Large OLS samples need not have perfectly
# normal residuals; robust standard errors address unequal error variance
# but do not solve nonlinearity or omitted-variable bias.

model_diagnostics <- model_data %>%
  mutate(
    fitted_cf = fitted(model3),
    residual_pp = residuals(model3),
    standardized_residual = rstandard(model3),
    leverage = hatvalues(model3),
    cooks_distance = cooks.distance(model3),
    influential_flag = cooks_distance > 4 / nrow(model_data),
    high_leverage = leverage > 2 * length(coef(model3)) / nrow(model_data)
  )

# A simple VIF check for the additive model, using indicator columns for
# its two binary categorical predictors. VIF = 1/(1 - auxiliary R-squared).
# Larger values suggest greater collinearity; they are a warning, not an
# automatic reason to remove useful explanatory variables.
predictor_matrix <- model.matrix(model3)[, -1, drop = FALSE]
vif_values <- diag(solve(cor(predictor_matrix)))
model_vif <- tibble(
  term = names(vif_values),
  predictor = coalesce(unname(coefficient_labels[names(vif_values)]),
                       names(vif_values)),
  vif = as.numeric(vif_values)
)
print(model_vif)

# Cook's distance flags possible influence; do not remove plants solely
# because they have unusually large model residuals or influence.
influential_plants <- model_diagnostics %>%
  filter(influential_flag | high_leverage) %>%
  select(plant_id, plant_name, state, tracking_type, panel_material,
         capacity_factor, fitted_cf, residual_pp, leverage, cooks_distance,
         influential_flag, high_leverage) %>%
  arrange(desc(cooks_distance))

# Map residuals and summarize them by state to check broad geographic
# clustering. The state summary is descriptive, not a formal spatial
# autocorrelation test or proof of independent errors.
state_residual_summary <- model_diagnostics %>%
  group_by(state) %>%
  summarise(
    plants = n(),
    mean_residual_pp = mean(residual_pp),
    median_residual_pp = median(residual_pp),
    .groups = "drop"
  ) %>%
  arrange(desc(plants))

# Fraction of residual variation associated with differences between
# state means. This is descriptive and not a causal variance component.
state_residual_fraction <- sum(state_residual_summary$plants *
                                 state_residual_summary$mean_residual_pp^2) /
  sum(model_diagnostics$residual_pp^2)

diagnostic_summary <- tibble(
  metric = c("Plants", "State clusters",
             "Predicted CF below 0 or above 100 percent",
             "Cook's distance above 4/n", "High leverage above 2p/n",
             "Maximum VIF", "Residual variation between state means (percent)"),
  value = c(nrow(model_diagnostics),
            n_distinct(model_diagnostics$state),
            sum(model_diagnostics$fitted_cf < 0 |
                  model_diagnostics$fitted_cf > 100),
            sum(model_diagnostics$influential_flag),
            sum(model_diagnostics$high_leverage),
            max(model_vif$vif),
            100 * state_residual_fraction)
)
print(diagnostic_summary)
print(head(influential_plants, 10))
print(state_residual_summary, n = 15)

# Figure 5: standard model diagnostics in one compact panel.
# Figure 5 is drawn with the base R plot.lm function.
draw_model_diagnostics <- function() {
  old_par <- par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.5, 1))
  on.exit(par(old_par))
  plot(model3, which = c(1, 2), id.n = 0,
       pch = 16, cex = 0.45,
       col = grDevices::adjustcolor("#167D9A", alpha.f = 0.35))
}

draw_model_diagnostics()

# Figure 6 (optional): geographic residuals using the same coordinate
# approach as Figure 1. Clip only the color scale at the 95th percentile
# of absolute residual magnitude, not the data used in the model.
residual_color_limit <- as.numeric(quantile(abs(model_diagnostics$residual_pp), 0.95))

residual_map_data <- model_diagnostics %>%
  mutate(display_residual = pmax(-residual_color_limit,
                                pmin(residual_color_limit, residual_pp)))

fig_residual_map <- ggplot(
  residual_map_data,
  aes(x = longitude, y = latitude, color = display_residual)
) +
  geom_point(size = 0.85, alpha = 0.78) +
  coord_fixed(ratio = 1 / cos(37 * pi / 180),
              xlim = c(-125, -66), ylim = c(24, 50), expand = FALSE) +
  scale_x_continuous(breaks = c(-120, -105, -90, -75)) +
  scale_y_continuous(breaks = c(25, 35, 45)) +
  scale_color_gradient2(low = "#246F9C", mid = "grey90", high = "#BC4F37",
                        midpoint = 0,
                        limits = c(-residual_color_limit, residual_color_limit),
                        name = "Residual (pp)") +
  labs(
    title = "Geographic distribution of primary-model residuals",
    x = "Longitude (degrees west; negative)", y = "Latitude (degrees north)",
    caption = paste0("Blue: model overpredicts; red: model underpredicts. ",
                     "Colors capped at +/- ", round(residual_color_limit, 1),
                     " pp.")
  ) +
  solar_theme

print(fig_residual_map)

# Figure 7 (optional alternative to the report regression table):
# adjusted coefficients and 95% state-clustered confidence intervals.
coefficient_plot_data <- primary_regression_results %>%
  filter(term != "(Intercept)") %>%
  mutate(predictor = factor(predictor, levels = rev(predictor)))

fig_coefficients <- ggplot(coefficient_plot_data, aes(y = predictor)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_segment(aes(x = conf_low, xend = conf_high, yend = predictor),
               color = "#167D9A", linewidth = 0.8) +
  geom_point(aes(x = estimate_pp), color = "#167D9A", size = 2.5) +
  labs(
    title = "Adjusted associations with annual solar performance",
    subtitle = paste(format(nrow(model_data), big.mark = ","),
                     "plants | 95% state-clustered confidence intervals"),
    x = "Change in capacity factor (percentage points)", y = NULL,
    caption = "Model 3: adjusted for all displayed characteristics. Associations are not causal."
  ) +
  solar_theme +
  theme(panel.grid.major.y = element_blank())

print(fig_coefficients)

# 27. Sensitivity analyses ------------------------------------------------
# A. Refit the primary model after excluding checks defined in Stage 2:
#    zero generation, annual CF > 50%, or DC/AC outside [0.5, 3].
# These are conservative review thresholds, not official EIA standards.
# The observations remain in the primary model; a flagged value is not
# necessarily an error. Compare technology coefficients, not significance
# labels alone, to assess sensitivity.

sensitivity_data <- model_data %>%
  filter(!zero_generation, !high_capacity_factor, !unusual_dc_ac_ratio)

model_sensitivity <- lm(
  formula(model3), data = sensitivity_data, na.action = na.fail
)

# B. Replace the linear latitude/longitude terms with state indicators.
# This alternative accounts for shared, time-invariant state differences
# more flexibly, but no longer estimates direct coordinate slopes.
# It also cannot account for geographic variation within each state.
model_state <- lm(
  capacity_factor ~ tracking_type + panel_material + factor(state) +
    age_10 + dc_ac_01 + log10_capacity,
  data = model_data, na.action = na.fail
)

sensitivity_results <- bind_rows(
  coefficient_table(model3, model_data, "Primary: all eligible plants"),
  coefficient_table(model_sensitivity, sensitivity_data, "Exclude flagged values"),
  coefficient_table(model_state, model_data, "Alternative: state indicators")
) %>%
  # Keep technology, coordinate, and facility coefficients, but not state
  # indicator effects or the intercept. State model has no coordinate slopes.
  filter(term %in% c("tracking_typeSingle-axis",
                     "panel_materialCadmium telluride", "latitude_10",
                     "longitude_10", "age_10", "dc_ac_01", "log10_capacity")) %>%
  mutate(predictor = unname(coefficient_labels[term])) %>%
  select(model, predictor, estimate_pp, conf_low, conf_high, p_value,
         plants, state_clusters)

sensitivity_fit_summary <- bind_rows(
  model_fit_summary(model3, "Primary: all eligible plants"),
  model_fit_summary(model_sensitivity, "Exclude flagged values"),
  model_fit_summary(model_state, "Alternative: state indicators")
)

print(sensitivity_results, n = Inf)
print(sensitivity_fit_summary)
cat("Plants excluded in data-quality sensitivity analysis:",
    nrow(model_data) - nrow(sensitivity_data), "\n")

# 28. Export regression tables and diagnostic figures ----------------------
# For the six-page report, prioritize the primary regression table and a
# compact diagnostic panel. Use the additional figures/tables only if
# they contribute directly to the interpretation.

export_model <- TRUE

if (export_model) {
  dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
  dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

  png("outputs/figures/figure_5_model_diagnostics.png",
      width = 7.2, height = 3.3, units = "in", res = 300, bg = "white")
  draw_model_diagnostics()
  dev.off()

  ggsave("outputs/figures/figure_6_residual_map.png",
         plot = fig_residual_map, width = 7.2, height = 3.5,
         units = "in", dpi = 300, bg = "white")
  ggsave("outputs/figures/figure_7_regression_coefficients.png",
         plot = fig_coefficients, width = 7.2, height = 3.5,
         units = "in", dpi = 300, bg = "white")

  write.csv(model_sample_summary, "outputs/tables/model_sample_summary.csv",
            row.names = FALSE)
  write.csv(model_comparison, "outputs/tables/model_comparison.csv",
            row.names = FALSE)
  write.csv(primary_regression_results, "outputs/tables/primary_regression_results.csv",
            row.names = FALSE)
  write.csv(all_model_coefficients, "outputs/tables/all_model_coefficients.csv",
            row.names = FALSE)
  write.csv(interaction_result, "outputs/tables/interaction_result.csv",
            row.names = FALSE)
  write.csv(model_vif, "outputs/tables/model_vif.csv", row.names = FALSE)
  write.csv(diagnostic_summary, "outputs/tables/diagnostic_summary.csv",
            row.names = FALSE)
  write.csv(state_residual_summary, "outputs/tables/state_residual_summary.csv",
            row.names = FALSE)
  write.csv(influential_plants, "outputs/tables/influential_plants.csv",
            row.names = FALSE)
  write.csv(sensitivity_results, "outputs/tables/sensitivity_results.csv",
            row.names = FALSE)
  write.csv(sensitivity_fit_summary, "outputs/tables/sensitivity_fit_summary.csv",
            row.names = FALSE)
}

# END OF STAGE 4 -----------------------------------------------------------
# Stage 5: interpret figures and model estimates in the six-page Quarto
# report. State limitations: one year, observational design, no direct
# irradiance/weather data, approximated capacity history, potential
# residual spatial dependence, and the distinction between capacity
# utilization and panel conversion/economic efficiency.
