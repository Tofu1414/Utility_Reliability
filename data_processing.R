library(tidyverse)
library(readxl)
library(janitor)
library(sf)
library(gt)
library(fixest)
library(modelsummary)
library(dplyr)
library(purrr)
library(readxl)
library(sf)
library(stringr)

# Years of analysis

years <- 2014:2025

# ------------------------------------------------------------------------------
# Dynamic Pricing
# ------------------------------------------------------------------------------

dynamic_pricing <- purrr::map(years, \(yr) {
  
  file <- Sys.glob(sprintf("Dynamic_Pricing_%d.xls*", yr))
  
  # Verify that exactly one file exists for each year
  if (length(file) != 1) {
    stop(sprintf("Expected one file for %d; found %d", yr, length(file)))
  }
  
  # Read the second and third header rows
  headers <- readxl::read_excel(
    path = file,
    skip = 1,
    n_max = 2,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  )
  
  # Construct column names
  column_names <- headers %>%
    t() %>%
    as_tibble(.name_repair = "minimal") %>%
    set_names(c("category", "variable")) %>%
    fill(category, .direction = "down") %>%
    mutate(
      name = if_else(
        is.na(category),
        variable,
        paste(category, variable, sep = "_")
      )
    ) %>%
    pull(name) %>%
    make_clean_names()
  
  # Import data using the constructed column names
  readxl::read_excel(
    path = file,
    skip = 3,
    col_names = column_names,
    col_types = "text",
    na = c("N/A", ".")
  ) %>%
    mutate(
      source_year = yr,
      data_year = as.integer(data_year),
      utility_number = as.integer(utility_number),
      across(contains("customers"), as.numeric)
    ) %>%
    filter(data_year == yr)
  
}) %>%
  purrr::list_rbind()


# Exclude withheld utilities

dynamic_pricing <- dynamic_pricing %>%
  filter(utility_number != 88888)
  
  # Convert program indicators to numeric
dynamic_pricing <- dynamic_pricing %>%
  mutate(
    across(
      matches("^(time_of_use_pricing|real_time_pricing|variable_peak_pricing|critical_peak_pricing|critical_peak_rebate)_"),
      ~ case_when(
        .x == "Y" ~ 1L,
        .x == "N" ~ 0L,
        TRUE ~ NA_integer_
      )
    )
  ) 
  
  # Harmonize reporting convention beginning in 2020
dynamic_pricing <- dynamic_pricing %>%
  mutate(
    across(
      matches("^(time_of_use_pricing|real_time_pricing|variable_peak_pricing|critical_peak_pricing|critical_peak_rebate)_"),
      ~ case_when(
        data_year >= 2020 &
          is.na(short_form) &
          is.na(.x) ~ 0L,
        TRUE ~ .x
      )
    )
  ) 

# create unique identifier
dynamic_pricing <- dynamic_pricing %>%
  mutate(utility_state_id = paste(utility_number, state, sep = "_"))
  

# Aggregate across balancing authorities
dynamic_pricing <- dynamic_pricing %>%
  group_by(data_year, utility_state_id) %>%
  summarise(
    across(
      contains("customers"),
      ~ if (all(is.na(.x))) {
        NA_real_
      } else {
        sum(.x, na.rm = TRUE)
      }
    ),
    across(
      matches("^(time_of_use_pricing|real_time_pricing|variable_peak_pricing|critical_peak_pricing|critical_peak_rebate)_"),
      ~ if (all(is.na(.x))) {
        NA_integer_
      } else {
        max(.x, na.rm = TRUE)
      }
    ),
    across(
      everything(),
      first
    ),
    .groups = "drop"
  ) %>%

# Remove balancing authority information
select(-contains("balancing_authority"))


# TVR construction

dynamic_pricing <- dynamic_pricing %>%
  mutate(
    tvr_residential = as.integer(
      if_any(
        ends_with("_residential") & !contains("customers"),
        ~ .x == 1
      )
    ),
    tvr_commercial = as.integer(
      if_any(
        ends_with("_commercial") & !contains("customers"),
        ~ .x == 1
      )
    ),
    tvr_industrial = as.integer(
      if_any(
        ends_with("_industrial") & !contains("customers"),
        ~ .x == 1
      )
    ),
    tvr_transportation = as.integer(
      if_any(
        ends_with("_transportation") & !contains("customers"),
        ~ .x == 1
      )
    )
  )


# ------------------------------------------------------------------------------
# Reliability 
# ------------------------------------------------------------------------------
reliability_names <- c(
  "data_year",
  "utility_number",
  "utility_name",
  "state",
  "ownership",
  "saidi_with_med",
  "saifi_with_med",
  "caidi_with_med",
  "saidi_without_med",
  "saifi_without_med",
  "caidi_without_med",
  "saidi_with_med_minus_los",
  "saifi_with_med_minus_los",
  "caidi_with_med_minus_los",
  "number_of_customers",
  "highest_dist_voltage",
  "outages_recorded_automatically"
)

reliability <- map(years, \(yr) {
  
  file <- sprintf("Reliability_%d.xlsx", yr)
  
  # Determine number of header rows
  header_rows <- if_else(yr >= 2021, 3L, 2L)
  
  # Account for the extra column in 2019
  column_names <- if (yr == 2019) {
    append(reliability_names, "short_form", after = 5)
  } else {
    reliability_names
  }
  
  # Define column types
  column_types <- if_else(
    column_names %in% c(
      "data_year",
      "utility_name",
      "state",
      "ownership",
      "short_form",
      "outages_recorded_automatically"
    ),
    "text",
    "numeric"
  )
  
  # Import utility characteristics and IEEE metrics
  read_excel(
    file,
    range = cell_limits(
      c(header_rows + 1, 1),
      c(NA, length(column_names))
    ),
    col_names = column_names,
    col_types = column_types,
    na = c("N/A", ".")
  ) %>%
    filter(str_detect(str_trim(data_year), "^\\d{4}$")) %>%
    mutate(data_year = as.integer(data_year)) %>%
    select(-any_of("short_form"))
  
}) %>%
  list_rbind()


# drop rows without the data
reliability <- reliability %>%
  drop_na(saifi_with_med)

# create unique identifier
reliability <- reliability %>%
  mutate(utility_state_id = paste(utility_number, state, sep = "_"))

# ==============================================================================
# Sales Data
# ==============================================================================

sales_names <- c(
  "data_year",
  "utility_number",
  "utility_name",
  "part",
  "service_type",
  "data_type",
  "state",
  "ownership",
  "ba_code",
  "residential_revenue",
  "residential_sales",
  "residential_customers",
  "commercial_revenue",
  "commercial_sales",
  "commercial_customers",
  "industrial_revenue",
  "industrial_sales",
  "industrial_customers",
  "transportation_revenue",
  "transportation_sales",
  "transportation_customers",
  "total_revenue",
  "total_sales",
  "total_customers"
)

sales <- map(years, \(yr) {
  
  # Account for historical file extensions
  extension <- if_else(yr <= 2014, "xls", "xlsx")
  
  file <- sprintf("Sales_Ult_Cust_%d.%s", yr, extension)
  
  # Account for additional column in 2019
  column_names <- if (yr == 2019) {
    append(sales_names, "short_form", after = 9)
  } else {
    sales_names
  }
  
  # Standardize column types
  column_types <- if_else(
    column_names %in% c(
      "data_year",
      "utility_name",
      "part",
      "service_type",
      "data_type",
      "state",
      "ownership",
      "ba_code",
      "short_form"
    ),
    "text",
    "numeric"
  )
  
  # Import and clean annual data
  read_excel(
    file,
    range = cell_limits(
      c(4, 1),
      c(NA, length(column_names))
    ),
    col_names = column_names,
    col_types = column_types,
    na = c("N/A", ".")
  ) %>%
    filter(str_trim(data_year) == as.character(yr)) %>%
    mutate(data_year = as.integer(data_year)) %>%
    select(-any_of("short_form"))
  
}) %>%
  list_rbind() 

# create unique identifier
sales <- sales %>%
  mutate(utility_state_id = paste(utility_number, state, sep = "_"))


# Aggregate Sales Data

sales <- sales %>%
  
  # Include bundled and delivery-only service
  filter(
    part %in% c("A", "C"),
    !utility_number %in% c(88888, 99999)
  ) %>%
  
  # Aggregate across reporting parts and balancing authorities
  group_by(data_year, utility_state_id) %>%
  summarise(
    utility_name = first(utility_name),
    across(
      matches("_(revenue|sales|customers)$"),
      ~ {
        if (all(is.na(.x))) {
          NA_real_
        } else {
          sum(.x, na.rm = TRUE)
        }
      }
    ),
    .groups = "drop"
  ) 

sales <- sales %>%
  mutate(
    across(
      c(residential_customers,
        commercial_customers,
        industrial_customers,
        transportation_customers),
      ~ replace_na(.x, 0)
    )
  )

# ==============================================================================
# Make data set
# ==============================================================================

join_keys <- c("data_year", "utility_state_id")

# Merge with dynamic pricing

data <- reliability %>%
  inner_join(
    dynamic_pricing %>%
      select(-any_of(c("ba_code", "utility_name"))),
    by = join_keys
  ) %>%
  
  # Merge with sales
  
  inner_join(
    sales %>%
      select(-utility_name),
    by = join_keys
  ) 

# clean names data"

data <- data %>%
  mutate(
    utility_name = utility_name %>%
      str_to_upper() %>%
      str_replace_all("&", " AND ") %>%
      str_replace_all("\\bCO\\b", " COMPANY ") %>%
      str_replace_all("\\bLT\\b", " LIGHT ") %>%
      str_replace_all("\\bELEC\\b", " ELECTRIC ") %>%
      str_replace_all("\\bPWR\\b", " POWER ") %>%
      str_replace_all("\\bASSN\\b", " ASSOCIATION ") %>%
      str_replace_all("\\bASSOC\\b", " ASSOCIATION ") %>%
      str_replace_all("\\bCOOP\\b", " COOPERATIVE ") %>%
      str_replace_all("\\bCORP\\b", " CORPORATION ") %>%
      str_replace_all("\\bLLC\\b", " ") %>%
      str_replace_all("\\bINC\\b", " ") %>%
      str_replace_all("[,.]", " ") %>%
      str_squish()
  )

data <- data %>%
  rename(
    utility_number = utility_number.x,
    state = state.x
  ) %>%
  select(
    -utility_number.y,
    -state.y
  )
################################################################################
# GIS Data
################################################################################

# Utility service territory preparation and geographic coverage audit
# Purpose: construct reusable utility-state-year service territory areas.
# Prerequisites: the analytical data object `data`, the vector `years` for
# merger imports must be loaded. The name-cleaning helper is defined below.
# Run from the directory containing the EIA workbooks and GIS shapefile.
# The state boundary download requires internet access unless cached.

library(dplyr)
library(purrr)
library(readxl)
library(sf)
library(stringr)

# Define the reusable name-cleaning helper before the merger audit.
clean_utility_name <- function(x) {
  x %>%
    str_to_upper() %>%
    str_replace_all("&", " AND ") %>%
    str_replace_all("\\bCO\\b", " COMPANY ") %>%
    str_replace_all("\\bLT\\b", " LIGHT ") %>%
    str_replace_all("\\bELEC\\b", " ELECTRIC ") %>%
    str_replace_all("\\bPWR\\b", " POWER ") %>%
    str_replace_all("\\bASSN\\b", " ASSOCIATION ") %>%
    str_replace_all("\\bASSOC\\b", " ASSOCIATION ") %>%
    str_replace_all("\\bCOOP\\b", " COOPERATIVE ") %>%
    str_replace_all("\\bCORP\\b", " CORPORATION ") %>%
    str_replace_all("\\bLLC\\b", " ") %>%
    str_replace_all("\\bINC\\b", " ") %>%
    str_replace_all("[,.]", " ") %>%
    str_squish()
}

# 1. Import EIA merger records ------------------------------------------------
# Stack annual files; preserve text fields during import and standardize IDs.
years <- 2014:2025
mergers <- map(years, \(yr) {
  
  read_excel(
    sprintf("Mergers_%d.xlsx", yr),
    na = c("N/A", ".", "n/a"),
    col_types = "text"
  ) %>%
    janitor::clean_names()
  
}) %>%
  list_rbind() %>%
  mutate(
    data_year = as.integer(data_year),
    utility_number = as.integer(utility_number)
  )

# 2. Import EIA reporting frame ------------------------------------------------
# Encode Y as short-form reporting (1); all other values become 0.

frame <- map(2016:2025, function(yr) {
  read_excel(sprintf("Frame_%d.xlsx", yr)) %>%
    janitor::clean_names() %>%
    select(utility_number, short_form) %>%
    mutate(
      data_year = yr,
      utility_number = as.integer(utility_number),
      short_form = as.integer(short_form %in% "Y")
    ) %>%
    select(data_year, utility_number, short_form)
}) %>%
  list_rbind()

# 3. Import baseline GIS (2022) ------------------------------------------------
# Use the 2022 inventory as the working baseline, not as proof of exact
# historical polygon boundaries.

territories_2022 <- st_read("electric-retail-service-territories.shp") %>%
  janitor::clean_names() %>%
  mutate(source_id = as.character(source_id), data_year = 2022L)

# 4. Investigate discontinued analytical observations --------------------------

#classification of Discontinued Utility Reliability Reporting and GIS Treatment

# Identify utilities that disappeared from the analytical dataset

utilities_stopped <- data %>%
  distinct(utility_number, utility_name, state, data_year) %>%
  arrange(data_year) %>%
  group_by(utility_number, state) %>%
  summarise(
    utility_name = last(utility_name),
    first_year = min(data_year),
    last_year = max(data_year),
    .groups = "drop"
  ) %>%
  filter(last_year < max(data$data_year)) %>%
  arrange(last_year, utility_number)

# Classify reporting changes using EIA Frame data

utilities_stopped <- utilities_stopped %>%
  mutate(next_year = last_year + 1L) %>%
  left_join(
    frame %>%
      rename(short_form_before = short_form),
    by = c(
      "utility_number",
      "last_year" = "data_year"
    )
  ) %>%
  left_join(
    frame %>%
      rename(short_form_after = short_form),
    by = c(
      "utility_number",
      "next_year" = "data_year"
    )
  ) %>%
  mutate(
    status = case_when(
      short_form_before == 0 & short_form_after == 1 ~
        "Transitioned to short form",
      short_form_before == 1 & short_form_after == 1 ~
        "Continued short form",
      last_year < min(frame$data_year) |
        next_year > max(frame$data_year) ~
        "Insufficient frame data",
      is.na(short_form_after) ~
        "Absent from frame",
      short_form_after == 0 ~
        "Continued long form",
      short_form_after == 1 ~
        "Short form - transition unconfirmed",
      TRUE ~ "Unexplained"
    ),
    
    # Check whether the utility identifier exists in the baseline inventory.
    present_in_gis = as.character(utility_number) %in% territories_2022$source_id,
    
    # Screen for merger activity
    
    merger_match =
      utility_number %in% mergers$utility_number |
      clean_utility_name(utility_name) %in%
      clean_utility_name(mergers$merge_company) |
      clean_utility_name(utility_name) %in%
      clean_utility_name(mergers$new_parent),
    
    # Document findings from manual merger and GIS investigation
    # NorthWestern Energy (12825) and Norris Public Power (13664)
    # retained their GIS territories and had no recorded mergers
    # coinciding with their disappearance from data.
    
    justification = case_when(
      status == "Transitioned to short form" ~
        "Changed reporting classification but retained EIA identifier.",
      
      status == "Continued short form" ~
        "Retained EIA identifier and short-form status despite analytical exclusion.",
      
      status == "Continued long form" &
        utility_number %in% c(12825, 13664) ~
        "Retained EIA identifier and GIS territory; recorded mergers did not coincide with disappearance.",
      
      status == "Continued long form" & !merger_match ~
        "Retained long-form status with no identified merger match.",
      
      status == "Absent from frame" &
        utility_number %in% c(
          20455, 13119, 599, 7801, 14557,
          12390, 14711, 14716, 20387
        ) ~
        "Manual investigation identified consolidation into a successor utility.",
      
      TRUE ~
        "Insufficient evidence to determine geographic treatment."
    ),
    
    # Assign geographic treatment
    
    gis_action = case_when(
      status %in% c(
        "Transitioned to short form",
        "Continued short form"
      ) ~ "Retain",
      
      status == "Continued long form" &
        (!merger_match |
           utility_number %in% c(12825, 13664)) ~
        "Retain",
      
      status == "Absent from frame" &
        utility_number %in% c(
          20455, 13119, 599, 7801, 14557,
          12390, 14711, 14716, 20387
        ) ~ "Reconstruct",
      
      TRUE ~ "Investigate"
    )
  )

# Initial reconstruction candidates are refined below using baseline presence.

# 5. Validate baseline and classify reconstruction ------------------------------
# Document consolidations preceding the 2022 GIS baseline

historical_mergers <- tibble::tribble(
  ~utility_number, ~successor, ~transition_year, ~verification,
  20455, "NSTAR Electric Company", 2018L, "EIA Merger Data",
  13119, "Middle Tennessee Electric", 2020L, "Municipal Records",
  599, "Chugach Electric Association", 2020L, "EIA Merger Data",
  7801, "Florida Power & Light", 2022L, "SEC Filings"
)

# Validate baseline GIS presence and classify reconstruction needs

utilities_stopped <- utilities_stopped %>%
  mutate(
    expected_in_gis = case_when(
      gis_action == "Reconstruct" ~ last_year >= 2022,
      gis_action == "Retain" ~ TRUE,
      TRUE ~ NA
    ),
    
    consistent_with_baseline =
      present_in_gis == expected_in_gis,
    
    gis_action = case_when(
      gis_action == "Reconstruct" &
        present_in_gis &
        consistent_with_baseline ~
        "Forward reconstruction",
      
      gis_action == "Reconstruct" &
        !present_in_gis &
        consistent_with_baseline &
        utility_number %in% historical_mergers$utility_number ~
        "Backward reconstruction",
      
      gis_action == "Reconstruct" ~ "Investigate",
      
      TRUE ~ gis_action
    ),
    
    justification = case_when(
      gis_action == "Forward reconstruction" ~
        "Post-baseline consolidation; predecessor polygons available.",
      
      gis_action == "Backward reconstruction" ~
        "Consolidation by 2022 verified; predecessor polygons unavailable.",
      
      TRUE ~ justification
    )
  )

# Isolate utilities requiring territory reconstruction

utilities_to_merge <- utilities_stopped %>%
  filter(
    gis_action %in% c(
      "Forward reconstruction",
      "Backward reconstruction"
    )
  )

# 6. Produce methodological audit table -----------------------------------------
# Expanded justifications are for display only; the underlying audit is unchanged.
gis_audit_table <- utilities_stopped %>%
  mutate(
    justification = case_when(
      status == "Transitioned to short form" ~
        "Transition to reduced reporting requirements likely explains the loss of analytical data. Utility identifier and GIS record retained.",
      
      status == "Continued short form" ~
        "Continued reduced reporting requirements may explain the absence of analytical data. Utility identifier and GIS record retained.",
      
      status == "Continued long form" & !merger_match ~
        "Continued long-form reporting suggests missing reliability, dynamic pricing, or sales data rather than utility consolidation. No merger match identified.",
      
      status == "Continued long form" &
        utility_number %in% c(12825, 13664) ~
        "Recorded mergers did not coincide with analytical disappearance. Missing analytical data may explain exclusion.",
      
      gis_action == "Forward reconstruction" ~
        "Post-baseline consolidation documented in EIA merger records. Predecessor polygons available.",
      
      gis_action == "Backward reconstruction" ~
        "Consolidation by 2022 confirmed through EIA merger records (2) or external research (2). Historical predecessor polygons unavailable.",
      
      TRUE ~ justification
    )
  ) %>%
  group_by(status, justification, gis_action) %>%
  summarise(
    n = n(),
    gis_present = sum(present_in_gis),
    gis_absent = sum(!present_in_gis),
    .groups = "drop"
  ) %>%
  mutate(percentage = n / sum(n)) %>%
  arrange(desc(n)) %>%
  select(
    status, n, percentage,
    gis_present, gis_absent,
    justification, gis_action
  ) %>%
  gt::gt() %>%
  gt::cols_label(
    status = "Reporting Status",
    n = "N",
    percentage = "%",
    gis_present = "Yes",
    gis_absent = "No",
    justification = "Justification",
    gis_action = "GIS Treatment"
  ) %>%
  gt::tab_spanner(
    label = "In 2022 GIS",
    columns = c(gis_present, gis_absent)
  ) %>%
  gt::fmt_percent(
    columns = percentage,
    decimals = 1
  ) %>%
  gt::tab_footnote(
    footnote = gt::md(paste0(
      "External verification: ",
      "[City of Murfreesboro, FY 2021 Annual Comprehensive Financial Report]",
      "(https://www.murfreesborotn.gov/ArchiveCenter/ViewFile/Item/2676), ",
      "documenting the sale of Murfreesboro Electric to Middle Tennessee Electric ",
      "on July 1, 2020; ",
      "[NextEra Energy, 2021 Form 10-K]",
      "(https://www.sec.gov/Archives/edgar/data/37634/000075330822000014/nee-20211231.htm), ",
      "documenting the Gulf Power merger and subsequent consolidation ",
      "with Florida Power & Light effective January 1, 2022."
    )),
    locations = gt::cells_body(
      columns = justification,
      rows = gis_action == "Backward reconstruction"
    )
  ) %>%
  gt::cols_width(
    status ~ gt::pct(20),
    n ~ gt::pct(5),
    percentage ~ gt::pct(7),
    gis_present ~ gt::pct(6),
    gis_absent ~ gt::pct(6),
    justification ~ gt::pct(40),
    gis_action ~ gt::pct(16)
  ) %>%
  gt::cols_align(
    align = "center",
    columns = c(
      n, percentage, gis_present,
      gis_absent, gis_action
    )
  ) %>%
  gt::cols_align(
    align = "left",
    columns = c(status, justification)
  ) %>%
  gt::tab_style(
    style = gt::cell_text(
      whitespace = "normal",
      v_align = "middle"
    ),
    locations = gt::cells_body(
      columns = c(status, justification, gis_action)
    )
  ) %>%
  gt::tab_options(
    table.width = gt::pct(100),
    table.layout = "fixed",
    table.font.size = gt::px(11),
    data_row.padding = gt::px(5),
    column_labels.padding = gt::px(4),
    row_group.padding = gt::px(4),
    heading.padding = gt::px(4),
    footnotes.font.size = gt::px(9),
    footnotes.padding = gt::px(3),
    table_body.hlines.style = "none"
  )

# 7. Construct annual GIS inventories ------------------------------------------
# Backward years use baseline geometry proxies, excluding consolidated
# successor territories where historical boundaries cannot be recovered.
# Forward years union known predecessor polygons and otherwise carry geometry
# forward. These are approximations, not independently observed annual maps.

# 2022-------------------------------------------------------------------------
# baseline, already imported

# 2021-------------------------------------------------------------------------

# Exclude FPL's consolidated service territory because
# the historical Gulf Power boundary cannot be recovered

territories_2021 <- territories_2022 %>%
  mutate(source_id = as.character(source_id)) %>%
  filter(source_id != "6452") %>%
  mutate(data_year = 2021L)

# 2020 -------------------------------------------------------------------------

# Exclude Chugach Electric's consolidated service territory
# because its pre-merger boundaries cannot be recovered

territories_2020 <- territories_2021 %>%
  filter(source_id != "3522") %>%
  mutate(data_year = 2020L)

# 2019 -------------------------------------------------------------------------

# Exclude the designated Middle Tennessee successor; historical boundaries
# are unavailable. Verify source ID 12470 against the EIA records.
territories_2019 <- territories_2020 %>%
  filter(source_id != "12470") %>%
  mutate(data_year = 2019L)

# 2018-------------------------------------------------------------------------

# Carry backward 2019 service territories

territories_2018 <- territories_2019 %>%
  mutate(data_year = 2018L)

# 2017-------------------------------------------------------------------------
# Exclude NSTAR's consolidated service territory
# because its pre-merger boundaries cannot be recovered

territories_2017 <- territories_2018 %>%
  filter(source_id != "54913") %>%
  mutate(data_year = 2017L)

# 2016-------------------------------------------------------------------------
# Carry backward 2017 service territories

territories_2016 <- territories_2017 %>%
  mutate(data_year = 2016L)

# 2015 -------------------------------------------------------------------------
# Carry backward 2016 service territories

territories_2015 <- territories_2016 %>%
  mutate(data_year = 2015L)

# 2014 -------------------------------------------------------------------------
territories_2014 <- territories_2015 %>%
  mutate(data_year = 2014L)

# 2023 -------------------------------------------------------------------------

# Identify predecessor utilities

predecessors_2023 <- c("11693", "14557")

# Confirm both predecessor polygons are available

stopifnot(
  all(predecessors_2023 %in% 
        as.character(territories_2022$source_id))
)

# Reconstruct MPD Electric Cooperative service territory

mpd_2023 <- territories_2022 %>%
  filter(as.character(source_id) %in% predecessors_2023) %>%
  st_make_valid() %>%
  summarise(
    geometry = st_union(geometry)
  ) %>%
  mutate(
    source_id = "66073",
    name = "MPD ELECTRIC COOPERATIVE",
    state = "SC"
  )

# Create 2023 GIS dataset

territories_2023 <- territories_2022 %>%
  mutate(source_id = as.character(source_id)) %>%
  filter(!source_id %in% predecessors_2023) %>%
  bind_rows(mpd_2023) %>%
  mutate(data_year = 2023L)

# 2024--------------------------------------------------------------------------

# Identify predecessor utilities

predecessors_2024 <- c("12390", "14711", "14716", "20387")

# Confirm all predecessor polygons are available

stopifnot(
  all(predecessors_2024 %in%
        as.character(territories_2023$source_id))
)

# Reconstruct FirstEnergy Pennsylvania service territory

firstenergy_2024 <- territories_2023 %>%
  filter(as.character(source_id) %in% predecessors_2024) %>%
  st_make_valid() %>%
  summarise(
    geometry = st_union(geometry)
  ) %>%
  mutate(
    source_id = "66101",
    name = "FIRSTENERGY PENNSYLVANIA ELECTRIC CO",
    state = "PA"
  )

# Create 2024 GIS dataset

territories_2024 <- territories_2023 %>%
  filter(!source_id %in% predecessors_2024) %>%
  bind_rows(firstenergy_2024) %>%
  mutate(data_year = 2024L)

# 2025--------------------------------------------------------------------------
territories_2025 <- territories_2024 %>%
  mutate(data_year = 2025L)

# 2026 -------------------------------------------------------------------------

territories_2026 <- territories_2025 %>%
  mutate(data_year = 2026L)

# 8. Stack annual GIS inventories ----------------------------------------------

territories <- bind_rows(
  territories_2014,
  territories_2015,
  territories_2016,
  territories_2017,
  territories_2018,
  territories_2019,
  territories_2020,
  territories_2021,
  territories_2022,
  territories_2023,
  territories_2024,
  territories_2025,
  territories_2026
) %>%
  arrange(data_year, source_id) %>%
  rename(utility_number = source_id) %>%
  mutate(utility_number = as.numeric(utility_number))

# 9. Prepare state boundaries and service territories ---------------------------
# Use a common equal-area CRS (EPSG:9311) for area calculations.
# The GIS state attribute is not necessarily the geographic service state.
states <- tigris::states(
  cb = TRUE,
  year = 2022
) %>%
  select(STUSPS) %>%
  rename(state = STUSPS) %>%
  st_transform(9311) %>%
  st_make_valid()

# retain only relevant utilities

territories <- territories %>%
  filter(utility_number %in% data$utility_number) %>%
  rename(gis_state = state) %>%
  st_transform(9311) %>%
  st_make_valid()

# 10. Intersect service territories with state boundaries ----------------------
# Dissolve polygon pieces within each utility-state-year before measuring area.
# Convert square metres to square kilometres and discard zero-area results.

territories_final <- territories %>%
  st_intersection(states) %>%
  st_collection_extract("POLYGON") %>%
  group_by(utility_number, state, data_year) %>%
  summarise(
    geometry = st_union(geometry),
    .groups = "drop"
  ) %>%
  mutate(
    area_km2 = as.numeric(st_area(geometry)) / 1e6
  ) %>%
  filter(area_km2 > 0)

# 11. Audit geographic coverage ------------------------------------------------
# Identify analytical records without a matching utility-state-year polygon. 

unmatched_territories <- data %>%
  distinct(utility_number, utility_name, state, data_year) %>%
  anti_join(
    territories_final %>%
      st_drop_geometry(),
    by = c("utility_number", "state", "data_year")
  ) %>%
  group_by(utility_number, state) %>%
  summarise(
    utility_name = last(utility_name),
    first_year = min(data_year),
    last_year = max(data_year),
    n_observations = n(),
    .groups = "drop"
  )

# verify that the geographic join keys are unique

duplicate_territories <- territories_final %>%
  st_drop_geometry() %>%
  count(utility_number, state, data_year) %>%
  filter(n > 1)

stopifnot(nrow(duplicate_territories) == 0)

# 12. Flag unreliable geographic measurements ----------------------------------
# Preserve geometries and analytical observations, but set suspect areas to NA.
# These five utility-state combinations were flagged in the coverage review.

unreliable_territories <- tibble::tribble(
  ~utility_number, ~state,
  5860,  "MO",
  9324,  "MI",
  10000, "MO",
  10171, "VA",
  12341, "SD"
) %>%
  mutate(
    gis_exclusion = "Suspected incomplete geographic coverage"
  )

territories_final <- territories_final %>%
  left_join(
    unreliable_territories,
    by = c("utility_number", "state")
  ) %>%
  mutate(
    area_km2 = if_else(
      !is.na(gis_exclusion),
      NA_real_,
      area_km2
    )
  )

# 13. Save reusable GIS output -------------------------------------------------
# Save before joining so statistical analysis can be rerun independently.
saveRDS(territories_final, "territories_final.rds")
saveRDS(utilities_stopped, "utilities_stopped.rds")
print(gis_audit_table)
print(unmatched_territories, n = Inf)

# 14. Join geographic data and check coverage -----------------------------------
# This section can be moved to the statistical analysis script.
# Remove previously joined GIS columns so this section can be rerun safely.
data <- data %>%
  select(-any_of(c("area_km2", "gis_exclusion", "customer_density")))
original_n <- nrow(data)

data <- data %>%
  left_join(
    territories_final %>%
      st_drop_geometry() %>%
      select(
        utility_number,
        state,
        data_year,
        area_km2,
        gis_exclusion
      ),
    by = c("utility_number", "state", "data_year"),
    relationship = "many-to-one"
  ) %>%
  mutate(
    customer_density = number_of_customers / area_km2
  )

# Confirm that no analytical observations were added or removed

stopifnot(nrow(data) == original_n)

coverage_summary <- data %>%
  summarise(
    total_observations = n(),
    valid_area = sum(!is.na(area_km2)),
    missing_area = sum(is.na(area_km2)),
    flagged_area = sum(!is.na(gis_exclusion)),
    valid_density = sum(is.finite(customer_density)),
    coverage_pct = 100 * mean(is.finite(customer_density))
  )

print(coverage_summary)

################################################################################
# Finish Setting Up Dataset
################################################################################


# Import cleaned GIS data
territories_final <- readRDS("territories_final.rds")


# Join GIS data and calculate customer density
# Import cleaned GIS data
territories_final <- readRDS("territories_final.rds")

# Join GIS data and calculate customer density
data <- data %>%
  select(-any_of(c("area_km2", "gis_exclusion", "customer_density"))) %>%
  left_join(
    territories_final %>%
      sf::st_drop_geometry() %>%
      mutate(utility_state_id = paste(utility_number, state, sep = "_")) %>%
      select(
        utility_state_id,
        data_year,
        area_km2,
        gis_exclusion
      ),
    by = c("utility_state_id", "data_year"),
    relationship = "many-to-one"
  ) %>%
  mutate(
    customer_density = number_of_customers / area_km2
  )


# ==============================================================================
# Make TVR index
# ==============================================================================

data <- data %>%
  mutate(
    prop_res_sales = residential_sales / total_sales,
    prop_com_sales = commercial_sales / total_sales,
    prop_ind_sales = industrial_sales / total_sales,
    prop_trans_sales = transportation_sales / total_sales,
    
    prop_res_enroll = if_else(
      residential_customers == 0, 0,
      100 * customers_enrolled_residential / residential_customers
    ),
    
    prop_com_enroll = if_else(
      commercial_customers == 0, 0,
      100 * customers_enrolled_commercial / commercial_customers
    ),
    
    prop_ind_enroll = if_else(
      industrial_customers == 0, 0,
      100 * customers_enrolled_industrial / industrial_customers
    ),
    
    prop_trans_enroll = if_else(
      transportation_customers == 0, 0,
      100 * customers_enrolled_transportation / transportation_customers
    ),
    
    index = rowSums(
      cbind(
        prop_res_sales * prop_res_enroll,
        prop_com_sales * prop_com_enroll,
        prop_ind_sales * prop_ind_enroll,
        prop_trans_sales * prop_trans_enroll
      ),
      na.rm = TRUE
    )
  )

# ------------------------------------------------------------------------------
# filtered data set for analysis
# ------------------------------------------------------------------------------

# Recalculate critical peak indicator

est_data <- data %>%
  mutate(
    crt_peak = as.integer(
      if_any(
        starts_with("critical_peak"),
        ~ .x %in% c("Y", "1")
      )
    )
  )

est_data <- est_data %>%
  filter(
    ownership %in% c(
      "Investor Owned",
      "Cooperative",
      "Municipal"
    )
  ) %>%
  mutate(
    ownership = factor(
      ownership,
      levels = c(
        "Investor Owned",
        "Cooperative",
        "Municipal"
      )
    )
  )

est_data <- est_data %>%
  filter(index <= 101) %>%
  filter(!is.na(saifi_without_med))

est_data <- est_data %>%
  mutate(
    total_sales = total_sales / 1e6,
    ownership = relevel(
      factor(ownership),
      ref = "Investor Owned"),
    customer_density = (total_customers / area_km2) / 1000)

# save

saveRDS(territories_final, "territories_final.rds")
saveRDS(est_data, "est_data.rds")
