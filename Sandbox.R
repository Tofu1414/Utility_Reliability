library(tidyverse)
library(broom)
library(readxl)
library(janitor)
library(statebins)
library(gridExtra)

# ==============================================================================
# Read in and clean sheets
# ==============================================================================

# Distribution Systems ---------------------------------------------------------

# ------------------------------------------------------------------------------
# Dynamic Pricing 
# ------------------------------------------------------------------------------

# get data 

dynamic_pricing <- read_excel(
  "Dynamic_Pricing_2024.xlsx",
  skip = 2,
  na = c("N/A", ".")
) %>%
  as_tibble()

# clean data
dynamic_pricing <- dynamic_pricing %>%
  janitor::clean_names() %>%
  mutate(
    state = as_factor(state),
    ba_code = as_factor(ba_code)
  ) %>%
  rename_with(~ paste0("time_customers_", .), .cols = 7:10) %>%
  rename_with(~ paste0("tou_", .), .cols = 11:15) %>%
  rename_with(~ paste0("rt_peak_", .), .cols = 16:19) %>%
  rename_with(~ paste0("var_peak_", .), .cols = 20:23) %>%
  rename_with(~ paste0("critical_peak_", .), .cols = 24:27) %>%
  rename_with(~ paste0("critical_peak_rebate_", .), .cols = 28:31) %>%
  rename_with(~ stringr::str_replace(.x, "_\\d+$", "")) %>%
  mutate(
    across(
      7:31,
      ~ case_when(
        as.character(.x) == "Y" ~ 1,
        as.character(.x) == "N" ~ 0,
        is.na(.x) ~ 0,
        TRUE ~ suppressWarnings(as.numeric(as.character(.x)))
      )
    )
  )

# exclude withheld utilities

dynamic_pricing <- dynamic_pricing %>%
  filter(utility_number != 88888)

# add BAs together

dynamic_pricing <- dynamic_pricing %>%
  group_by(utility_number, state) %>%
  summarise(
    across(contains("customers"), ~ sum(.x, na.rm = TRUE)),
    across(
      -c(contains("customers")),
      first
    ),
    .groups = "drop"
  )
  

# create binary column that shows whether the utility has a TVR or not
dynamic_pricing <- dynamic_pricing %>%
  mutate(tvr_residential = as.integer(if_any(contains("residential"), ~ .x == 1)),
         tvr_commercial = as.integer(if_any(contains("commercial"), ~ .x == 1)),
         tvr_industrial = as.integer(if_any(contains("industrial"), ~ .x == 1)),
         tvr_transportation = as.integer(if_any(contains("transportation"), ~ .x == 1))
  )

# proportion of utilities offering TVRs

tvr_summary <- dynamic_pricing %>%
  select(tvr_residential, tvr_commercial, tvr_industrial, tvr_transportation) %>%
  summarize(tvr_residential = mean(tvr_residential),
            tvr_commercial = mean(tvr_commercial),
            tvr_industrial = mean(tvr_industrial),
            tvr_transportation = mean(tvr_transportation))
tvr_summary

tvr_long <- dynamic_pricing %>%
  pivot_longer(
    cols = contains("tvr"),
    names_to = "type",
    values_to = "offers"
  )

# bar chart
tvr_prop <- tvr_long %>%
  group_by(type) %>%
  summarise(offers = mean(offers, na.rm = TRUE)) %>%
  ggplot(aes(x = type, y = offers)) +
  geom_col(color = "black",
           fill = "lightblue") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Program Type",
    y = "Percent Offers Time Varying Rates",
    title = "Proportion of Utilities Offering Each Program Type"
  ) +
  scale_x_discrete(labels = c(
    "tvr_commercial" = "TVR Commerial",
    "tvr_industrial" = "TVR Industrial",
    "tvr_residential" = "TVR Residential",
    "tvr_transportation" = "TVR Transportation")) +
  theme_classic()
tvr_prop


# ------------------------------------------------------------------------------
# Reliability 
# ------------------------------------------------------------------------------

reliability <- read_excel(
  "Reliability_2024.xlsx",
  skip = 2,
  na = c("N/A", ".")
) %>%
  select(1:5, 6:7, 9:10) %>%
  set_names(c(
    "year",
    "utility_number",
    "utility_name",
    "state",
    "ownership",
    "saidi_with_med",
    "saifi_with_med",
    "saidi_without_med",
    "saifi_without_med"
  ))

# drop rows without the data
reliability <- reliability %>%
  drop_na(saifi_with_med)

# plot SAIFI

hist_SAIFI = reliability %>%
  ggplot(aes(x = saifi_with_med)) +
  geom_histogram(
    color = "black",
    fill = "lightblue"
  ) + 
  labs(x = "SAIFI" , y = "Count", title = "SAIFI Distribution")+
  theme_classic()
hist_SAIFI

# Service Territory ------------------------------------------------------------

library(sf)

territories <- st_read(
  "electric-retail-service-territories.gpkg"
)

# sales ------------------------------------------------------------------------


sales <- as_tibble(read_excel("Sales_Ult_Cust_2024.xlsx",
                              skip = 2,
                              na = c("N/A", "."))) %>%
  select(1:3, 7,9:24) %>%
  mutate(State = as_factor(State), `BA Code` = as_factor(`BA Code`))

# clean up names
sales <- sales %>% 
  janitor::clean_names() %>%
  rename_with(~ paste('residential', .x, sep = '_'), .cols = 6:8) %>%
  rename_with(~ paste('commercial', .x, sep = '_'), .cols = 9:11) %>%
  rename_with(~ paste('industrial', .x, sep = '_'), .cols = 12:14) %>%
  rename_with(~ paste('transportation', .x, sep = '_'), .cols = 15:17) %>%
  rename_with(~ paste('total', .x, sep = '_'), .cols = 18:20)

sales <- sales %>% 
  rename_with(
    ~ stringr::str_replace(.x, "_.*", "_revenue"), 
    .cols = matches("_(thousand_dollars|dollars)") 
  ) %>%
  rename_with(
    ~ stringr::str_replace(.x, "_.*", "_sales"), 
    .cols = matches("megawatthours")
  ) %>%
  rename_with(
    ~ stringr::str_replace(.x, "_.*", "_customers"), 
    .cols = matches("count")
  ) 

# exclude withheld utilities

sales <- sales %>%
  filter(utility_number != 88888)

# add BAs together

sales <- sales %>%
  group_by(utility_number, state, ba_code) %>%
  summarise(
    across(where(is.numeric) & !all_of(names(sales)[1]),
           ~ sum(.x, na.rm = TRUE)),
    across(!where(is.numeric) | all_of(names(sales)[1]),
           first),
    .groups = "drop"
  )

# demand response --------------------------------------------------------------

demand_response <- as_tibble(read_excel("Demand_response_2024.xlsx",
                                        skip = 2,
                                        na = c("N/A", ".")) %>%
                               select(-c(1, 35))) %>%
  janitor::clean_names() %>%
  mutate(state = as_factor(state), ba_code = as_factor(ba_code)) %>%
  rename_with(~paste0('customers_', .), .cols = 5:9) %>%
  rename_with(~paste0('mw_savings_', .), .cols = 10:14) %>%
  rename_with(~paste0('potential_peak_savings_', .), .cols = 15:19) %>%
  rename_with(~paste0('actual_peak_savings_', .), .cols = 20:24) %>%
  rename_with(~paste0('peak_incentives_', .), .cols = 25:29) %>%
  rename_with(~ stringr::str_replace(.x, "_\\d+$", ""))

# ------------------------------------------------------------------------------
# Distribution Systems
# ------------------------------------------------------------------------------




# ==============================================================================
# Make data set
# ==============================================================================

data <- left_join(reliability,
              dynamic_pricing %>% select(-8),
              by = c("utility_number", "state"))

# ensure dataset has entries for all observations

data <- data %>%
  filter(!if_all(34:37, is.na))

# merge with sales

data <- left_join(data,
                  sales %>% select(-c(3,19:20)),
                  by = c("utility_number", "state"))

# create index variables

data <- data %>%
  mutate(
    prop_res_sales = residential_sales / total_sales,
    prop_com_sales = commercial_sales / total_sales,
    prop_ind_sales = industrial_sales / total_sales,
    prop_trans_sales = transportation_sales / total_sales,
    
    prop_res_enroll = if_else(
      residential_customers == 0, 0,
      100 * time_customers_residential / residential_customers
    ),
    prop_com_enroll = if_else(
      commercial_customers == 0, 0,
      100 * time_customers_commercial / commercial_customers
    ),
    prop_ind_enroll = if_else(
      industrial_customers == 0, 0,
      100 * time_customers_industrial / industrial_customers
    ),
    prop_trans_enroll = if_else(
      transportation_customers == 0, 0,
      100 * time_customers_transportation / transportation_customers
    )
  ) %>%
  mutate(
    index = round(
      prop_res_sales * prop_res_enroll +
        prop_com_sales * prop_com_enroll +
        prop_ind_sales * prop_ind_enroll +
        prop_trans_sales * prop_trans_enroll,
      2
    )
  )

# explore dataset

freq_data <- data %>%
  group_by(ownership) %>%
  summarise(
    count = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(count))

hist_freq = data %>%
  ggplot(aes(x = ownership)) +
  geom_bar(
    color = "black",
    fill = "lightblue"
  ) + 
  labs(x = "Ownership" , y = "Count", title = "Ownership Distribution")+
  theme_classic()
hist_freq

# SAIFI reg scatterplot

index_SAIFI_scatter <- data %>%
  ggplot(aes(x = index, y = saifi_without_med)) +
  geom_point(aes(color = as_factor(ownership)), alpha = 0.5) +
  geom_smooth(
    method = "lm",
    formula = y ~ x + I(x^2),
    se = TRUE
  ) +
  labs(
    title = "TVR Enrollment and Grid Reliability",
    x = "Sales-Weighted TVR Enrollment Index",
    y = "SAIFI (Interruptions per Customer)",
    color = "Utility Ownership"
  ) +
  theme_classic()

index_SAIFI_scatter

# SAIFI scatter

index_SAIFI_scatter <- data %>%
  filter(as_factor(ownership) != "State") %>%
  ggplot(aes(x = index, y = saifi_without_med)) +
  geom_point(alpha = 0.5, color = "steelblue", size = 2) +
  facet_wrap(
    ~ as_factor(ownership),
    ncol = 2,
    axes = "all",
    axis.labels = "all"
  ) +
  labs(
    title = "TVR Enrollment and Grid Reliability by Utility Ownership",
    x = "Sales-Weighted TVR Enrollment Index",
    y = "SAIFI (Interruptions per Customer)"
  ) +
  theme_classic(base_size = 14) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(face = "bold"),
    panel.spacing = unit(1.5, "lines")
  )

index_SAIFI_scatter


library(gt)

table1 <- data %>%
  select(
    index,
    saifi_without_med,
    total_customers
  ) %>%
  summarise(
    across(
      everything(),
      list(
        N = ~sum(!is.na(.x)),
        Mean = ~mean(.x, na.rm = TRUE),
        SD = ~sd(.x, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE),
        Min = ~min(.x, na.rm = TRUE),
        Max = ~max(.x, na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("Variable", ".value"),
    names_pattern = "^(.*)_(N|Mean|SD|Median|Min|Max)$"
  ) %>%
  gt() %>%
  tab_header(
    title = "Table 1. Descriptive Statistics",
    subtitle = "Utility-Level Electricity Reliability and TVR Enrollment"
  ) %>%
  fmt_number(
    columns = c(Mean, SD, Median, Min, Max),
    decimals = 2
  ) %>%
  cols_label(
    Variable = "Variable",
    N = "N",
    Mean = "Mean",
    SD = "SD",
    Median = "Median",
    Min = "Minimum",
    Max = "Maximum"
  ) %>%
  opt_row_striping()

table1

