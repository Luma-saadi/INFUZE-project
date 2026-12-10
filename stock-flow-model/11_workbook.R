# ============================================================================
# 11_workbook.R  (FENCE 6 - the workbook build)
# ----------------------------------------------------------------------------
# Reads the checkpoints saved by 04-08, applies the mileage patches
#   (BEV/HEV/PHEV patch v3, HEV tail, PHEV fill, DfT NRTP 22 Core calibration),
#   adds type-approval CO2 (TA_CO2_g_km), writes UK_Fleet_Model_Outputs sheets and
#   Fleet_Composition_Full.csv.gz (the input to the Python LCA), then origin figures,
#   sensitivity analysis and the 2019->2024 back-test.
# Can run on its own after 00_setup.R, provided the .rds checkpoints exist.
# Needs DVLA_collapsed_v3.rds (with column Mileage_Source) from the mileage step.
# ============================================================================

#===================================
#FENCE 6 — The Workbook Build Fence
#==================================
# rm(list = ls())  removed: keeps base_dir/data_dir/out_dir from 00_setup.R
gc()

library(tidyverse); library(openxlsx); library(data.table)

# out_dir and data_dir are set in 00_setup.R (run it first)

retirement_avg        <- readRDS(file.path(out_dir, "retirement_avg.rds"))
fleet_2024_complete   <- readRDS(file.path(out_dir, "fleet_2024_complete.rds"))
fleet_complete        <- readRDS(file.path(out_dir, "fleet_complete.rds"))
fuel_shares_complete  <- readRDS(file.path(out_dir, "fuel_shares_complete.rds"))
fuel_shares_baseline  <- readRDS(file.path(out_dir, "fuel_shares_baseline.rds"))
fuel_shares_70pct     <- readRDS(file.path(out_dir, "fuel_shares_70pct.rds"))
fuel_shares_60pct     <- readRDS(file.path(out_dir, "fuel_shares_60pct.rds"))
natcop_targets        <- readRDS(file.path(out_dir, "natcop_targets.rds"))
inflow_unique         <- readRDS(file.path(out_dir, "inflow_unique.rds"))
engine_sales_distribution <- readRDS(file.path(out_dir, "engine_sales_distribution.rds"))
smmt_sales_forecast   <- readRDS(file.path(out_dir, "smmt_sales_forecast.rds"))
sales_by_fuel_smmt    <- readRDS(file.path(out_dir, "sales_by_fuel_smmt.rds"))
fleet_all             <- readRDS(file.path(out_dir, "fleet_all.rds"))
origin_scenarios_year <- readRDS(file.path(out_dir, "origin_scenarios_year.rds"))
origin_by_fuel        <- readRDS(file.path(out_dir, "origin_by_fuel.rds"))
base_fleet_2024       <- readRDS(file.path(out_dir, "base_fleet_2024.rds"))
growth_rates          <- readRDS(file.path(out_dir, "growth_rates.rds"))
weight_model          <- readRDS(file.path(out_dir, "weight_model.rds"))
project_fleet              <- readRDS(file.path(out_dir, "project_fleet.rds"))
project_fleet_fixed_sales  <- readRDS(file.path(out_dir, "project_fleet_fixed_sales.rds"))
bev_country_2024 <- readRDS(file.path(out_dir, "bev_country_2024.rds"))
results <- list()
results$fleet           <- readRDS(file.path(out_dir, "results_baseline_fleet.rds"))
results$accounting      <- readRDS(file.path(out_dir, "accounting_baseline.rds"))
results$retired_by_fuel <- readRDS(file.path(out_dir, "retired_by_fuel_baseline.rds"))
results$sales_by_fuel   <- readRDS(file.path(out_dir, "sales_by_fuel_baseline.rds"))
bev_new_region <- readRDS(file.path(out_dir, "bev_new_region.rds"))
DVLA_collapsed_v3 <- readRDS(file.path(out_dir, "DVLA_collapsed_v3.rds"))

library(arrow)
data <- read_parquet(file.path(data_dir, "join_final_complete.parquet"))
# Rebuild what the workbook needs but that isn't yet saved
# (results$accounting, results$retired_by_fuel, all_origin_scenarios, fleet_by_origin, region_share_by_year)
# You'll need to have saved those first — so add them to FENCE 2 or FENCE 4.


# Which loaded objects have a column named "filter"?
check_cols <- function(obj, name) {
  if (is.data.frame(obj) || inherits(obj, "tbl_df")) {
    return(name %in% names(obj))
  }
  if (is.list(obj) && !is.data.frame(obj)) {
    return(any(vapply(obj, function(x) {
      is.data.frame(x) && (name %in% names(x))
    }, logical(1))))
  }
  return(FALSE)
}

objs <- c(
  "retirement_avg", "fleet_2024_complete", "fleet_complete",
  "fuel_shares_complete", "fuel_shares_baseline", "fuel_shares_70pct",
  "fuel_shares_60pct", "natcop_targets", "inflow_unique",
  "engine_sales_distribution", "smmt_sales_forecast", "sales_by_fuel_smmt",
  "fleet_all", "origin_scenarios_year", "origin_by_fuel", "base_fleet_2024",
  "bev_country_2024", "bev_new_region"
)

has_filter_col <- sapply(objs, function(nm) {
  if (exists(nm, envir = .GlobalEnv)) {
    check_cols(get(nm, envir = .GlobalEnv), "filter")
  } else FALSE
})

print(has_filter_col)
print(names(has_filter_col)[has_filter_col])




#--------------------------------------------------------------
# PATCH v3: fix 2024 directly; reshape the old-age tail in projection years
#--------------------------------------------------------------
if (!"Mileage_Source" %in% names(DVLA_collapsed_v3)) {
  stop("DVLA_collapsed_v3.rds is the OLD version - rerun the mileage script first")
}

fixed_fuels  <- intersect(c("BEV", "HEV", "PHEV"), unique(DVLA_collapsed_v3$Fuel_Group))
anchor_age   <- 9      # last age where projection values are trusted
reshape_tail <- TRUE   # FALSE = keep the projection's flat tail for 2025+

new_2024 <- DVLA_collapsed_v3 %>%
  filter(Data_Year == 2024, Fuel_Group %in% fixed_fuels) %>%
  select(Fuel_Group, Vehicle_Age, New_Mileage = Avg_Mileage)

# 2024 calibration factor (~1.087), from ages 0-8
cal_2024 <- fleet_all %>%
  filter(Year == 2024, Fuel_Group %in% fixed_fuels, Vehicle_Age <= 8) %>%
  inner_join(new_2024, by = c("Fuel_Group", "Vehicle_Age")) %>%
  group_by(Fuel_Group) %>%
  summarise(Cal_2024 = median(Final_Mileage / New_Mileage), .groups = "drop")

# Age shape relative to the anchor age, from the corrected curve
shape <- new_2024 %>%
  group_by(Fuel_Group) %>%
  mutate(Shape = New_Mileage / New_Mileage[Vehicle_Age == anchor_age]) %>%
  ungroup() %>%
  select(Fuel_Group, Vehicle_Age, Shape)

# Each projection year's own value at the anchor age
anchor_vals <- fleet_all %>%
  filter(Fuel_Group %in% fixed_fuels, Vehicle_Age == anchor_age) %>%
  group_by(Year, Fuel_Group) %>%
  summarise(Anchor = first(Final_Mileage), .groups = "drop")

fleet_all <- fleet_all %>%
  left_join(new_2024,    by = c("Fuel_Group", "Vehicle_Age")) %>%
  left_join(cal_2024,    by = "Fuel_Group") %>%
  left_join(shape,       by = c("Fuel_Group", "Vehicle_Age")) %>%
  left_join(anchor_vals, by = c("Year", "Fuel_Group")) %>%
  mutate(
    Final_Mileage_old = Final_Mileage,
    Final_Mileage = case_when(
      !(Fuel_Group %in% fixed_fuels) ~ Final_Mileage,
      Year == 2024 & !is.na(New_Mileage) ~ round(New_Mileage * Cal_2024, 1),
      reshape_tail & Year > 2024 & Vehicle_Age > anchor_age &
        !is.na(Shape) & !is.na(Anchor) ~ round(pmin(Anchor * Shape, Anchor), 1),
      TRUE ~ Final_Mileage
    )
  )

# Check
fleet_all %>%
  filter(Fuel_Group == "BEV", Year %in% c(2024, 2030, 2037)) %>%
  distinct(Year, Vehicle_Age, Final_Mileage_old, Final_Mileage) %>%
  arrange(Year, Vehicle_Age) %>%
  as_tibble() %>%
  print(n = Inf)

fleet_all <- fleet_all %>%
  select(-New_Mileage, -Cal_2024, -Shape, -Anchor, -Final_Mileage_old)
#--------------------------------------------------------------


#--------------------------------------------------------------
# PATCH: smooth HEV tail with petrol age shape (all years)
#--------------------------------------------------------------
hev_anchor_age <- 10

petrol_ref <- fleet_all %>%
  filter(Fuel_Group == "Petrol") %>%
  group_by(Year, Vehicle_Age) %>%
  summarise(P = first(Final_Mileage), .groups = "drop")

petrol_anchor <- petrol_ref %>%
  filter(Vehicle_Age == hev_anchor_age) %>%
  select(Year, P_anchor = P)

hev_anchor <- fleet_all %>%
  filter(Fuel_Group == "HEV", Vehicle_Age == hev_anchor_age) %>%
  group_by(Year) %>%
  summarise(H_anchor = first(Final_Mileage), .groups = "drop")

fleet_all <- fleet_all %>%
  left_join(petrol_ref,    by = c("Year", "Vehicle_Age")) %>%
  left_join(petrol_anchor, by = "Year") %>%
  left_join(hev_anchor,    by = "Year") %>%
  mutate(Final_Mileage = ifelse(
    Fuel_Group == "HEV" & Vehicle_Age > hev_anchor_age &
      !is.na(P) & !is.na(P_anchor) & !is.na(H_anchor),
    round(H_anchor * pmin(P / P_anchor, 1), 1),
    Final_Mileage)) %>%
  select(-P, -P_anchor, -H_anchor)

#--------------------------------------------------------------
# PATCH: PHEV with zero/missing mileage -> HEV profile (same Year x Age)
#--------------------------------------------------------------
hev_profile <- fleet_all %>%
  filter(Fuel_Group == "HEV") %>%
  group_by(Year, Vehicle_Age) %>%
  summarise(HEV_Mileage = first(Final_Mileage), .groups = "drop")

fleet_all <- fleet_all %>%
  left_join(hev_profile, by = c("Year", "Vehicle_Age")) %>%
  mutate(Final_Mileage = ifelse(
    Fuel_Group == "PHEV" & (is.na(Final_Mileage) | Final_Mileage == 0) & !is.na(HEV_Mileage),
    HEV_Mileage, Final_Mileage)) %>%
  select(-HEV_Mileage)
#--------------------------------------------------------------

#--------------------------------------------------------------
# PATCH: car mileage matched to DfT NRTP 22 Core Scenario
#   1. mileage per car (by fuel and age) held at its 2024 level
#   2. each year scaled so total car traffic follows NRTP 22 Core growth
#--------------------------------------------------------------
# DfT National Road Traffic Projections 2022, Core Scenario: car traffic
# (England and Wales, billion vehicle miles), index 2025 = 1
# https://www.gov.uk/government/publications/national-road-traffic-projections
nrtp <- tibble(
  Year      = c(2025, 2030, 2035, 2040, 2045, 2050, 2055, 2060),
  car_bn_vm = c(250.117, 264.828, 276.560, 285.121, 290.714, 294.100, 296.007, 297.486)
) %>% mutate(index_2025 = car_bn_vm / car_bn_vm[Year == 2025])
freeze_year <- 2024

# 1. hold mileage per car at its 2024 level (by fuel and age)
ref_2024 <- fleet_all %>%
  filter(Year == freeze_year, Fleet > 0) %>%
  group_by(Fuel_Group, Vehicle_Age) %>%
  summarise(M_ref = weighted.mean(Final_Mileage, Fleet, na.rm = TRUE), .groups = "drop")
oldest_ref <- ref_2024 %>%                      # ages not seen in 2024: use the oldest 2024 age
  group_by(Fuel_Group) %>% slice_max(Vehicle_Age, n = 1) %>%
  select(Fuel_Group, M_old = M_ref)
now_mean <- fleet_all %>%
  filter(Fleet > 0) %>%
  group_by(Year, Fuel_Group, Vehicle_Age) %>%
  summarise(M_now = weighted.mean(Final_Mileage, Fleet, na.rm = TRUE), .groups = "drop")

fleet_all <- fleet_all %>%
  left_join(now_mean,   by = c("Year", "Fuel_Group", "Vehicle_Age")) %>%
  left_join(ref_2024,   by = c("Fuel_Group", "Vehicle_Age")) %>%
  left_join(oldest_ref, by = "Fuel_Group") %>%
  mutate(M_ref    = coalesce(M_ref, M_old),
         f_freeze = ifelse(Year > freeze_year & !is.na(M_now) & M_now > 0 & !is.na(M_ref),
                           M_ref / M_now, 1),
         Final_Mileage = Final_Mileage * f_freeze) %>%
  select(-M_now, -M_ref, -M_old, -f_freeze)

# 2. scale each year to NRTP 22 Core car traffic growth (2024 unchanged)
g     <- (nrtp$index_2025[nrtp$Year == 2030] / nrtp$index_2025[nrtp$Year == 2025])^(1 / 5)
pts   <- bind_rows(tibble(Year = 2024, index_2025 = 1 / g),   # 2024 from the 2025-30 growth rate
                   nrtp %>% select(Year, index_2025))
years <- sort(unique(fleet_all$Year))
idx   <- approx(pts$Year, pts$index_2025, xout = years, rule = 2)$y
idx   <- idx / idx[years == 2024]

scale_tbl <- fleet_all %>%
  group_by(Year) %>%
  summarise(VM = sum(Fleet * Final_Mileage, na.rm = TRUE), .groups = "drop") %>%
  mutate(Target = VM[Year == 2024] * idx[match(Year, years)],
         f_nrtp = Target / VM)

fleet_all <- fleet_all %>%
  left_join(scale_tbl %>% select(Year, f_nrtp), by = "Year") %>%
  mutate(Final_Mileage = round(Final_Mileage * f_nrtp, 1)) %>%
  select(-f_nrtp)

# Check: total car-km (billion) should be about 416 (2024), 445 (2030), 471 (2037)
fleet_all %>%
  group_by(Year) %>%
  summarise(car_km_bn = sum(Fleet * Final_Mileage, na.rm = TRUE) * 1.609344 / 1e9,
            km_per_car = car_km_bn * 1e9 / sum(Fleet)) %>%
  filter(Year %in% c(2024, 2030, 2035, 2037)) %>%
  print()
#--------------------------------------------------------------














# ============================================
# CREATE COMPREHENSIVE EXCEL FILE WITH ALL DATA
# ============================================

library(openxlsx)
library(tidyverse)

# Create a new workbook
wb <- createWorkbook()




# ============================================
# SHEET 1: Fuel Groups and Sale Percentages
# ============================================

# Get fuel shares data
fuel_shares_export <- fuel_shares_complete %>%
  rename(
    Sale_Percentage = sale_percentage,
    Fuel_Type = Fuel_Group
  ) %>%
  arrange(Year, Fuel_Type)

addWorksheet(wb, "Fuel_Shares")
writeData(wb, "Fuel_Shares", fuel_shares_export)
# Add conditional formatting to highlight percentages
addStyle(wb, "Fuel_Shares",
         style = createStyle(numFmt = "0.00%"),
         rows = 2:(nrow(fuel_shares_export)+1),
         cols = 3, gridExpand = TRUE)

# ============================================
# SHEET 2: NATCOP Targets by Year
# ============================================

natcop_export <- natcop_targets %>%
  rename(
    NATCOP_Target = Target_Fleet,
    Growth_Rate = Annual_Growth_Rate,
    Core_Forecast = Core_Model
  ) %>%
  mutate(
    NATCOP_Target_Millions = NATCOP_Target / 1e6,
    Core_Forecast_Millions = Core_Forecast / 1e6
  )

addWorksheet(wb, "NATCOP_Targets")
writeData(wb, "NATCOP_Targets", natcop_export)
# Format numbers
addStyle(wb, "NATCOP_Targets",
         style = createStyle(numFmt = "#,##0"),
         rows = 2:(nrow(natcop_export)+1),
         cols = c(2,4), gridExpand = TRUE)
addStyle(wb, "NATCOP_Targets",
         style = createStyle(numFmt = "0.00%"),
         rows = 2:(nrow(natcop_export)+1),
         cols = 3, gridExpand = TRUE)

# ============================================
# SHEET 3: Retirement Rates by Age and Fuel Type
# ============================================

# Get retirement rates in wide format (easier to read)
retirement_wide <- retirement_avg %>%
  select(Fuel_Group, Vehicle_Age, Retirement_Rate) %>%
  pivot_wider(
    names_from = Fuel_Group,
    values_from = Retirement_Rate,
    values_fill = 0
  ) %>%
  arrange(Vehicle_Age) %>%
  rename(Age = Vehicle_Age)

addWorksheet(wb, "Retirement_Rates")
writeData(wb, "Retirement_Rates", retirement_wide)
# Format as percentages
for(col in 2:ncol(retirement_wide)) {
  addStyle(wb, "Retirement_Rates",
           style = createStyle(numFmt = "0.00%"),
           rows = 2:(nrow(retirement_wide)+1),
           cols = col, gridExpand = TRUE)
}

# ============================================
# SHEET 4: Survival Rates by Age and Fuel Type
# ============================================

survival_wide <- retirement_avg %>%
  select(Fuel_Group, Vehicle_Age, Survival_Rate) %>%
  pivot_wider(
    names_from = Fuel_Group,
    values_from = Survival_Rate,
    values_fill = 0
  ) %>%
  arrange(Vehicle_Age) %>%
  rename(Age = Vehicle_Age)

addWorksheet(wb, "Survival_Rates")
writeData(wb, "Survival_Rates", survival_wide)
# Format as percentages
for(col in 2:ncol(survival_wide)) {
  addStyle(wb, "Survival_Rates",
           style = createStyle(numFmt = "0.00%"),
           rows = 2:(nrow(survival_wide)+1),
           cols = col, gridExpand = TRUE)
}

# ============================================
# SHEET 5: Annual New Sales by Fuel Type
# ============================================

# Get sales from results
sales_by_fuel <- bind_rows(results$fleet) %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Year, Fuel_Group) %>%
  summarise(New_Sales = sum(Fleet), .groups = "drop") %>%
  pivot_wider(
    names_from = Fuel_Group,
    values_from = New_Sales,
    values_fill = 0
  ) %>%
  arrange(Year) %>%
  mutate(
    Total_Sales = rowSums(select(., -Year)),
    Total_Sales_Millions = Total_Sales / 1e6
  )

addWorksheet(wb, "New_Sales_by_Fuel")
writeData(wb, "New_Sales_by_Fuel", sales_by_fuel)
# Format numbers
for(col in 2:ncol(sales_by_fuel)) {
  if(col <= ncol(sales_by_fuel)-1) {
    addStyle(wb, "New_Sales_by_Fuel",
             style = createStyle(numFmt = "#,##0"),
             rows = 2:(nrow(sales_by_fuel)+1),
             cols = col, gridExpand = TRUE)
  }
}

# ============================================
# SHEET 6: Annual Retired Vehicles by Fuel Type
# ============================================

# # Calculate retirements (difference between years)
# retired_by_fuel <- data.frame()
#
# for(yr in 2025:2037) {
#   current_year <- results$fleet[[as.character(yr)]]
#   prev_year <- results$fleet[[as.character(yr-1)]]
#
#   # Match by age and fuel to find vehicles that didn't survive
#   retired <- prev_year %>%
#     left_join(
#       current_year %>%
#         rename(Survived = Fleet) %>%
#         mutate(Age_in_Current = Vehicle_Age),
#       by = c("Fuel_Group", "Vehicle_Age" = "Age_in_Current")
#     ) %>%
#     mutate(
#       Survived = coalesce(Survived, 0),
#       Retired = Fleet - Survived
#     ) %>%
#     filter(Retired > 0) %>%
#     group_by(Fuel_Group) %>%
#     summarise(Retired = sum(Retired), .groups = "drop") %>%
#     mutate(Year = yr)
#
#   retired_by_fuel <- bind_rows(retired_by_fuel, retired)
# }
#
# # Convert to wide format
# retired_wide <- retired_by_fuel %>%
#   pivot_wider(
#     names_from = Fuel_Group,
#     values_from = Retired,
#     values_fill = 0
#   ) %>%
#   arrange(Year) %>%
#   mutate(
#     Total_Retired = rowSums(select(., -Year)),
#     Total_Retired_Millions = Total_Retired / 1e6
#   )
#
# addWorksheet(wb, "Retired_by_Fuel")
# writeData(wb, "Retired_by_Fuel", results$retired_by_fuel)
# # Format numbers
# for(col in 2:ncol(retired_wide)) {
#   if(col <= ncol(retired_wide)-1) {
#     addStyle(wb, "Retired_by_Fuel",
#              style = createStyle(numFmt = "#,##0"),
#              rows = 2:(nrow(retired_wide)+1),
#              cols = col, gridExpand = TRUE)
#   }
# }

# Use results$retired_by_fuel directly - it already has engine_size and engine_size_liters
addWorksheet(wb, "Retired_by_Fuel")
writeData(wb, "Retired_by_Fuel", results$retired_by_fuel)

# Format the Retired column (column 6 in results$retired_by_fuel)
addStyle(wb, "Retired_by_Fuel",
         style = createStyle(numFmt = "#,##0"),
         rows = 2:(nrow(results$retired_by_fuel)+1),
         cols = 6, gridExpand = TRUE)
# ============================================
# SHEET 7: Complete Fleet Composition (Age × Fuel × Year) WITH ENGINE SIZE and MILEAGE
# ============================================


# # Get all fleet data with engine size columns
# Get all fleet data with Region and Origin included
# fleet_all <- bind_rows(results$fleet) %>%
#   select(Year, Vehicle_Age, Fuel_Group, Fleet, engine_size, engine_size_liters, Region, Origin) %>%
#   arrange(Year, Fuel_Group, Vehicle_Age, Region, Origin)


# 1. Weighted mean that falls back to a plain mean when all weights are 0
#    (2024 base fleet has many Fleet = 0 groups after integer rounding)
wmean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  if (!any(ok)) return(NA_real_)
  if (sum(w[ok]) > 0) weighted.mean(x[ok], w[ok]) else mean(x[ok])
}

fa <- fleet_all %>% mutate(engine_size = round(engine_size, 1))

kerb_L1 <- fa %>%
  group_by(Prev_Year = Year, Prev_Age = Vehicle_Age, Fuel_Group, engine_size) %>%
  summarise(kerb_L1 = wmean(kerb_weight_kg, Fleet), .groups = "drop")

kerb_L2 <- fa %>%
  group_by(Build_Year, Fuel_Group, engine_size) %>%
  summarise(kerb_L2 = wmean(kerb_weight_kg, Fleet), .groups = "drop")

kerb_L3 <- fa %>%
  group_by(Fuel_Group, engine_size) %>%
  summarise(kerb_L3 = wmean(kerb_weight_kg, Fleet), .groups = "drop")

kerb_L4 <- fa %>%
  group_by(Fuel_Group) %>%
  summarise(kerb_L4 = wmean(kerb_weight_kg, Fleet), .groups = "drop")

mileage_lookup <- fa %>%
  group_by(Prev_Year = Year, Prev_Age = Vehicle_Age, Fuel_Group) %>%
  summarise(Final_Mileage = wmean(Final_Mileage, Fleet), .groups = "drop")

# 2. Attach kerb weight and mileage to each Scrapped row
retired_rows <- results$retired_by_fuel %>%
  mutate(
    engine_size = round(engine_size, 1),
    Type        = "Scrapped",
    Count       = Retired,
    Build_Year  = Year - Vehicle_Age,
    Prev_Age    = Vehicle_Age - 1,
    Prev_Year   = Year - 1,
    Region      = NA_character_,
    Origin      = NA_character_
  ) %>%
  left_join(kerb_L1, by = c("Prev_Year", "Prev_Age", "Fuel_Group", "engine_size")) %>%
  left_join(kerb_L2, by = c("Build_Year", "Fuel_Group", "engine_size")) %>%
  left_join(kerb_L3, by = c("Fuel_Group", "engine_size")) %>%
  left_join(kerb_L4, by = "Fuel_Group") %>%
  left_join(mileage_lookup, by = c("Prev_Year", "Prev_Age", "Fuel_Group")) %>%
  mutate(kerb_weight_kg = coalesce(kerb_L1, kerb_L2, kerb_L3, kerb_L4)) %>%
  select(Year, Vehicle_Age, Build_Year, Fuel_Group, Region, Origin,
         engine_size, kerb_weight_kg, Final_Mileage, Type, Count)

stopifnot(sum(is.na(retired_rows$kerb_weight_kg)) == 0,
          sum(is.na(retired_rows$Final_Mileage))  == 0)

# 3. Stack with the stock rows
fleet_all_with_retired <- bind_rows(
  fleet_all %>%
    mutate(Type = "In_Use", Count = Fleet) %>%
    select(Year, Vehicle_Age, Build_Year, Fuel_Group, Region, Origin,
           engine_size, kerb_weight_kg, Final_Mileage, Type, Count),
  retired_rows
) %>%
  arrange(Type, Year, Fuel_Group, Vehicle_Age)







# --- Write to sheet ---
addWorksheet(wb, "Fleet_Composition_Full")
writeData(wb, "Fleet_Composition_Full", fleet_all_with_retired)

# --- Format ---
col_idx <- function(nm) which(names(fleet_all_with_retired) == nm)
n_rows  <- nrow(fleet_all_with_retired)

addStyle(wb, "Fleet_Composition_Full",
         style = createStyle(numFmt = "#,##0"),
         rows = 2:(n_rows + 1),
         cols = col_idx("Count"), gridExpand = TRUE)

addStyle(wb, "Fleet_Composition_Full",
         style = createStyle(numFmt = "#,##0"),
         rows = 2:(n_rows + 1),
         cols = col_idx("Final_Mileage"), gridExpand = TRUE)

addStyle(wb, "Fleet_Composition_Full",
         style = createStyle(textDecoration = "bold", fontSize = 12),
         rows = 1, cols = 1:ncol(fleet_all_with_retired), gridExpand = TRUE)






# ============================================
# SHEET 8: Summary Statistics
# ============================================

summary_stats <- data.frame(
  Metric = c(
    "2024 Base Fleet",
    "2024 New Sales",
    "2025 New Sales",
    "2037 New Sales",
    "Total New Sales (2025-2037)",
    "Total Retirements (2025-2037)",
    "2037 Target Fleet",
    "2037 Actual Fleet",
    "Difference from Target",
    "Average Annual Sales (2025-2037)"
  ),
  Value = c(
    sum(base_fleet_2024$Fleet_Count),
    sales_by_fuel$Total_Sales[sales_by_fuel$Year == 2024],
    sales_by_fuel$Total_Sales[sales_by_fuel$Year == 2025],
    sales_by_fuel$Total_Sales[sales_by_fuel$Year == 2037],
    sum(sales_by_fuel$Total_Sales[sales_by_fuel$Year >= 2025]),
    sum(
      results$retired_by_fuel$Retired[
        results$retired_by_fuel$Year >= 2025 &
          results$retired_by_fuel$Year <= 2037
      ],
      na.rm = TRUE
    ),
    natcop_targets$Target_Fleet[natcop_targets$Year == 2037],
    results$accounting$Final_Fleet[results$accounting$Year == 2037],
    results$accounting$Final_Fleet[results$accounting$Year == 2037] -
      natcop_targets$Target_Fleet[natcop_targets$Year == 2037],
    mean(sales_by_fuel$Total_Sales[sales_by_fuel$Year >= 2025])
  )
) %>%
  mutate(
    Value_Millions = Value / 1e6,
    Value_Formatted = ifelse(
      abs(Value) > 1e6,
      paste0(format(round(Value/1e6, 2), nsmall=2), "M"),
      format(round(Value, 0), big.mark=",")
    )
  )

addWorksheet(wb, "Summary")
writeData(wb, "Summary", summary_stats)

# ============================================
# SHEET 9: Accounting Summary
# ============================================

accounting_export <- results$accounting %>%
  mutate(
    Target_Fleet_Millions = Target_Fleet / 1e6,
    Starting_Fleet_Millions = Starting_Fleet / 1e6,
    Predefined_Sales_Millions = Predefined_Sales / 1e6,
    Natural_Retirements_Millions = Natural_Retirements / 1e6,
    Final_Fleet_Millions = Final_Fleet / 1e6,
    Error_Millions = Error / 1e6
  )

addWorksheet(wb, "Accounting")
writeData(wb, "Accounting", accounting_export)

# ============================================
# SHEET 10: Retirement Rates Summary (Average by Fuel)
# ============================================

retirement_summary <- retirement_avg %>%
  group_by(Fuel_Group) %>%
  summarise(
    Avg_Retirement_Rate = mean(Retirement_Rate),
    Min_Retirement_Rate = min(Retirement_Rate),
    Max_Retirement_Rate = max(Retirement_Rate),
    Rate_at_Age_10 = Retirement_Rate[Vehicle_Age == 10],
    Rate_at_Age_15 = Retirement_Rate[Vehicle_Age == 15],
    Rate_at_Age_20 = Retirement_Rate[Vehicle_Age == 20],
    Rate_at_Age_25 = Retirement_Rate[Vehicle_Age == 25],
    .groups = "drop"
  )

addWorksheet(wb, "Retirement_Summary")
writeData(wb, "Retirement_Summary", retirement_summary)
# Format percentages
for(col in 2:ncol(retirement_summary)) {
  addStyle(wb, "Retirement_Summary",
           style = createStyle(numFmt = "0.00%"),
           rows = 2:(nrow(retirement_summary)+1),
           cols = col, gridExpand = TRUE)
}
# ============================================
# SHEET 11: Origin Scenarios by Fuel Type
# ============================================

# Calculate origin scenarios (2021-2024 average)
origin_scenarios <- origin_by_fuel %>%
  filter(Data_Year %in% 2019:2024) %>%
  group_by(Region, Fuel_Group) %>%
  summarise(
    Avg_Share = mean(Share_Within_Fuel, na.rm = TRUE),
    Std_Share = sd(Share_Within_Fuel, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Std_Share = ifelse(is.na(Std_Share), 0, Std_Share),
         Base = round(Avg_Share, 1),
         Plus = round(Avg_Share + Std_Share, 1),
         Minus = round(Avg_Share - Std_Share, 1),
         Minus = ifelse(Minus < 0, 0, Minus)
  ) %>%
  group_by(Fuel_Group) %>%
  mutate(
    Base = round(100 * Base / sum(Base), 1),
    Plus = round(100 * Plus / sum(Plus), 1),
    Minus = round(100 * Minus / sum(Minus), 1)
  ) %>%
  ungroup() %>%
  arrange(Fuel_Group, desc(Base))%>% select(Region,Fuel_Group,Base,Plus,Minus)
print(origin_scenarios, n=Inf)

addWorksheet(wb, "Origin_Scenarios")
writeData(wb, "Origin_Scenarios", origin_scenarios)
# Format as percentages
for(col in c("Base", "Plus", "Minus")) {
  addStyle(wb, "Origin_Scenarios",
           style = createStyle(numFmt = "0.0"),
           rows = 2:(nrow(origin_scenarios)+1),
           cols = which(names(origin_scenarios) == col),
           gridExpand = TRUE)
}

# ============================================
# SHEET 12: Origin Distribution by Year (Base Scenario)
# ============================================

# Apply origin scenarios to results
# apply_origin_scenario <- function(results, origin_scenarios, scenario_name = "Base") {
#   sales_by_fuel <- results$sales_by_fuel
#   sales_with_origin <- sales_by_fuel %>%
#     left_join(
#       origin_scenarios %>%
#         distinct(Fuel_Group, Region, .keep_all = TRUE) %>%
#         select(Fuel_Group, Region, Share = !!sym(scenario_name)),
#       by = "Fuel_Group",
#       relationship = "many-to-many"
#     ) %>%
#     mutate(
#       Vehicles_By_Origin = Required_Sales * Share / 100,
#       Scenario = scenario_name
#     )
#   return(sales_with_origin)
# }
# 
# # Apply scenarios
# sales_base <- apply_origin_scenario(results, origin_scenarios, "Base")
# sales_plus <- apply_origin_scenario(results, origin_scenarios, "Plus")
# sales_minus <- apply_origin_scenario(results, origin_scenarios, "Minus")
# all_origin_scenarios <- bind_rows(sales_base, sales_plus, sales_minus)

apply_origin_scenario <- function(results, origin_scenarios, scenario_name = "Base") {
  sales_by_fuel <- results$sales_by_fuel
  
  region_shares <- origin_scenarios %>%
    group_by(Fuel_Group, Region) %>%
    summarise(Share = sum(!!sym(scenario_name), na.rm = TRUE), .groups = "drop")
  
  sales_with_origin <- sales_by_fuel %>%          # <-- must start from sales_by_fuel
    left_join(region_shares, by = "Fuel_Group", relationship = "many-to-many") %>%
    mutate(
      Vehicles_By_Origin = Required_Sales * Share / 100,
      Scenario = scenario_name)
  
  return(sales_with_origin)
}

sales_base  <- apply_origin_scenario(results, origin_scenarios, "Base")
sales_plus  <- apply_origin_scenario(results, origin_scenarios, "Plus")
sales_minus <- apply_origin_scenario(results, origin_scenarios, "Minus")
all_origin_scenarios <- bind_rows(sales_base, sales_plus, sales_minus)


# Summarize
origin_summary <- all_origin_scenarios %>%
  group_by(Scenario, Year, Region) %>%
  summarise(Vehicles = sum(Vehicles_By_Origin, na.rm = TRUE), .groups = "drop") %>%
  group_by(Scenario, Year) %>%
  mutate(Share = round(100 * Vehicles / sum(Vehicles), 1)) %>%
  ungroup()

# Wide format for Base scenario
origin_wide_base <- origin_summary %>%
  filter(Scenario == "Base") %>%
  select(Year, Region, Share) %>%
  pivot_wider(names_from = Region, values_from = Share, values_fill = 0) %>%
  mutate(Total = rowSums(across(where(is.numeric) & !c(Year)), na.rm = TRUE))
print(origin_wide_base)

addWorksheet(wb, "Origin_By_Year_Base_newsales")
writeData(wb, "Origin_By_Year_Base_newsales", origin_wide_base)
# Format as percentages
for(col in 2:ncol(origin_wide_base)) {
  addStyle(wb, "Origin_By_Year_Base_newsales",
           style = createStyle(numFmt = "0.0"),
           rows = 2:(nrow(origin_wide_base)+1),
           cols = col, gridExpand = TRUE)
}

# ============================================
# SHEET 13: 2035 Origin Comparison (All Scenarios)
# ============================================

# origin_2035_comparison <- origin_summary %>%
#   filter(Year == 2035) %>%
#   select(Scenario, Region, Share) %>%
#   pivot_wider(names_from = Region, values_from = Share, values_fill = 0) %>%
#   mutate(Total = rowSums(across(where(is.numeric)), na.rm = TRUE))
# 
# addWorksheet(wb, "Origin_2035_Comparison")
# writeData(wb, "Origin_2035_Comparison", origin_2035_comparison)
# # Format as percentages
# for(col in 2:ncol(origin_2035_comparison)) {
#   addStyle(wb, "Origin_2035_Comparison",
#            style = createStyle(numFmt = "0.0"),
#            rows = 2:(nrow(origin_2035_comparison)+1),
#            cols = col, gridExpand = TRUE)
# }

# ============================================
# SHEET 14: Origin Sales Detail (All Scenarios)
# ============================================


addWorksheet(wb, "Origin_Sales_Detail")
writeData(wb, "Origin_Sales_Detail", all_origin_scenarios)
# Format numbers
addStyle(wb, "Origin_Sales_Detail",
         style = createStyle(numFmt = "#,##0"),
         rows = 2:(nrow(all_origin_scenarios)+1),
         cols = which(names(all_origin_scenarios) %in% c("Required_Sales", "Vehicles_By_Origin")),
         gridExpand = TRUE)
# ============================================
# SHEET 15: Fleet Composition by Region
# ============================================
# Fleet by Origin — same idea
fleet_by_origin <- fleet_all %>%
  group_by(Year, Region) %>%
  summarise(Fleet = sum(Fleet, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Region, values_from = Fleet, values_fill = 0) %>%
  mutate(
    Total = rowSums(across(where(is.numeric) & !matches("Year")), na.rm = TRUE),
    Total_Millions = Total / 1e6
  )

cat("\n=== FLEET BY ORIGIN ===\n")
print(fleet_by_origin, n = Inf)

addWorksheet(wb, "fleet_by_Region")
writeData(wb, "fleet_by_Region", fleet_by_origin)

# Format numbers
for(col in 2:ncol(fleet_by_origin)) {
  if(col < ncol(fleet_by_origin)) {
    addStyle(wb, "fleet_by_Region",
             style = createStyle(numFmt = "#,##0"),
             rows = 2:(nrow(fleet_by_origin)+1),
             cols = col, gridExpand = TRUE)
  }
}

# ============================================
# SHEET 16: Fleet Composition by Origin (Country)
# ============================================

# # Aggregate fleet by Origin and Year
# fleet_by_origin <- fleet_parc_origin %>%
#   group_by(Year, Origin) %>%
#   summarise(
#     Fleet = sum(Fleet, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   pivot_wider(
#     names_from = Origin,
#     values_from = Fleet,
#     values_fill = 0
#   ) %>%
#   mutate(
#     Total = rowSums(across(where(is.numeric) & !matches("Year")), na.rm = TRUE),
#     Total_Millions = Total / 1e6
#   )
# 
# addWorksheet(wb, "Fleet_By_Origin")
# writeData(wb, "Fleet_By_Origin", fleet_by_origin)
# 
# # Format numbers
# for(col in 2:ncol(fleet_by_origin)) {
#   if(col < ncol(fleet_by_origin)) {
#     addStyle(wb, "Fleet_By_Origin",
#              style = createStyle(numFmt = "#,##0"),
#              rows = 2:(nrow(fleet_by_origin)+1),
#              cols = col, gridExpand = TRUE)
#   }
# }

# ============================================
# SHEET 17: Fleet Composition by Region and Fuel
# ============================================

# # Aggregate by Region, Fuel, and Year
# fleet_by_region_fuel <- fleet_parc_origin %>%
#   group_by(Year, Region, Fuel_Group) %>%
#   summarise(
#     Fleet = sum(Fleet, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   mutate(Fleet_Millions = Fleet / 1e6) %>%  # Convert to millions
#   pivot_wider(
#     names_from = c(Region, Fuel_Group),
#     values_from = Fleet_Millions,  # Use the millions version
#     values_fill = 0,
#     names_sep = "_"
#   ) %>%
#   mutate(
#     Total = rowSums(across(where(is.numeric) & !matches("Year")), na.rm = TRUE)
#   )
# 
# addWorksheet(wb, "Fleet_By_Region_Fuel")
# writeData(wb, "Fleet_By_Region_Fuel", fleet_by_region_fuel)
# 
# # Format numbers with 2 decimal places
# for(col in 2:ncol(fleet_by_region_fuel)) {
#   if(col < ncol(fleet_by_region_fuel)) {
#     addStyle(wb, "Fleet_By_Region_Fuel",
#              style = createStyle(numFmt = "#,##0.00"),
#              rows = 2:(nrow(fleet_by_region_fuel)+1),
#              cols = col, gridExpand = TRUE)
#   }
# }

# ============================================
# SHEET 18: Origin Share by Year (Percentage)
# ============================================

# # Calculate origin share percentages by year
# origin_share_by_year <- fleet_parc_origin %>%
#   group_by(Year, Origin) %>%
#   summarise(
#     Fleet = sum(Fleet, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   group_by(Year) %>%
#   mutate(
#     Share = round(100 * Fleet / sum(Fleet), 1)
#   ) %>%
#   ungroup() %>%
#   select(Year, Origin, Share) %>%
#   pivot_wider(
#     names_from = Origin,
#     values_from = Share,
#     values_fill = 0
#   ) %>%
#   mutate(
#     Total = rowSums(across(where(is.numeric) & !matches("Year")), na.rm = TRUE)
#   )
# 
# addWorksheet(wb, "Origin_Share_By_Year")
# writeData(wb, "Origin_Share_By_Year", origin_share_by_year)
# 
# # Format as percentages
# for(col in 2:ncol(origin_share_by_year)) {
#   addStyle(wb, "Origin_Share_By_Year",
#            style = createStyle(numFmt = "0.0"),
#            rows = 2:(nrow(origin_share_by_year)+1),
#            cols = col, gridExpand = TRUE)
# }

# ============================================
# SHEET 19: Region Share by Year (Percentage)
# ============================================

# Calculate region share percentages by year
region_share_by_year <- fleet_all %>%
  group_by(Year, Region) %>%
  summarise(
    Fleet = sum(Fleet, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Year) %>%
  mutate(
    Share = round(100 * Fleet / sum(Fleet), 1)
  ) %>%
  ungroup() %>%
  select(Year, Region, Share) %>%
  pivot_wider(
    names_from = Region,
    values_from = Share,
    values_fill = 0
  ) %>%
  mutate(
    Total = rowSums(across(where(is.numeric) & !matches("Year")), na.rm = TRUE)
  )

addWorksheet(wb, "Region_Share_By_Year")
writeData(wb, "Region_Share_By_Year", region_share_by_year)

# Format as percentages
for(col in 2:ncol(region_share_by_year)) {
  addStyle(wb, "Region_Share_By_Year",
           style = createStyle(numFmt = "0.0"),
           rows = 2:(nrow(region_share_by_year)+1),
           cols = col, gridExpand = TRUE)
}

# ============================================
# SHEET 20: Origin Sales Distribution by Year (from projection)
# ============================================

# Get the origin distribution used in the projection
origin_distribution_export <- origin_scenarios_year %>%
  filter(Scenario == "Base") %>%
  select(Year, Fuel_Group, Region,Origin, Origin_Share = Share_exact) %>%
  pivot_wider(
    names_from = c(Region, Origin),
    values_from = Origin_Share,
    values_fill = 0,
    names_sep = "_"
  ) %>%
  arrange(Year, Fuel_Group)
print(origin_distribution_export)

addWorksheet(wb, "Origin_Distribution_Used")
writeData(wb, "Origin_Distribution_Used", origin_distribution_export)

# Format as percentages
for(col in 3:ncol(origin_distribution_export)) {
  addStyle(wb, "Origin_Distribution_Used",
           style = createStyle(numFmt = "0.0"),
           rows = 2:(nrow(origin_distribution_export)+1),
           cols = col, gridExpand = TRUE)
}

# ============================================
# Update the save section
# ============================================

# Set column widths for better readability (updated for 20 sheets)
for(sheet in seq_along(wb$worksheets)) {
  setColWidths(wb, sheet = sheet, cols = 1:16, widths = 15)
}

library(data.table)

# ============================================
# SAVE FLEET DATA AS GZIPPED CSV
# ============================================

output_dir <- out_dir

# Define the full file path for the final message
# Define the full file path
csv_gz_path <- file.path(output_dir, "Fleet_Composition_Full.csv.gz")


DVLA_1 <- read.csv(file.path(data_dir, "Mileage_CO2_data.csv"))
# ---- Type-approval CO2 by fuel x build year x engine band (for the LCA) ----
engine_breaks_lca <- c(0, 1150, 1550, 2050, 2550, Inf)   # same edges as 03_full_lca.py
min_n_co2 <- 200                                         # min vehicles for a cell to be trusted

co2_obs <- DVLA_1 %>%
  mutate(
    Fuel_Group = ifelse(fuel %in% c("Petrol", "Diesel", "HEV"), fuel, NA_character_),
    Data_Year  = as.numeric(str_sub(EndDate, 1, 4)),
    Build_Year = Data_Year - Age,
    engine_mid = as.numeric(size) + 50,   # MOT size is rounded DOWN to 100 cc -> use middle of range
    band_lo    = as.numeric(as.character(cut(engine_mid, engine_breaks_lca,
                                             labels = head(engine_breaks_lca, -1), right = FALSE))),
    co2 = as.numeric(Avg_CO2_g_km),
    w   = as.numeric(Total_Vehicles_stats)
  ) %>%
  filter(!is.na(Fuel_Group), Build_Year >= 2001, !is.na(band_lo),
         co2 > 50, co2 < 500, w > 0,
         !(Fuel_Group == "HEV" & co2 < 60))      # drop plug-in hybrid records counted as HEV

co2_fy <- co2_obs %>%
  group_by(Fuel_Group, Build_Year) %>%
  summarise(FY = weighted.mean(co2, w), .groups = "drop")

co2_cells <- co2_obs %>%
  group_by(Fuel_Group, Build_Year, band_lo) %>%
  summarise(TA = weighted.mean(co2, w), N = sum(w), .groups = "drop")

# thin cells (< min_n_co2 vehicles) = fuel-year average x typical ratio for that engine band
co2_band_ratio <- co2_cells %>%
  filter(N >= min_n_co2) %>%
  inner_join(co2_fy, by = c("Fuel_Group", "Build_Year")) %>%
  group_by(Fuel_Group, band_lo) %>%
  summarise(Ratio = weighted.mean(TA / FY, N), .groups = "drop")

co2_by_build_band <- co2_fy %>%
  inner_join(co2_band_ratio, by = "Fuel_Group", relationship = "many-to-many") %>%
  left_join(co2_cells, by = c("Fuel_Group", "Build_Year", "band_lo")) %>%
  mutate(TA_CO2_g_km = case_when(
    Fuel_Group == "HEV"        ~ FY,          # hybrid types are mixed in the MOT data: no engine-size split
    !is.na(N) & N >= min_n_co2 ~ TA,
    TRUE                       ~ FY * Ratio
  )) %>%
  select(Fuel_Group, Build_Year, band_lo, TA_CO2_g_km)

saveRDS(co2_by_build_band, file.path(out_dir, "co2_by_build_band.rds"))


# ---- Add TA_CO2_g_km (fuel x build year x engine band) to the fleet file ----
co2_by_build_band <- readRDS(file.path(out_dir, "co2_by_build_band.rds"))
engine_breaks_lca <- c(0, 1150, 1550, 2050, 2550, Inf)   # same edges as Part A and 03_full_lca.py

fleet_all_with_retired <- fleet_all_with_retired %>%
  select(-any_of("TA_CO2_g_km")) %>%
  mutate(band_lo = as.numeric(as.character(cut(engine_size, engine_breaks_lca,
                                               labels = head(engine_breaks_lca, -1), right = FALSE)))) %>%
  left_join(co2_by_build_band, by = c("Fuel_Group", "Build_Year", "band_lo")) %>%
  select(-band_lo)

# Check: CO2 should rise with engine size within each fuel
fleet_all_with_retired %>%
  filter(Type == "In_Use", Year == 2024, Count > 0, !is.na(TA_CO2_g_km)) %>%
  mutate(size = cut(engine_size, engine_breaks_lca, right = FALSE)) %>%
  group_by(Fuel_Group, size) %>%
  summarise(TA_CO2 = round(weighted.mean(TA_CO2_g_km, Count), 1), .groups = "drop") %>%
  print(n = Inf)


# Make sure you're exporting the STACKED table, not fleet_all
fleet_export <- fleet_all_with_retired %>% as.data.frame()   # fwrite doesn't like data.table quirks in some setups

fwrite(fleet_export,
       csv_gz_path,
       row.names = FALSE,
       sep = ",",
       dec = ".",
       nThread = 4,
       compress = "gzip") # This creates .gz file automatically

cat("File created: Fleet_Composition_Full.csv.gz\n")

# To read it back:
fleet_data <- fread(csv_gz_path)

# Check it worked
cat("Rows in saved file:", nrow(fleet_data), "\n")
cat("Columns in saved file:", ncol(fleet_data), "\n")
head(fleet_data)

# Final message
cat("\n", strrep("=", 60), "\n")
cat("FILE SAVED SUCCESSFULLY")
cat("\n", strrep("=", 60), "\n")
cat("Path:", csv_gz_path, "\n")
cat("File size (MB):", round(file.size(csv_gz_path) / 1e6, 1), "\n")
cat("\nData summary:\n")
cat("  - Rows:", format(nrow(fleet_data), big.mark = ","), "\n")
cat("  - Columns:", ncol(fleet_data), "\n")
cat("  - Years:", paste(unique(fleet_data$Year), collapse = ", "), "\n")
cat(strrep("=", 60), "\n")





# ============================================
# FIGURES: VEHICLE ORIGIN AND REGION ANALYSIS
# ============================================

library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(patchwork)
library(viridis)


# -------------------------------------------------------------------
# FIGURE 2: BEV Origin Breakdown (2024)
# -------------------------------------------------------------------

# Top origins for BEV (group smaller origins)
# Aggregate BEV origin by Region only
bev_origin_top <- bev_country_2024 %>%
  # Combine USA with Other (rename USA to Other)
  mutate(Region = ifelse(Region %in% c("USA", "Other"), "Other", Region)) %>%
  group_by(Region) %>%
  summarise(Share = sum(Share, na.rm = TRUE), .groups = "drop") %>%
  
  arrange(desc(Share))

# Create color palette for regions
bev_colors <- c(
  "China" = "#D62728",      # Red
  "EU" = "#1F77B4",         # Blue
  "UK" = "#FF7F0E",         # Orange
  "Korea" = "#9467BD",      # Purple
  "Japan" = "#2CA02C",      # Green
  "Other" = "#8C564B"         # Brown
)

# Assign colors to groups - FIXED: using bev_colors (not bev_region_colors)
bev_origin_top <- bev_origin_top %>%
  mutate(Color = bev_colors[Region])

# Create the plot
p_bev_origin <- ggplot(bev_origin_top, aes(x = reorder(Region, Share), y = Share, fill = Region)) +
  geom_bar(stat = "identity", width = 0.6, alpha = 0.9) +
  geom_text(aes(label = paste0(round(Share, 1), "%")), 
            hjust = -0.1, size = 5, fontface = "bold") +
  scale_fill_manual(values = setNames(bev_origin_top$Color, bev_origin_top$Region)) +
  coord_flip() +
  labs(
    # title = "B) Origin of Battery Electric Vehicles by Region (2024)",
    # subtitle = "China leads at 24.3%, EU combined accounts for ~46%",
    x = "Manufacturing Region",
    y = "Share of BEV Fleet (%)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 15, hjust = 0.5),
    plot.subtitle = element_text(size = 11, color = "gray40", hjust = 0.5),
    axis.text = element_text(size = 12),
    axis.title = element_text(face = "bold", size = 12),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  scale_y_continuous(limits = c(0, 50), breaks = seq(0, 50, 10))

print(p_bev_origin)

# -------------------------------------------------------------------
# FIGURE 3: China's BEV Share Trend (2014-2024)
# -------------------------------------------------------------------

# Extract China BEV trend
china_trend <- bev_new_region %>%
  filter(Region == "China") %>%
  select(Year = Data_Year, Share)

# Add EU and UK for comparison
region_trend <- bev_new_region %>%
  # filter(Data_Year >= 2019) %>%
  # Combine smaller regions into "Other"
  mutate(Region = ifelse(Region %in% c("EU", "UK", "China", "Japan", "Korea"), 
                         Region, "Other")) %>%
  group_by(Data_Year, Region) %>%
  summarise(
    Share = sum(Share, na.rm = TRUE),
    Reg = sum(Reg, na.rm = TRUE),  # Keep Reg for totals
    .groups = "drop"
  )

print(region_trend, n = Inf)

check_sums <- region_trend%>%
  group_by(Data_Year) %>%
  summarise(Total = sum(Share, na.rm = TRUE), .groups = "drop")
print(check_sums)



# Calculate yearly totals (your version)
yearly_total <- region_trend %>%
  #filter(Data_Year >= 2019) %>%
  group_by(Data_Year) %>%
  summarise(
    Total_Reg = sum(Reg, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Total_Label = ifelse(
      Total_Reg >= 1000,
      paste0(round(Total_Reg / 1000, 0), "k"),
      paste0(round(Total_Reg, 0))
    )
  )

table <- region_trend %>%
  group_by(Data_Year, Region) %>%
  summarise(
    Total_Reg = sum(Reg, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    id_cols = Data_Year,           # One row per year
    names_from = Region,
    values_from = Total_Reg,
    values_fill = 0                # Fill missing with 0
  ) %>%
  mutate(
    Total = rowSums(across(where(is.numeric)), na.rm = TRUE),
    Total_Label = ifelse(
      Total >= 1000000,
      paste0(round(Total / 1000000, 1), "M"),
      paste0(round(Total / 1000, 0), "k")
    )
  ) %>%
  select(Data_Year, China, EU, UK, Japan, Korea, Other, Total, Total_Label)

print(table, n = Inf)

p_stacked_counts <- ggplot(region_trend, aes(x = factor(Data_Year), y = Share, fill = Region)) +
  geom_bar(stat = "identity", position = "fill", width = 0.7, alpha = 0.9) +
  # Add percentage labels inside bars
  geom_text(aes(label = ifelse(Share > 5, paste0(round(Share, 1), "%"), "")),
            position = position_fill(vjust = 0.5), 
            size = 3.5, color = "white", fontface = "bold") +
  # Add total registration counts above bars
  geom_text(data = yearly_total,
            aes(x = factor(Data_Year), y = 1.05, label = Total_Label),
            inherit.aes = FALSE, size = 3.5, color = "black", fontface = "bold") +
  scale_fill_manual(values = c(
    "China" = "#D62728",
    "EU" = "#1F77B4",
    "UK" = "#FF7F0E",
    "Japan" = "#2CA02C",
    "Korea" = "#9467BD",
    "Other" = "#8C564B"         # Brown
  )) +
  scale_y_continuous(labels = percent_format(accuracy = 1), 
                     breaks = seq(0, 1, 0.2)) +
  labs(
    # title = "C) New BEV Registrations by Manufacturing Region (2019-2024)",
    #subtitle = "Numbers above bars show total BEV registrations (thousands)",
    x = "Year",
    y = "Share of New BEV Registrations (%)",
    fill = "Manufacturing Region"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, color = "gray40", hjust = 0.5),
    axis.text = element_text(size = 11, face = "bold"),
    axis.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

print(p_stacked_counts)



# -------------------------------------------------------------------
# FIGURE 5: Stacked Area - Origin Evolution (2014-2024)
# -------------------------------------------------------------------

# Prepare stacked area data for new registrations
stacked_data <- data %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Data_Year, Region) %>%
  summarise(Reg = sum(Vehicle_Stock_GB, na.rm = TRUE), .groups = "drop") %>%
  group_by(Data_Year) %>%
  mutate(Share = 100 * Reg / sum(Reg)) %>%
  ungroup()
print(stacked_data)

yearly_totals <- stacked_data %>%
  group_by(Data_Year) %>%
  summarise(
    Total_Reg = sum(Reg, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # Simple formatting: millions with 1 decimal, or thousands with k
    Total_Label = ifelse(
      Total_Reg >= 1000000,
      paste0(round(Total_Reg / 1000000, 3), "M"),
      paste0(round(Total_Reg / 1000, 0), "k")
    )
  )

print(yearly_totals)

# Filter to key regions
stacked_data <- stacked_data %>%
  mutate(Region = ifelse(Region %in% c("EU", "UK", "China", "Japan", "Korea"), 
                         Region, "Other")) 

p_stacked <- ggplot(stacked_data, aes(x = factor(Data_Year), y = Share, fill = Region)) +
  geom_bar(stat = "identity", position = "fill", width = 0.7, alpha = 0.9) +
  # Add percentage labels inside bars
  geom_text(aes(label = ifelse(Share > 5, paste0(round(Share, 1), "%"), "")),
            position = position_fill(vjust = 0.5), 
            size = 3.5, color = "white", fontface = "bold") +
  # Add total registration counts above bars
  geom_text(data = yearly_totals,
            aes(x = factor(Data_Year), y = 1.05, label = Total_Label),
            inherit.aes = FALSE, size = 3.5, color = "black", fontface = "bold") +
  scale_fill_manual(values = c(
    "China" = "#D62728",
    "EU" = "#1F77B4",
    "UK" = "#FF7F0E",
    "Japan" = "#2CA02C",
    "Korea" = "#9467BD",
    "Other" = "#8C564B"         # Brown
  )) +
  scale_y_continuous(labels = percent_format(accuracy = 1), 
                     breaks = seq(0, 1, 0.2)) +
  labs(
    #title = "New Vehicle Registrations by Manufacturing Region (2014-2024)",
    #subtitle = "Numbers above bars show total BEV registrations (thousands)",
    x = "Year",
    y = "Share of New Vehicle Registrations (%)",
    fill = "Manufacturing Region"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, color = "gray40", hjust = 0.5),
    axis.text = element_text(size = 11, face = "bold"),
    axis.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

print(p_stacked)


# -------------------------------------------------------------------
# FIGURE 6: Origin Slopes - Rate of Change
# -------------------------------------------------------------------

# # Focus on key fuel-region combinations with significant slopes
# slopes_plot <- origin_slopes %>%
#   filter(abs(slope_pp) > 0.2) %>%
#   arrange(slope_pp) %>%
#   mutate(
#     Label = paste0(Region, " (", Fuel_Group, ")"),
#     Direction = ifelse(slope_pp > 0, "Increasing", "Decreasing")
#   ) %>%
#   slice_max(order_by = abs(slope_pp), n = 15)
# 
# p_slopes <- ggplot(slopes_plot, aes(x = reorder(Label, slope_pp), y = slope_pp, fill = Direction)) +
#   geom_bar(stat = "identity", width = 0.7, alpha = 0.85) +
#   geom_hline(yintercept = 0, linetype = "solid", color = "black", size = 0.5) +
#   geom_text(aes(label = paste0(round(slope_pp, 2), " pp/yr")), 
#             hjust = ifelse(slopes_plot$slope_pp > 0, -0.1, 1.1), 
#             size = 3.5, fontface = "bold") +
#   scale_fill_manual(values = c("Increasing" = "#2CA02C", "Decreasing" = "#D62728")) +
#   coord_flip() +
#   labs(
#     title = "Rate of Change in Regional Share by Fuel Type (2019-2024)",
#     subtitle = "China BEV share increasing at 4.2 percentage points per year",
#     x = "Region (Fuel Type)",
#     y = "Change in Share (Percentage Points per Year)",
#     fill = "Trend"
#   ) +
#   theme_minimal(base_size = 12) +
#   theme(
#     legend.position = "bottom",
#     plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
#     plot.subtitle = element_text(size = 11, color = "gray40", hjust = 0.5),
#     axis.text = element_text(size = 10),
#     axis.title = element_text(face = "bold"),
#     panel.grid.major.y = element_blank(),
#     panel.grid.minor = element_blank()
#   )
# 
# print(p_slopes)






# -------------------------------------------------------------------
# FIGURE 9: Fuel Mix by Region (2024)
# -------------------------------------------------------------------

# Prepare fuel mix data
fuel_mix_2024 <- fleet_complete %>%
  filter(Data_Year == 2024) %>%
  mutate(Region = ifelse(Region %in% c("EU", "UK", "China", "Japan", "Korea"), 
                         Region, "Other")) %>%
  group_by(Region, Fuel_Group) %>%
  summarise(Vehicles = sum(Fleet_Count, na.rm = TRUE), .groups = "drop") %>%
  group_by(Region) %>%
  mutate(Share = 100 * Vehicles / sum(Vehicles)) %>%
  filter(Region %in% c("EU", "China", "UK", "Japan", "Korea","Other"))

p_fuel_mix <- ggplot(fuel_mix_2024, aes(x = Region, y = Share, fill = Fuel_Group)) +
  geom_bar(stat = "identity", position = "stack", width = 0.6, alpha = 0.85) +
  geom_text(aes(label = ifelse(Share > 5, paste0(round(Share, 1), "%"), "")),
            position = position_stack(vjust = 0.5), size = 3.5, color = "white", fontface = "bold") +
  scale_fill_brewer(palette = "Set1", name = "Fuel Type") +
  labs(
    #title = "Fuel Mix by Manufacturing Region (2024)",
    #subtitle = "Petrol and Diesel dominate in all regions, but EU has higher HEV/PHEV shares",
    x = "Manufacturing Region",
    y = "Share of Vehicles (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, color = "gray40", hjust = 0.5),
    axis.text = element_text(size = 11),
    axis.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  scale_y_continuous(breaks = seq(0, 100, 20), labels = function(x) paste0(x, "%"))

print(p_fuel_mix)




#-----------------------------------------
# Adding uncertainty/sensitivity analysis
#-----------------------------------------
run_scenario <- function(growth_mult = 1, max_age = 30, zev_scenario = "baseline") {
  zev_scenario <- as.character(zev_scenario)
  
  # FIXED: Removed the extra 'zev_scenario' at the end
  fuel_shares_use <- switch(zev_scenario,
                            "baseline" = fuel_shares_baseline,
                            "mild"     = fuel_shares_70pct,
                            "medium"   = fuel_shares_60pct,
                            stop("Unknown ZEV scenario: ", zev_scenario))
  
  natcop_adj <- natcop_targets %>% mutate(Target_Fleet = Target_Fleet * growth_mult)
  fleet_base <- fleet_2024_complete %>% filter(Vehicle_Age <= max_age)
  retire_use <- retirement_avg %>% filter(Vehicle_Age <= max_age)
  
  res <- project_fleet(fleet_base,
                       retire_use,
                       fuel_shares_use,
                       natcop_adj,
                       engine_sales_distribution)
  
  # Extract 2037 results with fuel-mix-sensitive metrics
  fleet_2037 <- bind_rows(res$fleet) %>% filter(Year == 2037)
  
  # CORRECTED: Use the actual column name 'Required_Sales'
  total_sales <- sum(res$sales$Required_Sales, na.rm = TRUE)
  
  fleet_2037 %>%
    summarise(
      # Total fleet (structurally fixed by NATCOP - won't vary much)
      Fleet_2037 = sum(Fleet),
      
      # Average age (diluted by 2024 base - weak signal)
      Avg_Age_2037 = sum(Vehicle_Age * Fleet) / sum(Fleet),
      
      # PRIMARY METRICS - these will actually show ZEV scenario effects
      BEV_Share_2037 = sum(Fleet[Fuel_Group == "BEV"]) / sum(Fleet),
      Fossil_Fleet_2037 = sum(Fleet[Fuel_Group %in% c("Petrol", "Diesel")]),
      
      # Additional useful metric for manufacturing/embodied carbon trade-off
      Total_Sales_2025_2037 = total_sales
    )
}

# Test it runs
test_result <- run_scenario()
print(test_result)

# Build parameter grid
param_grid <- expand.grid(
  growth_mult   = c(0.9, 1.0, 1.1),      # NATCOP growth ±10%
  max_age       = c(20,25, 30),         # retirement cutoff
  zev_scenario  = c("baseline", "mild", "medium"),
  stringsAsFactors = FALSE
)

# Run sensitivity analysis
sensitivity_results <- param_grid %>%
  rowwise() %>%
  mutate(out = list(run_scenario(growth_mult, max_age, zev_scenario))) %>%
  unnest(out)

print(sensitivity_results)

# Verify the fix worked
print(unique(sensitivity_results$zev_scenario))
print(class(sensitivity_results$zev_scenario))

# Visualization - now showing metrics that actually respond to ZEV scenarios
library(ggplot2)
library(tidyr)

# Reshape for faceted visualization
sensitivity_results %>%
  pivot_longer(
    cols = c(BEV_Share_2037, Fossil_Fleet_2037, Avg_Age_2037, Total_Sales_2025_2037),
    names_to = "Metric",
    values_to = "Value"
  ) %>%
  ggplot(aes(x = growth_mult, y = Value, color = factor(max_age), shape = zev_scenario)) +
  geom_point(size = 2.5) +
  geom_line(aes(group = interaction(max_age, zev_scenario)), alpha = 0.4) +
  facet_wrap(~Metric, scales = "free_y") +
  labs(
    # title = "Sensitivity Analysis: Key Fleet Metrics in 2037",
    #subtitle = "Note: BEV_Share and Fossil_Fleet show clear ZEV scenario effects",
    x = "NATCOP Growth Multiplier",
    y = "Metric Value",
    color = "Max Age (years)",
    shape = "ZEV Scenario"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# Summary statistics by ZEV scenario
sensitivity_results %>%
  group_by(zev_scenario) %>%
  summarise(
    BEV_Share_Mean = mean(BEV_Share_2037),
    BEV_Share_SD = sd(BEV_Share_2037),
    Fossil_Fleet_Mean = mean(Fossil_Fleet_2037),
    Fossil_Fleet_SD = sd(Fossil_Fleet_2037),
    Age_Mean = mean(Avg_Age_2037),
    Age_SD = sd(Avg_Age_2037),
    Total_Sales_Mean = mean(Total_Sales_2025_2037),
    Total_Sales_SD = sd(Total_Sales_2025_2037),
    .groups = 'drop'
  ) %>%
  print()

# Additional analysis: Interaction effects
sensitivity_results %>%
  group_by(growth_mult, max_age) %>%
  summarise(
    BEV_Spread = max(BEV_Share_2037) - min(BEV_Share_2037),
    Fossil_Spread = max(Fossil_Fleet_2037) - min(Fossil_Fleet_2037),
    .groups = 'drop'
  ) %>%
  print()

# Correlation matrix
cor(sensitivity_results[, c("growth_mult", "max_age", "BEV_Share_2037", 
                            "Fossil_Fleet_2037", "Avg_Age_2037", 
                            "Total_Sales_2025_2037")], 
    use = "complete.obs") %>%
  round(3) %>%
  print()




#---------------------------------------------------
# Strengthening validation with a genuine back-test
# FIXED: Properly maps historical data to internal year labels
#---------------------------------------------------
# STEP 1: Aggregate fleet by Year × Age × Fuel for ALL fuel types
survival_year_all <- fleet_complete %>%
  filter(!is.na(Vehicle_Age), Fuel_Group!="Other") %>%  # Remove "Other" but keep ALL others
  group_by(Fuel_Group, Vehicle_Age,Data_Year) %>%
  summarise(Fleet = sum(Fleet_Count, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(Fuel_Group, Data_Year, Vehicle_Age)

# STEP 2: Create diagonal match (t,a) → (t+1,a+1)
survival_year_next_all <- survival_year_all %>%
  mutate(
    Data_Year = Data_Year - 1,
    Vehicle_Age = Vehicle_Age - 1
  ) %>%
  rename(Fleet_next = Fleet)

survival_year_all <- survival_year_all %>%
  left_join(survival_year_next_all,
            by = c("Fuel_Group", "Data_Year", "Vehicle_Age")) %>%
  filter(Fleet > 0)

# STEP 3: Compute annual survival & retirement for ALL fuels
survival_year_all <- survival_year_all %>%
  mutate(
    Annual_Survival = Fleet_next / Fleet,
    Annual_Survival = pmin(pmax(Annual_Survival, 0), 1),
    Annual_Retirement = 1 - Annual_Survival
  ) %>%
  filter(!is.na(Annual_Survival))

# Save with year information
survival_by_year_all <- survival_year_all

# Check what fuel types we have
cat("\n=== FUEL TYPES IN SURVIVAL CALCULATION ===\n")
print(unique(survival_by_year_all$Fuel_Group))

# Calibrate using only data through 2019
retirement_backtest <- survival_by_year_all %>%
  filter(Data_Year %in% 2017:2019, Vehicle_Age <= 30) %>%
  group_by(Fuel_Group, Vehicle_Age) %>%
  summarise(Retirement_Rate = mean(1 - Annual_Survival, na.rm = TRUE),
            Survival_Rate   = mean(Annual_Survival, na.rm = TRUE), .groups = "drop")

# Base fleet is 2019
fleet_2019 <- fleet_complete %>% filter(Data_Year == 2019, Vehicle_Age <= 30)

# Historical fuel shares for 2020-2024 (actual data)
fuel_shares_historical <- data %>%
  filter(Data_Year %in% 2020:2024, Vehicle_Age == 0) %>%
  group_by(Data_Year, Fuel_Group) %>%
  summarise(n = sum(Vehicle_Stock_GB), .groups = "drop") %>%
  group_by(Data_Year) %>%
  mutate(sale_percentage = n / sum(n)) %>%
  rename(Year = Data_Year) %>%
  ungroup()

# Historical NATCOP targets for 2020-2024 (actual data)
natcop_historical <- data %>% 
  filter(Data_Year %in% 2020:2024) %>%
  group_by(Data_Year) %>% 
  summarise(Target_Fleet = sum(Vehicle_Stock_GB)) %>%
  rename(Year = Data_Year) %>%
  ungroup()

# CRITICAL FIX: Shift historical data to the internal year labels
# The function expects:
#   - Base fleet to be labeled as "2024"
#   - Loop runs from 2025 to 2037
# So we need to map:
#   - 2019 base fleet → label as 2024
#   - 2020 actual data → label as 2025 (1st forecast year)
#   - 2021 actual data → label as 2026 (2nd forecast year)
#   - 2022 actual data → label as 2027 (3rd forecast year)
#   - 2023 actual data → label as 2028 (4th forecast year)
#   - 2024 actual data → label as 2029 (5th forecast year)
#   - 2025-2037 → use 2024 data as projection (for remaining years)

# Shift fuel shares
fuel_shares_shifted <- fuel_shares_historical %>%
  mutate(
    # Shift Year: 2020→2025, 2021→2026, ..., 2024→2029
    Year_Shifted = Year + 5
  ) %>%
  select(Year = Year_Shifted, Fuel_Group, sale_percentage)

# Shift NATCOP targets
natcop_shifted <- natcop_historical %>%
  mutate(
    Year_Shifted = Year + 5
  ) %>%
  select(Year = Year_Shifted, Target_Fleet)

# Now extend to 2037 using 2024 (now at 2029) as projection
# We have shifted data for 2025-2029 (originally 2020-2024)
# Need to fill 2030-2037

# Get the last shifted year's data (originally 2024 → shifted to 2029)
last_shifted_fuel <- fuel_shares_shifted %>% 
  filter(Year == 2029) %>%
  select(Fuel_Group, sale_percentage)

last_shifted_natcop <- natcop_shifted %>% 
  filter(Year == 2029) %>%
  pull(Target_Fleet)

# Extend fuel shares for 2030-2037 using 2029 data
fuel_shares_extended <- bind_rows(
  fuel_shares_shifted,
  expand.grid(Year = 2030:2037, Fuel_Group = unique(last_shifted_fuel$Fuel_Group)) %>%
    left_join(last_shifted_fuel, by = "Fuel_Group") %>%
    mutate(sale_percentage = ifelse(is.na(sale_percentage), 0.2, sale_percentage))
)

# Extend NATCOP targets for 2030-2037
natcop_extended <- bind_rows(
  natcop_shifted,
  tibble(
    Year = 2030:2037,
    Target_Fleet = last_shifted_natcop
  )
)

# Now run the backtest
# IMPORTANT: The base fleet (2019) will be labeled as 2024 internally
backtest <- project_fleet(
  base_fleet = fleet_2019,
  retirement_rates = retirement_backtest,
  fuel_shares = fuel_shares_extended,
  natcop_targets = natcop_extended,
  engine_sales_distribution = engine_sales_distribution
)

# Extract results for validation
if (!is.null(backtest)) {
  
  # The internal year 2029 corresponds to actual 2024
  # (because 2019 → 2024 is a 5-year shift)
  
  # Compare predicted 2024 (internal year 2029) vs actual 2024
  predicted_2024 <- bind_rows(backtest$fleet) %>% 
    filter(Year == 2029) %>%  # 2029 internal = 2024 actual
    group_by(Fuel_Group) %>% 
    summarise(Predicted = sum(Fleet))
  
  actual_2024 <- data %>% 
    filter(Data_Year == 2024) %>%
    group_by(Fuel_Group) %>% 
    summarise(Actual = sum(Vehicle_Stock_GB))
  
  comparison <- predicted_2024 %>% 
    full_join(actual_2024, by = "Fuel_Group") %>%
    mutate(
      Predicted = ifelse(is.na(Predicted), 0, Predicted),
      Actual = ifelse(is.na(Actual), 0, Actual),
      Pct_Error = ifelse(Actual != 0, 100 * (Predicted - Actual) / Actual, NA)
    )
  
  cat("\n========================================\n")
  cat("BACKTEST RESULTS (2019 → 2024):\n")
  cat("========================================\n")
  print(comparison)
  # # summarise(MAPE = mean(abs(Pct_Error), na.rm = TRUE)) %>%
  # #   pull(MAPE)
  # #   summarise(MAPE = mean(abs(Pct_Error), na.rm = TRUE)) %>%
  # #   pull(MAPE)
  # # Overall accuracy
  # total_predicted <- sum(comparison$Predicted)
  # total_actual <- sum(comparison$Actual)
  # average_fuel_type_composition_error <- comparison %>%
  #  # summarise(MAPE = mean(abs(Pct_Error), na.rm = TRUE)) %>%
  #   print(average_fuel_type_composition_error)
  
  
  #  #cat("\nTotal Predicted 2024 Fleet:", format(round(total_predicted), big.mark = ","))
  #  cat("\nTotal Actual 2024 Fleet:  ", format(round(total_actual), big.mark = ","))
  # # cat("\nOverall Error:", round(100 * (total_predicted - total_actual) / total_actual, 2), "%")
  #  cat("\n========================================\n")
  #  
  #  # Also show the accounting to verify the simulation ran correctly
  #  cat("\n=== ACCOUNTING TABLE (showing internal years) ===\n")
  #  print(head(backtest$accounting, 10))
  
  # Enhanced visualization
  library(ggplot2)
  library(tidyr)
  
  comparison <- comparison %>%
    mutate(
      Error_Label = paste0(round(Pct_Error, 1), "%"),
      Error_Direction = ifelse(Pct_Error > 0, "Over-predicted", "Under-predicted")
    )
  
  comparison %>%
    pivot_longer(cols = c(Predicted, Actual), names_to = "Source", values_to = "Count") %>%
    ggplot(aes(x = Fuel_Group, y = Count, fill = Source)) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
    geom_text(aes(label = format(round(Count), big.mark = ",")), 
              position = position_dodge(width = 0.9), vjust = -0.5, size = 3.5) +
    geom_text(data = comparison,
              aes(x = Fuel_Group, 
                  y = pmax(Predicted, Actual) * 1.12, 
                  label = Error_Label,
                  color = Error_Direction),
              size = 4, fontface = "bold", inherit.aes = FALSE) +
    scale_color_manual(values = c("Over-predicted" = "#e74c3c", 
                                  "Under-predicted" = "#3498db")) +
    labs(
      #title = "Backtest Validation: Predicted vs Actual 2024 Fleet",
      # subtitle = paste0(
      #   "Model: 2017-2019 calibration → 2020-2024 forecast | ",
      #   "Overall Error: ", round(100 * (total_predicted - total_actual) / total_actual, 2), "%"
      #),
      x = "Fuel Group",
      y = "Fleet Count",
      fill = "Source",
      color = "Prediction"
    ) +
    scale_y_continuous(labels = scales::comma) +
    theme_minimal() +
    theme(
      legend.position = "bottom",
      plot.title = element_text(size = 14, face = "bold")
    )
}


# Enhanced visualization WITHOUT percentage labels
comparison %>%
  pivot_longer(cols = c(Predicted, Actual), names_to = "Source", values_to = "Count") %>%
  ggplot(aes(x = Fuel_Group, y = Count, fill = Source)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  geom_text(aes(label = format(round(Count), big.mark = ",")), 
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3.5) +
  # REMOVED: geom_text for error labels
  labs(
    x = "Fuel Group",
    y = "Fleet Count",
    fill = "Source"
  ) +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal() +
  theme(
    legend.position = "right"
  )




# ============================================
# EXTRACT REAL MILEAGE PATTERNS FROM YOUR DATA
# ============================================

# 1. Get actual mileage by age, fuel, and size class
real_mileage_by_age_size <- fleet_2024_complete %>%
  filter(!is.na(Avg_Mileage_Calibrated), !is.na(vehicle_class), Vehicle_Age <= 25) %>%
  group_by(Fuel_Group, vehicle_class, Vehicle_Age) %>%
  summarise(
    Avg_Mileage = weighted.mean(Avg_Mileage_Calibrated, Fleet_Count, na.rm = TRUE),
    Total_Fleet = sum(Fleet_Count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Fuel_Group, vehicle_class, Vehicle_Age)

# View the results
print("=== REAL MILEAGE BY FUEL, SIZE, AND AGE ===")
print(real_mileage_by_age_size, n = Inf)


#===================================

# paper_age_table <- results$fleet[["2024"]] %>%
#   mutate(age_band = case_when(
#     Vehicle_Age <= 5 ~ "0-5",
#     Vehicle_Age <= 10 ~ "6-10",
#     Vehicle_Age <= 15 ~ "11-15",
#     Vehicle_Age <= 20 ~ "16-20",
#     Vehicle_Age <= 25 ~ "21-25",
#     TRUE ~ "26-30"
#   )) %>% filter (Avg_CO2 !="NA")%>%
#   group_by(Fuel_Group, age_band) %>%
#   summarise(
#     Avg_CO2_gkm = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE),
#     Avg_Mileage = weighted.mean(Avg_Mileage_Calibrated, Fleet, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   arrange(Fuel_Group, age_band)
# print(paper_age_table,n=Inf)
# 
# 
# 
# paper_emissions_table <- results$fleet[["2024"]] %>%
#   filter(Fuel_Group %in% c("Petrol", "Diesel", "HEV", "PHEV", "BEV"),Avg_CO2 !="NA") %>%
#   # Extract vehicle class from the combined field
#   mutate(
#     vehicle_class_clean = case_when(
#       grepl("^Small", vehicle_class) ~ "Small",
#       grepl("^Medium", vehicle_class) ~ "Medium",
#       grepl("^Large", vehicle_class) ~ "Large",
#       grepl("^Very Large", vehicle_class) ~ "Very Large",
#       TRUE ~ NA_character_
#     )
#   ) %>%
#   filter(!is.na(vehicle_class_clean)) %>%
#   group_by(vehicle_class_clean, Fuel_Group) %>%
#   summarise(
#     Avg_CO2_gkm = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE),
#     Avg_Mileage_miles = weighted.mean(Avg_Mileage_Calibrated, Fleet, na.rm = TRUE),
#     N_Vehicles = sum(Fleet, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   mutate(
#     vehicle_class_clean = factor(vehicle_class_clean, 
#                                  levels = c("Small", "Medium", "Large", "Very Large"))
#   ) %>%
#   arrange(vehicle_class_clean, Fuel_Group)
# 
# print(paper_emissions_table, n = Inf)
# # ============================================
# # SECTION 1: GREG'S ORIGINAL g/km VALUES
# # ============================================
# # ============================================
# # CORRECTED EMISSIONS FACTORS — addressing Greg's review
# # ============================================
# # Sources:
# #  - T&E (2025) "Smoke Screen: The Growing PHEV Emissions Scandal" — real-world
# #    PHEV average ~139 g/km vs ~28 g/km official (5x gap)
# #  - European Commission (2024) — 2021 PHEV registrations: 139.5 g/km real-world
# #    vs 180.3 g/km for conventional ICE (only 23% lower, not ~78% as WLTP implies)
# #  - ICCT (2024) — HEVs grouped with conventional ICE in real-world analysis;
# #    the distinct benefit of non-plug-in hybrids is modest and not separately
# #    quantified in available EU fleet data
# #
# # APPROACH: keep Greg's original blended new-car target unchanged, then split
# # it across fuel types using SMALL, literature-anchored relative differences.
# # Petrol/Diesel are scaled UP to compensate for any HEV/PHEV discount, so the
# # sales-weighted average always equals the original blended target — no
# # double-counting of favourable assumptions.
# 
# # CCC surface transport target (Balanced Net Zero Pathway from the report)
# # Values for 2024-2035
# ccc_surface_residual <- data.frame(
#   Year = 2024:2035,
#   CCC_Surface_CO2_Mt = c(98, 92, 87, 81, 76, 69, 62, 55, 49, 43, 38, 32)
# )
# 
# # Verify the data
# cat("\n=== CCC SURFACE TARGETS (2024-2035) ===\n")
# print(ccc_surface_residual)
# 
# 
# 
# size_multiplier_from_data <- paper_emissions_table%>%
#   mutate(vehicle_class_clean = ifelse(
#     Fuel_Group == "HEV" & vehicle_class_clean == "Large", "Very Large", vehicle_class_clean
#   )) %>%
#   group_by(vehicle_class_clean, Fuel_Group) %>%
#   summarise(
#     Avg_CO2_gkm = weighted.mean(Avg_CO2_gkm, N_Vehicles, na.rm = TRUE),
#     Avg_Mileage_miles = weighted.mean(Avg_Mileage_miles, N_Vehicles, na.rm = TRUE),
#     N_Vehicles = sum(N_Vehicles),
#     .groups = "drop"
#   )%>%
#   group_by(Fuel_Group) %>%
#   mutate(
#     fuel_avg_CO2   = weighted.mean(Avg_CO2_gkm, N_Vehicles, na.rm = TRUE),
#     size_multiplier = Avg_CO2_gkm / fuel_avg_CO2
#   ) %>%
#   ungroup() %>%
#   select(Fuel_Group, vehicle_class = vehicle_class_clean, size_multiplier)
# 
# print(size_multiplier_from_data, n = Inf)
# 
# 
# emissions_new_cars <- data.frame(
#   Year = 2024:2035,
#   g_per_km = c(paper_emissions_table$Avg_CO2_gkm, 150,150, 147, 145, 139, 130, 130, 130, 130, 130, 130, 130, 130)
# )
# 
# cat("\n=== GREG'S NEW CAR g/km VALUES ===\n")
# print(emissions_new_cars)
# 
# #Modest relative multipliers — deliberately smaller gaps than before
# 
# #in this i want to take the fule muliper to emission per vehicle class 
# 
# # ============================================
# # UPDATED: Exclude BEV, HEV, PHEV from fleet
# # ============================================
# 
# get_emissions_factor <- function(build_year, fuel) {
#   # Only Petrol and Diesel contribute to emissions
#   if(fuel %in% c("Petrol", "Diesel", "HEV", "PHEV")) {
#     # Use the build year to determine g/km
#     val <- emissions_new_cars$g_per_km[emissions_new_cars$Year == build_year]
#     if(length(val) > 0) return(val)
#     if(build_year < 2027) return(150)
#     if(build_year > 2035) return(130)
#     return(150)
#   }
#   return(0)
# }
# 
# calculate_emissions <- function(fleet_data, scenario_name) {
#   non_zero_emission_fleet <- fleet_data %>%
#     filter(Fuel_Group %in% c("Petrol", "Diesel", "HEV", "PHEV")) %>%
#     mutate(Build_Year = Year - Vehicle_Age)  # Calculate when car was built
#   
#   result <- non_zero_emission_fleet %>%
#     rowwise() %>%
#     mutate(
#       g_per_km = get_emissions_factor(Build_Year, Fuel_Group),  # Use build year
#       annual_km = 11000,
#       emissions_Mt = Fleet * g_per_km * annual_km / 1e12
#     ) %>%
#     group_by(Year) %>%
#     summarise(Car_CO2_Mt = sum(emissions_Mt, na.rm = TRUE)) %>%
#     mutate(Scenario = scenario_name)
#   
#   return(result)
# }
# 
# # Calculate for all scenarios (now only Petrol + Diesel)
# em_baseline <- calculate_emissions(bind_rows(results_baseline$fleet), "Baseline")
# em_70 <- calculate_emissions(bind_rows(results_70pct$fleet), "70% by 2030")
# em_60 <- calculate_emissions(bind_rows(results_60pct$fleet), "60% by 2030")
# em_s4 <- calculate_emissions(bind_rows(results_scenario4$fleet), "Scenario 4")
# 
# all_car_emissions <- bind_rows(em_baseline, em_70, em_60, em_s4)
# 
# # Check the results
# cat("\n=== EMISSIONS FROM PETROL & DIESEL ONLY (BEV/HEV/PHEV EXCLUDED) ===\n")
# print(all_car_emissions)
# ============================================================================
# EMISSIONS MODEL — FULLY CORRECTED VERSION
# Addresses Greg's review: PHEV real-world evidence, HEV real-world correction,
# fuel-shares reconciliation (no favourable bias), and a working size multiplier
# # ============================================================================
# library(dplyr); library(tidyr); library(zoo); library(ggplot2)
# 
# # ----------------------------------------------------------------------------
# # CONSTANTS — every non-measured number here has a citation
# # ----------------------------------------------------------------------------
# HEV_REALWORLD_UPLIFT <- 1.15   # ICCT (2024): 14-20% real-world gap for ICE+HEV, midpoint used
# PHEV_REALWORLD_GKM   <- 139    # T&E (2025) "Smoke Screen" / EC (2024) OBFCM data — real-world
# # PHEV average; held CONSTANT (no age/size trajectory: no data exists)
# 
# ccc_surface_residual <- data.frame(
#   Year = 2024:2035,
#   CCC_Surface_CO2_Mt = c(98, 92, 87, 81, 76, 69, 62, 55, 49, 43, 38, 32)
# )
# 
# # Greg's original blended new-car target (unchanged) — used ONLY as the
# # reconciliation anchor for the 2030 endpoint below, not applied per-fuel directly
# blended_target_2030 <- 130
# 
# # Relative harshness of reduction between fuels at the 2030 endpoint —
# # small, literature-anchored differences, NOT independent flat assumptions
# relative_multiplier <- tribble(
#   ~Fuel_Group, ~multiplier,
#   "Diesel", 1.03,   # EC (2024): diesel real-world runs slightly above petrol
#   "Petrol", 0.98,
#   "HEV",    0.92    # modest assumed benefit vs ICE — explicitly a judgement call, flagged in text
# )
# 
# # ----------------------------------------------------------------------------
# # HELPER — single source of truth for size-class extraction (used everywhere below)
# # ----------------------------------------------------------------------------
# extract_size_class <- function(vehicle_class_vec) {
#   case_when(
#     grepl("^Small", vehicle_class_vec)      ~ "Small",
#     grepl("^Medium", vehicle_class_vec)     ~ "Medium",
#     grepl("^Very Large", vehicle_class_vec) ~ "Very Large",
#     grepl("^Large", vehicle_class_vec)      ~ "Large",
#     TRUE ~ NA_character_
#   )
# }
# 
# # ============================================================================
# # STEP 1: REAL 2024 ANCHOR (, i.e. Build_Year == 2024)
# # ============================================================================
# real_new_car_anchor <- results$fleet[["2024"]] %>%
#   filter(Fuel_Group %in% c("Petrol","Diesel","HEV"), !is.na(Avg_CO2), Vehicle_Age <= 10) %>%
#   group_by(Fuel_Group, Vehicle_Age) %>%
#   summarise(CO2 = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE),
#             N   = sum(Fleet, na.rm = TRUE), .groups = "drop") %>%
#   group_by(Fuel_Group) %>%
#   arrange(Vehicle_Age, .by_group = TRUE)
# 
# cat("\n=== CO2 BY AGE, 3-10 YEARS (MOT-measured window) ===\n")
# print(real_new_car_anchor, n = Inf)
# 
# # Fit a simple linear trend on the youngest available ages (3-6) and
# # extrapolate back to age 0 — the same style of extrapolation already
# # used elsewhere in this pipeline (e.g. mileage decay curves)
# extrapolate_to_age0 <- function(df) {
#   fit_data <- df %>% filter(Vehicle_Age <= 6)
#   if (nrow(fit_data) < 2) return(df$CO2[which.min(df$Vehicle_Age)])  # fallback: youngest measured point
#   model <- lm(CO2 ~ Vehicle_Age, data = fit_data, weights = N)
#   predict(model, newdata = data.frame(Vehicle_Age = 0))
# }
# 
# real_2024_anchor <- real_new_car_anchor %>%
#   group_by(Fuel_Group) %>%
#   group_modify(~ tibble(CO2_2024_raw = extrapolate_to_age0(.x))) %>%
#   ungroup() %>%
#   mutate(
#     Anchor_Method = "Extrapolated to age 0 from ages 3-6 (no MOT data below age 3)",
#     CO2_2024 = ifelse(Fuel_Group == "HEV", CO2_2024_raw * HEV_REALWORLD_UPLIFT, CO2_2024_raw)
#   )
# 
# cat("\n=== REAL 2024 NEW-CAR ANCHOR (extrapolated to age 0, HEV real-world corrected) ===\n")
# print(real_2024_anchor)
# 
# # ============================================================================
# # STEP 2: FULL-RESOLUTION HISTORICAL g/km BY BUILD YEAR (already-registered fleet)
# # This replaces the flat "old car = 150 g/km" fallback with real, measured,
# # age-specific data — the core fix to the original supervisor critique.
# # ============================================================================
# historical_co2_by_buildyear <- results$fleet[["2024"]] %>%
#   filter(Fuel_Group %in% c("Petrol","Diesel","HEV"), !is.na(Avg_CO2)) %>%
#   group_by(Fuel_Group, Vehicle_Age) %>%
#   summarise(Real_CO2 = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE), .groups = "drop") %>%
#   group_by(Fuel_Group) %>%
#   arrange(Vehicle_Age, .by_group = TRUE) %>%
#   mutate(
#     Real_CO2 = zoo::na.approx(Real_CO2, x = Vehicle_Age, na.rm = FALSE),
#     Real_CO2 = zoo::na.locf(Real_CO2, na.rm = FALSE),                     # fills sparse old-age tail
#     Real_CO2 = zoo::na.locf(Real_CO2, fromLast = TRUE, na.rm = FALSE),
#     Real_CO2 = ifelse(Fuel_Group == "HEV", Real_CO2 * HEV_REALWORLD_UPLIFT, Real_CO2),
#     Build_Year = 2024 - Vehicle_Age
#   ) %>%
#   ungroup() %>%
#   select(Fuel_Group, Build_Year, g_per_km = Real_CO2)
# 
# cat("\n=== HISTORICAL BUILD-YEAR COVERAGE ===\n")
# print(range(historical_co2_by_buildyear$Build_Year))
# 
# # ============================================================================
# # STEP 3: SIZE MULTIPLIERS FROM REAL 2024 FLEET DATA
# # ============================================================================
# paper_emissions_table <- results$fleet[["2024"]] %>%
#   filter(Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV","BEV"), !is.na(Avg_CO2)) %>%
#   mutate(vehicle_class_clean = extract_size_class(vehicle_class)) %>%
#   filter(!is.na(vehicle_class_clean)) %>%
#   group_by(vehicle_class_clean, Fuel_Group) %>%
#   summarise(
#     Avg_CO2_gkm = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE),
#     N_Vehicles  = sum(Fleet, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# # Merge the thin Large/HEV cell (N=539) into Very Large/HEV before using it for anything
# size_multiplier_from_data <- paper_emissions_table %>%
#   mutate(vehicle_class_clean = ifelse(
#     Fuel_Group == "HEV" & vehicle_class_clean == "Large", "Very Large", vehicle_class_clean
#   )) %>%
#   group_by(vehicle_class_clean, Fuel_Group) %>%
#   summarise(
#     Avg_CO2_gkm = weighted.mean(Avg_CO2_gkm, N_Vehicles, na.rm = TRUE),
#     N_Vehicles  = sum(N_Vehicles, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   group_by(Fuel_Group) %>%
#   mutate(
#     fuel_avg_CO2    = weighted.mean(Avg_CO2_gkm, N_Vehicles, na.rm = TRUE),
#     size_multiplier = Avg_CO2_gkm / fuel_avg_CO2
#   ) %>%
#   ungroup() %>%
#   select(Fuel_Group, vehicle_class = vehicle_class_clean, size_multiplier)
# 
# cat("\n=== SIZE MULTIPLIERS (thin Large/HEV cell merged into Very Large) ===\n")
# print(size_multiplier_from_data, n = Inf)
# 
# # ============================================================================
# # STEP 4: RECONCILED 2030 ENDPOINT — Petrol/Diesel/HEV solved so the FULL
# # four-fuel sales-weighted average (including fixed PHEV) hits 130 g/km exactly
# # ============================================================================
# shares_2030 <- fuel_shares_complete %>%
#   filter(Year == 2030, Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV")) %>%
#   mutate(sale_percentage = sale_percentage / sum(sale_percentage))  # renormalise, excl. BEV
# 
# w_phev <- shares_2030$sale_percentage[shares_2030$Fuel_Group == "PHEV"]
# 
# scaled_shares <- shares_2030 %>%
#   filter(Fuel_Group != "PHEV") %>%
#   left_join(relative_multiplier, by = "Fuel_Group")
# 
# k <- (blended_target_2030 - w_phev * PHEV_REALWORLD_GKM) /
#   sum(scaled_shares$sale_percentage * scaled_shares$multiplier)
# 
# fuel_2030_target <- scaled_shares %>%
#   mutate(CO2_2030 = multiplier * k) %>%
#   select(Fuel_Group, CO2_2030) %>%
#   bind_rows(tibble(Fuel_Group = "PHEV", CO2_2030 = PHEV_REALWORLD_GKM))
# 
# cat("\n=== RECONCILED 2030 TARGETS BY FUEL ===\n")
# print(fuel_2030_target)
# 
# # MANDATORY CHECK — must equal 130 exactly, confirms no favourable bias introduced
# check_2030 <- shares_2030 %>%
#   left_join(fuel_2030_target, by = "Fuel_Group") %>%
#   summarise(weighted_avg = weighted.mean(CO2_2030, sale_percentage))
# cat("\n=== RECONCILIATION CHECK (must equal 130.0) ===\n")
# print(check_2030)
# stopifnot(abs(check_2030$weighted_avg - blended_target_2030) < 0.01)
# 
# # ============================================================================
# # STEP 5: FORWARD TRAJECTORY (Build_Year 2025-2037) — glide from the real 2024
# # anchor to the reconciled 2030 endpoint, hold flat after; PHEV constant throughout
# # ============================================================================
# forward_co2_by_buildyear <- real_2024_anchor %>%
#   left_join(fuel_2030_target %>% filter(Fuel_Group != "PHEV"), by = "Fuel_Group") %>%
#   tidyr::crossing(Build_Year = 2025:2037) %>%
#   mutate(g_per_km = ifelse(
#     Build_Year <= 2030,
#     CO2_2024 + (CO2_2030 - CO2_2024) * (Build_Year - 2024) / 6,
#     CO2_2030
#   )) %>%
#   select(Fuel_Group, Build_Year, g_per_km)
# print(forward_co2_by_buildyear)
# 
# # ============================================================================
# # STEP 6: COMBINE HISTORICAL + FORWARD (Petrol/Diesel/HEV only — PHEV handled
# # separately in the lookup function below, since it's constant, not build-year indexed)
# # ============================================================================
# base_gkm_by_buildyear <- bind_rows(historical_co2_by_buildyear, forward_co2_by_buildyear)
# 
# cat("\n=== SAMPLE: HEV g/km BY BUILD YEAR ===\n")
# print(base_gkm_by_buildyear %>% filter(Fuel_Group == "HEV") %>%
#         filter(Build_Year %in% c(2000, 2010, 2020, 2024, 2025, 2030, 2037)))
# 
# # ============================================================================
# # STEP 7: LOOKUP FUNCTION — bug from before fixed (arg no longer shadows column)
# # ============================================================================
# create_emissions_lookup <- function(build_year, fuel, target_class) {
#   if (fuel == "PHEV") {
#     base_gkm <- PHEV_REALWORLD_GKM   # no age/size differentiation — no data exists
#   } else if (fuel == "BEV") {
#     return(0)
#   } else {
#     clamped_year <- pmin(pmax(build_year, min(base_gkm_by_buildyear$Build_Year)),
#                          max(base_gkm_by_buildyear$Build_Year))
#     base_gkm <- base_gkm_by_buildyear %>%
#       filter(Fuel_Group == fuel, Build_Year == clamped_year) %>%
#       pull(g_per_km)
#     if (length(base_gkm) == 0) base_gkm <- ifelse(build_year < 2025, 150, 130)  # safety net only
#   }
#   
#   size_mult <- size_multiplier_from_data %>%
#     filter(Fuel_Group == fuel, vehicle_class == target_class) %>%   # target_class, not vehicle_class — bug fixed
#     pull(size_multiplier)
#   if (length(size_mult) == 0) size_mult <- 1.0
#   
#   base_gkm * size_mult
# }
# 
# # Sanity test
# cat("\n=== TEST CASES ===\n")
# test_cases <- tibble(
#   Build_Year = c(2010, 2024, 2030, 2035, 2035),
#   Fuel       = c("Petrol", "HEV", "Diesel", "PHEV", "Petrol"),
#   Class      = c("Small", "Very Large", "Medium", "Large", "Very Large")
# )
# test_cases %>% rowwise() %>%
#   mutate(g_per_km = create_emissions_lookup(Build_Year, Fuel, Class)) %>%
#   ungroup() %>% print()
# 
# # ============================================================================
# # STEP 8: REVISED EMISSIONS CALCULATION
# # ============================================================================
# calculate_emissions_size_fuel <- function(fleet_data, scenario_name) {
#   fleet_data %>%
#     filter(Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV")) %>%
#     mutate(
#       Build_Year = Year - Vehicle_Age,
#       vehicle_class_clean = coalesce(extract_size_class(vehicle_class), "Medium")  # explicit, stated fallback
#     ) %>%
#     rowwise() %>%
#     mutate(
#       g_per_km = create_emissions_lookup(Build_Year, Fuel_Group, vehicle_class_clean),
#       annual_km = 11000,
#       emissions_Mt = Fleet * g_per_km * annual_km / 1e12
#     ) %>%
#     ungroup() %>%
#     group_by(Year) %>%
#     summarise(Car_CO2_Mt = sum(emissions_Mt, na.rm = TRUE), .groups = "drop") %>%
#     mutate(Scenario = scenario_name)
# }
# 
# # How much of the projected fleet falls back to "Medium" — report this, don't hide it
# # ============================================
# # FIXED: CHECK VEHICLES DEFAULTING TO 'MEDIUM'
# # ============================================
# 
# fallback_check <- bind_rows(results_baseline$fleet) %>%
#   mutate(
#     vehicle_class_clean = extract_size_class(vehicle_class)
#   ) %>%
#   filter(is.na(vehicle_class_clean)) %>%
#   summarise(
#     N = sum(Fleet, na.rm = TRUE),
#     Pct_of_Total = 100 * N / sum(bind_rows(results_baseline$fleet)$Fleet, na.rm = TRUE)
#   )
# 
# cat("\n=== VEHICLES DEFAULTING TO 'MEDIUM' SIZE CLASS ===\n")
# print(fallback_check)
# 
# # Also check by year to see if this is a problem
# fallback_by_year <- bind_rows(results_baseline$fleet) %>%
#   mutate(
#     vehicle_class_clean = extract_size_class(vehicle_class)
#   ) %>%
#   group_by(Year) %>%
#   summarise(
#     Total_Fleet = sum(Fleet, na.rm = TRUE),
#     Missing_Class = sum(Fleet[is.na(vehicle_class_clean)], na.rm = TRUE),
#     Pct_Missing = round(100 * Missing_Class / Total_Fleet, 1),
#     .groups = "drop"
#   )
# 
# cat("\n=== MISSING SIZE CLASS BY YEAR ===\n")
# print(fallback_by_year)
# 
# em_baseline_revised <- calculate_emissions_size_fuel(bind_rows(results_baseline$fleet), "Baseline")
# em_70_revised       <- calculate_emissions_size_fuel(bind_rows(results_70pct$fleet), "70% by 2030")
# em_60_revised        <- calculate_emissions_size_fuel(bind_rows(results_60pct$fleet), "60% by 2030")
# em_s4_revised        <- calculate_emissions_size_fuel(bind_rows(results_scenario4$fleet), "Scenario 4")
# 
# all_car_emissions_revised <- bind_rows(em_baseline_revised, em_70_revised, em_60_revised, em_s4_revised)
