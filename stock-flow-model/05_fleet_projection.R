# ============================================================================
# 05_fleet_projection.R
# ----------------------------------------------------------------------------
# Inflow data and NATCOP targets, SMMT sales forecast, fuel shares (FENCE 3),
#   project_fleet() and the baseline projection 2025-2037.
# Run after 00_setup.R and the previous scripts, in the SAME R session.
# ============================================================================

#=====================================
# data to prepare the inflow data 
#====================================
# ---------------------------
# 2. DATA PREPARATION
# ---------------------------

Forcast_fleet<- fread(file.path(data_dir, "your_forecast_core_trend_2024_2037.csv"))
Forcast_fleet <-Forcast_fleet %>% select(Year,Annual_Growth_Rate,Total_Vehicles,Core_Model)
 # rename(Core_Model = Total_Vehicles) 
# fuel-share forecasts: the original zipped copy if present, otherwise the file written by 03
ff_file <- file.path(data_dir, "fuel_forecasts_updated.zip")
if (!file.exists(ff_file)) ff_file <- file.path(out_dir, "fuel_forecasts_updated.csv.gz")
Fuel_forecast <- fread(ff_file)

Fuel_forecast <- Fuel_forecast %>% 
  mutate(Fuel_percentage = Percentage / 100) %>%
  rename(Year = Data_Year)%>%filter(Model_Used=="Manual (CCC)") 


# Check if percentages sum to 1 for each year
Fuel_check <- Fuel_forecast %>%
  group_by(Year) %>%
  summarise(
    Total = sum(Fuel_percentage, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Check = ifelse(round(Total, 10) == 1, "✓ Yes", "✗ No"))

# Print the result
cat("Check if percentages sum to 1 (100%) for each year:\n")
print(Fuel_check)


# Merge the tables
merged_fleet <- Forcast_fleet %>% select(Annual_Growth_Rate,Core_Model,Year)%>%
  left_join(Fuel_forecast , by = "Year")

# Calculate inflow
merged_fleet <- merged_fleet %>% filter(Year>=2024)%>%
  rename(sale_percentage= Fuel_percentage) %>%
  select(Year,Core_Model, Fuel_Group, sale_percentage,Annual_Growth_Rate)%>% arrange(Fuel_Group,Year)
# View output
print(merged_fleet,wide=Inf)

# setwd("C:\\Users\\fzzb134\\OneDrive - University of Leeds\\Infuze\\R-programming-Infuze\\R-programming_Updated analysis\\New-updated_data\\Excell_files")
# write.csv(merged_fleet,"inflow_model.csv")

# ============================================
# PART 3: LOAD INFLOW DATA AND CREATE SALES FORECAST 2025-2037
# ============================================
# Calculate 2024 base fleet (filtering vehicles age <= 30)
fleet_2024_base <- Forcast_fleet$Total_Vehicles[Forcast_fleet$Year == 2024]
print(fleet_2024_base)

cat("2024 Base Fleet (age <= 30):", format(fleet_2024_base, big.mark = ","), "\n")



# Step 1: Keep ALL columns in inflow_data (for fuel shares, etc.)
inflow_data <- merged_fleet  # Keep all columns, multiple rows per year


# Get fuel shares from inflow data
fuel_shares_all <- inflow_data %>%
  select(Year, Fuel_Group , sale_percentage) %>%
  group_by(Year, Fuel_Group) %>%
  summarise(sale_percentage = mean(sale_percentage), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(sale_percentage = sale_percentage / sum(sale_percentage)) %>%
  ungroup()

# Create complete fuel shares for all years
fuel_shares_complete <- expand.grid(Year = 2025:2037, Fuel_Group = c("Petrol", "Diesel", "BEV", "PHEV", "HEV")) %>%
  left_join(fuel_shares_all, by = c("Year", "Fuel_Group")) %>%
  group_by(Year) %>%
  mutate(
    sale_percentage = ifelse(is.na(sale_percentage), mean(sale_percentage, na.rm = TRUE), sale_percentage),
    sale_percentage = ifelse(is.na(sale_percentage), 0.2, sale_percentage),
    sale_percentage = sale_percentage / sum(sale_percentage)
  ) %>%
  ungroup()

print(fuel_shares_complete,n=Inf)
# Extract fuel future sale shares data
fuel_shares_table <- fuel_shares_complete %>%
  select(Year, Fuel_Group, sale_percentage) %>%
  arrange(Year, Fuel_Group) %>%
  # Convert percentage to percentage format (0-100)
  mutate(
    sale_percentage = sale_percentage * 100,
    sale_percentage = round(sale_percentage, 2)
  ) %>%
  # Pivot to wide format for better readability
  pivot_wider(
    names_from = Fuel_Group,
    values_from = sale_percentage,
    values_fill = 0
  ) %>%
  arrange(Year)

# View the table
print(fuel_shares_table)


# ========================================================================
# FENCE 3 — Save retirement, fuel shares, NATCOP, base fleet
# ========================================================================

saveRDS(retirement_avg,      file.path(out_dir, "retirement_avg.rds"))
saveRDS(fleet_2024_complete, file.path(out_dir, "fleet_2024_complete.rds"))
saveRDS(fleet_complete,      file.path(out_dir, "fleet_complete.rds"))
saveRDS(fuel_shares_complete,file.path(out_dir, "fuel_shares_complete.rds"))
saveRDS(weight_model,        file.path(out_dir, "weight_model.rds"))
saveRDS(growth_rates,        file.path(out_dir, "growth_rates.rds"))
# Save it
saveRDS(bev_country_2024, file.path(out_dir, "bev_country_2024.rds"))

cat("\n=== FENCE 3: retirement/fuel/base objects saved ===\n")
# ========================================================================



# Step 2: Create unique version for target calculation (one row per year)
inflow_unique <- inflow_data %>%
  select(Year, Annual_Growth_Rate, Core_Model) %>%
  distinct() %>%
  arrange(Year)

# Step 3: Calculate cumulative growth and targets using unique data
inflow_unique <- inflow_unique %>%
  mutate(
    Cumulative_Growth = cumprod(1 + coalesce(Annual_Growth_Rate/100, 0)),
    Cumulative_Growth = ifelse(Year == 2024, 1, Cumulative_Growth),
    Target_Fleet = fleet_2024_base * Cumulative_Growth
  )

# Step 4: Create natcop_targets from the unique data
natcop_targets <- inflow_unique %>%
  select(Year, Target_Fleet, Annual_Growth_Rate, Core_Model)

cat("\n=== NATCOP TARGETS (from unique data) ===\n")
print(natcop_targets)


# ============================================
# PART 4: CREATE SALES FORECAST 2025-2037 USING SMMT + GROWTH RATES
# ============================================

# SMMT total sales targets for 2025-2027
target_sales <- data.frame(
  Year = c(2025, 2026, 2027),
  Total_Sales = c(2020520, 2032000, 2058000)  # Already in actual numbers
)

cat("\n=== SMMT TOTAL SALES TARGETS ===\n")
print(target_sales)

# Get growth rates from inflow data
growth_rate <- inflow_data %>%
  select(Year, Annual_Growth_Rate) %>%
  distinct() %>%
  arrange(Year)

# Start from 2027 sales
sales_2027 <- target_sales$Total_Sales[3]

# Calculate sales for 2028-2037 using growth rates
smmt_sales_forecast <- data.frame(Year = 2025:2037)
smmt_sales_forecast$Total_Sales <- NA
smmt_sales_forecast$Total_Sales[1:3] <- target_sales$Total_Sales

for(i in 4:13) {
  yr <- smmt_sales_forecast$Year[i]
  prev_sales <- smmt_sales_forecast$Total_Sales[i-1]
  
  growth <- growth_rate$Annual_Growth_Rate[growth_rate$Year == yr]
  if(length(growth) > 0 && !is.na(growth)) {
    smmt_sales_forecast$Total_Sales[i] <- prev_sales * (1 + growth/100)
  } else {
    smmt_sales_forecast$Total_Sales[i] <- prev_sales * 1.01  # Default 1% growth
  }
}

cat("\n=== COMPLETE SALES FORECAST 2025-2037 ===\n")
print(smmt_sales_forecast)





# ============================================
# PART 5: GET FUEL SHARES FOR NEW SALES
# ============================================





# Calculate sales by fuel type
sales_by_fuel_smmt <- fuel_shares_complete %>%
  left_join(smmt_sales_forecast, by = "Year") %>%
  mutate(
    New_Sales = sale_percentage * Total_Sales,
    Vehicle_Age = 0
  ) %>%
  select(Year, Fuel_Group, New_Sales, Vehicle_Age)

cat("\n=== SALES BY FUEL TYPE (First few years) ===\n")
print(sales_by_fuel_smmt %>% filter(Year <= 2037) %>% pivot_wider(names_from = Fuel_Group, values_from = New_Sales))





#=========================
#project model
#=========================
engine_sales_distribution <- fleet_2024_complete %>%
  
  filter(
    Vehicle_Age == 0,
    !is.na(engine_size)
  ) %>%
  
  mutate(
    engine_size_liters = round(engine_size / 1000, 1)
  ) %>%
  
  group_by(Fuel_Group, engine_size_liters,vehicle_class) %>%
  
  summarise(
    registrations = sum(Fleet_Count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  
  group_by(Fuel_Group) %>%
  
  mutate(
    share = registrations / sum(registrations)
  ) %>%
  
  ungroup()

names(engine_sales_distribution)



#============================================================================================

project_fleet <- function(base_fleet, retirement_rates, fuel_shares,
                          natcop_targets, engine_sales_distribution) {
  if (!"kerb_weight_kg" %in% names(base_fleet)) {
    base_fleet <- base_fleet %>% mutate(kerb_weight_kg = NA_real_)
  }
  
  
  # Get average dimensions by Fuel_Group and vehicle_class from 2024 data
  base_dimensions <- fleet_2024_complete %>%
    filter(!is.na(rdw_length_mm), !is.na(rdw_width_mm), !is.na(rdw_height_mm)) %>%
    group_by(Fuel_Group, vehicle_class) %>%
    summarise(
      avg_length_mm = weighted.mean(rdw_length_mm, Fleet_Count, na.rm = TRUE),
      avg_width_mm  = weighted.mean(rdw_width_mm,  Fleet_Count, na.rm = TRUE),
      avg_height_mm = weighted.mean(rdw_height_mm, Fleet_Count, na.rm = TRUE),
      .groups = "drop"
    )
  
  
  
  fleet_list <- list()
  fleet_list[["2024"]] <- base_fleet %>%
    rename(Fleet = Fleet_Count) %>%
    mutate(Year = 2024,
           engine_size = engine_size,
           engine_size_liters = engine_size / 1000 )%>%
    # kerb_weight_kg should already be in base_fleet, so just select it
    select(Year, Vehicle_Age, Fuel_Group, Fleet, engine_size, engine_size_liters, 
           vehicle_class, kerb_weight_kg, everything())
  
  accounting <- data.frame()
  sales_by_fuel_list   <- list()
  retired_by_fuel_list <- list()
  
  current_fleet <- base_fleet %>%
    rename(Fleet = Fleet_Count) %>%
    mutate(engine_size = engine_size,
           engine_size_liters = engine_size / 1000) %>%
    mutate(Fleet = ifelse(is.na(Fleet), 0, Fleet),
           engine_size = ifelse(is.na(engine_size), 1.5, engine_size),
           engine_size_liters = ifelse(is.na(engine_size_liters), 1.5, engine_size_liters),
           kerb_weight_kg = ifelse(is.na(kerb_weight_kg), NA_real_, kerb_weight_kg)) 
  
  for (yr in 2025:2037) {
    
    target_fleet <- natcop_targets %>% filter(Year == yr) %>% pull(Target_Fleet)
    
    aged_fleet_all <- current_fleet %>%
      left_join(retirement_rates, by = c("Vehicle_Age", "Fuel_Group")) %>%
      mutate(
        Retirement_Rate = coalesce(Retirement_Rate, 1),
        Survival_Rate   = coalesce(Survival_Rate, 0),
        Survivors           = round(Fleet * Survival_Rate, 0),
        Natural_Retirements = Fleet - Survivors,
        Vehicle_Age = Vehicle_Age + 1,
        engine_size = engine_size,
        engine_size_liters = engine_size_liters,
        kerb_weight_kg = kerb_weight_kg
      ) %>%
      mutate(
        Survivors = ifelse(is.na(Survivors), 0, Survivors),
        Natural_Retirements = ifelse(is.na(Natural_Retirements), 0, Natural_Retirements)
      )
    
    aged_fleet <- aged_fleet_all %>%
      filter(Vehicle_Age <= 30) %>%
      select(Vehicle_Age, Fuel_Group, Survivors, engine_size, engine_size_liters, vehicle_class,kerb_weight_kg)
    
    retired_by_fuel <- aged_fleet_all %>%
      filter(Natural_Retirements > 0) %>%
      group_by(Fuel_Group, Vehicle_Age, engine_size, engine_size_liters, vehicle_class) %>%
      summarise(Retired = sum(Natural_Retirements, na.rm = TRUE), .groups = "drop") %>%
      mutate(Year = yr)
    retired_by_fuel_list[[as.character(yr)]] <- retired_by_fuel
    
    total_survivors <- sum(aged_fleet$Survivors)
    total_natural_retirements <- sum(current_fleet$Fleet) - total_survivors
    
    required_total_sales <- max(0, target_fleet - total_survivors)
    
    year_shares <- fuel_shares %>% filter(Year == yr)
    if (nrow(year_shares) > 0) {
      year_sales <- year_shares %>%
        mutate(Required_Sales = round(sale_percentage * required_total_sales, 0),
               Vehicle_Age = 0)
      actual_new_sales <- sum(year_sales$Required_Sales)
      if (actual_new_sales != required_total_sales) {
        diff <- required_total_sales - actual_new_sales
        largest_idx <- which.max(year_sales$Required_Sales)
        year_sales$Required_Sales[largest_idx] <- year_sales$Required_Sales[largest_idx] + diff
        actual_new_sales <- sum(year_sales$Required_Sales)
      }
      required_total_sales <- actual_new_sales
    } else {
      year_sales <- expand.grid(
        Year = yr,
        Fuel_Group = c("Petrol", "Diesel", "BEV", "PHEV", "HEV"),
        sale_percentage = 0.2,
        Required_Sales = round(0.2 * required_total_sales, 0),
        Vehicle_Age = 0)
      required_total_sales <- sum(year_sales$Required_Sales)
    }
    
    
    
    new_vehicles <- year_sales %>%
      rename(Fleet = Required_Sales) %>%
      left_join(engine_sales_distribution, by = "Fuel_Group", relationship = "many-to-many") %>%
      mutate(
        Fleet_original = Fleet,
        Fleet = round(Fleet * share, 0),
        engine_size = engine_size_liters * 1000,
        Vehicle_Age = 0,
        Year = yr
      ) %>%
      group_by(Fuel_Group) %>%
      mutate(
        rounding_diff = first(Fleet_original) - sum(Fleet),
        Fleet = ifelse(row_number() == which.max(Fleet), Fleet + rounding_diff, Fleet)
      ) %>%
      ungroup() %>%
      # Join dimensions AFTER ungroup
      left_join(base_dimensions, by = c("Fuel_Group", "vehicle_class")) %>%
      mutate(
        # Project dimensions for this year
        projected_length_mm = avg_length_mm + growth_rates$length_mm_per_year * (yr - 2024),
        projected_width_mm = avg_width_mm + growth_rates$width_mm_per_year * (yr - 2024),
        projected_height_mm = avg_height_mm + growth_rates$height_mm_per_year * (yr - 2024),
        
        # Predict kerb weight using the model - FIXED parenthesis
        kerb_weight_kg = predict(weight_model, 
                                 newdata = data.frame(
                                   length_m = projected_length_mm / 1000,
                                   width_m = projected_width_mm / 1000,
                                   height_m = projected_height_mm / 1000,
                                   Fuel_Group = Fuel_Group,
                                   vehicle_class = vehicle_class
                                 )),
        # Round the predicted weight
        kerb_weight_kg = round(kerb_weight_kg, 0)
      ) %>%
      select(Year, Vehicle_Age, Fuel_Group, Fleet, engine_size, engine_size_liters, 
             vehicle_class, kerb_weight_kg) %>%
      filter(Fleet > 0)
    
    
    
    
    
    
    
    
    
    combined_fleet <- bind_rows(
      aged_fleet %>%
        mutate(Year = yr, Fleet = Survivors) %>%
        select(Year, Vehicle_Age, Fuel_Group, Fleet, engine_size, engine_size_liters, vehicle_class,kerb_weight_kg),
      new_vehicles
    )
    
    final_fleet_total <- sum(combined_fleet$Fleet, na.rm = TRUE)
    
    if (total_survivors + required_total_sales != target_fleet) {
      diff <- target_fleet - (total_survivors + required_total_sales)
      largest_idx <- which.max(new_vehicles$Fleet)
      new_vehicles$Fleet[largest_idx] <- new_vehicles$Fleet[largest_idx] + diff
      required_total_sales <- required_total_sales + diff
      final_fleet_total <- total_survivors + required_total_sales
      combined_fleet <- bind_rows(
        aged_fleet %>% mutate(Year = yr, Fleet = Survivors) %>%
          select(Year, Vehicle_Age, Fuel_Group, Fleet, engine_size, engine_size_liters, vehicle_class,kerb_weight_kg),
        new_vehicles
      )
    }
    
    sales_by_fuel_list[[as.character(yr)]] <- year_sales %>%
      mutate(Year = yr) %>% select(Year, Fuel_Group, Required_Sales)
    
    accounting <- bind_rows(accounting, data.frame(
      Year = yr,
      Starting_Fleet = sum(current_fleet$Fleet),
      Target_Fleet = target_fleet,
      Predefined_Sales = required_total_sales,
      Natural_Retirements = total_natural_retirements,
      Additional_Retirements = 0,
      Total_Retirements = total_natural_retirements,
      Fleet_Before_Forced = total_survivors + required_total_sales,
      Final_Fleet = final_fleet_total,
      Error = final_fleet_total - target_fleet,
      Pct_Error = 100 * (final_fleet_total - target_fleet) / target_fleet
    ))
    
    fleet_list[[as.character(yr)]] <- combined_fleet
    current_fleet <- combined_fleet %>%
      select(Vehicle_Age, Fuel_Group, Fleet, engine_size, engine_size_liters, vehicle_class,kerb_weight_kg)
    
    rm(aged_fleet_all, aged_fleet, retired_by_fuel, new_vehicles, combined_fleet,
       year_sales, year_shares)
    gc(verbose = FALSE)
    }
  
  retired_by_fuel_df <- bind_rows(retired_by_fuel_list)
  
  return(list(
    fleet = fleet_list,
    accounting = accounting,
    retired_by_fuel = retired_by_fuel_df,
    additional_retirements = data.frame(Year = integer(), Additional_Retirements = numeric()),
    sales_by_fuel = bind_rows(sales_by_fuel_list)
  ))
}

#===============================================================================

# Run the fixed function
library(tidyverse)
fleet_2024_complete <- fleet_2024_complete %>% filter(Vehicle_Age <= 30)
sum(fleet_2024_complete$Fleet_Count)
print(natcop_targets)

retirement_avg <- retirement_avg %>% filter(Vehicle_Age <= 30)

base_fleet_2024 <- fleet_2024_complete

# Now run the projection
results <- project_fleet(
  base_fleet = base_fleet_2024,
  retirement_rates = retirement_avg,
  fuel_shares = fuel_shares_complete,
  natcop_targets = natcop_targets,
  engine_sales_distribution = engine_sales_distribution
)


# HEV new sales should now have real, non-NaN/non-NA weight ( row count)
bind_rows(results$fleet) %>%
  filter(Vehicle_Age == 0, Fuel_Group == "HEV") %>%
  summarise(
    total = n(),
    n_valid = sum(!is.na(kerb_weight_kg) & !is.nan(kerb_weight_kg)),
    pct_valid = round(100 * n_valid / total, 1)
  )
#total HEV vehicles entering the fleet as new sales, 2025–2037 — sum Fleet

weight_check <- bind_rows(results$fleet) %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Year, Fuel_Group) %>%
  summarise(
    total_new_sales = sum(Fleet, na.rm = TRUE),
    n_rows = n(),
    n_valid = sum(!is.na(kerb_weight_kg) & !is.nan(kerb_weight_kg)),
    pct_valid = round(100 * n_valid / n_rows, 1),
    .groups = "drop"
  ) %>%
  arrange(Fuel_Group, Year)

print(weight_check, n = Inf)

# Fast way to spot any gaps across all 65 combinations at once
weight_check %>% filter(pct_valid < 100)


# total vehicle in fleet 
bind_rows(results$fleet) %>% group_by(Year) %>%
  summarise(total = sum(Fleet)) %>% print(n = Inf)

#Full Fleet Composition
all_fleet <- bind_rows(results$fleet)

# Check results
print(results$accounting)


# Check maximum ages now
age_summary <- data.frame(
  Year = 2024:2037,
  Max_Vehicle_Age = sapply(2024:2037, function(y) {
    max(results$fleet[[as.character(y)]]$Vehicle_Age)
  })
)
print(age_summary)


# Compare with original fixed sales
sales_comparison <- results$accounting %>%
  select(Year, Predefined_Sales) %>%
  rename(Model_Predicted_Sales = Predefined_Sales) %>%
  left_join(smmt_sales_forecast, by = "Year") %>%
  rename(smmt_Sales = Total_Sales)

cat("\n=== ORIGINAL VS PREDICTED SALES ===\n")
print(sales_comparison)

# Combine all years into one dataframe
sal_at_age_0 <- bind_rows(results$fleet) %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Year) %>%
  summarise(Total_Sales = sum(Fleet))

print(sal_at_age_0)


#------------------------------
# Show NATCOP targets vs Sales
#------------------------------
fleet_targets <- results$accounting %>%
  select(Year, Target_Fleet, Starting_Fleet, Predefined_Sales) %>%
  mutate(
    Target_Growth = Target_Fleet - lag(Target_Fleet),
    Sales_Ratio = Predefined_Sales / Target_Fleet * 100
  )

print(fleet_targets)

# Visualize
ggplot(fleet_targets, aes(x = Year)) +
  geom_line(aes(y = Target_Fleet/1e6, color = "Target Fleet"), size = 1.2) +
  geom_line(aes(y = Predefined_Sales/1e6, color = "New Sales"), size = 1.2) +
  scale_y_continuous(labels = scales::comma_format(suffix = "M")) +
  labs(
    title = "NATCOP Fleet Targets vs Required Sales",
    subtitle = "Sales cap reflects slowing fleet growth",
    x = "Year", y = "Millions of Vehicles"
  )


# Add calculations to understand the dynamics
fleet_analysis <- fleet_targets %>%
  mutate(
    Implied_Survivors = Starting_Fleet - (Starting_Fleet - lag(Starting_Fleet, default = first(Starting_Fleet))),
    Retirement_Rate_Implied = 1 - (Starting_Fleet - Predefined_Sales) / lag(Starting_Fleet, default = first(Starting_Fleet)),
    Sales_Change = Predefined_Sales - lag(Predefined_Sales, default = first(Predefined_Sales)),
    Target_Change = Target_Fleet - lag(Target_Fleet, default = first(Target_Fleet))
  )

print(fleet_analysis)
