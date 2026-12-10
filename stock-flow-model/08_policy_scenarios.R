# ============================================================================
# 08_policy_scenarios.R
# ----------------------------------------------------------------------------
# Fuel shares for the policy scenarios (FENCE 3b), the four scenarios incl.
#   project_fleet_fixed_sales (FENCE 4), combined scenario figures.
# Run after 00_setup.R and the previous scripts, in the SAME R session.
# ============================================================================

# -------------------------------------------------------------------
# STEP 1: Create modified fuel shares for scenarios 2 and 3 (FIXED)
# -------------------------------------------------------------------
# Scenarios to present in the first paper:
#   
#   1)	Current Government Policy as our Baseline – planned fleet growth, retirement rates as based on existing data and the ZEV mandate EV adoption rates.
# 2)	As 1) but with 70% new car sales as electric by 2030 (and the line from 2026 levels to 2030 levels of EV sales adjusted so it is linear) and 100% by 2035 (again linear from 2030-2035)
# 3)	As 1) but with 60% new car sales as electric by 2030 (and the line from 2026 levels to 2030 levels of EV sales adjusted so it is linear) and 100% by 2035 (again, linear from 2030-2035)
# Then
# 4)	Keep the total planned fleet size as with 1). Keep the ZEV mandate as with 1) but fix the volume of new car sales at 2m per annum (this would mean increasing the retirement age of vehicles to balance the total fleet).
# 

# Function to modify BEV share (linear from 2026 to 2030 to 2035)
modify_bev_shares <- function(base_fuel_shares, target_BEV_2030_pct) {
  
  # Make a copy
  modified_shares <- base_fuel_shares
  
  # Get years from 2025 to 2037
  years <- 2025:2037
  
  # Get actual 2026 BEV share from base data
  BEV_2026 <- base_fuel_shares %>%
    filter(Year == 2026, Fuel_Group == "BEV") %>%
    pull(sale_percentage)
  
  if(length(BEV_2026) == 0) BEV_2026 <- 0.282
  
  # Target BEV values
  BEV_2030 <- target_BEV_2030_pct / 100
  BEV_2035 <- 1.00
  
  # Linear interpolation from 2026 → 2030 → 2035
  BEV_targets <- approx(
    x = c(2026, 2030, 2035),
    y = c(BEV_2026, BEV_2030, BEV_2035),
    xout = years,
    method = "linear"
  )$y
  
  # For years BEFORE 2026, keep original BEV shares
  for(yr in years) {
    if(yr < 2026) {
      original_bev <- base_fuel_shares %>%
        filter(Year == yr, Fuel_Group == "BEV") %>%
        pull(sale_percentage)
      if(length(original_bev) > 0 && !is.na(original_bev)) {
        BEV_targets[years == yr] <- original_bev
      }
    }
  }
  
  # Cap at reasonable bounds
  BEV_targets <- pmax(0, pmin(1, BEV_targets))
  
  # For each year, adjust shares
  for(i in seq_along(years)) {
    yr <- years[i]
    target_bev <- BEV_targets[i]
    
    # Skip if target_bev is NA
    if(is.na(target_bev)) next
    
    # Get current BEV share for this year
    current_bev <- modified_shares$sale_percentage[
      modified_shares$Year == yr & modified_shares$Fuel_Group == "BEV"]
    
    # Skip if current_bev is NA or invalid
    if(length(current_bev) == 0 || is.na(current_bev) || is.nan(current_bev)) next
    
    # If target is same as current (within tolerance), no adjustment needed
    if(!is.na(current_bev) && abs(target_bev - current_bev) < 0.001) next
    
    # If current BEV is already 100% or target is 100%
    if(current_bev >= 0.999 || target_bev >= 0.999) {
      modified_shares$sale_percentage[
        modified_shares$Year == yr & modified_shares$Fuel_Group == "BEV"] <- target_bev
      
      # Set non-BEV fuels to 0 if target is 100%
      if(target_bev >= 0.999) {
        non_bev_idx <- modified_shares$Year == yr & modified_shares$Fuel_Group != "BEV"
        modified_shares$sale_percentage[non_bev_idx] <- 0
      }
      next
    }
    
    # Calculate scaling factor for non-BEV fuels
    # Avoid division by zero
    if((1 - current_bev) > 0.001) {
      scale <- (1 - target_bev) / (1 - current_bev)
    } else {
      scale <- 1
    }
    
    # Update BEV
    modified_shares$sale_percentage[
      modified_shares$Year == yr & modified_shares$Fuel_Group == "BEV"] <- target_bev
    
    # Update non-BEV fuels
    non_bev_idx <- modified_shares$Year == yr & modified_shares$Fuel_Group != "BEV"
    modified_shares$sale_percentage[non_bev_idx] <- 
      modified_shares$sale_percentage[non_bev_idx] * scale
  }
  
  # Replace NaN, NA, Inf with 0, then renormalize each year to sum to 1
  modified_shares <- modified_shares %>%
    group_by(Year) %>%
    mutate(
      sale_percentage = ifelse(is.na(sale_percentage) | is.nan(sale_percentage) | is.infinite(sale_percentage), 0, sale_percentage),
      # Renormalize to sum to 1 (only if total > 0)
      sale_percentage = if(sum(sale_percentage, na.rm = TRUE) > 0) sale_percentage / sum(sale_percentage, na.rm = TRUE) else sale_percentage
    ) %>%
    ungroup()
  
  return(modified_shares)
}

# -------------------------------------------------------------------
# STEP 2: Create fuel shares for all scenarios
# -------------------------------------------------------------------

# Scenario 1: Baseline (original fuel shares)
fuel_shares_baseline <- fuel_shares_complete
print(fuel_shares_baseline,n=Inf)
# Scenario 2: 70% BEV by 2030
fuel_shares_70pct <- modify_bev_shares(fuel_shares_complete, 70)
print(fuel_shares_70pct,n=Inf)
# Remove any remaining NaN values
fuel_shares_70pct <- fuel_shares_70pct %>%
  mutate(sale_percentage = ifelse(is.nan(sale_percentage), 0, sale_percentage))

# Scenario 3: 60% BEV by 2030
fuel_shares_60pct <- modify_bev_shares(fuel_shares_complete, 60)
# Remove any remaining NaN values
fuel_shares_60pct <- fuel_shares_60pct %>%
  mutate(sale_percentage = ifelse(is.nan(sale_percentage), 0, sale_percentage))




# ========================================================================
# ✅ FENCE 3b (RELOCATED) — save scenario shares AFTER they are created
# ========================================================================
saveRDS(fuel_shares_baseline,      file.path(out_dir, "fuel_shares_baseline.rds"))
saveRDS(fuel_shares_70pct,         file.path(out_dir, "fuel_shares_70pct.rds"))
saveRDS(fuel_shares_60pct,         file.path(out_dir, "fuel_shares_60pct.rds"))
saveRDS(natcop_targets,            file.path(out_dir, "natcop_targets.rds"))
saveRDS(inflow_unique,             file.path(out_dir, "inflow_unique.rds"))
saveRDS(engine_sales_distribution, file.path(out_dir, "engine_sales_distribution.rds"))
saveRDS(smmt_sales_forecast,       file.path(out_dir, "smmt_sales_forecast.rds"))
saveRDS(sales_by_fuel_smmt,        file.path(out_dir, "sales_by_fuel_smmt.rds"))
# ========================================================================

# -------------------------------------------------------------------
# STEP 3: Verify modified BEV shares and check for NAs
# -------------------------------------------------------------------

cat("\n=== VERIFYING MODIFIED BEV SHARES ===\n")
cat("\nBaseline BEV shares (2030):", 
    fuel_shares_baseline %>% filter(Year == 2030, Fuel_Group == "BEV") %>% pull(sale_percentage))
cat("\n70% Scenario BEV shares (2030):", 
    fuel_shares_70pct %>% filter(Year == 2030, Fuel_Group == "BEV") %>% pull(sale_percentage))
cat("\n60% Scenario BEV shares (2030):", 
    fuel_shares_60pct %>% filter(Year == 2030, Fuel_Group == "BEV") %>% pull(sale_percentage))

# Check for NAs
cat("\n\n=== NA CHECK ===\n")
cat("Baseline NAs:", sum(is.na(fuel_shares_baseline$sale_percentage)), "\n")
cat("70% Scenario NAs:", sum(is.na(fuel_shares_70pct$sale_percentage)), "\n")
cat("60% Scenario NAs:", sum(is.na(fuel_shares_60pct$sale_percentage)), "\n")

# Verify 2025 fuel shares for 70% scenario
cat("\n=== 2025 FUEL SHARES (70% Scenario) ===\n")
fuel_shares_70pct %>% filter(Year == 2025) %>% select(Fuel_Group, sale_percentage) %>% print()

# Verify sums to 1 for 70% scenario
cat("\n=== SUM CHECK (70% Scenario - 2025) ===\n")
sum_2025 <- sum(fuel_shares_70pct %>% filter(Year == 2025) %>% pull(sale_percentage))
cat("Sum of 2025 fuel shares:", sum_2025, "\n")

# -------------------------------------------------------------------
# STEP 4: Run Scenarios 1-3 using existing project_fleet function
# -------------------------------------------------------------------

cat("\n\n>>> RUNNING SCENARIO 1: Baseline (ZEV mandate) <<<\n")

results_baseline <- project_fleet(
  base_fleet = base_fleet_2024,
  retirement_rates = retirement_avg,
  fuel_shares = fuel_shares_baseline,
  natcop_targets = natcop_targets,
  engine_sales_distribution = engine_sales_distribution   # ← ADD THIS
)

gc(verbose = FALSE)

cat("\n\n>>> RUNNING SCENARIO 2: 70% BEV by 2030 <<<\n")
results_70pct <- project_fleet(
  base_fleet = base_fleet_2024,
  retirement_rates = retirement_avg,
  fuel_shares = fuel_shares_70pct,
  natcop_targets = natcop_targets,
  engine_sales_distribution = engine_sales_distribution   # ← ADD THIS
)

gc(verbose = FALSE)

cat("\n\n>>> RUNNING SCENARIO 3: 60% BEV by 2030 <<<\n")

results_60pct <- project_fleet(
  base_fleet = base_fleet_2024,
  retirement_rates = retirement_avg,
  fuel_shares = fuel_shares_60pct,
  natcop_targets = natcop_targets,
  engine_sales_distribution = engine_sales_distribution   # ← ADD THIS
)

gc(verbose = FALSE)
# -------------------------------------------------------------------
# STEP 5: Verify sales_by_fuel for 2025
# -------------------------------------------------------------------

cat("\n\n=== VERIFYING SALES BY FUEL (2025) ===\n")
cat("\nBaseline 2025 sales:\n")
results_baseline$sales_by_fuel %>% filter(Year == 2026) %>% print()

cat("\n70% Scenario 2025 sales:\n")
results_70pct$sales_by_fuel %>% filter(Year == 2026) %>% print()

cat("\n60% Scenario 2025 sales:\n")
results_60pct$sales_by_fuel %>% filter(Year == 2026) %>% print()




#2030 sales
cat("\n=== 2030 SALES COMPARISON ===\n")

cat("\nBaseline 2030 sales:\n")
results_baseline$sales_by_fuel %>% filter(Year == 2030) %>% print()

cat("\n70% Scenario 2030 sales:\n")
results_70pct$sales_by_fuel %>% filter(Year == 2030) %>% print()

cat("\n60% Scenario 2030 sales:\n")
results_60pct$sales_by_fuel %>% filter(Year == 2030) %>% print()   



# Calculate total sales 2025-2037 for each scenario
total_baseline <- sum(results_baseline$accounting$Predefined_Sales)
total_70pct <- sum(results_70pct$accounting$Predefined_Sales)
total_60pct <- sum(results_60pct$accounting$Predefined_Sales)

cat("\n=== TOTAL SALES (2025-2037) ===\n")
cat("Baseline:", round(total_baseline / 1e6, 2), "M\n")
cat("70% Scenario:", round(total_70pct / 1e6, 2), "M\n")
cat("60% Scenario:", round(total_60pct / 1e6, 2), "M\n")
# -------------------------------------------------------------------
# STEP 3: Verify modified BEV shares and check for NAs
# -------------------------------------------------------------------

cat("\n=== VERIFYING MODIFIED BEV SHARES ===\n")
cat("\nBaseline BEV shares (2030):", 
    fuel_shares_baseline %>% filter(Year == 2030, Fuel_Group == "BEV") %>% pull(sale_percentage))
cat("\n70% Scenario BEV shares (2030):", 
    fuel_shares_70pct %>% filter(Year == 2030, Fuel_Group == "BEV") %>% pull(sale_percentage))
cat("\n60% Scenario BEV shares (2030):", 
    fuel_shares_60pct %>% filter(Year == 2030, Fuel_Group == "BEV") %>% pull(sale_percentage))

# Check for NAs
cat("\n\n=== NA CHECK ===\n")
cat("Baseline NAs:", sum(is.na(fuel_shares_baseline$sale_percentage)), "\n")
cat("70% Scenario NAs:", sum(is.na(fuel_shares_70pct$sale_percentage)), "\n")
cat("60% Scenario NAs:", sum(is.na(fuel_shares_60pct$sale_percentage)), "\n")

# Verify sums to 1
cat("\n=== SUM CHECK (70% Scenario - first 3 years) ===\n")
fuel_shares_70pct %>%
  filter(Year %in% c(2025, 2026, 2027)) %>%
  group_by(Year) %>%
  summarise(Total = sum(sale_percentage)) %>%
  print()

# -------------------------------------------------------------------
# STEP 4: Run Scenarios 1-3 using existing project_fleet function
# -------------------------------------------------------------------

cat("\n\n>>> RUNNING SCENARIO 1: Baseline (ZEV mandate) <<<\n")
results_baseline <- project_fleet(
  base_fleet = base_fleet_2024,
  retirement_rates = retirement_avg,
  fuel_shares = fuel_shares_baseline,
  natcop_targets = natcop_targets,
  engine_sales_distribution = engine_sales_distribution   # ← Make sure this parameter is included!
)
print(results_baseline)

cat("\n\n>>> RUNNING SCENARIO 2: 70% BEV by 2030 <<<\n")
results_70pct <- project_fleet(
  base_fleet = base_fleet_2024,
  retirement_rates = retirement_avg,
  fuel_shares = fuel_shares_70pct,
  natcop_targets = natcop_targets,
  engine_sales_distribution = engine_sales_distribution   # ← Add this!
)
print(results_70pct)
cat("\n\n>>> RUNNING SCENARIO 3: 60% BEV by 2030 <<<\n")
results_60pct <- project_fleet(
  base_fleet = base_fleet_2024,
  retirement_rates = retirement_avg,
  fuel_shares = fuel_shares_60pct,
  natcop_targets = natcop_targets,
  engine_sales_distribution = engine_sales_distribution   # ← Add this!
)
print(results_60pct)
# -------------------------------------------------------------------
# STEP 5: Scenario 4 - Fixed sales at 2M (using Baseline fuel shares)
# -------------------------------------------------------------------

# ============================================
# UPDATED: project_fleet_fixed_sales (with automatic retirement adjustment)
# ============================================

project_fleet_fixed_sales <- function(base_fleet, retirement_rates, fuel_shares, 
                                      natcop_targets, engine_sales_distribution, fixed_sales = 2000000) {
  
  # Make a copy of retirement rates to adjust dynamically
  current_retirement_rates <- retirement_rates
  
  # Iterate to find correct retirement rates (max 15 iterations)
  for(iter in 1:15) {
    
    fleet_list <- list()
    fleet_list[["2024"]] <- base_fleet %>%
      rename(Fleet = Fleet_Count) %>%
      mutate(Year = 2024)
    
    accounting <- data.frame()
    sales_by_fuel_list <- list()
    
    current_fleet <- base_fleet %>% rename(Fleet = Fleet_Count)
    
    for (yr in 2025:2037) {
      
      target_fleet <- natcop_targets %>% filter(Year == yr) %>% pull(Target_Fleet)
      
      # Age the fleet with current retirement rates
      aged_fleet_all <- current_fleet %>%
        left_join(current_retirement_rates, by = c("Vehicle_Age", "Fuel_Group")) %>%
        mutate(
          Retirement_Rate = coalesce(Retirement_Rate, 0),
          Survival_Rate = 1 - Retirement_Rate,
          Survivors = round(Fleet * Survival_Rate, 0),
          Natural_Retirements = Fleet - Survivors,
          Vehicle_Age = Vehicle_Age + 1
        )
      
      aged_fleet <- aged_fleet_all %>% filter(Vehicle_Age <= 30)
      total_survivors <- sum(aged_fleet$Survivors)
      
      # FORCE fixed sales
      required_total_sales <- fixed_sales
      
      # Distribute fixed sales by fuel shares
      year_shares <- fuel_shares %>% filter(Year == yr)
      
      if(nrow(year_shares) > 0) {
        year_sales <- year_shares %>%
          mutate(
            Required_Sales = round(sale_percentage * required_total_sales, 0),
            Vehicle_Age = 0
          )
        actual_new_sales <- sum(year_sales$Required_Sales)
        
        if(actual_new_sales != required_total_sales) {
          diff <- required_total_sales - actual_new_sales
          largest_idx <- which.max(year_sales$Required_Sales)
          year_sales$Required_Sales[largest_idx] <- year_sales$Required_Sales[largest_idx] + diff
        }
      } else {
        year_sales <- expand.grid(
          Year = yr,
          Fuel_Group = c("Petrol", "Diesel", "BEV", "PHEV", "HEV"),
          sale_percentage = 0.2,
          Required_Sales = round(0.2 * required_total_sales, 0),
          Vehicle_Age = 0
        )
      }
      
      # Add new vehicles
      fleet_with_sales <- aged_fleet %>%
        select(Vehicle_Age, Fuel_Group, Fleet = Survivors)
      
      new_vehicles <- year_sales %>%
        rename(Fleet = Required_Sales) %>%
        mutate(Year = yr) %>%
        select(Year, Vehicle_Age, Fuel_Group, Fleet) %>%
        filter(Fleet > 0)
      
      combined_fleet <- bind_rows(
        fleet_with_sales %>% mutate(Year = yr),
        new_vehicles
      )
      
      final_fleet_total <- sum(combined_fleet$Fleet)
      total_natural_retirements <- sum(current_fleet$Fleet) - total_survivors
      
      # Record accounting
      accounting <- bind_rows(accounting, data.frame(
        Year = yr,
        Starting_Fleet = sum(current_fleet$Fleet),
        Target_Fleet = target_fleet,
        Fixed_Sales = required_total_sales,
        Natural_Retirements = total_natural_retirements,
        Final_Fleet = final_fleet_total,
        Error = final_fleet_total - target_fleet,
        Pct_Error = 100 * (final_fleet_total - target_fleet) / target_fleet
      ))
      
      sales_by_fuel_list[[as.character(yr)]] <- year_sales %>% mutate(Year = yr)
      fleet_list[[as.character(yr)]] <- combined_fleet
      current_fleet <- combined_fleet %>% select(Vehicle_Age, Fuel_Group, Fleet)
    }
    
    # Check final error (2037 fleet vs target)
    final_error <- accounting %>% filter(Year == 2037) %>% pull(Error)
    
    # If within 0.5% tolerance, stop iterating
    if(abs(final_error) < 0.005 * (natcop_targets %>% filter(Year == 2037) %>% pull(Target_Fleet))) {
      cat("Converged after", iter, "iterations. Final fleet error:", round(final_error), "vehicles\n")
      break
    }
    
    # Adjust retirement rates based on error
    # If fleet is too small (negative error), reduce retirement rates (keep cars longer)
    # If fleet is too large (positive error), increase retirement rates (scrap more cars)
    if(final_error < 0) {
      # Fleet too small -> need to retire LESS -> reduce retirement rates by 5%
      adjustment <- 0.95
    } else {
      # Fleet too large -> need to retire MORE -> increase retirement rates by 5%
      adjustment <- 1.05
    }
    
    # Apply adjustment to retirement rates (only for ages where retirement is not already 0 or 1)
    current_retirement_rates <- current_retirement_rates %>%
      mutate(
        Retirement_Rate = case_when(
          Retirement_Rate <= 0.01 ~ 0,
          Retirement_Rate >= 0.99 ~ 1,
          TRUE ~ pmin(0.99, pmax(0.01, Retirement_Rate * adjustment))
        )
      )
    
    cat("Iteration", iter, "- Error:", round(final_error), "- Adjusted retirement rates by", 
        ifelse(final_error < 0, "-5%", "+5%"), "\n")
  }
  
  return(list(
    fleet = fleet_list,
    accounting = accounting,
    sales_by_fuel = bind_rows(sales_by_fuel_list)
  ))
}

cat("\n\n>>> RUNNING SCENARIO 4: Fixed 2M Sales (Balanced Fleet) <<<\n")
results_scenario4 <- project_fleet_fixed_sales(
  base_fleet = base_fleet_2024,
  retirement_rates = retirement_avg,
  fuel_shares = fuel_shares_baseline,
  natcop_targets = natcop_targets,
  fixed_sales = 2000000
)

gc(verbose = FALSE)

# ========================================================================
# FENCE 4 — Save the four scenario results
# ========================================================================
saveRDS(results_baseline,                 file.path(out_dir, "results_baseline.rds"))
saveRDS(results_70pct,                    file.path(out_dir, "results_70pct.rds"))
saveRDS(results_60pct,                    file.path(out_dir, "results_60pct.rds"))
saveRDS(results_scenario4,                file.path(out_dir, "results_scenario4.rds"))

# Save the sub-components the workbook section needs
saveRDS(results_baseline$accounting,      file.path(out_dir, "accounting_baseline.rds"))
saveRDS(results_baseline$retired_by_fuel, file.path(out_dir, "retired_by_fuel_baseline.rds"))
saveRDS(results_baseline$sales_by_fuel,   file.path(out_dir, "sales_by_fuel_baseline.rds"))
saveRDS(results_baseline$fleet,           file.path(out_dir, "results_baseline_fleet.rds"))
saveRDS(origin_by_fuel,                   file.path(out_dir, "origin_by_fuel.rds"))
saveRDS(base_fleet_2024,                  file.path(out_dir, "base_fleet_2024.rds"))
saveRDS(project_fleet,                    file.path(out_dir, "project_fleet.rds"))
saveRDS(project_fleet_fixed_sales,        file.path(out_dir, "project_fleet_fixed_sales.rds"))

cat("\n=== FENCE 4: four scenario results + accounting saved ===\n")
gc(verbose = FALSE)
# ========================================================================

# -------------------------------------------------------------------
# STEP 6: Extract and compare results
# -------------------------------------------------------------------

# Extract metrics function
# Fixed extract_scenario_metrics function
extract_scenario_metrics <- function(results, scenario_name, sales_type = "Predefined") {
  
  # Fix: Handle case where results$fleet might be a list
  if(is.list(results$fleet)) {
    fleet_2037 <- bind_rows(results$fleet) %>% filter(Year == 2037)
  } else {
    fleet_2037 <- results$fleet %>% filter(Year == 2037)
  }
  
  # Calculate total sales
  if(sales_type == "Predefined") {
    if("Predefined_Sales" %in% colnames(results$accounting)) {
      total_sales <- sum(results$accounting$Predefined_Sales, na.rm = TRUE)
    } else if("Fixed_Sales" %in% colnames(results$accounting)) {
      total_sales <- sum(results$accounting$Fixed_Sales, na.rm = TRUE)
    } else {
      total_sales <- NA
    }
  } else {
    if("Fixed_Sales" %in% colnames(results$accounting)) {
      total_sales <- sum(results$accounting$Fixed_Sales, na.rm = TRUE)
    } else {
      total_sales <- NA
    }
  }
  
  # Calculate BEV share in 2037
  bev_share_2037 <- fleet_2037 %>%
    group_by(Fuel_Group) %>%
    summarise(Fleet = sum(Fleet, na.rm = TRUE)) %>%
    mutate(Share = Fleet / sum(Fleet) * 100) %>%
    filter(Fuel_Group == "BEV") %>%
    pull(Share)
  if(length(bev_share_2037) == 0) bev_share_2037 <- 0
  
  # Calculate average fleet age in 2037
  avg_age_2037 <- fleet_2037 %>%
    summarise(Age = sum(Vehicle_Age * Fleet, na.rm = TRUE) / sum(Fleet, na.rm = TRUE)) %>%
    pull(Age)
  
  return(data.frame(
    Scenario = scenario_name,
    Total_Sales_2025_2037_M = round(total_sales / 1e6, 2),
    BEV_Share_2037_pct = round(bev_share_2037, 1),
    Avg_Fleet_Age_2037 = round(avg_age_2037, 1)
  ))
}

# Extract all metrics
metrics_baseline <- extract_scenario_metrics(results_baseline, "Baseline (ZEV mandate)", "Predefined")
metrics_70pct <- extract_scenario_metrics(results_70pct, "70% BEV by 2030", "Predefined")
metrics_60pct <- extract_scenario_metrics(results_60pct, "60% BEV by 2030", "Predefined")
metrics_scenario4 <- extract_scenario_metrics(results_scenario4, "Scenario 4 (Fixed 2M Sales)", "Fixed")

# Combine all results
all_scenario_metrics <- bind_rows(
  metrics_baseline,
  metrics_70pct,
  metrics_60pct,
  metrics_scenario4
)

cat("\n\n", strrep("=", 80), "\n")
cat("FINAL SCENARIO COMPARISON SUMMARY")
cat("\n", strrep("=", 80), "\n")
print(all_scenario_metrics)

# -------------------------------------------------------------------
# STEP 7: Verify Scenario 4 sales are fixed at 2M
# -------------------------------------------------------------------

cat("\n\n", strrep("=", 80), "\n")
cat("SCENARIO 4 SALES VERIFICATION (should be 2M each year)")
cat("\n", strrep("=", 80), "\n")
results_scenario4$accounting %>%
  select(Year, Fixed_Sales) %>%
  head(5) %>%
  print()


# ============================================
# COMBINED FIGURE: BEV Share, New Sales & Fleet Age
# Using results from your scenario runs
# ============================================

library(ggplot2)
library(patchwork)
library(scales)
library(dplyr)
library(tidyr)

# -------------------------------------------------------------------
# STEP 1: Prepare BEV Share data (from fuel shares)
# -------------------------------------------------------------------

# Create BEV comparison from fuel shares
bev_comparison <- bind_rows(
  fuel_shares_baseline %>% filter(Fuel_Group == "BEV", Year >= 2025, Year <= 2035) %>% mutate(Scenario = "Baseline"),
  fuel_shares_70pct %>% filter(Fuel_Group == "BEV", Year >= 2025, Year <= 2035) %>% mutate(Scenario = "70% by 2030"),
  fuel_shares_60pct %>% filter(Fuel_Group == "BEV", Year >= 2025, Year <= 2035) %>% mutate(Scenario = "60% by 2030")
) %>%
  select(Scenario, Year, BEV_Share = sale_percentage) %>%
  mutate(BEV_Share = round(BEV_Share * 100, 1))

# Add Scenario 4 (same as Baseline for BEV share)
bev_scenario4 <- bev_comparison %>%
  filter(Scenario == "Baseline") %>%
  mutate(Scenario = "Scenario 4")

bev_comparison_all <- bind_rows(bev_comparison, bev_scenario4)

# Convert to long format for plotting
bev_long <- bev_comparison_all %>%
  mutate(
    Year = as.numeric(Year),
    BEV_Share = as.numeric(BEV_Share),
    Metric = "BEV Share (%)"
  ) %>%
  rename(Value = BEV_Share)

# -------------------------------------------------------------------
# STEP 2: Prepare New Sales data from accounting results
# -------------------------------------------------------------------

# Baseline sales
sales_baseline <- results_baseline$sales_by_fuel %>%
  filter(Fuel_Group %in% c("BEV")) %>%  # ← ADD THIS LINE
  group_by(Year) %>%
  summarise(New_Sales = sum(Required_Sales, na.rm = TRUE)) %>%
  mutate(
    Scenario = "Baseline",
    New_Sales_M = New_Sales / 1e6,
    Metric = "New Sales (M vehicles)"
  )

# 70% scenario sales
sales_70pct <- results_70pct$sales_by_fuel %>%
  filter(Fuel_Group %in% c("BEV")) %>%  # ← ADD THIS LINE
  group_by(Year) %>%
  summarise(New_Sales = sum(Required_Sales, na.rm = TRUE)) %>%
  mutate(
    Scenario = "70% by 2030",
    New_Sales_M = New_Sales / 1e6,
    Metric = "New Sales (M vehicles)"
  )

# 60% scenario sales
sales_60pct <- results_60pct$sales_by_fuel %>%
  filter(Fuel_Group %in% c("BEV")) %>%  # ← ADD THIS LINE
  group_by(Year) %>%
  summarise(New_Sales = sum(Required_Sales, na.rm = TRUE)) %>%
  mutate(
    Scenario = "60% by 2030",
    New_Sales_M = New_Sales / 1e6,
    Metric = "New Sales (M vehicles)"
  )

# Scenario 4 sales (uses Fixed_Sales)
sales_scenario4 <- results_scenario4$sales_by_fuel %>%
  filter(Fuel_Group %in% c("BEV")) %>%  # ← ADD THIS LINE
  group_by(Year) %>%
  summarise(New_Sales = sum(Required_Sales, na.rm = TRUE)) %>%
  mutate(
    Scenario = "Scenario 4",
    New_Sales_M = New_Sales / 1e6,
    Metric = "New Sales (M vehicles)"
  )

# Combine all sales
sales_long <- bind_rows(sales_baseline, sales_70pct, sales_60pct, sales_scenario4) %>%
  select(Year, Scenario, Value = New_Sales_M, Metric)

# -------------------------------------------------------------------
# STEP 3: Prepare Fleet Age data from fleet results
# -------------------------------------------------------------------

# Function to extract age data
get_age_data <- function(fleet_list, scenario_name) {
  bind_rows(fleet_list) %>%
    group_by(Year) %>%
    summarise(
      Avg_Age = sum(Vehicle_Age * Fleet, na.rm = TRUE) / sum(Fleet, na.rm = TRUE)
    ) %>%
    mutate(
      Scenario = scenario_name,
      Metric = "Avg Fleet Age (years)"
    ) %>%
    rename(Value = Avg_Age)
}

# Extract age for all scenarios
age_baseline <- get_age_data(results_baseline$fleet, "Baseline")
age_70pct <- get_age_data(results_70pct$fleet, "70% by 2030")
age_60pct <- get_age_data(results_60pct$fleet, "60% by 2030")
age_scenario4 <- get_age_data(results_scenario4$fleet, "Scenario 4")

# Combine all age data
age_long <- bind_rows(age_baseline, age_70pct, age_60pct, age_scenario4)

# -------------------------------------------------------------------
# STEP 4: Combine all metrics
# -------------------------------------------------------------------

all_metrics <- bind_rows(
  bev_long %>% select(Year, Scenario, Value, Metric),
  sales_long,
  age_long
) %>%
  mutate(
    Scenario = factor(Scenario, levels = c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4")),
    Metric = factor(Metric, levels = c("BEV Share (%)", "New Sales (M vehicles)", "Avg Fleet Age (years)"))
  )

# -------------------------------------------------------------------
# STEP 5: Create individual plots
# -------------------------------------------------------------------

# Plot 1: BEV Share (%)
p1 <- all_metrics %>%
  filter(Metric == "BEV Share (%)") %>%
  ggplot(aes(x = Year, y = Value, color = Scenario, group = Scenario)) +
  geom_line(size = 1.2) +
  geom_point(size = 2.5, aes(shape = Scenario)) +
  geom_vline(xintercept = 2030, linetype = "dashed", color = "gray50", size = 0.5) +
  geom_vline(xintercept = 2035, linetype = "dashed", color = "gray50", size = 0.5) +
  scale_x_continuous(breaks = seq(2025, 2035, 2), limits = c(2025, 2035)) +
  scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +
  scale_color_manual(values = c(
    "Baseline" = "#2E86AB",
    "70% by 2030" = "#F18F01",
    "60% by 2030" = "#C73E1D",
    "Scenario 4" = "#4DAF4A"
  )) +
  scale_shape_manual(values = c(16, 17, 15, 18)) +
  labs(
    title = "A) BEV Share of New Sales",
    x = NULL,
    y = "BEV Share (%)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# Plot 2: New Sales (M vehicles)
p2 <- all_metrics %>%
  filter(Metric == "New Sales (M vehicles)") %>%
  ggplot(aes(x = Year, y = Value, color = Scenario, group = Scenario)) +
  geom_line(size = 1.2) +
  geom_point(size = 2.5, aes(shape = Scenario)) +
  scale_x_continuous(breaks = seq(2025, 2035, 2), limits = c(2025, 2035)) +
  scale_y_continuous(limits = c(0, 2.5), breaks = seq(0, 2.5, 0.5),
                     labels = function(x) paste0(x, "M")) +
  scale_color_manual(values = c(
    "Baseline" = "#2E86AB",
    "70% by 2030" = "#F18F01",
    "60% by 2030" = "#C73E1D",
    "Scenario 4" = "#4DAF4A"
  )) +
  scale_shape_manual(values = c(16, 17, 15, 18)) +
  labs(
    title = "B) Annual New BEVs Sales",
    x = NULL,
    y = "New Sales (millions)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# Plot 3: Average Fleet Age (years)
p3 <- all_metrics %>%
  filter(Metric == "Avg Fleet Age (years)") %>%
  ggplot(aes(x = Year, y = Value, color = Scenario, group = Scenario)) +
  geom_line(size = 1.2) +
  geom_point(size = 2.5, aes(shape = Scenario)) +
  scale_x_continuous(breaks = seq(2025, 2035, 2), limits = c(2025, 2035)) +
  scale_y_continuous(limits = c(8.5, 10.5), breaks = seq(8.5, 10.5, 0.5)) +
  scale_color_manual(name = "Scenario", values = c(
    "Baseline" = "#2E86AB",
    "70% by 2030" = "#F18F01",
    "60% by 2030" = "#C73E1D",
    "Scenario 4" = "#4DAF4A"
  )) +
  scale_shape_manual(name = "Scenario", values = c(16, 17, 15, 18)) +
  labs(
    title = "C) Average Fleet Age",
    x = "Year",
    y = "Age (years)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",  # Remove legend from p3 - we'll add it globally
    plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# -------------------------------------------------------------------
# STEP 6: Combine all three plots
# -------------------------------------------------------------------

combined_figure <- (p1 | p2) / p3 +
  plot_annotation(
    theme = theme(
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
      plot.subtitle = element_text(size = 11, color = "gray40", hjust = 0.5)
    )
  ) +
  plot_layout(guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  )

# Save and display
#ggsave("Figure_Combined_Scenarios.png", combined_figure, 
      # width = 12, height = 10, dpi = 300, bg = "white")

print(combined_figure)

# -------------------------------------------------------------------
# STEP 8: Summary table for key years
# -------------------------------------------------------------------

cat("\n\n", strrep("=", 80), "\n")
cat("SCENARIO COMPARISON SUMMARY (Key Years)")
cat("\n", strrep("=", 80), "\n")

key_years <- c(2025, 2028, 2030, 2032, 2035)

summary_table <- all_metrics %>%
  filter(Year %in% key_years) %>%
  pivot_wider(
    id_cols = c(Scenario, Year),
    names_from = Metric,
    values_from = Value
  ) %>%
  arrange(Scenario, Year) %>%
  mutate(
    `BEV Share (%)` = round(`BEV Share (%)`, 1),
    `New Sales (M)` = round(`New Sales (M vehicles)`, 2),
    `Fleet Age (yrs)` = round(`Avg Fleet Age (years)`, 1)
  ) %>%
  select(Scenario, Year, `BEV Share (%)`, `New Sales (M)`, `Fleet Age (yrs)`)

print(summary_table, n = 20)
