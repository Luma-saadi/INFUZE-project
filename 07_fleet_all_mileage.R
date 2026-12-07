# ============================================================================
# 07_fleet_all_mileage.R
# ----------------------------------------------------------------------------
# 2024 base-fleet analysis, NATCOP validation, fleet figures, mileage model,
#   fleet_all with Region/Origin (FENCE 5), mileage-based retirement analysis.
# Run after 00_setup.R and the previous scripts, in the SAME R session.
# ============================================================================

# ============================================
# ANALYSIS OF 2024 BASE FLEET
# ============================================

# Get 2024 fleet data
fleet_2024 <- bind_rows(results$fleet[["2024"]])

# 1. New sales in 2024 (age 0)
new_sales_2024 <- fleet_2024 %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Fuel_Group) %>%
  summarise(New_Sales_2024 = sum(Fleet)) %>%
  mutate(Share = New_Sales_2024 / sum(New_Sales_2024) * 100)

cat("\n", strrep("=", 80), "\n")
cat("NEW SALES IN 2024 (AGE 0 VEHICLES)")
cat("\n", strrep("=", 80), "\n")
print(new_sales_2024)
cat("\nTotal new sales in 2024:", format(sum(new_sales_2024$New_Sales_2024), big.mark = ","), "vehicles\n")

# 2. Vehicles above age 40 in 2024
vehicles_above_40 <- fleet_2024 %>%
  filter(Vehicle_Age > 40) %>%
  group_by(Fuel_Group) %>%
  summarise(Fleet_Above_40 = sum(Fleet)) %>%
  mutate(Share = Fleet_Above_40 / sum(Fleet_Above_40) * 100)

cat("\n", strrep("=", 80), "\n")
cat("VEHICLES ABOVE AGE 40 IN 2024")
cat("\n", strrep("=", 80), "\n")
print(vehicles_above_40)
cat("\nTotal vehicles above age 40:", format(sum(vehicles_above_40$Fleet_Above_40), big.mark = ","), "vehicles\n")

# 3. Vehicles above age 25 in 2024
vehicles_above_25 <- fleet_2024 %>%
  filter(Vehicle_Age > 25) %>%
  group_by(Fuel_Group) %>%
  summarise(Fleet_Above_25 = sum(Fleet)) %>%
  mutate(Share = Fleet_Above_25 / sum(Fleet_Above_25) * 100)

cat("\n", strrep("=", 80), "\n")
cat("VEHICLES ABOVE AGE 25 IN 2024")
cat("\n", strrep("=", 80), "\n")
print(vehicles_above_25)
cat("\nTotal vehicles above age 25:", format(sum(vehicles_above_25$Fleet_Above_25), big.mark = ","), "vehicles\n")

# 4. Survival analysis - what happens to these vehicles by 2025
cat("\n", strrep("=", 80), "\n")
cat("SURVIVAL ANALYSIS - WHAT HAPPENS TO 2024 VEHICLES IN 2025")
cat("\n", strrep("=", 80), "\n")

# Get 2025 fleet
fleet_2025 <- bind_rows(results$fleet[["2025"]])

# Track 2024 vehicles into 2025
survival_2024_to_2025 <- fleet_2024 %>%
  left_join(
    retirement_table %>% select(Vehicle_Age, Fuel_Group, Retirement_Rate),
    by = c("Vehicle_Age", "Fuel_Group")
  ) %>%
  mutate(
    # Apply retirement rate to calculate survivors
    Applied_Rate = coalesce(Retirement_Rate, ifelse(Vehicle_Age >= 40, 1, 0.05)),
    Expected_Survivors = Fleet * (1 - Applied_Rate),
    Expected_Retirements = Fleet * Applied_Rate,
    Age_in_2025 = Vehicle_Age + 1
  ) %>%
  select(Vehicle_Age, Fuel_Group, Fleet, Applied_Rate, 
         Expected_Survivors, Expected_Retirements, Age_in_2025)

# Summary by age group
survival_summary <- survival_2024_to_2025 %>%
  mutate(
    Age_Group = case_when(
      Vehicle_Age == 0 ~ "New (0)",
      Vehicle_Age <= 5 ~ "0-5",
      Vehicle_Age <= 10 ~ "6-10",
      Vehicle_Age <= 15 ~ "11-15",
      Vehicle_Age <= 20 ~ "16-20",
      Vehicle_Age <= 25 ~ "21-25",
      Vehicle_Age <= 30 ~ "26-30",
      Vehicle_Age <= 35 ~ "31-35",
      Vehicle_Age <= 40 ~ "36-40",
      TRUE ~ "40+"
    )
  ) %>%
  group_by(Age_Group) %>%
  summarise(
    Fleet_2024 = sum(Fleet),
    Avg_Retirement_Rate = mean(Applied_Rate),
    Expected_Survivors_2025 = sum(Expected_Survivors),
    Expected_Retirements = sum(Expected_Retirements),
    Survival_Rate = Expected_Survivors_2025 / Fleet_2024
  ) %>%
  arrange(factor(Age_Group, levels = c("New (0)", "0-5", "6-10", "11-15", 
                                       "16-20", "21-25", "26-30", "31-35", 
                                       "36-40", "40+")))

print(survival_summary)

# 5. Focus on vehicles above 25 - what happens to them?
above_25_survival <- survival_2024_to_2025 %>%
  filter(Vehicle_Age > 25) %>%
  mutate(
    Age_Group = case_when(
      Vehicle_Age <= 30 ~ "26-30",
      Vehicle_Age <= 35 ~ "31-35",
      Vehicle_Age <= 40 ~ "36-40",
      TRUE ~ "40+"
    )
  ) %>%
  group_by(Age_Group, Fuel_Group) %>%
  summarise(
    Fleet_2024 = sum(Fleet),
    Retirement_Rate = mean(Applied_Rate),
    Survivors_2025 = sum(Expected_Survivors),
    Retirements = sum(Expected_Retirements),
    .groups = "drop"
  )

cat("\n", strrep("=", 80), "\n")
cat("DETAILED SURVIVAL OF VEHICLES ABOVE AGE 25")
cat("\n", strrep("=", 80), "\n")
print(above_25_survival)

# 6. Visualize the age distribution and survival
library(ggplot2)

# Age distribution plot
p_age_dist_2024 <- ggplot(fleet_2024, aes(x = Vehicle_Age, y = Fleet/1e6, fill = Fuel_Group)) +
  geom_area(alpha = 0.7) +
  geom_vline(xintercept = 25, linetype = "dashed", color = "red", size = 1) +
  geom_vline(xintercept = 40, linetype = "dashed", color = "blue", size = 1) +
  annotate("text", x = 22, y = max(fleet_2024$Fleet/1e6) * 0.9, 
           label = "Age 25", color = "red", angle = 90) +
  annotate("text", x = 38, y = max(fleet_2024$Fleet/1e6) * 0.9, 
           label = "Age 40", color = "blue", angle = 90) +
  scale_x_continuous(limits = c(0, 50), breaks = seq(0, 50, 5)) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "2024 Fleet Age Distribution",
    subtitle = paste("Total fleet:", format(sum(fleet_2024$Fleet), big.mark = ","), "vehicles"),
    x = "Vehicle Age",
    y = "Fleet Size (millions)",
    fill = "Fuel Type"
  ) +
  theme_minimal()

print(p_age_dist_2024)


#--------------------
age_data_2024 <- fleet_2024 %>%
  filter(Vehicle_Age <= 25, !is.na(Fleet), Fleet > 0) %>%
  mutate(
    Age_Group = case_when(
      Vehicle_Age <= 7  ~ "0-7",
      Vehicle_Age <= 15 ~ "8-15",
      TRUE              ~ "16-25"
    )
  ) %>%
  group_by(Year, Fuel_Group, Age_Group) %>%
  summarise(
    Fleet = sum(Fleet, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Year, Fuel_Group) %>%
  mutate(
    Share_Percent = 100 * Fleet / sum(Fleet)
  ) %>%
  ungroup()

# Create the summary table
age_summary_2024 <- age_data_2024 %>%
  select(Year, Fuel_Group, Age_Group, Share_Percent) %>%
  arrange(Fuel_Group, Age_Group)

print(age_summary_2024, n = 30)

# Optional: Create a wide format table for easier viewing
age_summary_2024_wide <- age_data_2024 %>%
  select(Year, Fuel_Group, Age_Group, Share_Percent) %>%
  pivot_wider(
    names_from = Age_Group,
    values_from = Share_Percent,
    values_fill = 0
  ) %>%
  arrange(Fuel_Group)

print(age_summary_2024_wide)


#---------------------------------

# 7. Calculate what percentage of 2024 fleet is above thresholds
threshold_summary <- data.frame(
  Threshold = c("Age 0 (New)", "Age > 25", "Age > 40"),
  Vehicles = c(
    sum(fleet_2024$Fleet[fleet_2024$Vehicle_Age == 0]),
    sum(fleet_2024$Fleet[fleet_2024$Vehicle_Age > 25]),
    sum(fleet_2024$Fleet[fleet_2024$Vehicle_Age > 40])
  )
) %>%
  mutate(
    Percentage = Vehicles / sum(fleet_2024$Fleet) * 100
  )

cat("\n", strrep("=", 80), "\n")
cat("SUMMARY: 2024 FLEET THRESHOLDS")
cat("\n", strrep("=", 80), "\n")
print(threshold_summary)
# ============================================
# PART 8: VALIDATION - Check if NATCOP targets are met
# ============================================

cat("\n", strrep("=", 80), "\n")
cat("VALIDATION - NATCOP TARGETS CHECK")
cat("\n", strrep("=", 80), "\n")

validation <- results$accounting %>%
  select(Year, Target_Fleet, Final_Fleet, Error, Pct_Error) %>%
  mutate(
    Target_Met = abs(Error) < 100,
    Pct_Within_1pct = abs(Pct_Error) < 1
  )

print(validation)

cat("\nSummary:\n")
cat("Years meeting target within 100 vehicles:", sum(validation$Target_Met), "out of", nrow(validation), "\n")
cat("Years within 1% of target:", sum(validation$Pct_Within_1pct), "out of", nrow(validation), "\n")




# ==========================================================
# CREATE COMPREHENSIVE FLEET DATASET (CORRECTED)
# ==========================================================

library(dplyr)

# ----------------------------------------------------------
# 1. Combine fleet data across all years
# ----------------------------------------------------------
# fleet_all <- bind_rows(results$fleet) %>%
#   select(
#     Year,
#     Vehicle_Age,
#     Fuel_Group,
#     Fleet,
#     engine_size,
#     engine_size_liters,
#     Region,
#     Origin
#   )
# 
# # Quick check
# cat("\n=== FLEET DATA CHECK ===\n")
# print(colnames(fleet_all))


# ----------------------------------------------------------
# 2. Annual sales summary by fuel type
# ----------------------------------------------------------
sales_by_fuel_smmt_summary <- sales_by_fuel_smmt %>%
  group_by(Year, Fuel_Group) %>%
  summarise(
    New_Sales_Annual = sum(New_Sales, na.rm = TRUE),
    .groups = "drop"
  )


# ----------------------------------------------------------
# 3. Retirement data
# KEEP ORIGINAL GRANULARITY
# ----------------------------------------------------------
retired_by_fuel_summary <- results$retired_by_fuel %>%
  select(
    Year,
    Fuel_Group,
    Vehicle_Age,
    engine_size,
    engine_size_liters,
    Retired
  )


# ----------------------------------------------------------
# 4. Join everything correctly
# ----------------------------------------------------------
# ----------------------------------------------------------
# 4. Join everything correctly (CORRECTED)
# ----------------------------------------------------------
# fleet_comprehensive <- fleet_all %>%
#   left_join(
#     sales_by_fuel_smmt_summary,
#     by = c("Year", "Fuel_Group")
#   ) %>%
#   left_join(
#     retired_by_fuel_summary,
#     by = c(
#       "Year",
#       "Fuel_Group",
#       "Vehicle_Age",
#       "engine_size",
#       "engine_size_liters",
#       "Region",
#       "Origin"  # ADD Region and Origin to join
#     )
#   ) %>%
#   mutate(
#     New_Sales_Annual = coalesce(New_Sales_Annual, 0)
#   ) %>%
#   group_by(Year, Fuel_Group, Vehicle_Age, Region, Origin) %>%  # Group by origin too
#   mutate(
#     New_Sales = case_when(
#       Vehicle_Age == 0 & Year == 2024 ~ Fleet,
#       Vehicle_Age == 0 & Year > 2024 ~ New_Sales_Annual * (Fleet / sum(Fleet)),
#       TRUE ~ 0
#     ),
#     Retired = coalesce(Retired, 0)
#   ) %>%
#   ungroup() %>%
#   select(
#     Year,
#     Vehicle_Age,
#     Fuel_Group,
#     engine_size,
#     engine_size_liters,
#     Region,
#     Origin,
#     Fleet,
#     New_Sales,
#     Retired
#   ) %>%
#   arrange(
#     Year,
#     Fuel_Group,
#     Vehicle_Age,
#     Region,
#     Origin,
#     engine_size
#   )
# 
# # ==========================================================
# # 5. CHECK RESULTS
# # ==========================================================
# 
# cat("\n=== FLEET COMPREHENSIVE SUMMARY ===\n")
# 
# cat("Total rows:",
#     nrow(fleet_comprehensive),
#     "\n")
# 
# cat("Years:",
#     paste(unique(fleet_comprehensive$Year),
#           collapse = ", "),
#     "\n")
# 
# cat("Fuel types:",
#     paste(unique(fleet_comprehensive$Fuel_Group),
#           collapse = ", "),
#     "\n")
# 
# cat("Age range:",
#     min(fleet_comprehensive$Vehicle_Age,
#         na.rm = TRUE),
#     "to",
#     max(fleet_comprehensive$Vehicle_Age,
#         na.rm = TRUE),
#     "\n")
# 
# 
# cat("\n=== FIRST 10 ROWS ===\n")
# print(head(fleet_comprehensive, 10))
# 
# 
# # ==========================================================
# # 6. YEARLY SUMMARY
# # ==========================================================
# 
# yearly_summary <- fleet_comprehensive %>%
#   group_by(Year) %>%
#   summarise(
#     Total_Fleet = sum(Fleet, na.rm = TRUE),
#     Total_New_Sales = sum(New_Sales, na.rm = TRUE),
#     Total_Retirements = sum(Retired, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# cat("\n=== YEARLY SUMMARY ===\n")
# print(yearly_summary)
# 
# 
# # ==========================================================
# # 7. SANITY CHECK
# # ==========================================================
# 
# cat("\n=== RETIREMENT/FLEET RATIO ===\n")
# 
# yearly_summary %>%
#   mutate(
#     Retirement_Rate =
#       Total_Retirements / Total_Fleet
#   ) %>%
#   print()
# 
# ###########################
# # filter by max age 40 
# #############################
# # fleet_composition_40 <-fleet_comprehensive%>% filter(Vehicle_Age <=40)
# # 
# # # Export to CSV
# # write.csv(fleet_comprehensive, 
# #           "C:\\Users\\fzzb134\\OneDrive - University of Leeds\\Infuze\\R-programming-Infuze\\R-programming_Updated analysis\\New-updated_data\\Excell_files\\Fleet_Comprehensive_2025_2037.csv", 
# #          row.names = FALSE)
# # write.csv(fleet_composition_40, 
# #           "C:\\Users\\fzzb134\\OneDrive - University of Leeds\\Infuze\\R-programming-Infuze\\R-programming_Updated analysis\\New-updated_data\\Excell_files\\Fleet_Comprehensive_2025_2037_40.csv", 
# #           row.names = FALSE)
# # 
# # cat("\nFile exported successfully to: Fleet_Comprehensive_2025_2037.csv\n")
# 
# # Also export the accounting summary for reference
# #write.csv(results$accounting, 
# # "C:\\Users\\fzzb134\\OneDrive - University of Leeds\\Infuze\\R-programming-Infuze\\R-programming_Updated analysis\\New-updated_data\\Excell_files\\Fleet_Accounting_Summary.csv", 
# # row.names = FALSE)
# 
# cat("Accounting summary exported to: Fleet_Accounting_Summary.csv\n")
# 
# # Create a more detailed version with natural vs additional retirements if available
# if(!is.null(results$additional_retirements)) {
#   
#   # Add additional retirements info to accounting
#   accounting_detailed <- results$accounting %>%
#     left_join(
#       results$additional_retirements %>% 
#         group_by(Year) %>% 
#         summarise(Forced_Retirements = sum(Additional_Retirements)),
#       by = "Year"
#     ) %>%
#     mutate(
#       Forced_Retirements = ifelse(is.na(Forced_Retirements), 0, Forced_Retirements),
#       Natural_Retirements_Check = Total_Retirements - Forced_Retirements
#     )
#   
#   write.csv(accounting_detailed, 
#             "C:\\Users\\fzzb134\\OneDrive - University of Leeds\\Infuze\\R-programming-Infuze\\R-programming_Updated analysis\\New-updated_data\\Excell_files\\Fleet_Accounting_Detailed.csv", 
#             row.names = FALSE)
#   
#   cat("Detailed accounting with forced retirements exported\n")
# }
# 



# See the full age distribution
fleet_age_2024 <- bind_rows(results$fleet[["2024"]]) %>%
  group_by(Vehicle_Age) %>%
  summarise(Fleet = sum(Fleet)) %>%
  mutate(
    Age_Group = case_when(
      Vehicle_Age <= 5 ~ "0-5",
      Vehicle_Age <= 10 ~ "6-10", 
      Vehicle_Age <= 15 ~ "11-15",
      Vehicle_Age <= 20 ~ "16-20",
      Vehicle_Age <= 30 ~ "21-30",
      Vehicle_Age <= 40 ~ "31-40",
      TRUE ~ "40+"
    )
  ) %>%
  group_by(Age_Group) %>%
  summarise(
    Total_Fleet = sum(Fleet),
    Retirement_Rate = mean(retirement_table$Retirement_Rate[match(Vehicle_Age, retirement_table$Vehicle_Age)], na.rm = TRUE)
  )

print(fleet_age_2024)


# Plot the age distribution
ggplot(fleet_age_2024, aes(x = Age_Group, y = Total_Fleet/1e6)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "2024 Fleet Age Distribution",
    subtitle = "The 'bulge' in middle ages causes 2025 sales spike",
    x = "Age Group",
    y = "Fleet Size (millions)"
  )




# Calculate retirements by age in 2025
retirements_2025 <- bind_rows(results$fleet[["2024"]]) %>%
  left_join(retirement_table, by = c("Vehicle_Age", "Fuel_Group")) %>%
  mutate(
    Expected_Retirements = Fleet * coalesce(Retirement_Rate, 0.25)
  ) %>%
  group_by(grp = cut(Vehicle_Age, breaks = c(0,5,10,15,20,30,40,Inf))) %>%
  summarise(Retirements = sum(Expected_Retirements))

print(retirements_2025)


# Calculate 2025 retirements based on 2024 fleet
retirements_2025_detailed <- bind_rows(results$fleet[["2024"]]) %>%
  # Add the retirement rates for the age they WILL BE in 2025
  mutate(
    Age_in_2025 = Vehicle_Age + 1
  ) %>%
  left_join(
    retirement_table %>% 
      select(Vehicle_Age, Fuel_Group, Retirement_Rate_2025 = Retirement_Rate),
    by = c("Age_in_2025" = "Vehicle_Age", "Fuel_Group")
  ) %>%
  mutate(
    # Use the rate for their age in 2025, or default for 40+
    Retirement_Rate_Applied = ifelse(
      Age_in_2025 > 40, 1, 
      coalesce(Retirement_Rate_2025, 0.05)
    ),
    Expected_Retirements = Fleet * Retirement_Rate_Applied
  )

# Summary by age group (using 2024 age)
retirements_by_2024_age <- retirements_2025_detailed %>%
  mutate(
    Age_Group_2024 = case_when(
      Vehicle_Age <= 5 ~ "0-5",
      Vehicle_Age <= 10 ~ "6-10",
      Vehicle_Age <= 15 ~ "11-15",
      Vehicle_Age <= 20 ~ "16-20",
      Vehicle_Age <= 30 ~ "21-30",
      Vehicle_Age <= 40 ~ "31-40",
      TRUE ~ "40+"
    )
  ) %>%
  group_by(Age_Group_2024) %>%
  summarise(
    Fleet_2024 = sum(Fleet),
    Retirements_2025 = sum(Expected_Retirements),
    Effective_Rate = Retirements_2025 / Fleet_2024
  ) %>%
  arrange(Age_Group_2024)

print(retirements_by_2024_age)

# Show detailed example for ages 10-15 (the bulge)
bulge_example <- retirements_2025_detailed %>%
  filter(Vehicle_Age >= 10, Vehicle_Age <= 15) %>%
  select(Vehicle_Age, Fuel_Group, Fleet, Age_in_2025, 
         Retirement_Rate_Applied, Expected_Retirements) %>%
  arrange(Vehicle_Age, Fuel_Group)

cat("\n=== DETAILED RETIREMENTS FOR AGES 10-15 (THE BULGE) ===\n")
print(bulge_example)

# Total retirements
total_retirements_2025 <- sum(retirements_2025_detailed$Expected_Retirements)
cat("\nTotal expected retirements in 2025:", 
    format(round(total_retirements_2025), big.mark = ","), "vehicles\n")
cat("This matches your accounting:", 
    format(round(results$accounting$Natural_Retirements[1]), big.mark = ","), "\n")


# ============================================
# FIGURE 1: Survival Rate per Fuel Type by Age
# ============================================
retirement_table %>%
  group_by(Fuel_Group) %>%
  arrange(Vehicle_Age) %>%
  mutate(Survival_Probability = cumprod(Survival_Rate))

# 
# retirement_table <- retirement_table %>%
#   mutate(
#     Retirement_Rate = ifelse(Vehicle_Age <= 1, 0, Retirement_Rate),
#     Survival_Rate = 1 - Retirement_Rate
#   )





# Complete PHEV overhaul - set realistic rates for ALL ages
# retirement_avg <- retirement_avg %>%
#   mutate(
#     Retirement_Rate = case_when(
#       # For PHEV, completely override with realistic rates
#       Fuel_Group == "PHEV" & Vehicle_Age <= 5 ~ 0.03,   # 3% for ages 0-5
#       Fuel_Group == "PHEV" & Vehicle_Age <= 8 ~ 0.06,   # 6% for ages 6-8
#       Fuel_Group == "PHEV" & Vehicle_Age <= 10 ~ 0.10,  # 10% for ages 9-10
#       Fuel_Group == "PHEV" & Vehicle_Age <= 12 ~ 0.15,  # 15% for ages 11-12
#       Fuel_Group == "PHEV" & Vehicle_Age <= 15 ~ 0.20,  # 20% for ages 13-15
#       Fuel_Group == "PHEV" & Vehicle_Age <= 18 ~ 0.25,  # 25% for ages 16-18
#       Fuel_Group == "PHEV" & Vehicle_Age <= 21 ~ 0.30,  # 30% for ages 19-21
#       Fuel_Group == "PHEV" & Vehicle_Age <= 24 ~ 0.35,  # 35% for ages 22-24
#       Fuel_Group == "PHEV" & Vehicle_Age > 24 ~ 0.40,   # 40% for ages 25+
#       TRUE ~ Retirement_Rate
#     ),
#     Survival_Rate = 1 - Retirement_Rate
#   )

# Verify the rates
phev_rates <- retirement_avg %>%
  filter(Fuel_Group == "PHEV") %>%
  select(Vehicle_Age, Retirement_Rate)

print(phev_rates, n=30)

# Recalculate survival curves
survival_curves <- retirement_avg %>%
  group_by(Fuel_Group) %>%
  arrange(Vehicle_Age) %>%
  mutate(Survival_Probability = cumprod(Survival_Rate))%>% arrange(Fuel_Group)

# Key findings from your survival_curves output
survival_curves %>%
  filter(Vehicle_Age %in% c(5,10,15,20,25,30)) %>%
  arrange(Fuel_Group, Vehicle_Age)
print(survival_curves ,n=Inf)
# Check new median
median_life <- survival_curves %>%
  group_by(Fuel_Group) %>%
  summarise(Median_Lifetime = min(Vehicle_Age[Survival_Probability <= 0.5]))

print(median_life)
# ============================================
# COMBINED RETIREMENT ANALYSIS PLOTS
# ============================================

# Prepare data for combined plots using your updated model names

# 1. Cumulative Retirement (percentage retired by each age)
cumulative_retirement <- retirement_avg %>%
  group_by(Fuel_Group) %>%
  arrange(Vehicle_Age) %>%
  mutate(
    Survival_Prob = cumprod(Survival_Rate),
    Cumulative_Retired = 1 - Survival_Prob
  ) %>%
  ungroup()

# 2. Retirement Probability at each age (hazard rate)
retirement_probability <- retirement_avg %>%
  group_by(Fuel_Group) %>%
  arrange(Vehicle_Age) %>%
  mutate(
    Survival_to_Age = lag(cumprod(Survival_Rate), default = 1),
    Hazard_Rate = Survival_to_Age * Retirement_Rate
  ) %>%
  ungroup()

# 3. Survival Probability (already in survival_curves)
survival_probability <- survival_curves

# Create combined plot with three panels
library(patchwork)

# Plot A: Cumulative Retirement
p_cumulative <- ggplot(cumulative_retirement, 
                       aes(x = Vehicle_Age, y = Cumulative_Retired, 
                           color = Fuel_Group)) +
  geom_line(size = 1.2) +
  geom_hline(yintercept = c(0.5, 0.75, 0.9), 
             linetype = "dashed", color = "gray50", alpha = 0.7) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_x_continuous(limits = c(0, 40), breaks = seq(0, 40, 10)) +
  labs(
    title = "Cumulative Retirement",
    subtitle = "Percentage of vehicles retired by each age",
    x = "Vehicle Age (years)",
    y = "Cumulative Retirement",
    color = "Fuel Type"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 12),
    panel.grid.minor = element_blank()
  ) +
  scale_color_brewer(palette = "Set1")

# Plot B: Retirement Probability at Age
p_hazard <- ggplot(retirement_probability, 
                   aes(x = Vehicle_Age, y = Hazard_Rate, 
                       color = Fuel_Group)) +
  geom_line(size = 1.2) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 0.3)) +
  scale_x_continuous(limits = c(0, 40), breaks = seq(0, 40, 10)) +
  labs(
    title = "Retirement Probability by Age",
    subtitle = "Probability of retiring AT each specific age",
    x = "Vehicle Age (years)",
    y = "Retirement Probability",
    color = "Fuel Type"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 12),
    panel.grid.minor = element_blank()
  ) +
  scale_color_brewer(palette = "Set1")

# Plot C: Survival Probability
p_survival <- ggplot(survival_probability, 
                     aes(x = Vehicle_Age, y = Survival_Probability, 
                         color = Fuel_Group)) +
  geom_line(size = 1.2) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red", alpha = 0.7) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_x_continuous(limits = c(0, 40), breaks = seq(0, 40, 10)) +
  labs(
    title = "Survival Probability",
    subtitle = "Percentage of vehicles still in fleet by age",
    x = "Vehicle Age (years)",
    y = "Survival Probability",
    color = "Fuel Type"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 12),
    panel.grid.minor = element_blank()
  ) +
  scale_color_brewer(palette = "Set1")

# Combine all three plots
combined_retirement_plot <- (p_cumulative | p_hazard | p_survival) +
  plot_annotation(
    title = "Vehicle Retirement and Survival Analysis by Fuel Type",
    subtitle = paste("Based on historical data | Median lifetime by fuel:",
                     paste(median_life$Fuel_Group, "=", median_life$Median_Lifetime, "yrs", 
                           collapse = ", ")),
    caption = "Shows survival probability, hazard rates, and cumulative retirement"
  ) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

# Display the combined plot
print(combined_retirement_plot)

# Optional: Save the combined plot
##ggsave("Combined_Retirement_Analysis.png", combined_retirement_plot, 
     #  width = 15, height = 8, dpi = 300)

# Also create a version with fuel-specific median lines
p_cumulative_with_medians <- ggplot(cumulative_retirement, 
                                    aes(x = Vehicle_Age, y = Cumulative_Retired, 
                                        color = Fuel_Group)) +
  geom_line(size = 1.2) +
  geom_vline(data = median_life, 
             aes(xintercept = Median_Lifetime, color = Fuel_Group),
             linetype = "dashed", alpha = 0.5, size = 0.8) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "black", alpha = 0.5) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_x_continuous(limits = c(0, 40), breaks = seq(0, 40, 10)) +
  labs(
    title = "Cumulative Retirement with Median Age Indicators",
    subtitle = "Dashed vertical lines show median retirement age for each fuel type",
    x = "Vehicle Age (years)",
    y = "Cumulative Retirement",
    color = "Fuel Type"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom") +
  scale_color_brewer(palette = "Set1")

print(p_cumulative_with_medians)
#-------------------
#extract median lifetime
#--------------------------
median_life <- survival_curves %>%
  group_by(Fuel_Group) %>%
  summarise(
    Median_Lifetime = min(Vehicle_Age[Survival_Probability <= 0.5])
  )

print(median_life)

# Plot survival curves
library(tidyverse)
p_survival <- ggplot(survival_curves, aes(x = Vehicle_Age, y = Survival_Probability, 
                                          color = Fuel_Group)) +
  geom_line(size = 1.2) +
  geom_point(data = survival_curves %>% filter(Vehicle_Age %% 5 == 0), size = 2) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_x_continuous(limits = c(0, 40), breaks = seq(0, 40, 5)) +
  labs(
    title = "Vehicle Survival Probability by Fuel Type and Age",
    #subtitle = "Based on historical retirement rates (2020-2024)",
    x = "Vehicle Age (years)",
    y = "Survival Probability",
    color = "Fuel Type",
    #caption = "Shows probability a vehicle survives to each age"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    panel.grid.minor = element_blank()
  ) +
  scale_color_brewer(palette = "Set1")

print(p_survival)

# ============================================
# FIGURE 2: New Sales by Fuel Type (2025-2037)
# ============================================

# Prepare sales data
sales_plot_data <- results$sales_by_fuel %>%
  group_by(Year, Fuel_Group) %>%
  summarise(New_Sales = sum(Required_Sales), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(Total_Sales = sum(New_Sales)) %>%
  ungroup()
print(sales_plot_data,n=Inf)

# Sales by fuel type - area chart
p_sales_area <- ggplot(sales_plot_data, aes(x = Year, y = New_Sales, fill = Fuel_Group)) +
  geom_area(alpha = 0.8, position = "stack") +
  scale_y_continuous(labels = scales::comma) +
  scale_x_continuous(breaks = 2025:2037) +
  labs(
    #title = "New Vehicle Sales by Fuel Type (2025-2037)",
    #subtitle = paste("SMMT targets (2025-2027) + NATCOP growth rates (2028-2037) | Total:",
          #           format(sum(sales_plot_data$New_Sales), big.mark = ","), "vehicles"),
    x = "Year",
    y = "Number of New Vehicles",
    fill = "Fuel Type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_fill_brewer(palette = "Set1")

print(p_sales_area)

# Sales by fuel type - grouped bar chart (alternative)
p_sales_bar <- ggplot(sales_plot_data, aes(x = factor(Year), y = New_Sales, fill = Fuel_Group)) +
  geom_col(position = "stack", alpha = 0.8) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "New Vehicle Sales by Fuel Type (2025-2037)",
    x = "Year",
    y = "Number of New Vehicles",
    fill = "Fuel Type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_fill_brewer(palette = "Set1")

print(p_sales_bar)

# ============================================
# FIGURE 3: Total Fleet by Fuel Type (2024-2037)
# ============================================

# Prepare fleet composition data
fleet_composition <- bind_rows(results$fleet) %>%
    group_by(Year, Fuel_Group) %>%
    summarise(Fleet = sum(Fleet), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(
    Total_Fleet = sum(Fleet),
    Share = Fleet / Total_Fleet * 100
  ) %>%
  ungroup()
print(fleet_composition,n=Inf)

# Fleet by fuel type - area chart
p_fleet_area <- ggplot(fleet_composition, aes(x = Year, y = Fleet, fill = Fuel_Group)) +
  geom_area(alpha = 0.8, position = "stack") +
  scale_y_continuous(labels = scales::comma) +
  scale_x_continuous(breaks = 2024:2037) +
  labs(
    title = "Total Fleet Composition by Fuel Type (2024-2037)",
    subtitle = paste("Fleet grows from",
                     format(fleet_composition$Total_Fleet[fleet_composition$Year == 2024][1], big.mark = ","),
                     "to",
                     format(fleet_composition$Total_Fleet[fleet_composition$Year == 2037][1], big.mark = ","),
                     "vehicles"),
    x = "Year",
    y = "Number of Vehicles",
    fill = "Fuel Type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_fill_brewer(palette = "Set1")

print(p_fleet_area)

# Fleet share by fuel type - percentage area chart
p_share_area <- ggplot(fleet_composition, aes(x = Year, y = Share, fill = Fuel_Group)) +
  geom_area(alpha = 0.8, position = "stack") +
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +
  scale_x_continuous(breaks = 2024:2037) +
  labs(
   # title = "Fleet Share by Fuel Type (2024-2037)",
    x = "Year",
    y = "Percentage of Total Fleet",
    fill = "Fuel Type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_fill_brewer(palette = "Set1")

print(p_share_area)



# ============================================
# FIGURE 5: Retirements vs New Sales
# ============================================

# Prepare retirement vs sales data
retirement_vs_sales <- results$accounting %>%
  select(Year, Predefined_Sales, Natural_Retirements, Additional_Retirements) %>%
  mutate(
    Total_Retirements = Natural_Retirements + Additional_Retirements,
    Net_Change = Predefined_Sales - Total_Retirements
  )

p_retire_vs_sales <- ggplot(retirement_vs_sales, aes(x = Year)) +
  geom_col(aes(y = Predefined_Sales, fill = "New Sales"), alpha = 0.8, width = 0.4, position = position_nudge(x = -0.2)) +
  geom_col(aes(y = Total_Retirements, fill = "Total Retirements"), alpha = 0.8, width = 0.4, position = position_nudge(x = 0.2)) +
  geom_line(aes(y = Net_Change * 10, color = "Net Change (×10)"), size = 1.2) +
  geom_point(aes(y = Net_Change * 10), size = 2) +
  scale_y_continuous(
    name = "Number of Vehicles",
    labels = scales::comma,
    sec.axis = sec_axis(~ . / 10, name = "Net Change", labels = scales::comma)
  ) +
  scale_x_continuous(breaks = 2025:2037) +
  labs(
    title = "Annual New Sales vs Retirements",
    subtitle = "Net change = New Sales - Total Retirements",
    x = "Year",
    fill = "",
    color = ""
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_fill_manual(values = c("New Sales" = "#377EB8", "Total Retirements" = "#E41A1C")) +
  scale_color_manual(values = c("Net Change (×10)" = "#4DAF4A"))

print(p_retire_vs_sales)

# ============================================
# FIGURE 6: Average Fleet Age
# ============================================

# Clean up avg_age to remove NA year if present
library(ggplot2)
library(dplyr)

avg_age_clean <- avg_age %>% filter(!is.na(Year))

p_age <- ggplot(avg_age_clean, aes(x = Year, y = Avg_Age)) +
  geom_line(color = "#0072B2", size = 1.5) +           # main line
  geom_point(color = "#D55E00", size = 3) +            # points
  geom_smooth(method = "lm", se = TRUE, linetype = "dashed", color = "gray50", alpha = 0.3) + # trend
  scale_y_continuous(limits = c(8, 10), breaks = seq(8, 10, 0.5)) +
  scale_x_continuous(breaks = 2024:2037) +
  labs(
   # title = "Projected Average Fleet Age (2024-2037)",
   # subtitle = paste0("Rising from ", round(avg_age_clean$Avg_Age[avg_age_clean$Year == 2024], 1),
                     # " to ", round(avg_age_clean$Avg_Age[avg_age_clean$Year == 2037], 1), " years"),
    x = "Year",
    y = "Average Age (years)"
  ) +
  geom_text(aes(label = round(Avg_Age,1)), vjust = -1.2, size = 3, color = "black") + # annotate points
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray30"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(face = "bold"),
    panel.grid.major = element_line(color = "gray85"),
    panel.grid.minor = element_blank()
  )

print(p_age)


# If you have standard errors or confidence intervals
p_age_ci <- ggplot(avg_age_clean, aes(x = Year, y = Avg_Age)) +
  # Confidence band
  geom_ribbon(aes(ymin = Avg_Age - 0.12, ymax = Avg_Age + 0.12),
              fill = "#984EA3", alpha = 0.15) +
  
  # Main elements
  geom_line(color = "#984EA3", size = 1.2) +
  geom_point(color = "#984EA3", size = 3) +
  
  # Linear trend
  geom_smooth(method = "lm", se = FALSE, color = "#E6AB02", 
              linetype = "dashed", size = 0.8) +
  
  # Scale adjustments
  scale_y_continuous(
    limits = c(8, 10),
    breaks = seq(8, 10, 0.5),
    labels = function(x) sprintf("%.1f", x)
  ) +
  
  scale_x_continuous(breaks = seq(2024, 2037, 2)) +
  
  labs(
    #title = "Projected Average Fleet Age with 95% Confidence Interval",
    x = "Year",
    y = "Average Age (years)"
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_age_ci)

# Academic journal style (more restrained)
p_age_academic <- ggplot(avg_age_clean, aes(x = Year, y = Avg_Age)) +
  geom_line(color = "black", size = 0.8) +
  geom_point(color = "black", size = 2, shape = 19) +
  geom_smooth(method = "lm", se = FALSE, color = "gray50", 
              linetype = "dashed", size = 0.5) +
  
  scale_y_continuous(
    limits = c(8, 10),
    breaks = seq(8, 10, 0.5),
    expand = expansion(mult = c(0.02, 0.05))
  ) +
  
  scale_x_continuous(
    breaks = seq(2024, 2037, 2),
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  
  labs(
  #  title = "Figure 1: Projected Average Age of UK Vehicle Fleet, 2024-2037",
    x = "Year",
    y = "Average Age (years)",
    caption = "Source: Author's calculations based on SMMT ZEV Mandate Compliance Model"
  ) +
  
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
    plot.caption = element_text(size = 8, color = "gray50", hjust = 0),
    axis.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_age_academic)

# ============================================
# PLOT: Age Distribution by Fuel Type (selected years)
# ============================================

# Get age distribution for selected years
selected_years <- c(2024, 2028, 2032, 2037)
age_distribution <- bind_rows(results$fleet) %>%
  filter(Year %in% selected_years) %>%
  group_by(Year, Fuel_Group, Vehicle_Age) %>%
  summarise(Fleet = sum(Fleet), .groups = "drop") %>%
  group_by(Year, Vehicle_Age) %>%
  mutate(Share = Fleet / sum(Fleet) * 100) %>%
  ungroup()

age_distribution <- age_distribution %>%
  tidyr::complete(Year, Vehicle_Age, Fuel_Group, fill = list(Fleet = 0)) %>%
  group_by(Year, Vehicle_Age) %>%
  mutate(
    total_age = sum(Fleet),
    Share = ifelse(total_age > 0, Fleet / total_age * 100, NA_real_)
  ) %>%
  ungroup() %>%
  filter(!is.na(Share))
print(age_distribution,n=Inf)

# Faceted plot - Age distribution by fuel type for each selected year
p_age_distribution <- ggplot(age_distribution, aes(x = Vehicle_Age, y = Share, fill = Fuel_Group)) +
  geom_area(alpha = 0.6, position = "stack", stat = "identity")+
  facet_wrap(~Year, ncol = 2) +
  scale_x_continuous(limits = c(0, 30), breaks = seq(0, 30, 10)) +
  scale_y_continuous(
    labels = scales::percent_format(scale = 1),
    limits = c(0, 105),  # ← ADD THIS LINE to set y-axis from 0 to 100%
    expand = c(0, 0)     # ← Optional: removes gap at bottom and top
  ) +
  labs(
    #title = "Vehicle Age Distribution by Fuel Type",
    #subtitle = "Stacked area shows fuel composition at each age",
    x = "Vehicle Age (years)",
    y = "Percentage of Fleet",
    fill = "Fuel Type"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    strip.text = element_text(face = "bold", size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_fill_brewer(palette = "Set1")

print(p_age_distribution)

# ============================================
# PLOT: Age Distribution by Fuel Type (small multiples)
# ============================================

# Alternative: Small multiples by fuel type
p_age_fuel_facet <- ggplot(age_distribution, aes(x = Vehicle_Age, y = Share)) +
  geom_area(aes(fill = Fuel_Group), alpha = 0.7, position = "stack") +
  facet_grid(Fuel_Group ~ Year) +
  scale_x_continuous(limits = c(0, 40), breaks = seq(0, 40, 10)) +
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +
  labs(
    title = "Age Distribution Evolution by Fuel Type",
    subtitle = "Each row shows one fuel type across selected years",
    x = "Vehicle Age (years)",
    y = "Percentage of Fuel Type",
    fill = "Fuel Type"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 14),
    strip.text = element_text(face = "bold", size = 10),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_fill_brewer(palette = "Set1")

print(p_age_fuel_facet)

# ============================================
# PLOT: Median Age by Fuel Type
# ============================================

# Calculate median age by fuel type for each year
median_age_by_fuel <- bind_rows(results$fleet) %>%
  filter(!is.na(Year)) %>%
  group_by(Year, Fuel_Group) %>%
  arrange(Vehicle_Age) %>%
  summarise(
    Median_Age = {
      cum_fleet <- cumsum(Fleet)
      total <- sum(Fleet)
      min(Vehicle_Age[cum_fleet >= total/2])
    },
    .groups = "drop"
  )

p_median_age <- ggplot(median_age_by_fuel, aes(x = Year, y = Median_Age, color = Fuel_Group)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  scale_y_continuous(limits = c(0, 25), breaks = seq(0, 25, 5)) +
  scale_x_continuous(breaks = 2024:2037) +
  labs(
    title = "Median Vehicle Age by Fuel Type (2024-2037)",
    subtitle = "Age at which half of each fuel type's fleet is older",
    x = "Year",
    y = "Median Age (years)",
    color = "Fuel Type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_color_brewer(palette = "Set1")

print(p_median_age)

# ============================================
# PLOT: Age Distribution Comparison (2024 vs 2037)
# ============================================
age_comparison <- bind_rows(
  # 2024 data - ensure no duplicates
  bind_rows(results$fleet) %>%
    filter(Year == 2024) %>%
    group_by(Vehicle_Age, Fuel_Group) %>%
    summarise(Fleet = sum(Fleet, na.rm = TRUE), .groups = "drop") %>%
    mutate(Year = 2024),
  
  # 2037 data
  bind_rows(results$fleet) %>%
    filter(Year == 2037) %>%
    group_by(Vehicle_Age, Fuel_Group) %>%
    summarise(Fleet = sum(Fleet, na.rm = TRUE), .groups = "drop") %>%
    mutate(Year = 2037)
) %>%
  tidyr::complete(Year, Vehicle_Age, Fuel_Group, fill = list(Fleet = 0)) %>%
  group_by(Year, Vehicle_Age) %>%
  mutate(Share = Fleet / sum(Fleet) * 100) %>%
  ungroup()

age_comparison <- age_comparison %>% filter(Vehicle_Age <=30)
p_age_comparison <- ggplot(age_comparison, aes(x = Vehicle_Age, y = Share, fill = Fuel_Group)) +
  geom_area(alpha = 0.7, position = "stack") +
  facet_wrap(~Year, ncol = 2, labeller = labeller(Year = c("2024" = "2024 Base Fleet", 
                                                           "2037" = "2037 Projected Fleet"))) +
  scale_x_continuous(limits = c(0, 30), breaks = seq(0, 30, 5)) +
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +
  labs(
    title = "Fleet Age Distribution: 2024 vs 2037",
    #subtitle = "Shift towards older vehicles and changing fuel mix",
    x = "Vehicle Age (years)",
    y = "Percentage of Fleet",
    fill = "Fuel Type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    strip.text = element_text(face = "bold", size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_fill_brewer(palette = "Set1")

print(p_age_comparison)



#-----------------
# data
#----------------

age_data <- age_comparison %>%
  filter(Vehicle_Age <= 25) %>%
  mutate(Age_Group = case_when(
    Vehicle_Age <= 7  ~ "0-7",
    Vehicle_Age <= 15 ~ "8-15",
    TRUE              ~ "16-25"
  )) %>%
  group_by(Year, Fuel_Group, Age_Group) %>%  # Group by all three
  summarise(Share = sum(Share, na.rm = TRUE), .groups = "drop") %>%
  group_by(Year, Fuel_Group) %>%  # Then calculate percentages within each fuel
  mutate(
    Total_Fuel = sum(Share, na.rm = TRUE),
    Share_Percent = 100 * Share / Total_Fuel
  ) %>%
  ungroup()

# Now this will sum to 100% for each Fuel_Group within each Year
age_summary <- age_data %>%
  select(Year, Fuel_Group, Age_Group, Share_Percent) %>%
  arrange(Year, Fuel_Group, Age_Group)

print(age_summary, n=30)

# ============================================
# SUMMARY TABLE: Age Statistics by Fuel Type
# ============================================

# Create summary table of age statistics
age_stats <- bind_rows(results$fleet) %>%
  filter(Year %in% c(2025, 2030, 2037)) %>%
  group_by(Year, Fuel_Group) %>%
  summarise(
    Mean_Age = sum(Vehicle_Age * Fleet) / sum(Fleet),
    Median_Age = {
      cum_fleet <- cumsum(Fleet[order(Vehicle_Age)])
      total <- sum(Fleet)
      Vehicle_Age[order(Vehicle_Age)][which(cum_fleet >= total/2)[1]]
    },
    P25_Age = {
      cum_fleet <- cumsum(Fleet[order(Vehicle_Age)])
      total <- sum(Fleet)
      Vehicle_Age[order(Vehicle_Age)][which(cum_fleet >= total*0.25)[1]]
    },
    P75_Age = {
      cum_fleet <- cumsum(Fleet[order(Vehicle_Age)])
      total <- sum(Fleet)
      Vehicle_Age[order(Vehicle_Age)][which(cum_fleet >= total*0.75)[1]]
    },
    Max_Age = max(Vehicle_Age),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~round(., 1)))

cat("\n=== AGE STATISTICS BY FUEL TYPE (Selected Years) ===\n")
print(age_stats)

# Wide format for easier viewing
age_stats_wide <- age_stats %>%
  pivot_wider(
    id_cols = Fuel_Group,
    names_from = Year,
    values_from = c(Mean_Age, Median_Age, P25_Age, P75_Age, Max_Age),
    names_glue = "{.value}_{Year}"
  )

cat("\n=== AGE STATISTICS WIDE FORMAT ===\n")
print(age_stats_wide)


# ============================================
# FINAL MILEAGE MODEL (ROBUST + CORRECTED)
# ============================================

library(dplyr)
library(tibble)
library(zoo)

# ------------------------------------------------
# STEP 1: 2024 observed only
# ------------------------------------------------
fleet_2024_with_mileage <- bind_rows(results$fleet) %>%
  filter(Year == 2024) %>%
  
  left_join(
    fleet_2024_complete %>%
      select(Vehicle_Age, Fuel_Group, Avg_Mileage_Calibrated) %>%
      rename(Base_Mileage = Avg_Mileage_Calibrated) %>%
      distinct(),
    by = c("Vehicle_Age", "Fuel_Group")
  ) %>%
  
  mutate(
    Final_Mileage = Base_Mileage,
    Predicted_Mileage = NA_real_
  ) %>%
  
  select(
    Year, Vehicle_Age, Fuel_Group,
    Fleet, engine_size, engine_size_liters,
    Final_Mileage, Predicted_Mileage
  )

# ------------------------------------------------
# STEP 2: AGE CURVE (ROBUST ANCHORING)
# ------------------------------------------------
mileage_decay_raw <- fleet_2024_complete %>%
  filter(!is.na(Avg_Mileage_Calibrated), Vehicle_Age <= 25) %>%
  
  group_by(Fuel_Group, Vehicle_Age) %>%
  summarise(
    Avg_Mileage = weighted.mean(
      Avg_Mileage_Calibrated,
      Fleet_Count,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  
  group_by(Fuel_Group) %>%
  arrange(Vehicle_Age, .by_group = TRUE) %>%
  
  mutate(
    # smooth curve first
    Smoothed = zoo::rollmean(
      Avg_Mileage,
      k = 3,
      fill = NA,
      align = "center"
    ),
    Smoothed = ifelse(is.na(Smoothed), Avg_Mileage, Smoothed)
  ) %>%
  
  mutate(
    # FIX: anchor at young fleet (0–2 years average)
    Anchor = mean(Smoothed[Vehicle_Age <= 1], na.rm = TRUE),
    Decay_Factor = Smoothed / Anchor,
    Decay_Factor = cummin(Decay_Factor)
  ) %>%
  
  ungroup()


# ------------------------------------------------
# STEP 3: SAFE FALLBACK (calibrated)
# ------------------------------------------------
decay_fallback <- function(age, fuel) {
  
  base_rate <- case_when(
    fuel == "BEV"    ~ 0.035,
    fuel == "PHEV"   ~ 0.045,
    fuel == "HEV"    ~ 0.05,
    fuel == "Diesel" ~ 0.055,
    TRUE             ~ 0.06
  )
  
  # calibrated to avoid extreme collapse
  pmax(0.35, exp(-base_rate * age))
}

# ------------------------------------------------
# STEP 4: BASELINE
# ------------------------------------------------
baseline_mileage_2024 <- tibble(
  Fuel_Group = c("Petrol", "Diesel", "BEV", "PHEV", "HEV"),
  Mileage_New = c(7585, 10728, 10054, 9367, 8500)
)

# ------------------------------------------------
# STEP 5: FUTURE FLEET
# ------------------------------------------------
fleet_future <- bind_rows(results$fleet) %>%
  filter(Year >= 2025)

# ------------------------------------------------
# STEP 6: PREDICTION ENGINE
# ------------------------------------------------
fleet_future_with_mileage <- fleet_future %>%
  
  left_join(
    mileage_decay_raw,
    by = c("Fuel_Group", "Vehicle_Age")
  ) %>%
  
  left_join(
    baseline_mileage_2024,
    by = "Fuel_Group"
  ) %>%
  
  mutate(
    Decay_Factor = coalesce(
      Decay_Factor,
      decay_fallback(Vehicle_Age, Fuel_Group)
    ),
    
    Decay_Factor = pmin(Decay_Factor, 1),
    
    fuel_floor = case_when(
      Fuel_Group == "BEV" ~ 0.45,
      Fuel_Group == "PHEV" ~ 0.40,
      Fuel_Group == "HEV" ~ 0.35,
      Fuel_Group == "Diesel" ~ 0.25,
      TRUE ~ 0.22
    ),
    
    Decay_Factor = pmax(Decay_Factor, fuel_floor),
    
    Year_Factor = (1 - 0.005) ^ (Year - 2024),
    
    Predicted_Mileage = Mileage_New * Decay_Factor * Year_Factor,
    Final_Mileage = Predicted_Mileage
  ) %>%
  
  select(
    Year, Vehicle_Age, Fuel_Group,
    Fleet, engine_size, engine_size_liters,
    Final_Mileage, Predicted_Mileage
  )

# ------------------------------------------------
# STEP 7: COMBINE
# ------------------------------------------------
# fleet_all <- bind_rows(
#   fleet_2024_with_mileage,
#   fleet_future_with_mileage
# ) %>%
#   # Add back Region and Origin from the original fleet data
#   left_join(
#     bind_rows(results$fleet) %>%
#       select(Year, Vehicle_Age, Fuel_Group, Region, Origin),
#     by = c("Year", "Vehicle_Age", "Fuel_Group")
#   ) %>%
#   arrange(Year, Fuel_Group, Vehicle_Age, Region, Origin)


# fleet_all <- bind_rows(results$fleet) %>%
#   select(Year, Vehicle_Age, Fuel_Group, Fleet, engine_size, engine_size_liters, Region, Origin) %>%
#   group_by(Year, Vehicle_Age, Fuel_Group, Region, Origin) %>%
#   summarise(
#     Fleet = sum(Fleet, na.rm = TRUE),
#     engine_size = mean(engine_size, na.rm = TRUE),
#     engine_size_liters = mean(engine_size_liters, na.rm = TRUE),
#     .groups = "drop"
#   ) %>% left_join (bind_rows(
#     fleet_2024_with_mileage,
#     fleet_future_with_mileage
#   ) %>%
#     group_by(Year, Vehicle_Age, Fuel_Group) %>%
#     summarise(
#       Final_Mileage = mean(Final_Mileage, na.rm = TRUE),
#       Predicted_Mileage = mean(Predicted_Mileage, na.rm = TRUE),
#       .groups = "drop"
#     ), by = c("Year", "Vehicle_Age", "Fuel_Group"))%>%
#   mutate(
#     Final_Mileage = ifelse(is.na(Final_Mileage), 0, Final_Mileage),
#     Predicted_Mileage = ifelse(is.na(Predicted_Mileage), 0, Predicted_Mileage)
#   ) %>%
#   arrange(Year, Fuel_Group, Vehicle_Age, Region, Origin)

# ============================================
# BUILD FLEET WITH REGION/ORIGIN (2024-2037) — replaces old broken fleet_all block
# ============================================

# STEP A: Region/Origin shares at birth (FIXED — derived from ALL ages, not just Vehicle_Age == 0)
origin_hist <- data %>%
  filter(Fuel_Group != "Other", !is.na(Region), !is.na(Origin)) %>%
  mutate(Build_Year = Data_Year - Vehicle_Age) %>%
  group_by(Build_Year, Fuel_Group, Region, Origin) %>%
  summarise(Reg = sum(Fleet_Count, na.rm = TRUE), .groups = "drop") %>%
  group_by(Build_Year, Fuel_Group) %>%
  mutate(Origin_Share = 100 * Reg / sum(Reg)) %>%
  ungroup() %>%
  rename(Year = Build_Year) %>%
  select(Year, Fuel_Group, Region, Origin, Origin_Share)

origin_proj <- origin_sales_distribution %>%
  select(Year, Fuel_Group, Region, Origin, Origin_Share)

origin_at_birth <- bind_rows(origin_hist, origin_proj) %>%
  group_by(Year, Fuel_Group, Region, Origin) %>%
  summarise(Origin_Share = sum(Origin_Share), .groups = "drop")

# STEP B: split Region/Origin at low granularity (fast, memory-safe) — UNCHANGED
library(data.table)
fleet_all_raw <- bind_rows(results$fleet) %>%
  mutate(Build_Year = Year - Vehicle_Age) %>%
  select(-any_of(c("Region", "Origin")))%>%
# Ensure kerb_weight_kg is included
mutate(kerb_weight_kg = as.numeric(kerb_weight_kg))

fleet_collapsed <- fleet_all_raw %>%
  group_by(Year, Vehicle_Age, Build_Year, Fuel_Group, engine_size, engine_size_liters) %>%
  summarise(
    kerb_weight_kg = weighted.mean(kerb_weight_kg, Fleet, na.rm = TRUE),
    Fleet = sum(Fleet, na.rm = TRUE),
    .groups = "drop"
  )


fc_dt <- as.data.table(fleet_collapsed)
fc_dt[, row_id := .I]
origin_dt <- as.data.table(origin_at_birth) %>% setnames("Year", "Build_Year")
joined <- origin_dt[fc_dt, on = .(Build_Year, Fuel_Group), allow.cartesian = TRUE]
joined[, Origin_Share := ifelse(is.na(Origin_Share), 100 / .N, Origin_Share), by = row_id]
joined[, Fleet_exact := Fleet * Origin_Share / 100]
joined[, Fleet_floor := floor(Fleet_exact)]
joined[, remainder := Fleet_exact - Fleet_floor]
joined[, n_extra := round(sum(Fleet_exact)) - sum(Fleet_floor), by = row_id]
joined[, rank_remainder := frank(-remainder, ties.method = "first"), by = row_id]
joined[, Fleet_final := Fleet_floor + as.numeric(rank_remainder <= n_extra)]
fleet_all <- joined[, .(Year, Vehicle_Age, Build_Year, Fuel_Group, Region, Origin,engine_size,kerb_weight_kg,
                        Fleet = Fleet_final)]
fleet_all <- fleet_all %>% left_join(bind_rows(
  fleet_2024_with_mileage,
  fleet_future_with_mileage
) %>%
  group_by(Year, Vehicle_Age, Fuel_Group) %>%
  summarise(
    Final_Mileage = mean(Final_Mileage, na.rm = TRUE),
    Predicted_Mileage = mean(Predicted_Mileage, na.rm = TRUE),
    .groups = "drop"
  ), by = c("Year", "Vehicle_Age", "Fuel_Group")) %>%
  mutate(
    Final_Mileage = ifelse(is.na(Final_Mileage), 0, Final_Mileage),
    Predicted_Mileage = ifelse(is.na(Predicted_Mileage), 0, Predicted_Mileage)
  ) %>%
  arrange(Year, Fuel_Group, Vehicle_Age, Region, Origin)


# ========================================================================
# FENCE 5 — Save fleet_all and clear the origin-join intermediates
# ========================================================================
saveRDS(fleet_all,                 file.path(out_dir, "fleet_all.rds"))
saveRDS(origin_by_fuel,            file.path(out_dir, "origin_by_fuel.rds"))
saveRDS(origin_sales_distribution, file.path(out_dir, "origin_sales_distribution.rds"))
saveRDS(origin_scenarios_year,     file.path(out_dir, "origin_scenarios_year.rds"))
saveRDS(origin_shares_summary,     file.path(out_dir, "origin_shares_summary.rds"))

rm(fc_dt, joined, fleet_all_raw, fleet_collapsed, origin_dt)
gc(verbose = FALSE)

cat("\n=== FENCE 5: fleet_all + origin objects saved; intermediates cleared ===\n")
# ========================================================================

cat("\n=== Sanity check: fleet_all totals ===\n")
print(fleet_all[, .(Total = sum(Fleet)), by = Year][order(Year)])

cat("\n=== Sanity check: fleet_all totals ===\n")
print(fleet_all[, .(Total = sum(Fleet)), by = Year][order(Year)])
fleet_all <- as_tibble(fleet_all)
fleet_all %>%
  filter(Year == 2030, Vehicle_Age == 5, Fuel_Group == "BEV") %>%
  select(Region, Origin, Fleet, Final_Mileage) %>%
  print(n = Inf)

cat("\n=== CHECKING REGION AND ORIGIN BY YEAR ===\n")
region_check <- fleet_all %>%
  group_by(Year) %>%
  summarise(
    Regions = paste(unique(Region), collapse=", "),
    Origins = paste(unique(Origin), collapse=", "),
    Total_Fleet = sum(Fleet, na.rm = TRUE)
  )
print(region_check, n = Inf)

# NEW: confirm zero NAs anywhere in Region/Origin
cat("\n=== Remaining NA count in Region/Origin ===\n")
cat("Region NAs:", sum(is.na(fleet_all$Region)), "\n")
cat("Origin NAs:", sum(is.na(fleet_all$Origin)), "\n")


# ------------------------------------------------
# STEP 8: VALIDATION
# ------------------------------------------------
fleet_all %>%
  filter(Year == 2024) %>%
  summarise(
    mean_mileage = mean(Final_Mileage, na.rm = TRUE),
    min_mileage = min(Final_Mileage, na.rm = TRUE),
    max_mileage = max(Final_Mileage, na.rm = TRUE)
  ) %>% print()

fleet_all %>%
  filter(Year == 2037) %>%
  summarise(
    mean_mileage = mean(Final_Mileage, na.rm = TRUE),
    min_mileage = min(Final_Mileage, na.rm = TRUE),
    max_mileage = max(Final_Mileage, na.rm = TRUE)
  ) %>% print()




# ============================================
# COMBINED FIGURE: All key plots in one layout
# ============================================

if(require(patchwork)) {
  
  # Arrange four main plots
  combined_plot <- (p_survival + p_sales_area) / 
    (p_fleet_area + p_retire_vs_sales) +
    plot_annotation(
      title = "UK Vehicle Fleet Projection Model Results",
      subtitle = paste("SMMT Sales (2025-2027) + NATCOP Growth Rates |",
                       "Total Additional Retirements Needed:",
                       format(ifelse(!is.null(results$additional_retirements), 
                                     sum(results$additional_retirements$Additional_Retirements), 0), 
                              big.mark = ","), "vehicles"),
      caption = "Based on historical retirement rates (2022-2024) and NATCOP fleet targets"
    ) +
    plot_layout(guides = "collect") &
    theme(legend.position = "bottom")
  
  print(combined_plot)
  
  # Save the combined plot
 # #ggsave("Fleet_Projection_Complete.png", combined_plot, width = 16, height = 12, dpi = 300)
}

# ============================================
# ADDITIONAL: Key metrics tables
# ============================================

# Survival rates at key ages
survival_key_ages <- survival_curves %>%
  filter(Vehicle_Age %in% c(5, 10, 15, 20, 25, 30)) %>%
  select(Fuel_Group, Vehicle_Age, Survival_Probability) %>%
  pivot_wider(names_from = Vehicle_Age, values_from = Survival_Probability, 
              names_prefix = "Age_")

cat("\n=== SURVIVAL PROBABILITY AT KEY AGES ===\n")
print(survival_key_ages)

# Sales summary by fuel type
sales_summary <- sales_plot_data %>%
  group_by(Fuel_Group) %>%
  summarise(
    Total_Sales_2025_2037 = sum(New_Sales),
    Share_of_Total = sum(New_Sales) / sum(sales_plot_data$New_Sales) * 100
  ) %>%
  arrange(desc(Share_of_Total))

cat("\n=== TOTAL NEW SALES BY FUEL TYPE (2025-2037) ===\n")
print(sales_summary)

# Fleet composition change (2024 vs 2037)
fleet_change <- fleet_composition %>%
  filter(Year %in% c(2024, 2037)) %>%
  group_by(Year, Fuel_Group) %>%
  summarise(Fleet = sum(Fleet), .groups = "drop") %>%
  pivot_wider(names_from = Year, values_from = Fleet, names_prefix = "Fleet_") %>%
  mutate(
    Change = Fleet_2037 - Fleet_2024,
    Pct_Change = (Change / Fleet_2024) * 100
  ) %>%
  arrange(desc(Pct_Change))


cat("\n=== FLEET COMPOSITION CHANGE (2024 vs 2037) ===\n")
print(fleet_change)

# Summary of additional retirements
if(!is.null(results$additional_retirements)) {
  cat("\n=== ADDITIONAL RETIREMENTS SUMMARY ===\n")
  print(results$additional_retirements %>%
          mutate(Additional_Retirements_thousands = round(Additional_Retirements/1000, 0)) %>%
          select(Year, Additional_Retirements, Additional_Retirements_thousands))
}

# Validation summary
cat("\n=== VALIDATION SUMMARY ===\n")
cat("Years meeting NATCOP target within 100 vehicles:", 
    sum(validation$Target_Met), "out of", nrow(validation), "\n")
cat("Years within 1% of NATCOP target:", 
    sum(validation$Pct_Within_1pct), "out of", nrow(validation), "\n")
cat("Average absolute error:", 
    format(round(mean(abs(validation$Error)), 0), big.mark = ","), "vehicles\n")
cat("Average absolute % error:", 
    round(mean(abs(validation$Pct_Error), na.rm = TRUE), 2), "%\n")


# ---------------------------------------------------------------------------
# 1. Historical origin shares within each fuel, by build year (measured, <=2024)
# ---------------------------------------------------------------------------
# origin_by_fuel must exist: Data_Year, Region, Fuel_Group, Share_Within_Fuel
origin_hist <- origin_by_fuel %>%
  filter(Data_Year <= 2024) %>%
  transmute(Build_Year = Data_Year, Fuel_Group, Region,
            Origin_Share = Share_Within_Fuel)

# ---------------------------------------------------------------------------
# 2. Projected origin shares by build year (2025–2037, Base scenario)
# ---------------------------------------------------------------------------
# origin_scenarios_year must exist: Fuel_Group, Region, Year, Share_exact, Scenario
origin_proj <- origin_scenarios_year %>%
  filter(Scenario == "Base", Year >= 2025) %>%
  transmute(Build_Year = Year, Fuel_Group, Region,
            Origin_Share = Share_exact)

# ---------------------------------------------------------------------------
# 3. Combine + normalise so each Build_Year × Fuel_Group sums to exactly 100
# ---------------------------------------------------------------------------
origin_by_build_year <- bind_rows(origin_hist, origin_proj) %>%
  group_by(Build_Year, Fuel_Group) %>%
  mutate(Origin_Share = 100 * Origin_Share / sum(Origin_Share, na.rm = TRUE)) %>%
  ungroup()

# quick confirm it exists and is clean
cat("origin_by_build_year rows:", nrow(origin_by_build_year), "\n")
origin_by_build_year %>%
  group_by(Build_Year, Fuel_Group) %>%
  summarise(s = sum(Origin_Share), .groups = "drop") %>%
  filter(abs(s - 100) > 1) %>% print()   # should be zero rows

# # rebuild origin-by-build-year, then attach to the CLEAN results
# fleet_all <- bind_rows(results$fleet) %>%
#   select(Year, Vehicle_Age, Fuel_Group, Fleet, engine_size, engine_size_liters)

# ... origin_hist, origin_proj, origin_by_build_year (with normalisation) ...

# fleet_parc_origin <- fleet_all%>%
#   mutate(
#          Build_Year_key = pmax(Build_Year, min(origin_by_build_year$Build_Year))) %>%
#   left_join(origin_by_build_year,
#             by = c("Fuel_Group", "Build_Year_key" = "Build_Year"),
#             relationship = "many-to-many") %>%
#   mutate(Origin_Share = coalesce(Origin_Share, 0),
#          Fleet_By_Origin = Fleet * Origin_Share / 100)

# 
# fleet_all %>%
#   group_by(Year, Vehicle_Age, Fuel_Group, engine_size) %>%
#   summarise(split_total = sum(Fleet_By_Origin, na.rm = TRUE), .groups = "drop") %>%
#   left_join(
#     fleet_all %>%
#       group_by(Year, Vehicle_Age, Fuel_Group, engine_size) %>%
#       summarise(orig_total = sum(Fleet, na.rm = TRUE), .groups = "drop"),
#     by = c("Year","Vehicle_Age","Fuel_Group","engine_size")
#   ) %>%
#   mutate(diff = round(split_total - orig_total, 0)) %>%
#   summarise(rows_failing = sum(abs(diff) > 1)) %>% print()   # want 0




# code for publication library(tidyverse)
library(tidyverse)
library(knitr)
library(kableExtra)

# Extract data from your results
fleet_dynamics <- results$accounting %>%
  select(
    Year,
    Starting_Fleet,      # Fleet(t)
    Natural_Retirements, # Retirements(t)
    Predefined_Sales,    # NewSales(t+1)
    Final_Fleet         # Fleet(t+1)
  ) %>%
  mutate(
    # Calculate Survivors using your formula: Survivors(t) = Fleet(t) - Retirements(t)
    Survivors = Starting_Fleet - Natural_Retirements,
    
    # Verify: Fleet(t+1) should equal Survivors + NewSales
    Verification = round(Final_Fleet - (Survivors + Predefined_Sales), 0),
    
    # Convert to millions for easier reading
    Fleet_Start_M = Starting_Fleet / 1e6,
    Survivors_M = Survivors / 1e6,
    Retirements_M = Natural_Retirements / 1e6,
    New_Sales_M = Predefined_Sales / 1e6,
    Fleet_End_M = Final_Fleet / 1e6
  ) %>%
  select(
    Year,
    Fleet_Start_M,
    Survivors_M,
    Retirements_M,
    New_Sales_M,
    Fleet_End_M,
    Verification
  )

# Print the table
print(fleet_dynamics)


# figure for analysis and discussion for our paper 
# Enhanced retirement rate figure
p_retirement_enhanced <- retirement_avg %>%
  mutate(
    Fuel_Group = factor(Fuel_Group, 
                        levels = c("Diesel", "Petrol", "HEV", "PHEV", "BEV"))
  ) %>%
  ggplot(aes(x = Vehicle_Age, y = Retirement_Rate, color = Fuel_Group)) +
  geom_line(size = 1.2) +
  geom_point(data = . %>% filter(Vehicle_Age %% 5 == 0), size = 2, alpha = 0.7) +
  
  # Add reference lines
  geom_vline(xintercept = c(10, 15, 20), linetype = "dashed", alpha = 0.5) +
  annotate("text", x = c(10, 15, 20), y = 0.22, 
           label = c("Age 10", "Age 15", "Age 20"), 
           size = 3, angle = 90, vjust = -0.5) +
  
  # # Add annotation for diesel disadvantage
  # annotate("text", x = 12, y = 0.08, 
  #          label = "Diesel retirement rates\nconsistently highest", 
  #          size = 3.5, color = "#E41A1C") +
  
  scale_y_continuous(
    labels = scales::percent_format(),
    limits = c(0, 0.25),
    breaks = seq(0, 0.25, 0.05)
  ) +
  scale_x_continuous(
    limits = c(0, 30),
    breaks = seq(0, 30, 5)
  ) +
  labs(
  #  title = "Annual Retirement Rates by Fuel Type",
    #subtitle = "Probability a vehicle retires in a given year",
    x = "Vehicle Age (years)",
    y = "Annual Retirement Rate",
    color = "Fuel Type",
   # caption = "Diesel vehicles show consistently higher retirement rates across all ages"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    panel.grid.minor = element_blank()
  ) +
  scale_color_brewer(palette = "Set1")

print(p_retirement_enhanced)

# ============================================
# EXTRACT AGE 20 RETIREMENT DATA (2025 → 2026)
# ============================================

# Get fleet data
fleet_2025 <- results$fleet[["2025"]] %>% mutate(Year = 2025)
fleet_2026 <- results$fleet[["2026"]] %>% mutate(Year = 2026)

# Extract age 20 vehicles in 2025 and age 21 vehicles in 2026
age20_retirement <- fleet_2025 %>%
  filter(Vehicle_Age == 20) %>%
  group_by(Fuel_Group) %>%
  summarise(
    `Age 20 Fleet (2025)` = sum(Fleet),
    .groups = "drop"
  ) %>%
  left_join(
    fleet_2026 %>%
      filter(Vehicle_Age == 21) %>%
      group_by(Fuel_Group) %>%
      summarise(
        `Survivors to Age 21 (2026)` = sum(Fleet),
        .groups = "drop"
      ),
    by = "Fuel_Group"
  ) %>%
  mutate(
    `Survivors to Age 21 (2026)` = coalesce(`Survivors to Age 21 (2026)`, 0),
    Retired = `Age 20 Fleet (2025)` - `Survivors to Age 21 (2026)`,
    `Retirement Rate` = Retired / `Age 20 Fleet (2025)`,
    
    # Format for display
    `Age 20 Fleet (2025)` = format(`Age 20 Fleet (2025)`, big.mark = ","),
    `Survivors to Age 21 (2026)` = format(`Survivors to Age 21 (2026)`, big.mark = ","),
    Retired = format(Retired, big.mark = ","),
    `Retirement Rate` = paste0(round(`Retirement Rate` * 100, 1), "%")
  ) %>%
  arrange(Fuel_Group)

# Display the table
cat("\n", strrep("=", 80), "\n")
cat("AGE 20 RETIREMENT ANALYSIS (2025 → 2026)")
cat("\n", strrep("=", 80), "\n")
print(age20_retirement, row.names = FALSE)




# ============================================
# SENSITIVITY ANALYSIS: 
# ============================================

#(1)	Build a retirement model which retires vehicles on the basis of miles driven rather than age
# ============================================
# FIXED: MILEAGE-BASED RETIREMENT ANALYSIS
# Using SINGLE YEAR (2024) to avoid time aggregation
# ============================================
library(ggplot2)
library(dplyr)
library(tidyr)


fleet_2024_complete <- fleet_2024_complete %>%
  arrange(Fuel_Group, Vehicle_Age) %>%
  group_by(Fuel_Group) %>%
  mutate(
    Avg_Mileage_Calibrated = zoo::na.approx(
      Avg_Mileage_Calibrated,
      x = Vehicle_Age,
      na.rm = FALSE
    )
  ) %>%
  ungroup()
fleet_2024 <- fleet_2024_complete %>%
  select(Vehicle_Age, Fuel_Group, Fleet_Count, Avg_Mileage_Calibrated) %>%
  filter(!is.na(Avg_Mileage_Calibrated)) %>%
  mutate(
    # Convert to proper miles (divide by 100)
    Annual_Mileage_Miles = Avg_Mileage_Calibrated 
  )

cat("After conversion to miles:\n")
print(head(fleet_2024))

# ============================================
# STEP 2: CALCULATE ANNUAL MILEAGE BY AGE
# ============================================

mileage_by_age <- fleet_2024_complete %>%
  filter(!is.na(Avg_Mileage_Calibrated)) %>%
  group_by(Fuel_Group, Vehicle_Age) %>%
  summarise(
    Fleet_Total = sum(Fleet_Count, na.rm = TRUE),
    Avg_Annual_Mileage = weighted.mean(
      Avg_Mileage_Calibrated,
      Fleet_Count,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

cat("\nAnnual mileage by age (proper miles/year):\n")
print(head(mileage_by_age, 20))

# ============================================
# STEP 3: VERIFY VALUES ARE REASONABLE
# ============================================

mileage_summary <- mileage_by_age %>%
  group_by(Fuel_Group) %>%
  summarise(
    Avg_Mileage = mean(Avg_Annual_Mileage, na.rm = TRUE),
    Min_Mileage = min(Avg_Annual_Mileage, na.rm = TRUE),
    Max_Mileage = max(Avg_Annual_Mileage, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n Annual mileage summary (proper miles/year):\n")
print(mileage_summary)

# ============================================
# STEP 4: CALCULATE CUMULATIVE MILEAGE
# ============================================

mileage_scenarios <- mileage_by_age %>%
  group_by(Fuel_Group) %>%
  arrange(Vehicle_Age) %>%
  mutate(
    Cumulative_Current = cumsum(Avg_Annual_Mileage),
    Cumulative_Shared = cumsum(Avg_Annual_Mileage * 2.5),
    Cumulative_Autonomous = cumsum(Avg_Annual_Mileage * 4.0)
  ) %>%
  ungroup()

# ============================================
# STEP 5: FIND RETIREMENT AGES
# ============================================

retirement_ages <- data.frame()

for(fuel in unique(mileage_scenarios$Fuel_Group)) {
  fuel_data <- mileage_scenarios %>% filter(Fuel_Group == fuel)
  
  # Current: 150,000 miles
  retire_current <- fuel_data %>% filter(Cumulative_Current >= 150000)
  age_current <- if(nrow(retire_current) > 0) min(retire_current$Vehicle_Age) else NA
  
  # Shared: 100,000 miles (2.5x usage)
  retire_shared <- fuel_data %>% filter(Cumulative_Shared >= 100000)
  age_shared <- if(nrow(retire_shared) > 0) min(retire_shared$Vehicle_Age) else NA
  
  # Autonomous: 70,000 miles (4x usage)
  retire_auto <- fuel_data %>% filter(Cumulative_Autonomous >= 70000)
  age_auto <- if(nrow(retire_auto) > 0) min(retire_auto$Vehicle_Age) else NA
  
  retirement_ages <- rbind(retirement_ages,
                           data.frame(Fuel_Group = fuel,
                                      Current_150k = age_current,
                                      Shared_100k = age_shared,
                                      Autonomous_70k = age_auto))
}

cat("\n", strrep("=", 80), "\n")
cat("MILEAGE-BASED RETIREMENT AGES (years) - PROPER MILES")
cat("\n", strrep("=", 80), "\n")
print(retirement_ages)

# ============================================
# STEP 6: VISUALIZE
# ============================================

# Plot annual mileage by age
p_annual <- ggplot(mileage_by_age %>% filter(Fuel_Group %in% c("Petrol", "Diesel", "BEV")), 
                   aes(x = Vehicle_Age, y = Avg_Annual_Mileage, color = Fuel_Group)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Annual Mileage by Age (2024 Data - Proper Miles)",
    subtitle = "Values now realistic: 5,000-15,000 miles/year",
    x = "Vehicle Age (years)", 
    y = "Annual Mileage (miles/year)",
    color = "Fuel Type"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(p_annual)

# Plot cumulative mileage for Petrol
p_cumulative <- ggplot(mileage_scenarios %>% filter(Fuel_Group == "Petrol", Vehicle_Age <= 25), 
                       aes(x = Vehicle_Age)) +
  geom_line(aes(y = Cumulative_Current / 1000, color = "Current (150k mi)"), size = 1.2) +
  geom_line(aes(y = Cumulative_Shared / 1000, color = "Shared (100k mi, 2.5x)"), size = 1.2) +
  geom_line(aes(y = Cumulative_Autonomous / 1000, color = "Autonomous (70k mi, 4x)"), size = 1.2) +
  geom_hline(yintercept = c(70, 100, 150), linetype = "dashed", alpha = 0.5) +
  scale_x_continuous(limits = c(0, 25), breaks = seq(0, 25, 5)) +
  scale_y_continuous(limits = c(0, 200), breaks = seq(0, 200, 25)) +
  labs(
    title = "Petrol: Cumulative Mileage (Proper Miles)",
    subtitle = "Annual mileage × years × utilization multiplier",
    x = "Vehicle Age (years)", 
    y = "Cumulative Mileage (thousand miles)",
    color = "Scenario"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(p_cumulative)

# ============================================
# PLOT CUMULATIVE MILEAGE FOR ALL FUEL TYPES (Shared Scenario)
# ============================================

p_shared_all_fuels <- ggplot(mileage_scenarios %>% filter(Vehicle_Age <= 25), 
                             aes(x = Vehicle_Age, y = Cumulative_Shared / 1000, color = Fuel_Group)) +
  geom_line(size = 1.2) +
  geom_hline(yintercept = 100, linetype = "dashed", alpha = 0.5, color = "gray50") +
  annotate("text", x = 22, y = 103, label = "100k miles (Shared threshold)", size = 3.5, hjust = 0) +
  scale_x_continuous(limits = c(0, 25), breaks = seq(0, 25, 5)) +
  scale_y_continuous(limits = c(0, 200), breaks = seq(0, 200, 25)) +
  labs(
    title = "Shared Vehicles (2.5× Annual Mileage): Cumulative Mileage by Fuel Type",
    subtitle = "HEV reaches 100k miles fastest (3 years), Petrol slowest (5 years)",
    x = "Vehicle Age (years)", 
    y = "Cumulative Mileage (thousand miles)",
    color = "Fuel Type",
    caption = "Shared vehicles assumed to retire at 100,000 cumulative miles"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom") +
  scale_color_brewer(palette = "Set1")

print(p_shared_all_fuels)
#ggsave("Shared_Vehicles_All_Fuels.png", p_shared_all_fuels, width = 10, height = 6, dpi = 300)




# ============================================
# BAR CHART: RETIREMENT AGES BY FUEL AND SCENARIO (INCLUDING HYBRID)
# ============================================

# Prepare data including hybrid scenario
retirement_plot_data <- retirement_ages %>%
  mutate(
    Hybrid_30pct = 0.7 * Current_150k + 0.3 * Shared_100k
  ) %>%
  select(Fuel_Group, Current_150k, Shared_100k, Autonomous_70k, Hybrid_30pct) %>%
  pivot_longer(cols = c(Current_150k, Shared_100k, Autonomous_70k, Hybrid_30pct),
               names_to = "Scenario",
               values_to = "Retirement_Years") %>%
  mutate(
    Scenario = case_when(
      Scenario == "Current_150k" ~ "Current (150k miles, 1x)",
      Scenario == "Shared_100k" ~ "Shared (100k miles, 2.5x)",
      Scenario == "Autonomous_70k" ~ "Autonomous (70k miles, 4x)",
      Scenario == "Hybrid_30pct" ~ "Hybrid (30% Shared + 70% Private)",
      TRUE ~ Scenario
    ),
    Scenario = factor(Scenario, levels = c("Current (150k miles, 1x)", 
                                           "Hybrid (30% Shared + 70% Private)",
                                           "Shared (100k miles, 2.5x)",
                                           "Autonomous (70k miles, 4x)"))
  ) %>%
  filter(!is.na(Retirement_Years))

# Create the bar chart
p_retirement_bars <- ggplot(retirement_plot_data, aes(x = Fuel_Group, y = Retirement_Years, fill = Scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = Retirement_Years), 
            position = position_dodge(width = 0.8), 
            vjust = -0.5, size = 3.5) +
  labs(
    #title = "Retirement Age by Fuel Type and Scenario",
    #subtitle = "Shared vehicles retire in 3-5 years | Hybrid (30% shared) reduces fleet age by 3-6 years",
    x = "Fuel Type", 
    y = "Retirement Age (years)",
    fill = "Scenario",
  #  caption = "Hybrid scenario assumes 30% shared vehicles + 70% private vehicles"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(face = "bold"),
    panel.grid.major.x = element_blank()
  ) +
  scale_fill_manual(values = c(
    "Current (150k miles, 1x)" = "#377EB8",           # Blue
    "Hybrid (30% Shared + 70% Private)" = "#984EA3",  # Purple
    "Shared (100k miles, 2.5x)" = "#E41A1C",          # Red
    "Autonomous (70k miles, 4x)" = "#4DAF4A"          # Green
  ))

print(p_retirement_bars)

# ============================================
# STEP 7: HYBRID RETIREMENT MODEL
# ============================================

hybrid_retirement <- retirement_ages %>%
  mutate(
    Hybrid_30pct_Shared = 0.7 * Current_150k + 0.3 * Shared_100k,
    Hybrid_50pct_Shared = 0.5 * Current_150k + 0.5 * Shared_100k
  )

cat("\n", strrep("=", 80), "\n")
cat("HYBRID RETIREMENT MODEL RESULTS")
cat("\n", strrep("=", 80), "\n")
print(hybrid_retirement %>% select(Fuel_Group, Current_150k, Shared_100k, Hybrid_30pct_Shared))

# ============================================
# STEP 8: SUMMARY FOR PUBLICATION
# ============================================

cat("\n", strrep("=", 80), "\n")
cat("KEY FINDINGS (Proper Miles)")
cat("\n", strrep("=", 80), "\n")

cat("\n1. ANNUAL MILEAGE BY FUEL TYPE (miles/year):\n")
for(i in 1:nrow(mileage_summary)) {
  cat(sprintf("   • %s: ~%s miles/year\n", 
              mileage_summary$Fuel_Group[i],
              format(round(mileage_summary$Avg_Mileage[i], 0), big.mark = ",")))
}

cat("\n2. MILEAGE-BASED RETIREMENT (150k mile threshold):\n")
for(i in 1:nrow(retirement_ages)) {
  if(!is.na(retirement_ages$Current_150k[i])) {
    cat(sprintf("   • %s: %d years\n", 
                retirement_ages$Fuel_Group[i],
                retirement_ages$Current_150k[i]))
  }
}

cat("\n3. SHARED VEHICLES (2.5x annual, 100k threshold):\n")
for(i in 1:nrow(retirement_ages)) {
  if(!is.na(retirement_ages$Shared_100k[i])) {
    cat(sprintf("   • %s: %d years\n", 
                retirement_ages$Fuel_Group[i],
                retirement_ages$Shared_100k[i]))
  }
}

cat("\n4. AUTONOMOUS VEHICLES (4x annual, 70k threshold):\n")
for(i in 1:nrow(retirement_ages)) {
  if(!is.na(retirement_ages$Autonomous_70k[i])) {
    cat(sprintf("   • %s: %d years\n", 
                retirement_ages$Fuel_Group[i],
                retirement_ages$Autonomous_70k[i]))
  }
}
