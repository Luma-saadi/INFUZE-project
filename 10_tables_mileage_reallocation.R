# ============================================================================
# 10_tables_mileage_reallocation.R
# ----------------------------------------------------------------------------
# Paper tables, age-disparity analysis, VKT-conserving mileage reallocation,
#   CCC surface-transport car allocation.
# Run after 00_setup.R and the previous scripts, in the SAME R session.
# ============================================================================

# ============================================
# TABLE 2: FUEL TYPE PERCENTAGES WITH VEHICLE TOTAL (2025-2035)
# ============================================

# Extract fuel type composition for all years
fuel_type_table <- bind_rows(results$fleet) %>%
  filter(Year >= 2025 & Year <= 2035) %>%
  group_by(Year, Fuel_Group) %>%
  summarise(
    Number_of_Vehicles = sum(Fleet, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  arrange(Year, Fuel_Group)

# Calculate percentages by year and get total vehicles
fuel_type_percent <- fuel_type_table %>%
  group_by(Year) %>%
  mutate(
    Total_Year = sum(Number_of_Vehicles, na.rm = TRUE),
    Percentage = round(Number_of_Vehicles / Total_Year * 100, 1)
  ) %>%
  ungroup() %>%
  arrange(Year, Fuel_Group)

# Create wide format with percentages
fuel_type_wide_percent <- fuel_type_percent %>%
  select(Year, Fuel_Group, Percentage) %>%
  pivot_wider(
    names_from = Fuel_Group,
    values_from = Percentage,
    values_fill = 0
  ) %>%
  # Add Total column showing actual number of vehicles (not percentage)
  left_join(
    fuel_type_percent %>%
      group_by(Year) %>%
      summarise(Total_Vehicles = first(Total_Year), .groups = "drop"),
    by = "Year"
  ) %>%
  mutate(
    Total_Vehicles_Millions = round(Total_Vehicles / 1e6, 2),
    Total_Display = paste0(format(Total_Vehicles, big.mark = ","), 
                           " (", Total_Vehicles_Millions, "M)")
  ) %>%
  select(Year, Petrol, Diesel, BEV, PHEV, HEV, Total_Display)

# Rename the Total column for clarity
names(fuel_type_wide_percent)[ncol(fuel_type_wide_percent)] <- "Total Vehicles"

# Print the table
cat("\n", strrep("=", 80), "\n")
cat("TABLE 2: FUEL TYPE PERCENTAGES WITH TOTAL VEHICLES (2025-2035)")
cat("\n", strrep("=", 80), "\n")
print(fuel_type_wide_percent)

##########################################################################################################
# updated figures based on paper feedback
##########################################################################################################
# ============================================
# UPDATED COMBINED FIGURE WITH NEW SCENARIO NAMES
# ============================================

# -------------------------------------------------------------------
# STEP 1: Prepare BEV Share data (from fuel shares) with new names
# -------------------------------------------------------------------

# Create BEV comparison from fuel shares with renamed scenarios
bev_comparison <- bind_rows(
  fuel_shares_baseline %>% filter(Fuel_Group == "BEV", Year >= 2025, Year <= 2035) %>% 
    mutate(Scenario = "Baseline"),
  fuel_shares_70pct %>% filter(Fuel_Group == "BEV", Year >= 2025, Year <= 2035) %>% 
    mutate(Scenario = "Mild ZEV Rowback"),
  fuel_shares_60pct %>% filter(Fuel_Group == "BEV", Year >= 2025, Year <= 2035) %>% 
    mutate(Scenario = "Medium ZEV Rowback")
) %>%
  select(Scenario, Year, BEV_Share = sale_percentage) %>%
  mutate(BEV_Share = round(BEV_Share * 100, 1))

# Add Scenario 4 (Slow sales) - same as Baseline for BEV share
bev_scenario4 <- bev_comparison %>%
  filter(Scenario == "Baseline") %>%
  mutate(Scenario = "Slow sales")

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
# STEP 2: Prepare New Sales data with new scenario names
# -------------------------------------------------------------------

# Baseline sales
sales_baseline <- results_baseline$sales_by_fuel %>%
  filter(Fuel_Group %in% c("BEV")) %>%
  group_by(Year) %>%
  summarise(New_Sales = sum(Required_Sales, na.rm = TRUE)) %>%
  mutate(
    Scenario = "Baseline",
    New_Sales_M = New_Sales / 1e6,
    Metric = "New Sales (M vehicles)"
  )

# Mild ZEV Rowback (70% scenario) sales
sales_mild <- results_70pct$sales_by_fuel %>%
  filter(Fuel_Group %in% c("BEV")) %>%
  group_by(Year) %>%
  summarise(New_Sales = sum(Required_Sales, na.rm = TRUE)) %>%
  mutate(
    Scenario = "Mild ZEV Rowback",
    New_Sales_M = New_Sales / 1e6,
    Metric = "New Sales (M vehicles)"
  )

# Medium ZEV Rowback (60% scenario) sales
sales_medium <- results_60pct$sales_by_fuel %>%
  filter(Fuel_Group %in% c("BEV")) %>%
  group_by(Year) %>%
  summarise(New_Sales = sum(Required_Sales, na.rm = TRUE)) %>%
  mutate(
    Scenario = "Medium ZEV Rowback",
    New_Sales_M = New_Sales / 1e6,
    Metric = "New Sales (M vehicles)"
  )

# Slow sales scenario (Scenario 4)
sales_slow <- results_scenario4$sales_by_fuel %>%
  filter(Fuel_Group %in% c("BEV")) %>%
  group_by(Year) %>%
  summarise(New_Sales = sum(Required_Sales, na.rm = TRUE)) %>%
  mutate(
    Scenario = "Slow sales",
    New_Sales_M = New_Sales / 1e6,
    Metric = "New Sales (M vehicles)"
  )

# Combine all sales
sales_long <- bind_rows(sales_baseline, sales_mild, sales_medium, sales_slow) %>%
  select(Year, Scenario, Value = New_Sales_M, Metric)

# -------------------------------------------------------------------
# STEP 3: Prepare Fleet Age data with new scenario names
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

# Extract age for all scenarios with new names
age_baseline <- get_age_data(results_baseline$fleet, "Baseline")
age_mild <- get_age_data(results_70pct$fleet, "Mild ZEV Rowback")
age_medium <- get_age_data(results_60pct$fleet, "Medium ZEV Rowback")
age_slow <- get_age_data(results_scenario4$fleet, "Slow sales")

# Combine all age data
age_long <- bind_rows(age_baseline, age_mild, age_medium, age_slow)

# -------------------------------------------------------------------
# STEP 4: Combine all metrics
# -------------------------------------------------------------------

all_metrics <- bind_rows(
  bev_long %>% select(Year, Scenario, Value, Metric),
  sales_long,
  age_long
) %>%
  mutate(
    Scenario = factor(Scenario, levels = c("Baseline", "Mild ZEV Rowback", "Medium ZEV Rowback", "Slow sales")),
    Metric = factor(Metric, levels = c("BEV Share (%)", "New Sales (M vehicles)", "Avg Fleet Age (years)"))
  )

# -------------------------------------------------------------------
# STEP 5: Create individual plots with updated colors and names
# -------------------------------------------------------------------

# Define color palette for the four scenarios
scenario_colors <- c(
  "Baseline" = "#2E86AB",           # Blue
  "Mild ZEV Rowback" = "#F18F01",   # Orange
  "Medium ZEV Rowback" = "#C73E1D", # Red
  "Slow sales" = "#4DAF4A"          # Green
)

# Define shapes for the four scenarios
scenario_shapes <- c(
  "Baseline" = 16,
  "Mild ZEV Rowback" = 17,
  "Medium ZEV Rowback" = 15,
  "Slow sales" = 18
)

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
  scale_color_manual(values = scenario_colors) +
  scale_shape_manual(values = scenario_shapes) +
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
  scale_color_manual(values = scenario_colors) +
  scale_shape_manual(values = scenario_shapes) +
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
  scale_color_manual(name = "Scenario", values = scenario_colors) +
  scale_shape_manual(name = "Scenario", values = scenario_shapes) +
  labs(
    title = "C) Average Fleet Age",
    x = "Year",
    y = "Age (years)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# -------------------------------------------------------------------
# STEP 6: Combine all three plots
# -------------------------------------------------------------------

combined_figure <- (p1 | p2) / p3 +
  plot_annotation(
    #title = "ZEV Mandate Scenario Comparison",
    #subtitle = "Comparing baseline policy, ZEV rowback scenarios, and slow sales growth",
   # caption = "Note: Slow sales scenario assumes 2M annual sales cap with unchanged ZEV mandate percentages"
  ) +
  plot_layout(guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  )

# Save and display
#ggsave("Figure_Combined_Scenarios.png", combined_figure, 
     #  width = 12, height = 10, dpi = 300, bg = "white")

print(combined_figure)

# -------------------------------------------------------------------
# STEP 7: Updated Summary Table with new scenario names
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

# -------------------------------------------------------------------
# STEP 8: Updated extract_scenario_metrics function with new names
# -------------------------------------------------------------------

# Re-run metrics extraction with new names
metrics_baseline <- extract_scenario_metrics(results_baseline, "Baseline", "Predefined")
metrics_mild <- extract_scenario_metrics(results_70pct, "Mild ZEV Rowback", "Predefined")
metrics_medium <- extract_scenario_metrics(results_60pct, "Medium ZEV Rowback", "Predefined")
metrics_slow <- extract_scenario_metrics(results_scenario4, "Slow sales", "Fixed")

# Combine all results
all_scenario_metrics <- bind_rows(
  metrics_baseline,
  metrics_mild,
  metrics_medium,
  metrics_slow
)

cat("\n\n", strrep("=", 80), "\n")
cat("FINAL SCENARIO COMPARISON SUMMARY (2037 Metrics)")
cat("\n", strrep("=", 80), "\n")
print(all_scenario_metrics)



# Extract age distribution for each scenario in 2035
get_age_distribution <- function(results, scenario_name, target_year = 2035) {
  bind_rows(results$fleet) %>%
    filter(Year == target_year) %>%
    group_by(Fuel_Group, Vehicle_Age) %>%
    summarise(Fleet = sum(Fleet), .groups = "drop") %>%
    mutate(Scenario = scenario_name)
}

# Get age distributions for all scenarios
age_dist_baseline <- get_age_distribution(results_baseline, "Baseline")
age_dist_mild <- get_age_distribution(results_70pct, "Mild ZEV Rowback")
age_dist_medium <- get_age_distribution(results_60pct, "Medium ZEV Rowback")
age_dist_slow <- get_age_distribution(results_scenario4, "Slow sales")

# Calculate average age by fuel type for each scenario
avg_age_by_fuel <- bind_rows(age_dist_baseline, age_dist_mild, age_dist_medium, age_dist_slow) %>%
  group_by(Scenario, Fuel_Group) %>%
  summarise(
    Avg_Age = sum(Vehicle_Age * Fleet) / sum(Fleet),
    .groups = "drop"
  )

print(avg_age_by_fuel)

###Fleet Turnover Rate - The Missing Metric###


# Calculate fleet turnover metrics for each scenario
calculate_turnover <- function(results, scenario_name, target_year = 2035) {
  fleet_year <- bind_rows(results$fleet) %>% filter(Year == target_year)
  sales_year <- results$sales_by_fuel %>% filter(Year == target_year)
  
  turnover <- fleet_year %>%
    group_by(Fuel_Group) %>%
    summarise(Fleet_Count = sum(Fleet), .groups = "drop") %>%
    left_join(
      sales_year %>%
        group_by(Fuel_Group) %>%
        summarise(New_Sales = sum(Required_Sales), .groups = "drop"),
      by = "Fuel_Group"
    ) %>%
    mutate(
      Turnover_Rate = New_Sales / Fleet_Count * 100,
      Scenario = scenario_name,
      Year = target_year
    )
  
  return(turnover)
}

# Calculate turnover for all scenarios in 2035
turnover_2035 <- bind_rows(
  calculate_turnover(results_baseline, "Baseline", 2035),
  calculate_turnover(results_70pct, "Mild ZEV Rowback", 2035),
  calculate_turnover(results_60pct, "Medium ZEV Rowback", 2035),
  calculate_turnover(results_scenario4, "Slow sales", 2035)
)

print(turnover_2035)


# # Create comprehensive scenario comparison table
# scenario_fleet_metrics <- bind_rows(
#   # Baseline
#   data.frame(
#     Scenario = "Baseline",
#     BEV_Share_2035 = all_scenario_metrics$BEV_Share_2037_pct[1],
#     Avg_Fleet_Age = all_scenario_metrics$Avg_Fleet_Age_2037[1],
#     Fossil_Fleet_Size_M = fossil_fleet_baseline_2035 / 1e6,
#     Petrol_Turnover_pct = turnover_2035$Turnover_Rate[turnover_2035$Scenario == "Baseline" & 
#                                                         turnover_2035$Fuel_Group == "Petrol"],
#     Diesel_Turnover_pct = turnover_2035$Turnover_Rate[turnover_2035$Scenario == "Baseline" & 
#                                                         turnover_2035$Fuel_Group == "Diesel"],
#     Median_Petrol_Retirement_Age = retirement_waves_baseline %>%
#       filter(Fuel_Group == "Petrol", Cumulative_Retired >= 0.5 * sum(Retired)) %>%
#       pull(Vehicle_Age) %>% min(),
#     Median_Diesel_Retirement_Age = retirement_waves_baseline %>%
#       filter(Fuel_Group == "Diesel", Cumulative_Retired >= 0.5 * sum(Retired)) %>%
#       pull(Vehicle_Age) %>% min()
#   ),
#   # Add similar rows for Mild, Medium, Slow...
# )
# 
# print(scenario_fleet_metrics)


# Create a figure showing age distribution shifts
p_age_shift <- bind_rows(
  age_dist_baseline %>% mutate(Scenario = "Baseline"),
  age_dist_mild %>% mutate(Scenario = "Mild ZEV Rowback"),
  age_dist_medium %>% mutate(Scenario = "Medium ZEV Rowback"),
  age_dist_slow %>% mutate(Scenario = "Slow sales")
) %>%
  filter(Fuel_Group %in% c("Petrol", "Diesel", "BEV")) %>%
  group_by(Scenario, Fuel_Group, Vehicle_Age) %>%
  summarise(Fleet = sum(Fleet), .groups = "drop") %>%
  ggplot(aes(x = Vehicle_Age, y = Fleet/1e6, fill = Fuel_Group)) +
  geom_area(alpha = 0.7) +
  facet_wrap(~Scenario, nrow = 2) +
  labs(title = "2035 Fleet Age Distribution by Scenario",
       subtitle = "Shows how ZEV rowback scenarios affect fossil fuel fleet composition",
       x = "Vehicle Age (years)", y = "Fleet Size (millions)") +
  theme_minimal()

print(p_age_shift)
##ggsave("Figure_Fleet_Age_by_Scenario.png", p_age_shift, width = 12, height = 8, dpi = 300)


# ============================================
# AGE DISPARITY TABLE BY FUEL TYPE AND SCENARIO
# ============================================

library(dplyr)
library(tidyr)
library(knitr)
library(kableExtra)

# -------------------------------------------------------------------
# STEP 1: Calculate average age for each scenario and fuel type
# -------------------------------------------------------------------

# Function to calculate average age from fleet results
calculate_avg_age <- function(results, scenario_name) {
  bind_rows(results$fleet) %>%
    filter(Year == 2035) %>%  # Use 2035 as the target year
    group_by(Fuel_Group) %>%
    summarise(
      Avg_Age = sum(Vehicle_Age * Fleet, na.rm = TRUE) / sum(Fleet, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(Scenario = scenario_name)
}

# Calculate for all four scenarios
age_baseline <- calculate_avg_age(results_baseline, "Baseline")
age_mild <- calculate_avg_age(results_70pct, "Mild ZEV Rowback")
age_medium <- calculate_avg_age(results_60pct, "Medium ZEV Rowback")
age_slow <- calculate_avg_age(results_scenario4, "Slow sales")

# Combine all results
all_ages <- bind_rows(age_baseline, age_mild, age_medium, age_slow)

# -------------------------------------------------------------------
# STEP 2: Pivot to wide format for the table
# -------------------------------------------------------------------

age_table_wide <- all_ages %>%
  # Round to 1 decimal place
  mutate(Avg_Age = round(Avg_Age, 1)) %>%
  # Pivot wider
  pivot_wider(
    id_cols = Fuel_Group,
    names_from = Scenario,
    values_from = Avg_Age
  ) %>%
  # Reorder fuel types as desired
  mutate(Fuel_Group = factor(Fuel_Group, 
                             levels = c("BEV", "PHEV", "HEV", "Petrol", "Diesel"))) %>%
  arrange(Fuel_Group) %>%
  # Add insight column based on fuel type
  mutate(
    Insight = case_when(
      Fuel_Group == "BEV" ~ "New technology, young fleet",
      Fuel_Group == "PHEV" ~ "Getting younger in faster ZEV scenarios",
      Fuel_Group == "HEV" ~ "Mature technology, stable age",
      Fuel_Group == "Petrol" ~ "⚠️ Aging fleet",
      Fuel_Group == "Diesel" ~ "⚠️ Critically old fleet",
      TRUE ~ ""
    )
  )%>%print()

# -------------------------------------------------------------------
# STEP 3: Display the formatted table
# -------------------------------------------------------------------

# Print basic table
cat("\n", strrep("=", 100), "\n")
cat("AGE DISPARITY BY FUEL TYPE AND SCENARIO (2035)")
cat("\n", strrep("=", 100), "\n")
print(age_table_wide)

# -------------------------------------------------------------------
# STEP 4: Create publication-ready formatted table
# -------------------------------------------------------------------

# Create a nicely formatted table for publication
age_table_formatted <- age_table_wide %>%
  select(Fuel_Group, Baseline, `Mild ZEV Rowback`, `Medium ZEV Rowback`, `Slow sales`, Insight)

# Print with kable for better formatting
if(require(kableExtra, quietly = TRUE)) {
  age_table_formatted %>%
    kable(
      caption = "Average Vehicle Age by Fuel Type and Scenario (2035)",
      format = "markdown",
      align = c("l", "c", "c", "c", "c", "l")
    ) %>%
    kable_styling(
      bootstrap_options = c("striped", "hover", "condensed"),
      full_width = FALSE
    ) %>%
    column_spec(2:5, width = "8em") %>%
    row_spec(4, bold = TRUE, color = "red") %>%
    row_spec(5, bold = TRUE, color = "red")
} else {
  # Simple print if kableExtra not available
  print(age_table_formatted)
}

# -------------------------------------------------------------------
# STEP 5: Calculate additional statistics for discussion
# -------------------------------------------------------------------

# Calculate the range (max - min) across scenarios for each fuel type
age_variability <- all_ages %>%
  group_by(Fuel_Group) %>%
  summarise(
    Min_Age = min(Avg_Age),
    Max_Age = max(Avg_Age),
    Range = Max_Age - Min_Age,
    Median_Age = median(Avg_Age),
    .groups = "drop"
  ) %>%
  mutate(
    Interpretation = case_when(
      Range < 0.3 ~ "Very stable across scenarios",
      Range < 0.8 ~ "Moderately affected by policy",
      Range >= 0.8 ~ "Strongly affected by policy",
      TRUE ~ ""
    )
  )

cat("\n", strrep("=", 100), "\n")
cat("AGE VARIABILITY ACROSS SCENARIOS")
cat("\n", strrep("=", 100), "\n")
print(age_variability)

# -------------------------------------------------------------------
# STEP 6: Calculate the difference from Baseline for each scenario
# -------------------------------------------------------------------

age_differences <- all_ages %>%
  pivot_wider(
    id_cols = Fuel_Group,
    names_from = Scenario,
    values_from = Avg_Age
  ) %>%
  mutate(
    `Mild Difference` = `Mild ZEV Rowback` - Baseline,
    `Medium Difference` = `Medium ZEV Rowback` - Baseline,
    `Slow Difference` = `Slow sales` - Baseline
  ) %>%
  select(Fuel_Group, `Mild Difference`, `Medium Difference`, `Slow Difference`)

cat("\n", strrep("=", 100), "\n")
cat("AGE DIFFERENCE FROM BASELINE (years)")
cat("\n", strrep("=", 100), "\n")
cat("Positive = older than Baseline, Negative = younger than Baseline\n\n")
print(age_differences)

# -------------------------------------------------------------------
# STEP 7: Visualization of age disparities
# -------------------------------------------------------------------

library(ggplot2)

# Create bar chart comparing ages across scenarios
p_age_comparison <- all_ages %>%
  mutate(
    Fuel_Group = factor(Fuel_Group, levels = c("BEV", "PHEV", "HEV", "Petrol", "Diesel")),
    Scenario = factor(Scenario, levels = c("Baseline", "Mild ZEV Rowback", "Medium ZEV Rowback", "Slow sales"))
  ) %>%
  ggplot(aes(x = Fuel_Group, y = Avg_Age, fill = Scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = round(Avg_Age, 1)), 
            position = position_dodge(width = 0.8), 
            vjust = -0.5, size = 3) +
  scale_fill_manual(values = c(
    "Baseline" = "#2E86AB",
    "Mild ZEV Rowback" = "#F18F01",
    "Medium ZEV Rowback" = "#C73E1D",
    "Slow sales" = "#4DAF4A"
  )) +
  labs(
    title = "Average Vehicle Age by Fuel Type (2035)",
    subtitle = "Diesel fleet critically old (17.6-18.2 yrs) across all scenarios",
    x = "Fuel Type",
    y = "Average Age (years)",
    fill = "Scenario"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold")
  )

print(p_age_comparison)
#ggsave("Figure_Age_Disparity.png", p_age_comparison, width = 10, height = 6, dpi = 300)

# -------------------------------------------------------------------
# STEP 8: Heatmap of age differences
# -------------------------------------------------------------------

# Create a heatmap showing age patterns
age_matrix <- all_ages %>%
  pivot_wider(
    id_cols = Fuel_Group,
    names_from = Scenario,
    values_from = Avg_Age
  ) %>%
  tibble::column_to_rownames("Fuel_Group") %>%
  as.matrix()

if(require(pheatmap, quietly = TRUE)) {
  pheatmap(age_matrix,
           main = "Average Vehicle Age by Fuel Type and Scenario (2035)",
           cluster_rows = FALSE,
           cluster_cols = FALSE,
           display_numbers = TRUE,
           number_format = "%.1f",
           colorRampPalette(c("#2E86AB", "#FFFFFF", "#C73E1D"))(50),
           width = 8, height = 6)
}

# -------------------------------------------------------------------
# STEP 9: Export to CSV for further analysis
# -------------------------------------------------------------------

# Export the main age table
write.csv(age_table_wide, 
          "Age_Disparity_Table.csv", 
          row.names = FALSE)

# Export the differences table
write.csv(age_differences, 
          "Age_Differences_from_Baseline.csv", 
          row.names = FALSE)

cat("\n", strrep("=", 100), "\n")
cat("FILES EXPORTED:")
cat("\n", strrep("=", 100), "\n")
cat("• Age_Disparity_Table.csv - Main age table\n")
cat("• Age_Differences_from_Baseline.csv - Differences from Baseline\n")
cat("• Figure_Age_Disparity.png - Bar chart visualization\n")

# -------------------------------------------------------------------
# STEP 10: Key findings for discussion (CORRECTED)
# -------------------------------------------------------------------

cat("\n", strrep("=", 100), "\n")
cat("KEY FINDINGS FOR DISCUSSION")
cat("\n", strrep("=", 100), "\n")

# Calculate key insights - CORRECTED VERSION
# Method 1: Using the age_table_wide directly
diesel_age <- age_table_wide %>% 
  filter(Fuel_Group == "Diesel") %>% 
  pull(Baseline)

petrol_age <- age_table_wide %>% 
  filter(Fuel_Group == "Petrol") %>% 
  pull(Baseline)

diesel_vs_petrol_gap <- diesel_age - petrol_age

cat("\n1. DIESEL VS PETROL AGE GAP (Baseline):\n")
cat("   Diesel vehicles are", round(diesel_vs_petrol_gap, 1), 
    "years older than petrol vehicles on average\n")
cat("   This gap persists across all scenarios\n\n")

# Calculate the gap for all scenarios
age_gaps <- data.frame(
  Scenario = c("Baseline", "Mild ZEV Rowback", "Medium ZEV Rowback", "Slow sales"),
  Diesel_Age = c(
    age_table_wide %>% filter(Fuel_Group == "Diesel") %>% pull(Baseline),
    age_table_wide %>% filter(Fuel_Group == "Diesel") %>% pull(`Mild ZEV Rowback`),
    age_table_wide %>% filter(Fuel_Group == "Diesel") %>% pull(`Medium ZEV Rowback`),
    age_table_wide %>% filter(Fuel_Group == "Diesel") %>% pull(`Slow sales`)
  ),
  Petrol_Age = c(
    age_table_wide %>% filter(Fuel_Group == "Petrol") %>% pull(Baseline),
    age_table_wide %>% filter(Fuel_Group == "Petrol") %>% pull(`Mild ZEV Rowback`),
    age_table_wide %>% filter(Fuel_Group == "Petrol") %>% pull(`Medium ZEV Rowback`),
    age_table_wide %>% filter(Fuel_Group == "Petrol") %>% pull(`Slow sales`)
  )
) %>%
  mutate(Gap = Diesel_Age - Petrol_Age)

print(age_gaps)

# Method 2: Alternative calculation using the differences table
cat("\n2. SLOW SALES SCENARIO IMPACT ON FLEET AGE:\n")

# Extract slow sales differences
slow_impact_petrol <- age_differences %>%
  filter(Fuel_Group == "Petrol") %>%
  pull(`Slow Difference`)

slow_impact_diesel <- age_differences %>%
  filter(Fuel_Group == "Diesel") %>%
  pull(`Slow Difference`)

slow_impact_hev <- age_differences %>%
  filter(Fuel_Group == "HEV") %>%
  pull(`Slow Difference`)

slow_impact_phev <- age_differences %>%
  filter(Fuel_Group == "PHEV") %>%
  pull(`Slow Difference`)

slow_impact_bev <- age_differences %>%
  filter(Fuel_Group == "BEV") %>%
  pull(`Slow Difference`)

cat("   • Petrol fleet ages by +", round(slow_impact_petrol, 1), "years\n", sep="")
cat("   • Diesel fleet ages by +", round(slow_impact_diesel, 1), "years\n", sep="")
cat("   • HEV fleet ages by +", round(slow_impact_hev, 1), "years\n", sep="")
cat("   • PHEV fleet ages by +", round(slow_impact_phev, 1), "years\n", sep="")
cat("   • BEV fleet ages by +", round(slow_impact_bev, 1), "years\n", sep="")

cat("\n3. PHEV AGE DYNAMICS:\n")
phev_ages <- age_table_wide %>%
  filter(Fuel_Group == "PHEV") %>%
  select(Baseline, `Mild ZEV Rowback`, `Medium ZEV Rowback`, `Slow sales`) %>%
  pivot_longer(everything(), names_to = "Scenario", values_to = "Age")

cat("   PHEV age ranges from", round(min(phev_ages$Age), 1), "to", round(max(phev_ages$Age), 1), "years\n")
cat("   • Fastest ZEV scenario (Medium) =", 
    round(phev_ages$Age[phev_ages$Scenario == "Medium ZEV Rowback"], 1), "years (youngest)\n")
cat("   • Slow sales =", 
    round(phev_ages$Age[phev_ages$Scenario == "Slow sales"], 1), "years (oldest)\n")
cat("   • Baseline =", 
    round(phev_ages$Age[phev_ages$Scenario == "Baseline"], 1), "years\n")

cat("\n4. POLICY SENSITIVITY ANALYSIS:\n")
cat("   Fuel types most affected by policy changes:\n")
age_variability %>%
  filter(Interpretation == "Strongly affected by policy") %>%
  mutate(Message = paste0("   • ", Fuel_Group, ": Range = ", round(Range, 2), " years")) %>%
  pull(Message) %>%
  cat(sep = "\n")

cat("\n   Fuel types moderately affected:\n")
age_variability %>%
  filter(Interpretation == "Moderately affected by policy") %>%
  mutate(Message = paste0("   • ", Fuel_Group, ": Range = ", round(Range, 2), " years")) %>%
  pull(Message) %>%
  cat(sep = "\n")

cat("\n5. CRITICAL INSIGHTS FOR DISCUSSION:\n")
cat("   • Diesel fleet is consistently", round(age_gaps$Gap[1], 1), 
    "years older than petrol fleet\n")
cat("   • Slow sales scenario ages ALL fuel types by", 
    round(max(slow_impact_petrol, slow_impact_diesel, slow_impact_hev, 
              slow_impact_phev, slow_impact_bev), 1), "years\n")
cat("   • PHEVs show the strongest policy response (", 
    round(age_variability$Range[age_variability$Fuel_Group == "PHEV"], 1), 
    "year range across scenarios)\n")
cat("   • BEVs remain young (4.1-4.4 years) regardless of scenario\n")

# -------------------------------------------------------------------
# STEP 11: Create a formatted summary table for publication
# -------------------------------------------------------------------

# Create a comprehensive summary table
summary_for_publication <- age_table_wide %>%
  left_join(age_variability %>% select(Fuel_Group, Range, Interpretation), by = "Fuel_Group") %>%
  mutate(
    `Policy Sensitivity` = case_when(
      Range < 0.3 ~ "Low",
      Range < 0.8 ~ "Medium",
      Range >= 0.8 ~ "High",
      TRUE ~ "Unknown"
    ),
    `Climate Implication` = case_when(
      Fuel_Group == "Diesel" ~ "Critical - highest emissions, oldest fleet",
      Fuel_Group == "Petrol" ~ "High - large fleet, aging",
      Fuel_Group == "HEV" ~ "Moderate - transitional technology",
      Fuel_Group == "PHEV" ~ "Moderate - policy-sensitive",
      Fuel_Group == "BEV" ~ "Low - zero tailpipe emissions",
      TRUE ~ ""
    )
  )

cat("\n", strrep("=", 100), "\n")
cat("SUMMARY TABLE FOR PUBLICATION")
cat("\n", strrep("=", 100), "\n")
print(summary_for_publication %>%
        select(Fuel_Group, Baseline, `Mild ZEV Rowback`, `Medium ZEV Rowback`, 
               `Slow sales`, `Policy Sensitivity`, `Climate Implication`))

# Export the summary table
write.csv(summary_for_publication, 
          "Age_Disparity_Summary_for_Publication.csv", 
          row.names = FALSE)

# -------------------------------------------------------------------
# STEP 12: Create a line plot showing age trends across scenarios
# -------------------------------------------------------------------

p_age_trends <- all_ages %>%
  mutate(
    Fuel_Group = factor(Fuel_Group, levels = c("BEV", "PHEV", "HEV", "Petrol", "Diesel")),
    Scenario = factor(Scenario, levels = c("Baseline", "Mild ZEV Rowback", "Medium ZEV Rowback", "Slow sales"))
  ) %>%
  ggplot(aes(x = Scenario, y = Avg_Age, color = Fuel_Group, group = Fuel_Group)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_text(aes(label = round(Avg_Age, 1)), vjust = -0.8, size = 3) +
  scale_color_manual(values = c(
    "BEV" = "#2E86AB",
    "PHEV" = "#F18F01",
    "HEV" = "#4DAF4A",
    "Petrol" = "#C73E1D",
    "Diesel" = "#8B0000"
  )) +
  labs(
    title = "Fleet Age Trends Across Scenarios",
    subtitle = "Diesel and Petrol show consistent aging; PHEV most policy-responsive",
    x = "Scenario",
    y = "Average Age (years)",
    color = "Fuel Type"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 15, hjust = 0.8)
  )

print(p_age_trends)
#ggsave("Figure_Age_Trends_Across_Scenarios.png", p_age_trends, width = 10, height = 6, dpi = 300)

cat("\n", strrep("=", 100), "\n")
cat("ADDITIONAL FILES EXPORTED:")
cat("\n", strrep("=", 100), "\n")
cat("• Age_Disparity_Summary_for_Publication.csv - Complete summary table\n")
cat("• Figure_Age_Trends_Across_Scenarios.png - Line plot showing age trends\n")







# ============================================================================
# MILEAGE REALLOCATION SCENARIOS (VKT-conserving) — CORRECTED
# ----------------------------------------------------------------------------
# FIX vs previous version: scenario 1 ("flat") now uses a genuinely CONSTANT
# per-vehicle mileage (FLAT_KM), not the empirical profile. Previously both the
# flat and empirical calls defaulted to neutral multipliers and so both used
# m0 — making them identical (the exact-zero difference you saw). We now pass
# the base mileage TABLE explicitly: base_flat for scenario 1, base_emp for the
# empirical/Exponential decay mileage/road-pricing scenarios. Calibration is anchored to the
# TRUE flat case so it reproduces your published 33.7 Mt.
#
# Dependencies: dplyr, tidyr, ggplot2, zoo, results_baseline$fleet,
#   mileage_decay_raw, emissions_new_cars, ccc_car_allocation_2035 (19.3)
# # ============================================================================
# 
# library(dplyr); library(tidyr); library(ggplot2); library(zoo)
# 
# FLAT_KM <- annual_km_lookup %>%
#   left_join(
#     paper_emissions_table %>%
#       filter(Fuel_Group != "BEV") %>%
#       select(Fuel_Group, vehicle_class = vehicle_class_clean, N_Vehicles),
#     by = c("Fuel_Group", "vehicle_class")
#   ) %>%
#   summarise(weighted_avg = weighted.mean(annual_km, N_Vehicles, na.rm = TRUE)) %>%
#   pull(weighted_avg)
# 
# # Fallback if calculation fails
# if(length(FLAT_KM) == 0 || is.na(FLAT_KM)) {
#   FLAT_KM <- 11000
# }
# 
# TARGET_YEAR       <- 2035
# CCC_TARGET        <- ccc_car_allocation_2035   # 19.3
# BASELINE_HEADLINE <- all_car_emissions_revised$Car_CO2_Mt[all_car_emissions_revised$Year == 2035 & 
#                                                             all_car_emissions_revised$Scenario == "Baseline"]
# 
# GAMMA_PRIMARY <- 0.05;  GAMMA_RANGE <- c(0.02, 0.05, 0.08)   # Exponential decay mileage
# DELTA_PRIMARY <- 0.20;  DELTA_RANGE <- c(0.10, 0.20, 0.30)   # EV road pricing
# # -----------------------------------------------------------------------------
# 
# 
# # === 1. Complete base per-vehicle mileage profile m0(age, fuel) ==============
# build_base_mileage <- function(decay_tbl, max_age = 30) {
#   fuels <- c("Petrol", "Diesel", "HEV", "PHEV", "BEV")
#   grid  <- expand.grid(Vehicle_Age = 0:max_age, Fuel_Group = fuels,
#                        stringsAsFactors = FALSE)
#   base <- grid %>%
#     left_join(decay_tbl %>%
#                 select(Fuel_Group, Vehicle_Age, Base_Mileage = Avg_Mileage),
#               by = c("Fuel_Group", "Vehicle_Age")) %>%
#     group_by(Fuel_Group) %>% arrange(Vehicle_Age, .by_group = TRUE) %>%
#     mutate(
#       Base_Mileage = zoo::na.approx(Base_Mileage, x = Vehicle_Age, na.rm = FALSE),
#       Base_Mileage = zoo::na.locf(Base_Mileage, na.rm = FALSE),
#       Base_Mileage = zoo::na.locf(Base_Mileage, fromLast = TRUE, na.rm = FALSE)
#     ) %>% ungroup()
#   petrol <- base %>% filter(Fuel_Group == "Petrol") %>%
#     select(Vehicle_Age, Petrol_M = Base_Mileage)
#   base %>% left_join(petrol, by = "Vehicle_Age") %>%
#     mutate(Base_Mileage = ifelse(is.na(Base_Mileage), Petrol_M, Base_Mileage)) %>%
#     select(Vehicle_Age, Fuel_Group, Base_Mileage)
# }
# 
# 
# # === 2. VKT-conserving reallocation ==========================================
# reallocate_mileage <- function(fleet_year, base_tbl, flat_km = FLAT_KM,
#                                age_mult  = function(a) rep(1, length(a)),
#                                fuel_mult = function(f) rep(1, length(f))) {
#   fleet_year %>%
#     left_join(base_tbl, by = c("Vehicle_Age", "Fuel_Group")) %>%
#     mutate(
#       Base_Mileage = ifelse(is.na(Base_Mileage), flat_km, Base_Mileage),
#       raw_m        = Base_Mileage * age_mult(Vehicle_Age) * fuel_mult(Fuel_Group)
#     ) %>%
#     group_by(Year) %>%
#     mutate(
#       vkt_target   = sum(Fleet * flat_km, na.rm = TRUE),  # SAME total VKT, all scenarios
#       lambda       = vkt_target / sum(Fleet * raw_m, na.rm = TRUE),
#       Mileage_scen = raw_m * lambda
#     ) %>% ungroup()
# }
# 
# 
# # === 3. Build-year emissions factor ==========================================
# # Conservative: pre-2027 fossil held at 150 g/km (your model's assumption).
# emis_factor_vec <- function(build_year, fuel) {
#   g <- numeric(length(build_year))
#   for (i in seq_along(build_year)) {
#     f <- fuel[i]; by <- build_year[i]
#     if (f %in% c("Petrol", "Diesel", "HEV", "PHEV")) {
#       v <- emissions_new_cars$g_per_km[emissions_new_cars$Year == by]
#       if (length(v) > 0) g[i] <- v
#       else if (by < 2027) g[i] <- 150
#       else if (by > 2035) g[i] <- 130
#       else g[i] <- 150
#     } else g[i] <- 0
#   }
#   g
# }
# 
# 
# # === 4. Emissions for one year / one base table / one tilt ===================
# # Rename, don't reuse
# baseline_emissions_results <- all_car_emissions_revised
# 
# # emissions_new_cars should be the original g/km table:
# emissions_new_cars <- data.frame(
#   Year = 2027:2035,
#   g_per_km = c(147, 145, 139, 130, 130, 130, 130, 130, 130)
# )
# 
# # OR better: use your reconciled fuel-specific trajectory
# # Since base_gkm_by_buildyear already has Fuel_Group, Build_Year, g_per_km
# # scenario_emissions <- function(fleet_all, base_tbl, year = TARGET_YEAR,
# #                                flat_km = FLAT_KM, age_mult = NULL,
# #                                fuel_mult = NULL, calib = 1) {
# #   am <- if (is.null(age_mult))  function(a) rep(1, length(a)) else age_mult
# #   fm <- if (is.null(fuel_mult)) function(f) rep(1, length(f)) else fuel_mult
# #   fleet_all %>% filter(Year == year) %>%
# #     reallocate_mileage(base_tbl, flat_km, am, fm) %>%
# #     mutate(Build_Year = Year - Vehicle_Age,
# #            g = emis_factor_vec(Build_Year, Fuel_Group),
# #            emis_Mt = Fleet * g * Mileage_scen / 1e12 * calib) %>%
# #     summarise(Emissions_Mt = sum(emis_Mt, na.rm = TRUE)) %>%
# #     pull(Emissions_Mt)
# # }
# 
# scenario_emissions <- function(fleet_all, base_tbl, 
#                                     flat_km = FLAT_KM, 
#                                     age_mult = NULL, 
#                                     fuel_mult = NULL, 
#                                     calib = 1,
#                                     years = 2025:2035) {
#   am <- if (is.null(age_mult)) function(a) rep(1, length(a)) else age_mult
#   fm <- if (is.null(fuel_mult)) function(f) rep(1, length(f)) else fuel_mult
#   
#   fleet_all %>%
#     filter(Year %in% years) %>%  # 🔴 CHANGED: Process all years at once
#     reallocate_mileage(base_tbl, flat_km, am, fm) %>%
#     mutate(
#       Build_Year = Year - Vehicle_Age,
#       g = emis_factor_vec(Build_Year, Fuel_Group),
#       emis_Mt = Fleet * g * Mileage_scen / 1e12 * calib
#     ) %>%
#     group_by(Year) %>%  # 🔴 CHANGED: Group by Year
#     summarise(Emissions_Mt = sum(emis_Mt, na.rm = TRUE), .groups = "drop")
# }
# 
# 
# 
# 
# 
# # === 5. Inputs, two base tables, calibration to TRUE flat ====================
# fleet_all_base <- bind_rows(results_baseline$fleet)
# base_emp  <- build_base_mileage(mileage_decay_raw)         # empirical m0
# base_flat <- base_emp %>% mutate(Base_Mileage = FLAT_KM)   # constant per vehicle
# 
# young_skew <- function(gamma) function(a) exp(-gamma * a)
# road_price <- function(delta) function(f)
#   ifelse(f %in% c("Petrol", "Diesel"), 1 + delta,
#          ifelse(f == "BEV", 1 - delta, 1))
# 
# raw_flat <- scenario_emissions(fleet_all_base, base_flat, years = TARGET_YEAR)  # true flat  # true flat
# calib_k  <- BASELINE_HEADLINE / raw_flat
# cat(sprintf("\nTRUE flat 2035 raw = %.2f Mt  ->  calib_k = %.4f\n", raw_flat, calib_k))
# 
# 
# # === 6. Four headline scenarios ==============================================
# # headline <- tibble(
# #   Scenario = factor(
# #     c("1. Flat baseline", "2. Age-specific mileage",
# #       "3. Exponential decay mileage(\u03b3=0.05)", "4. EV road pricing (\u03b4=0.20)"),
# #     levels = c("1. Flat baseline", "2. Age-specific mileage",
# #                "3. Exponential decay mileage(\u03b3=0.05)", "4. EV road pricing (\u03b4=0.20)")
# #   ),
# #   Emissions_Mt = c(
# #     scenario_emissions(fleet_all_base, base_flat, calib = calib_k),
# #     scenario_emissions(fleet_all_base, base_emp,  calib = calib_k),
# #     scenario_emissions(fleet_all_base, base_emp,  calib = calib_k,
# #                        age_mult = young_skew(GAMMA_PRIMARY)),
# #     scenario_emissions(fleet_all_base, base_emp,  calib = calib_k,
# #                        fuel_mult = road_price(DELTA_PRIMARY))
# #   )
# # ) %>% mutate(
# #   Meets_CCC   = ifelse(Emissions_Mt <= CCC_TARGET, "Yes", "No"),
# #   vs_Flat     = round(Emissions_Mt - Emissions_Mt[1], 1),
# #   pct_vs_Flat = round(100 * (Emissions_Mt / Emissions_Mt[1] - 1), 1)
# # )
# 
# 
# # 🔴 NEW: Calculate all four scenarios in one go
# headline_data <- list(
#   flat = scenario_emissions_fast(fleet_all_base, base_flat, calib = calib_k, years = TARGET_YEAR),
#   emp = scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k, years = TARGET_YEAR),
#   exp = scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k, 
#                                 age_mult = young_skew(GAMMA_PRIMARY), years = TARGET_YEAR),
#   road = scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
#                                  fuel_mult = road_price(DELTA_PRIMARY), years = TARGET_YEAR)
# )
# 
# headline <- tibble(
#   Scenario = factor(
#     c("1. Flat baseline", "2. Age-specific mileage",
#       "3. Exponential decay mileage(\u03b3=0.05)", "4. EV road pricing (\u03b4=0.20)"),
#     levels = c("1. Flat baseline", "2. Age-specific mileage",
#                "3. Exponential decay mileage(\u03b3=0.05)", "4. EV road pricing (\u03b4=0.20)")
#   ),
#   Emissions_Mt = c(
#     headline_data$flat$Emissions_Mt,
#     headline_data$emp$Emissions_Mt,
#     headline_data$exp$Emissions_Mt,
#     headline_data$road$Emissions_Mt
#   )
# )
# cat("\n=== HEADLINE 2035 SCENARIOS (VKT conserved) ===\n"); print(headline)
# 
# 
# # === 7. Illustrative ranges ==================================================
# # range_young <- tibble(gamma = GAMMA_RANGE) %>% rowwise() %>%
# #   mutate(Emissions_Mt = scenario_emissions(fleet_all_base, base_emp,
# #                                            calib = calib_k,
# #                                            age_mult = young_skew(gamma))) %>%
# #   ungroup() %>% mutate(Lever = "Exponential decay mileage (\u03b3)", x = gamma)
# # 
# # range_road <- tibble(delta = DELTA_RANGE) %>% rowwise() %>%
# #   mutate(Emissions_Mt = scenario_emissions(fleet_all_base, base_emp,
# #                                            calib = calib_k,
# #                                            fuel_mult = road_price(delta))) %>%
# #   ungroup() %>% mutate(Lever = "EV road pricing (\u03b4)", x = delta)
# 
# # 🔴 NEW: Vectorized calculation of ranges
# range_young <- purrr::map_dfr(GAMMA_RANGE, function(g) {
#   scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
#                           age_mult = young_skew(g), years = TARGET_YEAR) %>%
#     mutate(Lever = "Exponential decay mileage (\u03b3)", x = g, gamma = g)
# })
# 
# range_road <- purrr::map_dfr(DELTA_RANGE, function(d) {
#   scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
#                           fuel_mult = road_price(d), years = TARGET_YEAR) %>%
#     mutate(Lever = "EV road pricing (\u03b4)", x = d, delta = d)
# })
# 
# cat("\n=== Exponential decay mileage RANGE ===\n");   print(range_young)
# cat("\n=== ROAD-PRICING RANGE ===\n"); print(range_road)
# 
# 
# # === 8. Trajectory 2025-2035 =================================================
# # traj_years <- 2025:TARGET_YEAR
# # traj <- bind_rows(lapply(traj_years, function(y) tibble(
# #   Year = y,
# #   `Flat baseline`             = scenario_emissions(fleet_all_base, base_flat, y, calib = calib_k),
# #   `Age-specific mileage`      = scenario_emissions(fleet_all_base, base_emp,  y, calib = calib_k),
# #   `Exponential decay mileage` = scenario_emissions(fleet_all_base, base_emp,  y, calib = calib_k,
# #                                                    age_mult = young_skew(GAMMA_PRIMARY)),
# #   `EV road pricing`           = scenario_emissions(fleet_all_base, base_emp,  y, calib = calib_k,
# #                                                    fuel_mult = road_price(DELTA_PRIMARY))
# # ))) %>% pivot_longer(-Year, names_to = "Scenario", values_to = "Emissions_Mt")
# 
# 
# # 🔴 NEW: Calculate all years at once for each scenario
# traj_flat <- scenario_emissions_fast(fleet_all_base, base_flat, calib = calib_k) %>% 
#   mutate(Scenario = "Flat baseline")
# traj_emp <- scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k) %>% 
#   mutate(Scenario = "Age-specific mileage")
# traj_exp <- scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
#                                     age_mult = young_skew(GAMMA_PRIMARY)) %>% 
#   mutate(Scenario = "Exponential decay mileage")
# traj_road <- scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
#                                      fuel_mult = road_price(DELTA_PRIMARY)) %>% 
#   mutate(Scenario = "EV road pricing")
# 
# # Combine all trajectories
# traj <- bind_rows(traj_flat, traj_emp, traj_exp, traj_road)
# 
# 
# traj$Scenario <- factor(traj$Scenario,
#                         levels = c("Flat baseline", "Age-specific mileage",
#                                    "Exponential decay mileage", "EV road pricing"))
# # === 9. FIGURES ==============================================================
# scen_cols <- c("1. Flat baseline" = "#999999",
#                "2. Age-specific mileage" = "#2E86AB",
#                "3. Exponential decay mileage(\u03b3=0.05)" = "#4DAF4A",
#                "4. EV road pricing (\u03b4=0.20)" = "#C73E1D")
# 
# p_headline <- ggplot(headline, aes(Scenario, Emissions_Mt, fill = Scenario)) +
#   geom_col(width = 0.65) +
#   geom_hline(yintercept = CCC_TARGET, linetype = "dashed", colour = "red", linewidth = 1) +
#   annotate("text", x = 0.6, y = CCC_TARGET + 0.8,
#            label = paste0("CCC Car Target (", CCC_TARGET, " Mt)"),
#            colour = "red", fontface = "bold", hjust = 0, size = 3.3) +
#   geom_text(aes(label = round(Emissions_Mt, 1)), vjust = -0.5, fontface = "bold", size = 4) +
#   scale_fill_manual(values = scen_cols) +
#   labs(x = NULL, y = expression(CO[2]~"emissions (Mt, 2035)")) +
#   theme_minimal(base_size = 12) +
#   theme(legend.position = "none", axis.text.x = element_text(angle = 12, hjust = 0.8),
#         panel.grid.major.x = element_blank())
# print(p_headline)
# 
# p_fan <- bind_rows(range_young, range_road) %>%
#   ggplot(aes(factor(x), Emissions_Mt, fill = Lever)) +
#   geom_col(width = 0.6) +
#   geom_hline(yintercept = CCC_TARGET, linetype = "dashed", colour = "red", linewidth = 1) +
#   geom_text(aes(label = round(Emissions_Mt, 1)), vjust = -0.5, size = 3.4) +
#   facet_wrap(~Lever, scales = "free_x") +
#   scale_fill_manual(values = c("Exponential decay mileage (\u03b3)" = "#4DAF4A",
#                                "EV road pricing (\u03b4)" = "#C73E1D")) +
#   labs(x = "Tilt strength", y = expression(CO[2]~"emissions (Mt, 2035)")) +
#   theme_minimal(base_size = 12) +
#   theme(legend.position = "none", strip.text = element_text(face = "bold"))
# print(p_fan)
# 
# p_traj <- ggplot(traj, aes(Year, Emissions_Mt, colour = Scenario)) +
#   geom_line(linewidth = 1.1) + geom_point(size = 1.8) +
#   geom_hline(yintercept = CCC_TARGET, linetype = "dashed", colour = "red") +
#   scale_colour_manual(values = c("Flat baseline" = "#999999", "Age-specific mileage" = "#2E86AB",
#                                  "Exponential decay mileage" = "#4DAF4A", "EV road pricing" = "#C73E1D")) +
#   scale_x_continuous(breaks = traj_years) +
#   labs(x = "Year", y = expression(CO[2]~"emissions (Mt)"), colour = NULL) +
#   theme_minimal(base_size = 12) +
#   theme(legend.position = "bottom", axis.text.x = element_text(angle = 45, hjust = 1))
# print(p_traj)
# 
# 
# 
# p_traj <- ggplot(traj, aes(factor(Year), Emissions_Mt, fill = Scenario)) +
#   geom_col(position = "stack", width = 0.7) +
#   geom_hline(yintercept = CCC_TARGET, linetype = "dashed", colour = "red") +
#   scale_fill_manual(values = c("Flat baseline" = "#999999", "Age-specific mileage" = "#2E86AB",
#                                "Exponential decay mileage" = "#4DAF4A", "EV road pricing" = "#C73E1D")) +
#   labs(x = "Year", y = expression(CO[2]~"emissions (Mt)"), fill = NULL) +
#   theme_minimal(base_size = 12) +
#   theme(legend.position = "bottom", axis.text.x = element_text(angle = 45, hjust = 1))
# print(p_traj)
# 
# traj$Scenario <- factor(traj$Scenario,
#                         levels = c("Flat baseline", "Age-specific mileage",
#                                    "Exponential decay mileage", "EV road pricing"))
# 
# p_traj <- ggplot(traj, aes(factor(Year), Emissions_Mt, fill = Scenario)) +
#   geom_col(position = "stack", width = 0.7) +
#   geom_text(aes(label = round(Emissions_Mt, 1)),
#             position = position_stack(vjust = 0.5),
#             size = 3, colour = "black") +
#  # geom_hline(yintercept = CCC_TARGET, linetype = "dashed", colour = "red") +
#   scale_fill_manual(
#     values = c("Flat baseline"             = "#999999",
#                "Age-specific mileage"      = "#2E86AB",
#                "Exponential decay mileage" = "#4DAF4A",
#                "EV road pricing"           = "#C73E1D"),
#     labels = c("Flat baseline",
#                "Age-specific mileage",
#                "Exponential decay mileage (γ=0.05)",
#                "EV road pricing (δ=0.20)")
#   ) +
#   labs(x = "Year", y = expression(CO[2]~"emissions (Mt)"), fill = NULL) +
#   theme_minimal(base_size = 12) +
#   theme(legend.position = "bottom", axis.text.x = element_text(angle = 45, hjust = 1))
# print(p_traj)



# ============================================================================
# MILEAGE REALLOCATION SCENARIOS (VKT-conserving) — CORRECTED
# ============================================================================

library(dplyr); library(tidyr); library(ggplot2); library(zoo)

FLAT_KM <- annual_km_lookup %>%
  left_join(
    paper_emissions_table %>%
      filter(Fuel_Group != "BEV") %>%
      select(Fuel_Group, vehicle_class = vehicle_class_clean, N_Vehicles),
    by = c("Fuel_Group", "vehicle_class")
  ) %>%
  summarise(weighted_avg = weighted.mean(annual_km, N_Vehicles, na.rm = TRUE)) %>%
  pull(weighted_avg)

if(length(FLAT_KM) == 0 || is.na(FLAT_KM)) {
  FLAT_KM <- 11000
}

TARGET_YEAR       <- 2035
CCC_TARGET        <- ccc_car_allocation_2035   # 19.3

# 🔴 FIX: Keep the original emissions results under a different name
baseline_emissions_results <- all_car_emissions_revised

# 🔴 FIX: Get BASELINE HEADLINE from the renamed object
BASELINE_HEADLINE <- baseline_emissions_results$Car_CO2_Mt[
  baseline_emissions_results$Year == 2035 & 
    baseline_emissions_results$Scenario == "Baseline"
]

GAMMA_PRIMARY <- 0.05;  GAMMA_RANGE <- c(0.02, 0.05, 0.08)
DELTA_PRIMARY <- 0.20;  DELTA_RANGE <- c(0.10, 0.20, 0.30)

# === 1. Complete base per-vehicle mileage profile m0(age, fuel) ==============
build_base_mileage <- function(decay_tbl, max_age = 30) {
  fuels <- c("Petrol", "Diesel", "HEV", "PHEV", "BEV")
  grid <- expand.grid(Vehicle_Age = 0:max_age, Fuel_Group = fuels,
                      stringsAsFactors = FALSE)
  base <- grid %>%
    left_join(decay_tbl %>%
                select(Fuel_Group, Vehicle_Age, Base_Mileage = Avg_Mileage),
              by = c("Fuel_Group", "Vehicle_Age")) %>%
    group_by(Fuel_Group) %>% arrange(Vehicle_Age, .by_group = TRUE) %>%
    mutate(
      Base_Mileage = zoo::na.approx(Base_Mileage, x = Vehicle_Age, na.rm = FALSE),
      Base_Mileage = zoo::na.locf(Base_Mileage, na.rm = FALSE),
      Base_Mileage = zoo::na.locf(Base_Mileage, fromLast = TRUE, na.rm = FALSE)
    ) %>% ungroup()
  petrol <- base %>% filter(Fuel_Group == "Petrol") %>%
    select(Vehicle_Age, Petrol_M = Base_Mileage)
  base %>% left_join(petrol, by = "Vehicle_Age") %>%
    mutate(Base_Mileage = ifelse(is.na(Base_Mileage), Petrol_M, Base_Mileage)) %>%
    select(Vehicle_Age, Fuel_Group, Base_Mileage)
}


# === 2. VKT-conserving reallocation ==========================================
reallocate_mileage <- function(fleet_year, base_tbl, flat_km = FLAT_KM,
                               age_mult = function(a) rep(1, length(a)),
                               fuel_mult = function(f) rep(1, length(f))) {
  fleet_year %>%
    left_join(base_tbl, by = c("Vehicle_Age", "Fuel_Group")) %>%
    mutate(
      Base_Mileage = ifelse(is.na(Base_Mileage), flat_km, Base_Mileage),
      raw_m = Base_Mileage * age_mult(Vehicle_Age) * fuel_mult(Fuel_Group)
    ) %>%
    group_by(Year) %>%
    mutate(
      vkt_target = sum(Fleet * flat_km, na.rm = TRUE),
      lambda = vkt_target / sum(Fleet * raw_m, na.rm = TRUE),
      Mileage_scen = raw_m * lambda
    ) %>% ungroup()
}


# ============================================================================
# 🔴 CRITICAL FIX: Vectorized emissions factor using reconciled fuel-specific data
# ============================================================================

# 🔴 FIX: Use base_gkm_by_buildyear (reconciled, fuel-specific) not flat single-column
emis_lookup_full <- base_gkm_by_buildyear %>%
  tidyr::complete(Fuel_Group, Build_Year = min(Build_Year):max(Build_Year)) %>%
  # For PHEV, use the constant value
  bind_rows(
    data.frame(
      Fuel_Group = "PHEV",
      Build_Year = min(base_gkm_by_buildyear$Build_Year):max(base_gkm_by_buildyear$Build_Year),
      g_per_km = PHEV_REALWORLD_GKM
    )
  )

min_by_lookup <- min(emis_lookup_full$Build_Year)
max_by_lookup <- max(emis_lookup_full$Build_Year)

# Vectorized function - no for loop!
emis_factor_join <- function(fleet_with_buildyear) {
  fleet_with_buildyear %>%
    mutate(Build_Year_clamped = pmin(pmax(Build_Year, min_by_lookup), max_by_lookup)) %>%
    left_join(emis_lookup_full, by = c("Fuel_Group", "Build_Year_clamped" = "Build_Year")) %>%
    mutate(
      g = ifelse(
        Fuel_Group == "BEV", 0,
        coalesce(g_per_km, ifelse(Build_Year < 2027, 150, 130))
      )
    )
}


# ============================================================================
# 🔴 FIX: Collapse fleet first (Region/Origin not used)
# ============================================================================

fleet_all_base <- bind_rows(results_baseline$fleet) %>%
  group_by(Year, Vehicle_Age, Fuel_Group) %>%
  summarise(Fleet = sum(Fleet, na.rm = TRUE), .groups = "drop")

cat("Rows before collapsing:", nrow(bind_rows(results_baseline$fleet)), "\n")
cat("Rows after collapsing: ", nrow(fleet_all_base), "\n")


# ============================================================================
# 🔴 FIX: Updated scenario_emissions_fast with vectorized factor
# ============================================================================

scenario_emissions_fast <- function(fleet_all, base_tbl, flat_km = FLAT_KM,
                                    age_mult = NULL, fuel_mult = NULL, calib = 1,
                                    years = 2025:2035) {
  am <- if (is.null(age_mult)) function(a) rep(1, length(a)) else age_mult
  fm <- if (is.null(fuel_mult)) function(f) rep(1, length(f)) else fuel_mult
  
  fleet_all %>%
    filter(Year %in% years) %>%
    reallocate_mileage(base_tbl, flat_km, am, fm) %>%
    mutate(Build_Year = Year - Vehicle_Age) %>%
    emis_factor_join() %>%
    mutate(emis_Mt = Fleet * g * Mileage_scen / 1e12 * calib) %>%
    group_by(Year) %>%
    summarise(Emissions_Mt = sum(emis_Mt, na.rm = TRUE), .groups = "drop")
}


# ============================================================================
# 🔴 FIX: Single-year version for calibration (uses same vectorized logic)
# ============================================================================

scenario_emissions_single <- function(fleet_all, base_tbl, year = TARGET_YEAR,
                                      flat_km = FLAT_KM, age_mult = NULL,
                                      fuel_mult = NULL, calib = 1) {
  am <- if (is.null(age_mult)) function(a) rep(1, length(a)) else age_mult
  fm <- if (is.null(fuel_mult)) function(f) rep(1, length(f)) else fuel_mult
  
  fleet_all %>%
    filter(Year == year) %>%
    reallocate_mileage(base_tbl, flat_km, am, fm) %>%
    mutate(Build_Year = Year - Vehicle_Age) %>%
    emis_factor_join() %>%
    mutate(emis_Mt = Fleet * g * Mileage_scen / 1e12 * calib) %>%
    summarise(Emissions_Mt = sum(emis_Mt, na.rm = TRUE)) %>%
    pull(Emissions_Mt)
}


# === 5. Inputs, two base tables, calibration to TRUE flat ====================

base_emp <- build_base_mileage(mileage_decay_raw)  # empirical m0
base_flat <- base_emp %>% mutate(Base_Mileage = FLAT_KM)  # constant per vehicle

young_skew <- function(gamma) function(a) exp(-gamma * a)
road_price <- function(delta) function(f)
  ifelse(f %in% c("Petrol", "Diesel"), 1 + delta,
         ifelse(f == "BEV", 1 - delta, 1))

# 🔴 FIX: Use the single-year version for calibration
raw_flat <- scenario_emissions_single(fleet_all_base, base_flat, TARGET_YEAR)
calib_k <- BASELINE_HEADLINE / raw_flat
cat(sprintf("\nTRUE flat 2035 raw = %.2f Mt  ->  calib_k = %.4f\n", raw_flat, calib_k))


# === 6. Four headline scenarios ==============================================

# 🔴 FIX: Use scenario_emissions_fast with collapsed fleet
headline_data <- list(
  flat = scenario_emissions_fast(fleet_all_base, base_flat, calib = calib_k, years = TARGET_YEAR),
  emp = scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k, years = TARGET_YEAR),
  exp = scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
                                age_mult = young_skew(GAMMA_PRIMARY), years = TARGET_YEAR),
  road = scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
                                 fuel_mult = road_price(DELTA_PRIMARY), years = TARGET_YEAR)
)

headline <- tibble(
  Scenario = factor(
    c("1. Flat baseline", "2. Age-specific mileage",
      "3. Exponential decay mileage(\u03b3=0.05)", "4. EV road pricing (\u03b4=0.20)"),
    levels = c("1. Flat baseline", "2. Age-specific mileage",
               "3. Exponential decay mileage(\u03b3=0.05)", "4. EV road pricing (\u03b4=0.20)")
  ),
  Emissions_Mt = c(
    headline_data$flat$Emissions_Mt,
    headline_data$emp$Emissions_Mt,
    headline_data$exp$Emissions_Mt,
    headline_data$road$Emissions_Mt
  )
) %>% mutate(
  Meets_CCC = ifelse(Emissions_Mt <= CCC_TARGET, "Yes", "No"),
  vs_Flat = round(Emissions_Mt - Emissions_Mt[1], 1),
  pct_vs_Flat = round(100 * (Emissions_Mt / Emissions_Mt[1] - 1), 1)
)

cat("\n=== HEADLINE 2035 SCENARIOS (VKT conserved) ===\n")
print(headline)


# === 7. Illustrative ranges ==================================================

range_young <- purrr::map_dfr(GAMMA_RANGE, function(g) {
  scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
                          age_mult = young_skew(g), years = TARGET_YEAR) %>%
    mutate(Lever = "Exponential decay mileage (\u03b3)", x = g)
})

range_road <- purrr::map_dfr(DELTA_RANGE, function(d) {
  scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
                          fuel_mult = road_price(d), years = TARGET_YEAR) %>%
    mutate(Lever = "EV road pricing (\u03b4)", x = d)
})

cat("\n=== Exponential decay mileage RANGE ===\n")
print(range_young)
cat("\n=== ROAD-PRICING RANGE ===\n")
print(range_road)


# === 8. Trajectory 2025-2035 =================================================

traj_flat <- scenario_emissions_fast(fleet_all_base, base_flat, calib = calib_k) %>%
  mutate(Scenario = "Flat baseline")
traj_emp <- scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k) %>%
  mutate(Scenario = "Age-specific mileage")
traj_exp <- scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
                                    age_mult = young_skew(GAMMA_PRIMARY)) %>%
  mutate(Scenario = "Exponential decay mileage")
traj_road <- scenario_emissions_fast(fleet_all_base, base_emp, calib = calib_k,
                                     fuel_mult = road_price(DELTA_PRIMARY)) %>%
  mutate(Scenario = "EV road pricing")

traj <- bind_rows(traj_flat, traj_emp, traj_exp, traj_road)
print(traj,n=Inf)

traj$Scenario <- factor(traj$Scenario,
                        levels = c("Flat baseline", "Age-specific mileage",
                                   "Exponential decay mileage", "EV road pricing"))

# === 9. FIGURES ==============================================================

scen_cols <- c("1. Flat baseline" = "#999999",
               "2. Age-specific mileage" = "#2E86AB",
               "3. Exponential decay mileage(\u03b3=0.05)" = "#4DAF4A",
               "4. EV road pricing (\u03b4=0.20)" = "#C73E1D")

p_headline <- ggplot(headline, aes(Scenario, Emissions_Mt, fill = Scenario)) +
  geom_col(width = 0.65) +
  geom_hline(yintercept = CCC_TARGET, linetype = "dashed", colour = "red", linewidth = 1) +
  annotate("text", x = 0.6, y = CCC_TARGET + 0.8,
           label = paste0("CCC Car Target (", CCC_TARGET, " Mt)"),
           colour = "red", fontface = "bold", hjust = 0, size = 3.3) +
  geom_text(aes(label = round(Emissions_Mt, 1)), vjust = -0.5, fontface = "bold", size = 4) +
  scale_fill_manual(values = scen_cols) +
  labs(x = NULL, y = expression(CO[2]~"emissions (Mt, 2035)")) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none", axis.text.x = element_text(angle = 12, hjust = 0.8),
        panel.grid.major.x = element_blank())
print(p_headline)

p_fan <- bind_rows(range_young, range_road) %>%
  ggplot(aes(factor(x), Emissions_Mt, fill = Lever)) +
  geom_col(width = 0.6) +
  geom_hline(yintercept = CCC_TARGET, linetype = "dashed", colour = "red", linewidth = 1) +
  geom_text(aes(label = round(Emissions_Mt, 1)), vjust = -0.5, size = 3.4) +
  facet_wrap(~Lever, scales = "free_x") +
  scale_fill_manual(values = c("Exponential decay mileage (\u03b3)" = "#4DAF4A",
                               "EV road pricing (\u03b4)" = "#C73E1D")) +
  labs(x = "Tilt strength", y = expression(CO[2]~"emissions (Mt, 2035)")) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none", strip.text = element_text(face = "bold"))
print(p_fan)

p_traj <- ggplot(traj, aes(Year, Emissions_Mt, colour = Scenario)) +
  geom_line(linewidth = 1.1) + geom_point(size = 1.8) +
  geom_hline(yintercept = CCC_TARGET, linetype = "dashed", colour = "red") +
  scale_colour_manual(values = c("Flat baseline" = "#999999", "Age-specific mileage" = "#2E86AB",
                                 "Exponential decay mileage" = "#4DAF4A", "EV road pricing" = "#C73E1D")) +
  scale_x_continuous(breaks = 2025:2035) +
  labs(x = "Year", y = expression(CO[2]~"emissions (Mt)"), colour = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", axis.text.x = element_text(angle = 45, hjust = 1))
print(p_traj)

# Also create the stacked bar version
p_traj_bar <- ggplot(traj, aes(factor(Year), Emissions_Mt, fill = Scenario)) +
  geom_col(position = "stack", width = 0.7) +
  geom_text(aes(label = round(Emissions_Mt, 1)),
            position = position_stack(vjust = 0.5),
            size = 3, colour = "black") +
  scale_fill_manual(
    values = c("Flat baseline" = "#999999",
               "Age-specific mileage" = "#2E86AB",
               "Exponential decay mileage" = "#4DAF4A",
               "EV road pricing" = "#C73E1D"),
    labels = c("Flat baseline",
               "Age-specific mileage",
               "Exponential decay mileage (γ=0.05)",
               "EV road pricing (δ=0.20)")
  ) +
  labs(x = "Year", y = expression(CO[2]~"emissions (Mt)"), fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", axis.text.x = element_text(angle = 45, hjust = 1))
print(p_traj_bar)

# ============================================
# CCC SURFACE TRANSPORT AND CAR ALLOCATION
# ============================================

# Step 1: Surface transport targets
ccc_surface_residual <- data.frame(
  Year = 2024:2035,
  CCC_Surface_CO2_Mt = c(98, 92, 87, 81, 76, 69, 62, 55, 49, 43, 38, 32)
)

# Step 2: Calculate car allocation (60.2% of surface)
car_share <- 0.602
ccc_car <- ccc_surface_residual %>%
  mutate(CCC_Car_CO2_Mt = round(CCC_Surface_CO2_Mt * car_share, 1))

# Step 3: Check 2035 car target
ccc_car_2035 <- ccc_car %>% 
  filter(Year == 2035) %>% 
  pull(CCC_Car_CO2_Mt)
cat("2035 Car Target:", ccc_car_2035, "MtC\n")  # Should be 19.3

# Step 4: Cumulative surface transport (2027-2035)
ccc_surface_cumulative <- ccc_surface_residual %>%
  filter(Year >= 2027, Year <= 2035) %>%
  summarise(total = sum(CCC_Surface_CO2_Mt)) %>%
  pull(total)
cat("Surface Transport Cumulative (2027-2035):", 
    round(ccc_surface_cumulative, 1), "MtC\n")  # 505

# Step 5: Cumulative cars only (2027-2035)
ccc_car_cumulative <- ccc_car %>%
  filter(Year >= 2027, Year <= 2035) %>%
  summarise(total = sum(CCC_Car_CO2_Mt)) %>%
  pull(total)
cat("Car Cumulative (2027-2035):", 
    round(ccc_car_cumulative, 1), "MtC\n")  # 304
