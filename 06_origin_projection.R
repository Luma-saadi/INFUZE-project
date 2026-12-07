# ============================================================================
# 06_origin_projection.R
# ----------------------------------------------------------------------------
# Origin (manufacturing region) scenarios: historical shares, quality-gated slopes,
#   China/Japan/Korea BEV ceilings, origin_scenarios_year, origin figures and tables,
#   max-age sensitivity.
# Run after 00_setup.R and the previous scripts, in the SAME R session.
# ============================================================================

# ============================================================================
# CREATE ORIGIN SCENARIOS (Year-Varying)
# ============================================================================

# STEP 1: Historical origin shares within each fuel (from your microdata)
origin_by_fuel <- data %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Data_Year, Region, Fuel_Group,Origin) %>%
  summarise(Reg = sum(Fleet_Count, na.rm = TRUE), .groups = "drop") %>%
  group_by(Data_Year, Fuel_Group) %>%
  mutate(Share_Within_Fuel = 100 * Reg / sum(Reg)) %>%
  ungroup()
print(origin_by_fuel,n=Inf)

# Confirm China/Japan/Korea/UK/USA now differ meaningfully within each fuel group
origin_by_fuel %>%
  filter(Region %in% c("China","Japan","Korea","UK","USA"), Data_Year == 2024) %>%
  select(Region, Fuel_Group, Share_Within_Fuel) %>%
  pivot_wider(names_from = Region, values_from = Share_Within_Fuel) %>%
  print(n = Inf)


# Check China's BEV production over time (global share)
# This requires data on China's BEV exports to calculate global share
# check data at difrrent region and all fuel trypes 

# FIXED: Aggregate across fuel groups first

all_fuel_by_region <- data %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Data_Year, Region, Fuel_Group) %>%
  summarise(
    Vehicles = sum(Fleet_Count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # SUM across fuel groups for each Region-Year
  group_by(Data_Year, Region) %>%
  summarise(
    Total_Vehicles = sum(Vehicles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Now calculate global share based on total vehicles
  group_by(Data_Year) %>%
  mutate(
    Global_Share = 100 * Total_Vehicles / sum(Total_Vehicles, na.rm = TRUE)
  ) %>%
  ungroup()

print("All vehicles by region over time (all fuel groups combined):")
print(all_fuel_by_region, n = Inf)

# Pivot to wide format
all_fuel_global <- all_fuel_by_region %>%
  select(Data_Year, Region, Global_Share) %>%
  pivot_wider(
    id_cols = Data_Year,
    names_from = Region,
    values_from = Global_Share,
    values_fill = 0
  ) %>%
  mutate(Total = rowSums(across(where(is.numeric) & !matches("Data_Year")), na.rm = TRUE))

print("All regions' share of global sales (all fuel types):")
print(all_fuel_global, n = Inf)


# Let's check the data for different regions
bev_by_region <- data %>%
  filter(Vehicle_Age == 0,Fuel_Group == "BEV") %>%
  group_by(Data_Year, Region) %>%
  summarise(
    Vehicles = sum(Fleet_Count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Data_Year) %>%
  mutate(
    Global_Share = 100 * Vehicles / sum(Vehicles)
  )

print("BEV sales by region over time:")
print(bev_by_region, n = Inf)

# Check all region specifically
all_bev_global <- bev_by_region %>%
  group_by(Data_Year)%>%
  pivot_wider(
    id_cols = Data_Year,
    names_from = Region,
    values_from = Global_Share
  ) %>%
  mutate(Total = rowSums(across(where(is.numeric) & !matches("Data_Year")), na.rm = TRUE))

print("China's share of global BEV sales:")
print(all_bev_global, n = Inf)

# Step 1: Get BEV sales by region (only BEV)
bev_by_region <- data %>%
  filter(Vehicle_Age == 0, Fuel_Group == "BEV") %>%
  group_by(Data_Year, Region) %>%
  summarise(
    Vehicles = sum(Fleet_Count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Data_Year) %>%
  mutate(
    Global_Share = 100 * Vehicles / sum(Vehicles, na.rm = TRUE)
  ) %>%
  ungroup()

# Step 2: Get China's share specifically
china_bev_global <- bev_by_region %>%
  filter(Region == "China") %>%
  select(Data_Year, Global_Share)

print("China's share of global BEV sales:")
print(china_bev_global, n = Inf)

# Step 3: Create the plot
library(ggplot2)

# Plot to see the trend
p_china_global <- china_bev_global  %>%
  ggplot(aes(x = Data_Year, y = Global_Share)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_vline(xintercept = 2016, linetype = "dashed", color = "red", alpha = 0.5) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "red", alpha = 0.5) +
  labs(
    title = "China's Share of Global BEV Sales",
    subtitle = "Post-pandemic recovery may explain the jump from 27.3% to 31.5%",
    x = "Year",
    y = "Share of Global BEV Sales (%)"
  ) +
  theme_minimal()

print(p_china_global)



# ============================================
# SIMPLE CODE: Global share for each Region × Fuel_Group
# ============================================

# Step 1: Calculate global share for each Region × Fuel_Group
fuel_region_share <- data %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Data_Year, Fuel_Group, Region) %>%
  summarise(
    Vehicles = sum(Fleet_Count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Data_Year, Fuel_Group) %>%
  mutate(
    Global_Share = 100 * Vehicles / sum(Vehicles, na.rm = TRUE)
  ) %>%
  ungroup()

# View the data
print("Global share for each Region × Fuel_Group:")
print(fuel_region_share, n = Inf)

# Step 2: Pivot to wide format - one column per Region, with values as Global_Share
# This will give you a table with Year, Fuel_Group, and each Region as a column
fuel_region_wide <- fuel_region_share %>%
  select(Data_Year, Fuel_Group, Region, Global_Share) %>%
  pivot_wider(
    id_cols = c(Data_Year, Fuel_Group),
    names_from = Region,
    values_from = Global_Share,
    values_fill = 0
  ) %>%
  mutate(Total = rowSums(across(where(is.numeric) & !matches("Data_Year|Fuel_Group")), na.rm = TRUE))

print("Wide format: Year, Fuel_Group, and Regions as columns:")
print(fuel_region_wide, n = Inf)

# Step 3: For each fuel type, create a separate table
# BEV only
bev_table <- fuel_region_wide %>%
  filter(Fuel_Group == "BEV") %>%
  select(-Fuel_Group)

print("BEV - share of global BEV sales by region:")
print(bev_table, n = Inf)

# Petrol only
petrol_table <- fuel_region_wide %>%
  filter(Fuel_Group == "Petrol") %>%
  select(-Fuel_Group)

print("Petrol - share of global Petrol sales by region:")
print(petrol_table, n = Inf)

# Diesel only
diesel_table <- fuel_region_wide %>%
  filter(Fuel_Group == "Diesel") %>%
  select(-Fuel_Group)

print("Diesel - share of global Diesel sales by region:")
print(diesel_table, n = Inf)

# HEV only
hev_table <- fuel_region_wide %>%
  filter(Fuel_Group == "HEV") %>%
  select(-Fuel_Group)

print("HEV - share of global HEV sales by region:")
print(hev_table, n = Inf)

# PHEV only
phev_table <- fuel_region_wide %>%
  filter(Fuel_Group == "PHEV") %>%
  select(-Fuel_Group)

print("PHEV - share of global PHEV sales by region:")
print(phev_table, n = Inf)

# Step 4: Calculate slopes for each Region × Fuel_Group
slopes <- fuel_region_share %>%
  group_by(Fuel_Group, Region) %>%
  summarise(
    Slope_pp = if (n() >= 2) coef(lm(Global_Share ~ Data_Year))[2] else NA,
    Last_Value = Global_Share[Data_Year == max(Data_Year)],
    R_Squared = if (n() >= 2) summary(lm(Global_Share ~ Data_Year))$r.squared else NA,
    .groups = "drop"
  ) %>%
  mutate(
    Slope_pp = round(Slope_pp, 2),
    Last_Value = round(Last_Value, 1),
    R_Squared = round(R_Squared, 3)
  )

print("Slopes for each Region × Fuel_Group (pp per year):")
print(slopes, n = Inf)

# Step 5: Pivot slopes to wide format
slopes_wide <- slopes %>%
  select(Fuel_Group, Region, Slope_pp) %>%
  pivot_wider(
    id_cols = Fuel_Group,
    names_from = Region,
    values_from = Slope_pp,
    values_fill = 0
  )

print("Slopes in wide format (Fuel_Group × Region):")
print(slopes_wide, n = Inf)





# ============================================
# REVISED: Region × Fuel_Group Slopes with R² Gating
# ============================================

# Step 1: Calculate slopes with R² and standard errors
slopes_detailed <- fuel_region_share %>%
  group_by(Fuel_Group, Region) %>%
  summarise(
    # Slope and statistics
    Slope_pp = if (n() >= 2) coef(lm(Global_Share ~ Data_Year))[2] else NA,
    R_Squared = if (n() >= 2) summary(lm(Global_Share ~ Data_Year))$r.squared else NA,
    Std_Error = if (n() >= 2) summary(lm(Global_Share ~ Data_Year))$coefficients[2, 2] else NA,
    P_Value = if (n() >= 2) summary(lm(Global_Share ~ Data_Year))$coefficients[2, 4] else NA,
    Last_Value = Global_Share[Data_Year == max(Data_Year)],
    N_Years = n(),
    .groups = "drop"
  ) %>%
  mutate(
    Slope_pp = round(Slope_pp, 2),
    R_Squared = round(R_Squared, 3),
    Std_Error = round(Std_Error, 3),
    P_Value = round(P_Value, 4),
    Last_Value = round(Last_Value, 1)
  )

print("=== DETAILED SLOPES WITH STATISTICS ===")
print(slopes_detailed, n = Inf)

# Step 2: Apply R² threshold and create gated slopes
R2_THRESHOLD <- 0.5  # Trend explains at least 50% of variance

slopes_gated <- slopes_detailed %>%
  mutate(
    # Base slope: use if R² >= threshold, otherwise 0 (flat)
    Slope_Base = ifelse(!is.na(R_Squared) & R_Squared >= R2_THRESHOLD, Slope_pp, 0),
    
    # Plus slope: use if R² >= threshold, otherwise 0
    # Use Slope + 1.96 * Std_Error for 95% confidence upper bound
    Slope_Plus = ifelse(!is.na(R_Squared) & R_Squared >= R2_THRESHOLD, 
                        Slope_pp + 1.96 * Std_Error, 0),
    
    # Minus slope: use if R² >= threshold, otherwise 0
    # Use Slope - 1.96 * Std_Error for 95% confidence lower bound
    Slope_Minus = ifelse(!is.na(R_Squared) & R_Squared >= R2_THRESHOLD, 
                         Slope_pp - 1.96 * Std_Error, 0),
    
    # Flag for trend quality
    Trend_Quality = case_when(
      is.na(R_Squared) ~ "Insufficient Data",
      R_Squared >= 0.7 ~ "Strong",
      R_Squared >= 0.5 ~ "Moderate",
      R_Squared >= 0.3 ~ "Weak",
      TRUE ~ "Noise"
    ),
    
    # Interpretation
    Interpretation = case_when(
      is.na(R_Squared) ~ "Flat (insufficient data)",
      R_Squared >= 0.5 ~ paste0("Trend (R²=", round(R_Squared, 2), ")"),
      TRUE ~ paste0("Flat (R²=", round(R_Squared, 2), " < 0.5)")
    )
  ) %>%
  select(Fuel_Group, Region, Slope_Base, Slope_Plus, Slope_Minus, 
         Slope_pp, R_Squared, Std_Error, Trend_Quality, Interpretation, Last_Value, N_Years)

print("=== GATED SLOPES WITH 95% CONFIDENCE BANDS ===")
print(slopes_gated, n = Inf)

# Step 3: Create wide format for easy viewing
slopes_gated_wide <- slopes_gated %>%
  select(Fuel_Group, Region, Slope_Base, Slope_Plus, Slope_Minus, R_Squared, Trend_Quality) %>%
  pivot_wider(
    id_cols = Fuel_Group,
    names_from = Region,
    values_from = c(Slope_Base, Slope_Plus, Slope_Minus, R_Squared, Trend_Quality),
    values_fill = list(Slope_Base = 0, Slope_Plus = 0, Slope_Minus = 0, 
                       R_Squared = 0, Trend_Quality = "No Data")
  )

print("=== GATED SLOPES - WIDE FORMAT ===")
print(slopes_gated_wide, n = Inf)

# Step 4: Summary of which trends are usable
trend_summary <- slopes_gated %>%
  group_by(Trend_Quality) %>%
  summarise(
    Count = n(),
    Fuel_Regions = paste(paste(Fuel_Group, Region, sep="-"), collapse=", ")
  ) %>%
  arrange(desc(Count))

print("=== TREND QUALITY SUMMARY ===")
print(trend_summary)

# Step 5: Create the final slope lookup for build_trajectory()
slope_lookup <- slopes_gated %>%
  select(Fuel_Group, Region, 
         Slope_Base, Slope_Plus, Slope_Minus, 
         Last_Value, R_Squared, Trend_Quality) %>%
  # For regions with insufficient data, use Last_Value as flat projection
  mutate(
    # If no trend, projection is flat (Last_Value)
    Projection_Base = ifelse(Trend_Quality %in% c("Strong", "Moderate"), 
                             Slope_Base, 0),
    Projection_Plus = ifelse(Trend_Quality %in% c("Strong", "Moderate"), 
                             Slope_Plus, 0),
    Projection_Minus = ifelse(Trend_Quality %in% c("Strong", "Moderate"), 
                              Slope_Minus, 0)
  )

print("=== FINAL SLOPE LOOKUP FOR BUILD_TRAJECTORY() ===")
print(slope_lookup, n = Inf)

# Step 6: Visualize which slopes pass the threshold
library(ggplot2)

p_slope_quality <- slopes_gated %>%
  ggplot(aes(x = reorder(paste(Fuel_Group, Region, sep="-"), R_Squared), 
             y = R_Squared, fill = Trend_Quality)) +
  geom_bar(stat = "identity") +
  geom_hline(yintercept = R2_THRESHOLD, linetype = "dashed", color = "red") +
  geom_text(aes(label = ifelse(R_Squared > 0.1, round(R_Squared, 2), "")), 
            hjust = -0.1, size = 2.5) +
  coord_flip() +
  scale_fill_manual(values = c(
    "Strong" = "#2CA02C",
    "Moderate" = "#FFD700",
    "Weak" = "#FF7F0E",
    "Noise" = "#D62728",
    "Insufficient Data" = "#9467BD"
  )) +
  labs(
   # title = "R² Values for Region × Fuel_Group Trends",
   # subtitle = paste("Threshold =", R2_THRESHOLD, "(trends above are used; below are held flat)"),
    x = "Fuel_Group - Region",
    y = "R² (proportion of variance explained)",
    fill = "Trend Quality"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14)
  )

print(p_slope_quality)


# Step 8: Quick check of what this means for 2025 projections
cat("\n=== PROJECTIONS FOR 2025 (USING GATED SLOPES) ===\n")

# BEV projections
bev_2025 <- slope_lookup %>%
  filter(Fuel_Group == "BEV") %>%
  mutate(
    Projected_Base = Last_Value + Projection_Base * 1,
    Projected_Plus = Last_Value + Projection_Plus * 1,
    Projected_Minus = Last_Value + Projection_Minus * 1
  ) %>%
  select(Region, Last_Value, Projected_Base, Projected_Plus, Projected_Minus, Trend_Quality)

print("BEV - 2025 Projections by Region:")
print(bev_2025, n = Inf)

# China BEV specifically
china_bev_2025 <- bev_2025 %>% filter(Region == "China")
cat("\nChina BEV: 2024 =", round(china_bev_2025$Last_Value, 1), 
    "% → 2025 Base =", round(china_bev_2025$Projected_Base, 1), 
    "% (95% CI:", round(china_bev_2025$Projected_Minus, 1), 
    "-", round(china_bev_2025$Projected_Plus, 1), "%)\n")

# Step 9: Create a clean summary table for your paper
cat("\n=== SUMMARY TABLE: TRENDS USED VS HELD FLAT ===\n")


# Step 9: Create a clean summary table for your paper
cat("\n=== SUMMARY TABLE: TRENDS USED VS HELD FLAT ===\n")

summary_table <- slope_lookup %>%
  mutate(
    Status = ifelse(Trend_Quality %in% c("Strong", "Moderate"), 
                    "Trend Used", "Held Flat"),
    Projection_2025 = Last_Value + Projection_Base * 1
  ) %>%
  select(Fuel_Group, Region, Status, Trend_Quality, 
         Slope_Base, R_Squared, Last_Value, Projection_2025) %>%
  arrange(Fuel_Group, desc(Status))

print(summary_table, n = Inf)


# ADD THIS before "Step 14" — bridges Step 8's output to Step 14's expected names
new_china_bev_base  <- china_bev_2025$Projected_Base
new_china_bev_plus  <- china_bev_2025$Projected_Plus
new_china_bev_minus <- china_bev_2025$Projected_Minus

cat("\nChecking bridged values:\n")
cat("Base:", new_china_bev_base, "| Plus:", new_china_bev_plus, "| Minus:", new_china_bev_minus, "\n")
# ============================================
# BRIDGE (run once, before Step 14) 
# ============================================
bev_2025 <- slope_lookup %>%
  filter(Fuel_Group == "BEV") %>%
  mutate(
    Projected_Base  = Last_Value + Projection_Base * 1,
    Projected_Plus  = Last_Value + Projection_Plus * 1,
    Projected_Minus = Last_Value + Projection_Minus * 1
  ) %>%
  select(Region, Last_Value, Projected_Base, Projected_Plus, Projected_Minus, Trend_Quality)

china_bev_2025 <- bev_2025 %>% filter(Region == "China")

new_china_bev_base  <- china_bev_2025$Projected_Base
new_china_bev_plus  <- china_bev_2025$Projected_Plus
new_china_bev_minus <- china_bev_2025$Projected_Minus

# ============================================
# STEP 14: China BEV projection plot (CORRECTED)
# ============================================
library(ggplot2)

# Get historical data for China BEV
china_bev_historical <- fuel_region_share %>%
  filter(Fuel_Group == "BEV", Region == "China") %>%
  select(Data_Year, Global_Share)

# Create projection data
projection_data <- data.frame(
  Data_Year = 2025,
  Global_Share = new_china_bev_base,
  Type = "Projected"
)

# Create confidence interval data
ci_data <- data.frame(
  Data_Year = 2025,
  ymin = new_china_bev_minus,
  ymax = new_china_bev_plus
)

# Combine historical and projection
china_bev_plot_data <- china_bev_historical %>%
  mutate(Type = "Historical") %>%
  bind_rows(projection_data)

# FIX: pull from slopes_gated, not slope_lookup — this is the object that
# actually carries Slope_pp and R_Squared together
china_bev_stats <- slopes_gated %>% 
  filter(Fuel_Group == "BEV", Region == "China")

cat("\n=== CHECKING china_bev_stats ===\n")
print(china_bev_stats)

# Guard: fail loudly and clearly if this combo doesn't exist in slopes_gated,
# rather than getting a cryptic downstream error again
if(nrow(china_bev_stats) == 0) {
  stop("No row for Fuel_Group == 'BEV' & Region == 'China' in slopes_gated. ",
       "Check that fuel_region_share has at least 3 years of China BEV data.")
}

# Create plot
p_china_bev_projection <- ggplot() +
  # Historical line
  geom_line(data = china_bev_historical, 
            aes(x = Data_Year, y = Global_Share), 
            color = "#1F77B4", size = 1.2) +
  # Historical points
  geom_point(data = china_bev_historical, 
             aes(x = Data_Year, y = Global_Share), 
             color = "#1F77B4", size = 3) +
  # Projection point
  geom_point(data = projection_data, 
             aes(x = Data_Year, y = Global_Share), 
             color = "#D62728", size = 4) +
  # Confidence interval
  geom_errorbar(data = ci_data,
                aes(x = Data_Year, ymin = ymin, ymax = ymax), 
                width = 0.3, color = "#D62728", size = 1.2) +
  # Labels
  geom_text(data = projection_data, 
            aes(x = Data_Year + 0.5, y = Global_Share, 
                label = paste0(round(Global_Share, 1), "%")),
            hjust = 0, vjust = -0.5, size = 4, color = "#D62728", fontface = "bold") +
  geom_text(data = ci_data,
            aes(x = Data_Year, y = ymax + 1, 
                label = paste0("95% CI: ", round(ymin, 1), " - ", round(ymax, 1), "%")),
            hjust = 0.5, size = 3.5, color = "#D62728") +
  labs(
    title = "China BEV Global Share: Historical Trend with 95% CI",
    subtitle = paste0("Slope = ", round(china_bev_stats$Slope_pp, 2), 
                      " pp/year (R\u00b2 = ", round(china_bev_stats$R_Squared, 3), 
                      ") | 2025 Projection: ", round(new_china_bev_base, 1), 
                      "% (95% CI: ", round(new_china_bev_minus, 1), 
                      " - ", round(new_china_bev_plus, 1), "%)"),
    x = "Year",
    y = "Share of Global BEV Sales (%)"
  ) +
  scale_x_continuous(breaks = seq(2014, 2026, 2)) +
  scale_y_continuous(limits = c(0, 35), breaks = seq(0, 35, 5)) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(size = 10)
  )

print(p_china_bev_projection)

# # Step 14: Create a visualization of the China BEV projection with confidence bands (FIXED)
# library(ggplot2)
# 
# # Get historical data for China BEV
# china_bev_historical <- fuel_region_share %>%
#   filter(Fuel_Group == "BEV", Region == "China") %>%
#   select(Data_Year, Global_Share)
# 
# # Create projection data
# projection_data <- data.frame(
#   Data_Year = 2025,
#   Global_Share = new_china_bev_base,
#   Type = "Projected"
# )
# 
# # Create confidence interval data
# ci_data <- data.frame(
#   Data_Year = 2025,
#   ymin = new_china_bev_minus,
#   ymax = new_china_bev_plus
# )
# 
# # Combine historical and projection
# china_bev_plot_data <- china_bev_historical %>%
#   mutate(Type = "Historical") %>%
#   bind_rows(projection_data)
# china_bev_stats <- slope_lookup %>% filter(Fuel_Group == "BEV", Region == "China")
# # Create plot - FIXED
# p_china_bev_projection <- ggplot() +
#   # Historical line
#   geom_line(data = china_bev_historical, 
#             aes(x = Data_Year, y = Global_Share), 
#             color = "#1F77B4", size = 1.2) +
#   # Historical points
#   geom_point(data = china_bev_historical, 
#              aes(x = Data_Year, y = Global_Share), 
#              color = "#1F77B4", size = 3) +
#   # Projection point
#   geom_point(data = projection_data, 
#              aes(x = Data_Year, y = Global_Share), 
#              color = "#D62728", size = 4) +
#   # Confidence interval - FIXED: use data=ci_data
#   geom_errorbar(data = ci_data,
#                 aes(x = Data_Year, ymin = ymin, ymax = ymax), 
#                 width = 0.3, color = "#D62728", size = 1.2) +
#   # Labels
#   geom_text(data = projection_data, 
#             aes(x = Data_Year + 0.5, y = Global_Share, 
#                 label = paste0(round(Global_Share, 1), "%")),
#             hjust = 0, vjust = -0.5, size = 4, color = "#D62728", fontface = "bold") +
#   geom_text(data = ci_data,
#             aes(x = Data_Year, y = ymax + 1, 
#                 label = paste0("95% CI: ", round(ymin, 1), " - ", round(ymax, 1), "%")),
#             hjust = 0.5, size = 3.5, color = "#D62728") +
#   labs(
#     title = "China BEV Global Share: Historical Trend with 95% CI",
#     subtitle = paste0("Slope = ", round(china_bev_stats$Slope_pp, 2), 
#                       " pp/year (R² = ", round(china_bev_stats$R_Squared, 3), 
#                       ") | 2025 Projection: ", round(new_china_bev_base, 1), 
#                       "% (95% CI: ", round(new_china_bev_minus, 1), 
#                       " - ", round(new_china_bev_plus, 1), "%)"),
#     x = "Year",
#     y = "Share of Global BEV Sales (%)"
#   ) +
#   scale_x_continuous(breaks = seq(2014, 2026, 2)) +
#   scale_y_continuous(limits = c(0, 35), breaks = seq(0, 35, 5)) +
#   theme_minimal() +
#   theme(
#     plot.title = element_text(face = "bold", size = 14),
#     plot.subtitle = element_text(size = 11),
#     axis.title = element_text(face = "bold"),
#     axis.text = element_text(size = 10)
#   )
# 
# print(p_china_bev_projection)

# Step 15: Also create a faceted plot for all BEV regions
cat("\n=== FACETED PLOT: ALL BEV REGIONS ===\n")

# Get BEV data for all regions
bev_all_regions <- fuel_region_share %>%
  filter(Fuel_Group == "BEV") %>%
  select(Data_Year, Region, Global_Share)

# Get 2025 projections for BEV
bev_2025_data <- slope_lookup %>%
  filter(Fuel_Group == "BEV") %>%
  mutate(
    Projected_2025 = Last_Value + Projection_Base * 1,
    Projected_2025_Plus = Last_Value + Projection_Plus * 1,
    Projected_2025_Minus = Last_Value + Projection_Minus * 1
  ) %>%
  select(Region, Projected_2025, Projected_2025_Plus, Projected_2025_Minus, Trend_Quality)

# Plot all BEV regions
p_bev_all <- bev_all_regions %>%
  ggplot(aes(x = Data_Year, y = Global_Share, color = Region)) +
  geom_line(size = 1) +
  geom_point(size = 2.5) +
  # Add projection points
  geom_point(data = bev_2025_data %>%
               left_join(bev_all_regions %>% 
                           filter(Data_Year == max(Data_Year)) %>% 
                           select(Region, Last_Value = Global_Share), by = "Region"),
             aes(x = 2025, y = Projected_2025), size = 3, shape = 17) +
  facet_wrap(~Region, scales = "free_y") +
  labs(
   # title = "BEV Global Share by Region (2014-2025)",
  #  subtitle = "Points show 2025 projections (triangles)",
    x = "Year",
    y = "Share of Global BEV Sales (%)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 14),
    strip.text = element_text(face = "bold", size = 11)
  ) +
  scale_x_continuous(breaks = seq(2014, 2025, 3))

print(p_bev_all)

# Step 16: Create a summary visualization of which trends are used
cat("\n=== TREND USAGE SUMMARY PLOT ===\n")

p_trend_usage <- slope_lookup %>%
  mutate(
    Status = ifelse(Trend_Quality %in% c("Strong", "Moderate"), 
                    "Trend Used", "Held Flat"),
    Label = paste(Fuel_Group, Region, sep="-")
  ) %>%
  ggplot(aes(x = reorder(Label, R_Squared), y = R_Squared, fill = Status)) +
  geom_bar(stat = "identity") +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red") +
  coord_flip() +
  scale_fill_manual(values = c("Trend Used" = "#2CA02C", "Held Flat" = "#D62728")) +
  labs(
    title = "R² Values by Region × Fuel_Group",
    subtitle = paste("Threshold = 0.5 (Red line) | Trends above are used; below are held flat"),
    x = "Region × Fuel_Group",
    y = "R² (proportion of variance explained)",
    fill = "Status"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14)
  )

print(p_trend_usage)

# Step 17: Save final results
cat("\n=== FINAL SUMMARY ===\n")
cat("========================================\n")
cat("CHINA BEV GLOBAL SHARE PROJECTION\n")
cat("========================================\n")
cat("Historical slope (2014-2024):", 3.62, "pp/year\n")
cat("R²:", 0.771, "(Strong trend)\n")
cat("2024 Actual:", 27.3, "%\n")
cat("2025 Projection (Base):", round(new_china_bev_base, 1), "%\n")
cat("95% Confidence Interval:", round(new_china_bev_minus, 1), "% -", round(new_china_bev_plus, 1), "%\n")
cat("========================================\n")
cat("\nNumber of trends used:", 
    sum(slope_lookup$Trend_Quality %in% c("Strong", "Moderate")), "out of", 
    nrow(slope_lookup), "combinations\n")
cat("Number held flat:", 
    sum(!slope_lookup$Trend_Quality %in% c("Strong", "Moderate")), "out of", 
    nrow(slope_lookup), "combinations\n")






























# 
# 
# 
# 
# 
# 
# 
# 
# 
# # STEP 3: Stated scenario assumptions (caps/floors + China levers)
# region_bounds <- tribble(
#   ~Region,  ~Fuel_Group, ~floor, ~ceiling,
#   "China",  "BEV",        0,      55,
#   "China",  "PHEV",       0,      30,
#   "China",  "HEV",        0,      15,
#   "China",  "Petrol",     0,      35,
#   "China",  "Diesel",     0,      5,
#   "Japan",  "BEV",        0,      12,
#   "Japan",  "PHEV",       0,      35,
#   "Japan",  "HEV",        0,      30,
#   "Japan",  "Petrol",     0,      10,
#   "Japan",  "Diesel",     0,      2,
#   "Korea",  "BEV",        0,      10,
#   "Korea",  "PHEV",       0,      35,
#   "Korea",  "HEV",        0,      30,
#   "Korea",  "Petrol",     0,      15,
#   "Korea",  "Diesel",     0,      2,
#   # EU/UK/USA/Other left uncapped -> flexible, absorb whatever China/Japan/Korea don't claim
#   "EU",     NA,           0,      100,
#   "UK",     NA,           0,      100,
#   "USA",    NA,           0,      100,
#   "Other",  NA,           0,      100
# )
# 
# scenario_china_mult <- c(Base = 1.00, Plus = 1.35, Minus = 0.65)
# china_decel <- function(years_ahead) pmax(0, 1 - years_ahead / 6)
# proj_years  <- 2025:2037
# 
# # STEP 4: Build year-varying trajectory (FIXED)
# origin_by_region <- origin_by_fuel %>%
#   group_by(Data_Year, Fuel_Group, Region) %>%
#   summarise(Reg = sum(Reg, na.rm = TRUE), .groups = "drop") %>%
#   group_by(Data_Year, Fuel_Group) %>%
#   mutate(Share_Within_Fuel = 100 * Reg / sum(Reg)) %>%
#   ungroup()
# 
# origin_slopes <- origin_by_region %>%
#   filter(Data_Year %in% 2019:2024) %>%
#   group_by(Region, Fuel_Group) %>%          # no Origin here anymore
#   summarise(
#     last_share = Share_Within_Fuel[Data_Year == max(Data_Year)][1],
#     slope_pp   = if (n() >= 2) coef(lm(Share_Within_Fuel ~ Data_Year))[2] else 0,
#     .groups = "drop"
#   ) %>%
#   mutate(last_share = coalesce(last_share, 0),
#          slope_pp   = coalesce(slope_pp, 0))
# 
# # 2. Historical origin composition WITHIN each region, to split totals back out
# origin_within_region <- origin_by_fuel %>%
#   filter(Data_Year == 2024) %>%
#   group_by(Fuel_Group, Region) %>%
#   mutate(Origin_Share_of_Region = 100 * Reg / sum(Reg)) %>%
#   ungroup() %>%
#   select(Fuel_Group, Region, Origin, Origin_Share_of_Region)
# 
# # 3. Region-level trajectory with a PLATEAU instead of a reset
# build_trajectory <- function(scenario_name) {
#   cm <- scenario_china_mult[[scenario_name]]
#   
#   raw <- origin_slopes %>%
#     tidyr::crossing(Year = proj_years) %>%
#     mutate(
#       years_ahead = Year - 2024,
#       horizon   = ifelse(Region == "China", 6, 12),
#       eff_years = pmin(years_ahead, horizon),
#       eff_slope = ifelse(Region == "China", slope_pp * cm, slope_pp),
#       raw_share = last_share + eff_slope * eff_years
#     ) %>%
#     left_join(region_bounds, by = c("Region", "Fuel_Group")) %>%
#     mutate(
#       has_cap     = !is.na(ceiling) & ceiling < 100,
#       raw_clamped = pmax(coalesce(floor, 0), pmin(coalesce(ceiling, 100), pmax(0.001, raw_share)))
#     )
#   
#   capped <- raw %>% filter(has_cap) %>% mutate(Region_Share = raw_clamped)
#   
#   uncapped <- raw %>% filter(!has_cap) %>%
#     left_join(
#       capped %>% group_by(Fuel_Group, Year) %>% summarise(Capped_Total = sum(Region_Share), .groups = "drop"),
#       by = c("Fuel_Group", "Year")
#     ) %>%
#     mutate(Capped_Total = coalesce(Capped_Total, 0)) %>%
#     group_by(Fuel_Group, Year) %>%
#     mutate(Region_Share = pmax(0, 100 - Capped_Total) * raw_clamped / sum(raw_clamped)) %>%
#     ungroup()
#   
#   bind_rows(capped, uncapped) %>%
#     select(Fuel_Group, Region, Year, Region_Share) %>%
#     left_join(origin_within_region, by = c("Fuel_Group", "Region"), relationship = "many-to-many") %>%
#     mutate(
#       Origin_Share_of_Region = coalesce(Origin_Share_of_Region, 100),
#       Share_exact = Region_Share * Origin_Share_of_Region / 100,
#       Share = round(Share_exact, 1),
#       Scenario = scenario_name
#     ) %>%
#     select(Fuel_Group, Region, Origin, Year, Share, Share_exact, Scenario)
# }
# 
# # Create the origin_scenarios_year object
# origin_scenarios_year <- bind_rows(
#   build_trajectory("Base"),
#   build_trajectory("Plus"),
#   build_trajectory("Minus")
# )
# print(origin_scenarios_year,n=Inf)


# 
# # Now create the origin_sales_distribution
# origin_sales_distribution <- origin_scenarios_year %>%
#   filter(Scenario == "Base") %>%
#   select(Year, Fuel_Group, Region,Origin, Origin_Share = Share_exact) %>%
#   
#   arrange(Fuel_Group, Year)


# # Calculate the fuel mix (share of each fuel type in total fleet) by region
# fuel_mix_by_region <- origin_sales_distribution %>%
#   group_by(Year, Region, Fuel_Group) %>%
#   summarise(Fuel_Share = sum(Origin_Share, na.rm = TRUE), .groups = "drop") %>%
#   group_by(Year, Region) %>%
#   mutate(Total_Region_Share = sum(Fuel_Share, na.rm = TRUE)) %>%
#   ungroup() %>%
#   # Convert to percentage of total fleet
#   group_by(Year, Region) %>%
#   mutate(Percent_of_Total = 100 * Fuel_Share / sum(Fuel_Share)) %>%
#   ungroup() %>%
#   # Pivot to wide format
#   pivot_wider(
#     id_cols = c(Year, Region),
#     names_from = Fuel_Group,
#     values_from = Percent_of_Total,
#     values_fill = 0
#   ) %>%
#   arrange(Year, Region) %>%
#   # Add Total column (should be 100 for each row)
#   mutate(Total = BEV + Diesel + HEV + PHEV + Petrol)
# 
# cat("\n=== FUEL MIX BY REGION (PERCENTAGE OF TOTAL FLEET) ===\n")
# print(fuel_mix_by_region, n = Inf)
  


# Check the result
# print(head(origin_sales_distribution))



# # First, ensure you have sales data by fuel type
# sales_by_fuel_volume <- sales_by_fuel_smmt %>%
#   select(Year, Fuel_Group, Total_Sales_Fuel = New_Sales)

# ============================================================
# FULL CORRECTED ORIGIN-PROJECTION PIPELINE
# Assumes these objects already exist from earlier in your script:
#   data                - your main vehicle microdata
#   sales_by_fuel_smmt   - New_Sales by Year/Fuel_Group (from your sales forecast)
# ============================================================

library(tidyverse)

proj_years <- 2025:2037

# ------------------------------------------------------------
# STEP 1: Historical origin shares, by Region and by Fuel_Group
# ------------------------------------------------------------

origin_by_fuel <- data %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Data_Year, Region, Fuel_Group, Origin) %>%
  summarise(Reg = sum(Fleet_Count, na.rm = TRUE), .groups = "drop") %>%
  group_by(Data_Year, Fuel_Group) %>%
  mutate(Share_Within_Fuel = 100 * Reg / sum(Reg)) %>%
  ungroup()

# Region-level (collapsed across Origin), used for the regressions
fuel_region_share <- origin_by_fuel %>%
  group_by(Data_Year, Fuel_Group, Region) %>%
  summarise(Vehicles = sum(Reg, na.rm = TRUE), .groups = "drop") %>%
  group_by(Data_Year, Fuel_Group) %>%
  mutate(Global_Share = 100 * Vehicles / sum(Vehicles, na.rm = TRUE)) %>%
  ungroup()

# Origin composition WITHIN each Region x Fuel_Group, using the latest year -
# used only to split a region's total back out into individual Origin countries
origin_within_region <- origin_by_fuel %>%
  filter(Data_Year == max(Data_Year)) %>%
  group_by(Fuel_Group, Region) %>%
  mutate(Origin_Share_of_Region = 100 * Reg / sum(Reg)) %>%
  ungroup() %>%
  select(Fuel_Group, Region, Origin, Origin_Share_of_Region)

# ------------------------------------------------------------
# STEP 2: Quality-gated slopes (R-squared, standard error, per Region x Fuel_Group)
# ------------------------------------------------------------

R2_THRESHOLD <- 0.5   # trend must explain at least half the variance to be trusted
Z_BAND       <- 1.96  # 95% CI multiplier for Plus/Minus

slopes_detailed <- fuel_region_share %>%
  group_by(Fuel_Group, Region) %>%
  filter(n() >= 3) %>%                      # need >=3 points to fit a trend at all
  summarise(
    n_obs      = n(),
    model      = list(lm(Global_Share ~ Data_Year)),
    Last_Value = Global_Share[Data_Year == max(Data_Year)],
    .groups = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    Slope_pp  = coef(model)[["Data_Year"]],
    Std_Error = summary(model)$coefficients["Data_Year", "Std. Error"],
    R_Squared = summary(model)$r.squared
  ) %>%
  ungroup() %>%
  select(-model)

# combinations with < 3 years of data (e.g. HEV-China) - held flat, not modelled
insufficient_data <- fuel_region_share %>%
  group_by(Fuel_Group, Region) %>%
  filter(n() < 3) %>%
  summarise(Last_Value = Global_Share[Data_Year == max(Data_Year)],
            n_obs = n(), .groups = "drop") %>%
  mutate(Slope_pp = 0, Std_Error = 0, R_Squared = NA_real_)

slopes_all <- bind_rows(slopes_detailed, insufficient_data)

slope_lookup <- slopes_all %>%
  mutate(
    Trend_Quality = case_when(
      is.na(R_Squared)        ~ "Insufficient Data",
      R_Squared >= 0.7        ~ "Strong",
      R_Squared >= R2_THRESHOLD ~ "Moderate",
      R_Squared >= 0.3        ~ "Weak",
      TRUE                    ~ "Noise"
    ),
    Trusted     = !is.na(R_Squared) & R_Squared >= R2_THRESHOLD,
    Slope_Base  = ifelse(Trusted, Slope_pp, 0),
    Slope_Plus  = ifelse(Trusted, Slope_pp + Z_BAND * Std_Error, 0),
    Slope_Minus = ifelse(Trusted, Slope_pp - Z_BAND * Std_Error, 0)
  ) %>%
  select(Fuel_Group, Region, Last_Value, Slope_Base, Slope_Plus, Slope_Minus,
         Slope_pp, R_Squared, Std_Error, Trend_Quality, n_obs)

cat("\n=== SLOPE LOOKUP (quality-gated) ===\n")
print(slope_lookup, n = Inf)

cat("\n=== Trend quality summary ===\n")
slope_lookup %>% count(Trend_Quality) %>% print()

origin_slopes_gated <- slope_lookup %>%
  select(Fuel_Group, Region, last_share = Last_Value, Slope_Base, Slope_Plus, Slope_Minus)

# ------------------------------------------------------------
# STEP 3: TWO ceiling scenarios for China/Japan/Korea BEV caps
# (this is the assumption we found is doing most of the work in the
#  "EU declines" finding - test sensitivity to it explicitly)
# ------------------------------------------------------------

region_bounds_original <- tribble(
  ~Region,  ~Fuel_Group, ~floor, ~ceiling,
  "China",  "BEV",        0,      55,
  "China",  "PHEV",       0,      30,
  "China",  "HEV",        0,      15,
  "China",  "Petrol",     0,      35,
  "China",  "Diesel",     0,      5,
  "Japan",  "BEV",        0,      12,
  "Japan",  "PHEV",       0,      35,
  "Japan",  "HEV",        0,      30,
  "Japan",  "Petrol",     0,      10,
  "Japan",  "Diesel",     0,      2,
  "Korea",  "BEV",        0,      10,
  "Korea",  "PHEV",       0,      35,
  "Korea",  "HEV",        0,      30,
  "Korea",  "Petrol",     0,      15,
  "Korea",  "Diesel",     0,      2
)

# Conservative variant: lower China's BEV ceiling substantially (55 -> 40),
# leaving everything else the same, to test how much of the EU-decline
# finding depends on this one number
region_bounds_conservative <- region_bounds_original %>%
  mutate(ceiling = ifelse(Region == "China" & Fuel_Group == "BEV", 40, ceiling))

# ------------------------------------------------------------
# STEP 4: Corrected build_trajectory() - takes a ceiling table as an
# explicit argument, so you can compare scenarios side by side. No more
# scenario_china_mult / china_decel() - Plus/Minus already come from each
# region-fuel pair's own regression uncertainty in origin_slopes_gated.
# ------------------------------------------------------------

build_trajectory <- function(scenario_name, bounds_table) {
  
  slope_col <- switch(scenario_name,
                      "Base"  = "Slope_Base",
                      "Plus"  = "Slope_Plus",
                      "Minus" = "Slope_Minus",
                      stop("Unknown scenario: ", scenario_name)
  )
  
  raw <- origin_slopes_gated %>%
    mutate(slope_used = .data[[slope_col]]) %>%
    tidyr::crossing(Year = proj_years) %>%
    mutate(
      years_ahead = Year - 2024,
      raw_share   = last_share + slope_used * years_ahead
    ) %>%
    left_join(bounds_table, by = c("Region", "Fuel_Group")) %>%
    mutate(
      has_cap     = !is.na(ceiling) & ceiling < 100,
      raw_clamped = pmax(coalesce(floor, 0), pmin(coalesce(ceiling, 100), pmax(0.001, raw_share)))
    )
  
  capped <- raw %>% filter(has_cap) %>% mutate(Region_Share = raw_clamped)
  
  uncapped <- raw %>% filter(!has_cap) %>%
    left_join(
      capped %>% group_by(Fuel_Group, Year) %>%
        summarise(Capped_Total = sum(Region_Share), .groups = "drop"),
      by = c("Fuel_Group", "Year")
    ) %>%
    mutate(Capped_Total = coalesce(Capped_Total, 0)) %>%
    group_by(Fuel_Group, Year) %>%
    mutate(Region_Share = pmax(0, 100 - Capped_Total) * raw_clamped / sum(raw_clamped)) %>%
    ungroup()
  
  bind_rows(capped, uncapped) %>%
    select(Fuel_Group, Region, Year, Region_Share) %>%
    left_join(origin_within_region, by = c("Fuel_Group", "Region"), relationship = "many-to-many") %>%
    mutate(
      Origin_Share_of_Region = coalesce(Origin_Share_of_Region, 100),
      Share_exact = Region_Share * Origin_Share_of_Region / 100,
      Share = round(Share_exact, 1),
      Scenario = scenario_name
    ) %>%
    select(Fuel_Group, Region, Origin, Year, Share, Share_exact, Scenario)
}

# ------------------------------------------------------------
# STEP 5: Run both ceiling scenarios
# ------------------------------------------------------------

origin_scenarios_year <- bind_rows(
  build_trajectory("Base",  region_bounds_original),
  build_trajectory("Plus",  region_bounds_original),
  build_trajectory("Minus", region_bounds_original)
)


origin_scenarios_year_conservative <- bind_rows(
  build_trajectory("Base",  region_bounds_conservative),
  build_trajectory("Plus",  region_bounds_conservative),
  build_trajectory("Minus", region_bounds_conservative)
)

# ------------------------------------------------------------
# STEP 6: Validation - China BEV 2025 should match the hand-calculated
# values from slope_lookup (Base ~30.9%, 95% CI ~29.3-33.7%)
# ------------------------------------------------------------

origin_scenarios_year %>%
  filter(Fuel_Group == "BEV", Year == 2025) %>%
  # Aggregate across Origins within each Region
  group_by(Scenario, Region) %>%
  summarise(
    Share_exact = sum(Share_exact, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Now pivot to wide format
  pivot_wider(
    id_cols = Scenario,
    names_from = Region,
    values_from = Share_exact,
    values_fill = 0
  ) %>%
  print()

# ------------------------------------------------------------
# STEP 7: Volume-weighted total origin share (corrects the earlier
# unweighted-average bug that overstated China's speed and understated EU/UK)
# ------------------------------------------------------------

sales_by_fuel_volume <- sales_by_fuel_smmt %>%
  select(Year, Fuel_Group, Total_Sales_Fuel = New_Sales)

make_weighted_origin_table <- function(scenario_data, scenario_filter = "Base") {
  scenario_data %>%
    filter(Scenario == scenario_filter) %>%
    select(Year, Fuel_Group, Region, Share_exact) %>%
    group_by(Year, Fuel_Group, Region) %>%
    summarise(Origin_Share = sum(Share_exact), .groups = "drop") %>%
    left_join(sales_by_fuel_volume, by = c("Year", "Fuel_Group")) %>%
    mutate(
      Vehicles_From_Region = Origin_Share / 100 * Total_Sales_Fuel,
      Vehicles_From_Region = ifelse(is.na(Vehicles_From_Region), 0, Vehicles_From_Region)
    ) %>%
    group_by(Year, Region) %>%
    summarise(Vehicles = sum(Vehicles_From_Region, na.rm = TRUE), .groups = "drop") %>%
    group_by(Year) %>%
    mutate(Share = round(100 * Vehicles / sum(Vehicles), 1)) %>%
    ungroup() %>%
    select(Year, Region, Share) %>%
    pivot_wider(names_from = Region, values_from = Share, values_fill = 0) %>%
    mutate(Total = rowSums(across(where(is.numeric) & !matches("Year")), na.rm = TRUE))
}

origin_shares_weighted_original     <- make_weighted_origin_table(origin_scenarios_year, "Base")
origin_shares_weighted_conservative <- make_weighted_origin_table(origin_scenarios_year_conservative, "Base")

cat("\n=== VOLUME-WEIGHTED TOTAL ORIGIN SHARE - ORIGINAL CEILINGS (China BEV cap = 55%) ===\n")
print(origin_shares_weighted_original, n = Inf)

cat("\n=== VOLUME-WEIGHTED TOTAL ORIGIN SHARE - CONSERVATIVE CEILINGS (China BEV cap = 40%) ===\n")
print(origin_shares_weighted_conservative, n = Inf)

# ------------------------------------------------------------
# STEP 8: Sensitivity diagnostic - how much does EU's fate actually
# depend on the China BEV ceiling assumption?
# ------------------------------------------------------------

eu_sensitivity <- origin_shares_weighted_original %>%
  select(Year, EU_Original = EU) %>%
  left_join(origin_shares_weighted_conservative %>% select(Year, EU_Conservative = EU), by = "Year") %>%
  mutate(Difference = EU_Conservative - EU_Original)

cat("\n=== EU SHARE: ORIGINAL vs CONSERVATIVE CHINA-BEV-CEILING ASSUMPTION ===\n")
print(eu_sensitivity, n = Inf)

# Unconstrained comparison: what EU's OWN trend alone would predict for BEV,
# with no ceiling squeeze at all - shows the gap the ceiling assumption creates
cat("\n=== EU's own BEV trend, unconstrained by any ceiling ===\n")
origin_slopes_gated %>%
  filter(Fuel_Group == "BEV", Region == "EU") %>%
  tidyr::crossing(Year = c(2025, 2030, 2035, 2037)) %>%
  mutate(years_ahead = Year - 2024,
         Unconstrained_EU_BEV_Share = round(last_share + Slope_Base * years_ahead, 1)) %>%
  select(Year, Unconstrained_EU_BEV_Share) %>%
  print()

# ------------------------------------------------------------
# STEP 9: Plot - EU trajectory under both ceiling assumptions
# ------------------------------------------------------------

p_eu_sensitivity <- bind_rows(
  origin_shares_weighted_original %>% select(Year, EU) %>% mutate(Ceiling = "Original (China BEV = 55%)"),
  origin_shares_weighted_conservative %>% select(Year, EU) %>% mutate(Ceiling = "Conservative (China BEV = 40%)")
) %>%
  ggplot(aes(x = Year, y = EU, color = Ceiling)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = seq(2025, 2037, 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title = "EU's Overall Origin Share: Sensitivity to China's Assumed BEV Ceiling",
    subtitle = "Volume-weighted across all fuel types",
    x = "Year", y = "EU Share of New Vehicle Sales (%)", color = "Scenario"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(p_eu_sensitivity)

# ------------------------------------------------------------
# STEP 10: Downstream object needed elsewhere in your pipeline
# (uses the ORIGINAL ceiling scenario / Base case as the primary result)
# ------------------------------------------------------------

origin_sales_distribution <- origin_scenarios_year %>%
  filter(Scenario == "Base") %>%
  select(Year, Fuel_Group, Region, Origin, Origin_Share = Share_exact) %>%
  arrange(Fuel_Group, Year)




# Calculate volume-weighted origin shares
origin_shares_weighted <- origin_scenarios_year %>%
  filter(Scenario == "Base", Year >= 2025, Year <= 2037) %>%
  left_join(sales_by_fuel_volume, by = c("Year", "Fuel_Group")) %>%
  mutate(
    # Convert Share_exact from percentage to proportion
    Share_Proportion = Share_exact / 100,
    # Calculate actual vehicles from this origin-fuel combination
    Vehicles_From_Origin = Share_Proportion * Total_Sales_Fuel,
    # Handle NAs
    Vehicles_From_Origin = ifelse(is.na(Vehicles_From_Origin), 0, Vehicles_From_Origin)
  ) %>%
  group_by(Year, Region) %>%
  summarise(
    Total_Vehicles = sum(Vehicles_From_Origin, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Year) %>%
  mutate(
    Share = 100 * Total_Vehicles / sum(Total_Vehicles, na.rm = TRUE),
    Share = round(Share, 1)
  ) %>%
  ungroup() %>%
  pivot_wider(
    names_from = Region,
    values_from = Share,
    values_fill = 0
  ) %>%
  mutate(Total = rowSums(across(where(is.numeric) & !matches("Year")), na.rm = TRUE))

# Compare old (unweighted) vs new (weighted)
cat("\n=== COMPARISON: UNWEIGHTED VS WEIGHTED ORIGIN SHARES ===\n")
cat("\nUNWEIGHTED (treats all fuel types equally):\n")


cat("\nWEIGHTED (by actual sales volume):\n")
print(origin_shares_weighted, n = Inf)
# Diagnostic 1: Check how much the capped regions are squeezing the pie
capped_share_by_year <- origin_scenarios_year %>%
  filter(Scenario == "Base", Year >= 2025, Year <= 2037) %>%
  left_join(sales_by_fuel_volume, by = c("Year", "Fuel_Group")) %>%
  mutate(
    Share_Proportion = Share_exact / 100,
    Vehicles_From_Origin = Share_Proportion * Total_Sales_Fuel,
    Vehicles_From_Origin = ifelse(is.na(Vehicles_From_Origin), 0, Vehicles_From_Origin)
  ) %>%
  group_by(Year, Fuel_Group) %>%
  mutate(
    Total_Fuel_Sales = sum(Total_Sales_Fuel, na.rm = TRUE),
    Region_Share_Of_Fuel = 100 * Vehicles_From_Origin / Total_Fuel_Sales
  ) %>%
  ungroup() %>%
  # Identify capped regions
  mutate(
    Is_Capped = Region %in% c("China", "Japan", "Korea")
  ) %>%
  group_by(Year, Fuel_Group, Is_Capped) %>%
  summarise(
    Total_Share = sum(Region_Share_Of_Fuel, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = Is_Capped,
    values_from = Total_Share,
    names_prefix = "Capped_"
  ) %>%
  mutate(
    Capped_Total = coalesce(Capped_TRUE, 0),
    Uncapped_Total = coalesce(Capped_FALSE, 0),
    Remaining_Pie = 100 - Capped_Total
  )

cat("\n=== DIAGNOSTIC 1: CAPPED VS UNCAPPED SHARES BY FUEL TYPE ===\n")
print(capped_share_by_year, n = Inf)


# Diagnostic 2: Check UK's historical trends by fuel type
uk_trends <- origin_by_fuel %>%
  filter(Region == "UK", Data_Year %in% 2019:2024) %>%
  group_by(Fuel_Group) %>%
  summarise(
    last_share = Share_Within_Fuel[Data_Year == max(Data_Year)][1],
    slope_pp = if (n() >= 2) coef(lm(Share_Within_Fuel ~ Data_Year))[2] else 0,
    .groups = "drop"
  )

cat("\n=== DIAGNOSTIC 2: UK HISTORICAL TRENDS BY FUEL TYPE ===\n")
print(uk_trends, n = Inf)

# Calculate volume-weighted fuel mix by region
fuel_mix_by_region_weighted <- origin_sales_distribution %>%
  left_join(sales_by_fuel_volume, by = c("Year", "Fuel_Group")) %>%
  mutate(
    Vehicles_From_Region = Origin_Share / 100 * Total_Sales_Fuel,
    # Handle any NAs
    Vehicles_From_Region = ifelse(is.na(Vehicles_From_Region), 0, Vehicles_From_Region)
  ) %>%
  group_by(Year, Region) %>%
  mutate(
    Percent_of_Total = 100 * Vehicles_From_Region / sum(Vehicles_From_Region, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  select(Year, Region, Fuel_Group, Percent_of_Total) %>%
  # FIX: Use a single value for values_fill (not a list)
  group_by(Year, Region, Fuel_Group) %>%
  summarise(
    Percent_of_Total = sum(Percent_of_Total, na.rm = TRUE),
    .groups = "drop"
  )%>%
  pivot_wider(
    names_from = Fuel_Group,
    values_from = Percent_of_Total,
    values_fill = list(Percent_of_Total = 0)
  ) %>%
  mutate(
    Total = rowSums(select(., where(is.numeric), -Year), na.rm = TRUE)
  )
print(fuel_mix_by_region_weighted)
# Check results for China
cat("\n=== VOLUME-WEIGHTED FUEL MIX FOR CHINA (2025-2030) ===\n")
fuel_mix_by_region_weighted %>%
  filter(Region == "China", Year %in% 2025:2037) %>%
  select(Year, BEV, PHEV, HEV, Petrol, Diesel, Total) %>%
  print(n = Inf)


# calculate volume weighted fule by year

origin_sales_distribution %>%
  filter(Year == 2025) %>%
  group_by(Region, Fuel_Group) %>%
  summarise(Origin_Share = sum(Origin_Share, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(
    id_cols = Region,
    names_from = Fuel_Group,
    values_from = Origin_Share,
    values_fill = 0
  ) %>%
  mutate(
    Total = rowSums(across(where(is.numeric)), na.rm = TRUE)
  ) %>%
  print()


data %>%
  filter(Vehicle_Age == 0,Data_Year==2024) %>%
  group_by(
    Region,
    Fuel_Group
  ) %>%
  summarise(
    Reg = sum(Fleet_Count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Fuel_Group) %>%
  mutate(
    Share_Within_Fuel = 100 * Reg / sum(Reg)
  ) %>%
  ungroup()%>%
  select(Region, Fuel_Group, Share_Within_Fuel) %>%
  pivot_wider(
    id_cols = Region,
    names_from = Fuel_Group,
    values_from = Share_Within_Fuel,
    values_fill = 0
  ) %>%
  mutate(
    Total = rowSums(across(where(is.numeric)), na.rm = TRUE))%>%
    print()
  


# ============================================================
# TABLE 4: STATISTICAL TREND QUALITY
# ============================================================

trend_quality_table <- slope_lookup %>%
  filter(Trend_Quality %in% c("Strong", "Moderate")) %>%
  mutate(
    Status = ifelse(Trend_Quality == "Strong", "✅ Strong", "⚠️ Moderate"),
    R_Squared = round(R_Squared, 3),
    Slope_Display = paste0(round(Slope_pp, 2), " pp/yr"),
    CI_Display = paste0(
      round(Last_Value + Slope_Minus, 1), " - ",
      round(Last_Value + Slope_Plus, 1)
    )
  ) %>%
  select(
    Fuel_Group, 
    Region, 
    Status, 
    R_Squared, 
    Slope_Display, 
    Last_Value, 
    CI_Display
  ) %>%
  arrange(Fuel_Group, desc(R_Squared))

cat("\n=== TABLE 4: STATISTICAL TREND QUALITY ===\n")
print(trend_quality_table, n = Inf)
#-----------------------------
# additional analysis for paper 
#----------------------------

# Extract and format origin shares for new vehicles
origin_shares_table <- origin_scenarios_year %>%
  filter(Scenario == "Base", Year >= 2025, Year <= 2037) %>%
  group_by(Year, Region) %>%
  summarise(Share = sum(Share_exact, na.rm = TRUE), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(
    Share = 100 * Share / sum(Share),  # Normalize to 100% per year
    Share = round(Share, 1)
  ) %>%
  ungroup() %>%
  pivot_wider(
    names_from = Region,
    values_from = Share,
    values_fill = 0
  ) %>%
  mutate(Total = rowSums(across(where(is.numeric) & !matches("Year")), na.rm = TRUE))

# Print the table
print(origin_shares_table, n = Inf)



# Fuel-specific origin shares for 2030
fuel_origin_2030 <- origin_scenarios_year %>%
  filter(Scenario == "Base", Year == 2030) %>%
  group_by(Fuel_Group, Region) %>%
  summarise(Share_exact = sum(Share_exact, na.rm = TRUE), .groups = "drop") %>%  # Aggregate duplicates
  pivot_wider(
    names_from = Region,
    values_from = Share_exact,
    values_fill = 0
  ) %>%
  mutate(Total = round(rowSums(across(where(is.numeric))), 1))

print(fuel_origin_2030, n = Inf)



# Extract China BEV share across scenarios
china_bev_scenarios <- origin_scenarios_year %>%
  filter(Fuel_Group == "BEV", Region == "China", Year >= 2025, Year <= 2037) %>%
  select(Year, Scenario, Share_exact) %>%
  pivot_wider(
    names_from = Scenario,
    values_from = Share_exact
  )

print(china_bev_scenarios, n = Inf)


# Impact on all regions in 2030
bev_scenario_2030 <- origin_scenarios_year %>%
  filter(Fuel_Group == "BEV", Year == 2030) %>%
  group_by(Scenario, Region) %>%
  summarise(Share = sum(Share, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(
    names_from = Scenario,
    values_from = Share,
    values_fill = 0
  ) %>%
  mutate(
    Change_Plus = Plus - Base,
    Change_Minus = Minus - Base
  )

print(bev_scenario_2030)

#------------------------------------------------
# Visualization: Compare unweighted vs weighted
#------------------------------------------------

# Calculate the change from 2025 to 2037 for key regions (FIXED)
# First, aggregate by Year and Region properly
changes <- origin_shares_weighted %>%
  # Pivot to long format first
  pivot_longer(
    cols = c(China, EU, UK, Japan, Korea, Other, USA),
    names_to = "Region",
    values_to = "Share"
  ) %>%
  # Aggregate by Year and Region (summing across fuel groups)
  group_by(Year, Region) %>%
  summarise(
    Share = sum(Share, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Filter to years we want
  filter(Year %in% c(2025, 2037)) %>%
  # Pivot wider to get 2025 and 2037 as columns
  pivot_wider(
    id_cols = Region,
    names_from = Year,
    values_from = Share,
    values_fill = 0
  ) %>%
  # Calculate changes
  mutate(
    Change = `2037` - `2025`,
    Pct_Change = ifelse(`2025` != 0, 100 * Change / `2025`, NA)
  )

cat("\n=== CHANGES 2025 → 2037 (WEIGHTED) ===\n")
print(changes, n = Inf)

# Now create the clean summary table (aggregated by region)
origin_shares_summary <- origin_shares_weighted %>%
  pivot_longer(
    cols = c(China, EU, UK, Japan, Korea, Other, USA),
    names_to = "Region",
    values_to = "Share"
  ) %>%
  group_by(Year, Region) %>%
  summarise(
    Share = sum(Share, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    id_cols = Year,
    names_from = Region,
    values_from = Share,
    values_fill = 0
  ) %>%
  mutate(Total = rowSums(across(where(is.numeric) & !matches("Year")), na.rm = TRUE))

cat("\n=== CLEAN ORIGIN SHARES SUMMARY (WEIGHTED, AGGREGATED BY REGION) ===\n")
print(origin_shares_summary, n = Inf)

# Calculate changes from the summary
changes_summary <- origin_shares_summary %>%
  filter(Year %in% c(2025, 2037)) %>%
  pivot_longer(
    cols = c(China, EU, UK, Japan, Korea),
    names_to = "Region",
    values_to = "Share"
  ) %>%
  pivot_wider(
    id_cols = Region,
    names_from = Year,
    values_from = Share,
    values_fill = 0
  ) %>%
  mutate(
    Change = `2037` - `2025`,
    Pct_Change = ifelse(`2025` != 0, 100 * Change / `2025`, NA)
  )

cat("\n=== CHANGES 2025 → 2037 (FROM SUMMARY) ===\n")
print(changes_summary, n = Inf)

# Now the clean comparison visualization
comparison_data_clean <- bind_rows(
  # Unweighted (old, buggy)
  origin_shares_table %>%
    select(Year, China, EU, UK, Japan, Korea) %>%
    pivot_longer(cols = c(China, EU, UK, Japan, Korea),
                 names_to = "Region",
                 values_to = "Share") %>%
    mutate(Type = "Unweighted"),
  # Weighted (new, corrected)
  origin_shares_summary %>%
    select(Year, China, EU, UK, Japan, Korea) %>%
    pivot_longer(cols = c(China, EU, UK, Japan, Korea),
                 names_to = "Region",
                 values_to = "Share") %>%
    mutate(Type = "Weighted")
)

# Method 1: Filter the comparison_data_clean correctly
weighted_data <- comparison_data_clean %>%
  filter(Type == "Weighted")
print(weighted_data,n=Inf)



# Plot comparison
p_comparison_clean <- comparison_data_clean %>%
  ggplot(aes(x = Year, y = Share, color = Region, linetype = Type)) +
  geom_line(size = 1.2) +
  facet_wrap(~Type, ncol = 2) +
  scale_color_manual(values = c(
    "China" = "#D62728",
    "EU" = "#1F77B4",
    "UK" = "#FF7F0E",
    "Japan" = "#2CA02C",
    "Korea" = "#9467BD"
  )) +
  scale_x_continuous(breaks = seq(2025, 2037, 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 80)) +
  labs(
    title = "Origin Share Evolution: Unweighted vs Volume-Weighted",
    subtitle = "Weighted approach accounts for declining fuel types (Petrol/Diesel)",
    x = "Year",
    y = "Share of New Vehicle Sales (%)",
    color = "Region",
    linetype = "Calculation Method"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold", size = 11)
  )

print(p_comparison_clean)



# ============================================================
# PLOT: WEIGHTED ORIGIN SHARE EVOLUTION (ONLY)
# ============================================================

p_weighted_only <- weighted_data %>%
  ggplot(aes(x = Year, y = Share, color = Region)) +
  geom_line(size = 1.2, linetype = "dashed") +
  geom_point(size = 2) +
 geom_vline(xintercept = 2030, linetype = "dashed", alpha = 0.5) +
  scale_color_manual(values = c(
    "China" = "#D62728",
    "EU" = "#1F77B4",
    "UK" = "#FF7F0E",
    "Japan" = "#2CA02C",
    "Korea" = "#9467BD"
  )) +
  scale_x_continuous(breaks = seq(2025, 2037, 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 80)) +
  labs(
   # title = "Origin Share Evolution (Volume-Weighted)",
    #subtitle = "China rises from 11.3% (2025) to 55% (2035), EU declines from 63.7% to 23.1%",
    x = "Year",
    y = "Share of New Vehicle Sales (%)",
    color = "Region"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold")
  )

print(p_weighted_only)



# Paper-ready table (selected years)
paper_table <- origin_shares_summary %>%
  filter(Year %in% c(2025, 2030, 2035, 2037)) %>%
  select(Year, China, EU, UK, Japan, Korea, Total) %>%
  mutate(across(where(is.numeric), ~ round(., 1)))

cat("\n=== PAPER-READY TABLE (SELECTED YEARS) ===\n")
print(paper_table, n = Inf)

# Create a LaTeX-ready table (for your paper)
library(knitr)
library(kableExtra)

# kable(paper_table, format = "latex", booktabs = TRUE, 
#       caption = "Volume-Weighted Origin Shares of New Vehicle Sales (Base Scenario)") %>%
#   kable_styling(latex_options = c("striped", "hold_position"))

# Compare weighted vs unweighted at key years
comparison_table <- origin_shares_summary %>%
  filter(Year %in% c(2025, 2030, 2035, 2037)) %>%
  select(Year, China_W = China, EU_W = EU, UK_W = UK, Japan_W = Japan, Korea_W = Korea) %>%
  left_join(
    origin_shares_table %>%
      filter(Year %in% c(2025, 2030, 2035, 2037)) %>%
      select(Year, China_U = China, EU_U = EU, UK_U = UK, Japan_U = Japan, Korea_U = Korea),
    by = "Year"
  ) %>%
  mutate(
    China_Diff = China_W - China_U,
    EU_Diff = EU_W - EU_U,
    UK_Diff = UK_W - UK_U
  )

cat("\n=== COMPARISON: WEIGHTED VS UNWEIGHTED AT KEY YEARS ===\n")
print(comparison_table, n = Inf)

# Final diagnostic: Check what's actually happening with fuel types
cat("\n=== DIAGNOSTIC: FUEL TYPE SALES VOLUMES OVER TIME ===\n")
sales_by_fuel_volume %>%
  filter(Year %in% 2025:2030) %>%
  pivot_wider(
    id_cols = Year,
    names_from = Fuel_Group,
    values_from = Total_Sales_Fuel
  ) %>%
  print(n = Inf)

# Check which fuel types are dominating in 2030
fuel_volume_2030 <- sales_by_fuel_volume %>%
  filter(Year == 2030) %>%
  mutate(Share_of_Total = 100 * Total_Sales_Fuel / sum(Total_Sales_Fuel))

cat("\n=== FUEL TYPE SHARES IN 2030 ===\n")
print(fuel_volume_2030, n = Inf)

# Create a combined visualization showing the mechanism
library(ggplot2)
library(patchwork)
library(tidyr)

# Plot 1: Fuel mix evolution
fuel_mix_plot <- sales_by_fuel_volume %>%
  filter(Year >= 2025, Year <= 2037) %>%
  group_by(Year) %>%
  mutate(Share = 100 * Total_Sales_Fuel / sum(Total_Sales_Fuel)) %>%
  ggplot(aes(x = Year, y = Share, fill = Fuel_Group)) +
  geom_area(alpha = 0.8) +
  scale_fill_manual(values = c(
    "BEV" = "#2CA02C",
    "PHEV" = "#FFD700",
    "HEV" = "#FF7F0E",
    "Petrol" = "#D62728",
    "Diesel" = "#9467BD"
  )) +
  scale_x_continuous(breaks = seq(2025, 2037, 2)) +
  labs(
    title = "A) Fuel Mix Evolution",
    x = "Year",
    y = "Share of New Sales (%)",
    fill = "Fuel Type"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )
print(fuel_mix_plot)
# Plot 2: Origin shares (weighted)
origin_plot <- origin_shares_summary %>%
  select(Year, China, EU, UK, Japan, Korea) %>%
  pivot_longer(cols = c(China, EU, UK, Japan, Korea),
               names_to = "Region",
               values_to = "Share") %>%
  ggplot(aes(x = Year, y = Share, color = Region)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2030, linetype = "dashed", alpha = 0.5) +
  scale_color_manual(values = c(
    "China" = "#D62728",
    "EU" = "#1F77B4",
    "UK" = "#FF7F0E",
    "Japan" = "#2CA02C",
    "Korea" = "#9467BD"
  )) +
  scale_x_continuous(breaks = seq(2025, 2037, 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 80)) +
  labs(
    title = "B) Origin Share Evolution (Volume-Weighted)",
    x = "Year",
    y = "Share of New Sales (%)",
    color = "Region"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )
print(origin_plot)
# Combine plots
combined_plot <- fuel_mix_plot / origin_plot +
  plot_annotation(
    title = "The Mechanism: BEV Dominance Drives Origin Share Shifts",
    subtitle = "As BEV reaches 80% of sales by 2030, China's BEV production advantage increases its total share",
    theme = theme(plot.title = element_text(face = "bold", size = 14))
  )

print(combined_plot)


#---------------------------------------------------------------------------------

# ============================================
# UPDATED FIGURE 1: Regional Origin Share Evolution
# ============================================
library(ggplot2)
library(tidyr)

p_origin_evolution <- origin_shares_summary %>%
  select(Year, China, EU, UK, Japan, Korea) %>%
  pivot_longer(cols = c(China, EU, UK, Japan, Korea),
               names_to = "Region",
               values_to = "Share") %>%
  mutate(
    Region = factor(Region, levels = c("EU", "China", "UK", "Korea", "Japan"))
  ) %>%
  ggplot(aes(x = Year, y = Share, color = Region, group = Region)) +
  geom_line(size = 1.2) +
  geom_point(size = 2.5) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "gray50", alpha = 0.5) +
  scale_color_manual(values = c(
    "EU" = "#1F77B4",
    "China" = "#D62728",
    "UK" = "#FF7F0E",
    "Korea" = "#9467BD",
    "Japan" = "#2CA02C"
  )) +
  scale_x_continuous(breaks = seq(2025, 2037, 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), 
                     breaks = seq(0, 80, 10)) +
  labs(
    title = "Regional Origin Share Evolution (2025-2037)",
    subtitle = "Base Scenario: EU declines from 61.2% to 54.1%, China grows from 9.1% to 16.4%",
    x = "Year",
    y = "Share of New Vehicle Sales (%)",
    color = "Manufacturing Region"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold")
  )

print(p_origin_evolution)



# ============================================
# UPDATED FIGURE 2: Fuel-Specific Origin Shares
# ============================================


# Create fuel-origin shares for 2030 using WEIGHTED data
fuel_origin_2030_weighted <- origin_scenarios_year %>%
  filter(Scenario == "Base", Year == 2030) %>%
  group_by(Fuel_Group, Region) %>%
  summarise(Share = round(sum(Share_exact, na.rm = TRUE), 1), .groups = "drop") %>%
  pivot_wider(
    names_from = Region,
    values_from = Share,
    values_fill = 0
  )

# Also calculate the fuel mix for context
fuel_mix_2030 <- sales_by_fuel_volume %>%
  filter(Year == 2030) %>%
  mutate(
    Fuel_Share = 100 * Total_Sales_Fuel / sum(Total_Sales_Fuel),
    Fuel_Label = paste0(Fuel_Group, " (", round(Fuel_Share, 0), "%)")
  )

print("Fuel mix in 2030:")
print(fuel_mix_2030)

p_fuel_origin_updated <- fuel_origin_2030_weighted %>%
  select(Fuel_Group, China, EU, UK, Japan, Korea) %>%
  pivot_longer(cols = c(China, EU, UK, Japan, Korea),
               names_to = "Region",
               values_to = "Share") %>%
  mutate(
    Region = factor(Region, levels = c("EU", "China", "UK", "Japan", "Korea")),
    Fuel_Group = factor(Fuel_Group, levels = c("BEV", "PHEV", "HEV", "Diesel", "Petrol"))
  ) %>%
  ggplot(aes(x = Fuel_Group, y = Share, fill = Region)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9), width = 0.7) +
  geom_text(aes(label = ifelse(Share > 5, paste0(round(Share, 1), "%"), "")),
            position = position_dodge(width = 0.9), 
            vjust = -0.5, size = 3) +
  scale_fill_manual(values = c(
    "EU" = "#1F77B4",
    "China" = "#D62728",
    "UK" = "#FF7F0E",
    "Japan" = "#2CA02C",
    "Korea" = "#9467BD"
  )) +
  scale_y_continuous(limits = c(0, 80), breaks = seq(0, 80, 20)) +
  labs(
    title = "Fuel-Specific Origin Shares (2030) - Volume Weighted",
    subtitle = paste0(
      "BEV: China ", round(fuel_origin_2030_weighted$China[fuel_origin_2030_weighted$Fuel_Group=="BEV"], 1), 
      "%, EU ", round(fuel_origin_2030_weighted$EU[fuel_origin_2030_weighted$Fuel_Group=="BEV"], 1), "% | ",
      "BEV = 80% of sales"
    ),
    x = "Fuel Type",
    y = "Share of New Vehicle Sales (%)",
    fill = "Manufacturing Region"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank()
  )

print(p_fuel_origin_updated)

# ============================================
# FIGURE 3: China BEV Sensitivity (Keep as-is, but verify data)
# ============================================

p_china_sensitivity <- china_bev_scenarios %>%
  pivot_longer(cols = c(Base, Plus, Minus),
               names_to = "Scenario",
               values_to = "Share") %>%
  mutate(
    Scenario = factor(Scenario, levels = c("Base", "Plus", "Minus"))
  ) %>%
  ggplot(aes(x = Year, y = Share, color = Scenario, group = Scenario)) +
  geom_line(size = 1.5) +
  geom_point(size = 3) +
  # FIX: Use geom_ribbon with correct aesthetics
  geom_ribbon(
    data = china_bev_scenarios %>%
      mutate(
        Range_Max = pmax(Base, Plus, Minus),
        Range_Min = pmin(Base, Plus, Minus)
      ),
    aes(x = Year, ymin = Range_Min, ymax = Range_Max),  # <-- FIX HERE
    fill = "grey70", alpha = 0.3,
    inherit.aes = FALSE
  ) +
  scale_color_manual(values = c(
    "Base" = "#2E86AB",
    "Plus" = "#E41A1C",
    "Minus" = "#4DAF4A"
  )) +
  scale_x_continuous(breaks = seq(2025, 2037, 2)) +
  scale_y_continuous(limits = c(25, 55), breaks = seq(25, 55, 5)) +
  labs(
    title = "China BEV Share: Sensitivity Analysis",
    subtitle = "Base: 37.4% in 2030 | Plus: 40.4% | Minus: 33.7%",
    x = "Year",
    y = "China's Share of BEV New Sales (%)",
    color = "Scenario"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold")
  )

print(p_china_sensitivity)


# ============================================
# NEW FIGURE 4: Combined Mechanism Figure
# ============================================

# Show the relationship between fuel mix and origin shares
library(patchwork)

# Fuel mix evolution
fuel_mix_plot <- sales_by_fuel_volume %>%
  filter(Year >= 2025, Year <= 2037) %>%
  group_by(Year) %>%
  mutate(Share = 100 * Total_Sales_Fuel / sum(Total_Sales_Fuel)) %>%
  ggplot(aes(x = Year, y = Share, fill = Fuel_Group)) +
  geom_area(alpha = 0.8) +
  scale_fill_manual(values = c(
    "BEV" = "#2CA02C",
    "PHEV" = "#FFD700",
    "HEV" = "#FF7F0E",
    "Petrol" = "#D62728",
    "Diesel" = "#9467BD"
  )) +
  scale_x_continuous(breaks = seq(2025, 2037, 2)) +
  labs(
    title = "A) Fuel Mix Evolution (New Sales)",
    x = "Year",
    y = "Share of Sales (%)",
    fill = "Fuel Type"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

# Origin shares evolution
origin_plot <- origin_shares_summary %>%
  select(Year, China, EU, UK, Japan, Korea) %>%
  pivot_longer(cols = c(China, EU, UK, Japan, Korea),
               names_to = "Region",
               values_to = "Share") %>%
  ggplot(aes(x = Year, y = Share, color = Region)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2030, linetype = "dashed", alpha = 0.5) +
  scale_color_manual(values = c(
    "China" = "#D62728",
    "EU" = "#1F77B4",
    "UK" = "#FF7F0E",
    "Japan" = "#2CA02C",
    "Korea" = "#9467BD"
  )) +
  scale_x_continuous(breaks = seq(2025, 2037, 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 80)) +
  labs(
    title = "B) Origin Share Evolution (Volume-Weighted)",
    x = "Year",
    y = "Share of Sales (%)",
    color = "Region"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

# Combined figure
combined_mechanism <- fuel_mix_plot / origin_plot +
  plot_annotation(
    title = "The Mechanism: BEV Dominance Drives Origin Share Shifts",
    subtitle = "As BEV reaches 80% of sales by 2030, China's BEV production advantage increases its total share",
    theme = theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 11)
    )
  )

print(combined_mechanism)


# ============================================================
# SUMMARY TABLES FOR PAPER DISCUSSION
# ============================================================

# 1. BEV SHARES BY REGION AND SCENARIO (2025, 2030, 2035, 2037)
cat("========================================\n")
cat("TABLE 1: BEV SHARES BY REGION AND SCENARIO\n")
cat("========================================\n")

bev_summary <- origin_scenarios_year %>%
  filter(Fuel_Group == "BEV") %>%
  group_by(Scenario, Year, Region) %>%
  summarise(Share = sum(Share_exact, na.rm = TRUE), .groups = "drop") %>%
  filter(Year %in% c(2025, 2030, 2035, 2037)) %>%
  pivot_wider(
    id_cols = c(Scenario, Year),
    names_from = Region,
    values_from = Share,
    values_fill = 0
  ) %>%
  arrange(Scenario, Year)

print(bev_summary, n = Inf)

# 2. KEY FINDINGS: CHINA BEV
cat("\n========================================\n")
cat("KEY FINDING 1: CHINA BEV SHARE\n")
cat("========================================\n")

china_bev <- origin_scenarios_year %>%
  filter(Fuel_Group == "BEV", Region == "China") %>%
  group_by(Scenario, Year) %>%
  summarise(Share = sum(Share_exact, na.rm = TRUE), .groups = "drop") %>%
  filter(Year %in% c(2024, 2025, 2030, 2035, 2037))

print(china_bev, n = Inf)

# 3. KEY FINDINGS: EU BEV
cat("\n========================================\n")
cat("KEY FINDING 2: EU BEV SHARE\n")
cat("========================================\n")

eu_bev <- origin_scenarios_year %>%
  filter(Fuel_Group == "BEV", Region == "EU") %>%
  group_by(Scenario, Year) %>%
  summarise(Share = sum(Share_exact, na.rm = TRUE), .groups = "drop") %>%
  filter(Year %in% c(2024, 2025, 2030, 2035, 2037))

print(eu_bev, n = Inf)

# 4. KEY FINDINGS: UK BEV
cat("\n========================================\n")
cat("KEY FINDING 3: UK BEV SHARE\n")
cat("========================================\n")

uk_bev <- origin_scenarios_year %>%
  filter(Fuel_Group == "BEV", Region == "UK") %>%
  group_by(Scenario, Year) %>%
  summarise(Share = sum(Share_exact, na.rm = TRUE), .groups = "drop") %>%
  filter(Year %in% c(2024, 2025, 2030, 2035, 2037))

print(uk_bev, n = Inf)

# 5. TOTAL ORIGIN SHARES (VOLUME-WEIGHTED) BY YEAR
cat("\n========================================\n")
cat("TABLE 2: VOLUME-WEIGHTED ORIGIN SHARES (BASE SCENARIO)\n")
cat("========================================\n")

print(origin_shares_weighted_original, n = Inf)

# 6. EU SENSITIVITY: ORIGINAL VS CONSERVATIVE CEILING
cat("\n========================================\n")
cat("TABLE 3: EU SENSITIVITY TO CHINA BEV CEILING\n")
cat("========================================\n")

print(eu_sensitivity, n = Inf)

# 7. CHANGES 2025 TO 2037 (BASE SCENARIO)
cat("\n========================================\n")
cat("TABLE 4: CHANGES 2025 → 2037 (BASE SCENARIO)\n")
cat("========================================\n")

changes_2025_2037 <- origin_shares_weighted_original %>%
  filter(Year %in% c(2025, 2037)) %>%
  pivot_longer(cols = c(China, EU, UK, Japan, Korea, USA),
               names_to = "Region",
               values_to = "Share") %>%
  pivot_wider(id_cols = Region, names_from = Year, values_from = Share) %>%
  mutate(
    Change = `2037` - `2025`,
    Pct_Change = round(100 * Change / `2025`, 1)
  ) %>%
  arrange(desc(Change))

print(changes_2025_2037, n = Inf)

# 8. STATISTICAL TREND QUALITY SUMMARY
cat("\n========================================\n")
cat("TABLE 5: TREND QUALITY SUMMARY\n")
cat("========================================\n")

trend_quality_summary <- slope_lookup %>%
  group_by(Trend_Quality) %>%
  summarise(
    Count = n(),
    Examples = paste(paste(Fuel_Group, Region, sep="-"), collapse=", ")
  ) %>%
  arrange(desc(Count))

print(trend_quality_summary, n = Inf)


# Exact crossover year for China overtaking EU in BEV share
china_eu_crossover <- origin_scenarios_year %>%
  filter(Fuel_Group == "BEV", Region %in% c("China", "EU")) %>%
  group_by(Scenario, Year, Region) %>%
  summarise(Share = sum(Share_exact, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Region, values_from = Share) %>%
  mutate(China_Leads = China > EU) %>%
  group_by(Scenario) %>%
  filter(China_Leads) %>%
  slice_min(Year, n = 1) %>%
  select(Scenario, Year, China, EU)

cat("\n=== CHINA OVERTAKES EU IN BEV SHARE ===\n")
print(china_eu_crossover)



# Extend feasibility check to ALL fuel types
capped_total_check_all <- origin_slopes_gated %>%
  tidyr::crossing(Year = proj_years) %>%
  mutate(
    years_ahead = Year - 2024,
    raw_share = last_share + Slope_Base * years_ahead
  ) %>%
  left_join(region_bounds_original, by = c("Region", "Fuel_Group")) %>%
  mutate(
    has_cap     = !is.na(ceiling) & ceiling < 100,
    raw_clamped = pmax(coalesce(floor, 0), pmin(coalesce(ceiling, 100), pmax(0.001, raw_share)))
  ) %>%
  filter(has_cap) %>%
  group_by(Fuel_Group, Year) %>%
  summarise(Capped_Total = sum(raw_clamped), .groups = "drop") %>%
  filter(Capped_Total > 100)

cat("\n=== CAPPED TOTAL CHECK (ALL FUEL TYPES) ===\n")
cat("Should be zero rows:\n")
print(capped_total_check_all, n = Inf)


# Determine whether each region-fuel combination is trend-driven or assumption-driven
binding_constraint_table <- origin_slopes_gated %>%
  tidyr::crossing(Year = proj_years) %>%
  mutate(
    years_ahead = Year - 2024,
    raw_share = last_share + Slope_Base * years_ahead
  ) %>%
  left_join(region_bounds_original, by = c("Region", "Fuel_Group")) %>%
  mutate(
    raw_clamped = pmax(coalesce(floor, 0), pmin(coalesce(ceiling, 100), pmax(0.001, raw_share))),
    Binding = case_when(
      !is.na(ceiling) & raw_clamped >= ceiling - 0.05 ~ "At ceiling (assumption-driven)",
      raw_share <= 0.01                                ~ "At zero floor (assumption-driven)",
      TRUE                                              ~ "Trend-driven"
    )
  ) %>%
  filter(Fuel_Group == "BEV", Year %in% c(2025, 2030, 2035, 2037))
  

binding_table_wide <- binding_constraint_table %>%
 # select(Scenario = "Base", Region, Year, Binding)%>%
  pivot_wider(names_from = Year, values_from = Binding) %>%
  arrange(Region)

cat("\n=== BINDING CONSTRAINT TABLE (BEV) ===\n")
print(binding_table_wide, n = Inf)



# Extend Table 2 to Plus and Minus scenarios
origin_shares_weighted_all_scenarios <- origin_scenarios_year %>%
  left_join(sales_by_fuel_volume, by = c("Year", "Fuel_Group")) %>%
  mutate(
    Vehicles = Share_exact / 100 * Total_Sales_Fuel,
    Vehicles = ifelse(is.na(Vehicles), 0, Vehicles)
  ) %>%
  group_by(Scenario, Year, Region) %>%
  summarise(Vehicles = sum(Vehicles, na.rm = TRUE), .groups = "drop") %>%
  group_by(Scenario, Year) %>%
  mutate(Share = round(100 * Vehicles / sum(Vehicles), 1)) %>%
  ungroup() %>%
  select(Scenario, Year, Region, Share) %>%
  pivot_wider(names_from = Region, values_from = Share, values_fill = 0) %>%
  mutate(Total = rowSums(across(where(is.numeric) & !matches("Year")), na.rm = TRUE)) %>%
  filter(Year %in% 2025:2037) %>%
  arrange(Scenario, Year)

cat("\n=== TABLE: VOLUME-WEIGHTED ORIGIN SHARES (ALL SCENARIOS) ===\n")
print(origin_shares_weighted_all_scenarios, n = Inf)



# Test sensitivity to a UK BEV floor (2%)
region_bounds_ukfloor <- region_bounds_original %>%
  mutate(floor = ifelse(Region == "UK" & Fuel_Group == "BEV", 2, floor))

# Rebuild with UK floor
origin_scenarios_ukfloor <- bind_rows(
  build_trajectory("Base", region_bounds_ukfloor),
  build_trajectory("Plus", region_bounds_ukfloor),
  build_trajectory("Minus", region_bounds_ukfloor)
)

# Compare UK BEV with and without floor
uk_comparison <- bind_rows(
  origin_scenarios_year %>%
    filter(Fuel_Group == "BEV", Region == "UK", Scenario == "Base") %>%
    group_by(Year) %>%
    summarise(Share = sum(Share_exact, na.rm = TRUE)) %>%
    mutate(Scenario = "No Floor"),
  origin_scenarios_ukfloor %>%
    filter(Fuel_Group == "BEV", Region == "UK", Scenario == "Base") %>%
    group_by(Year) %>%
    summarise(Share = sum(Share_exact, na.rm = TRUE)) %>%
    mutate(Scenario = "With 2% Floor")
) %>%
  pivot_wider(names_from = Scenario, values_from = Share) %>%
  filter(Year %in% c(2025, 2030, 2035, 2037))

cat("\n=== UK BEV FLOOR SENSITIVITY ===\n")
print(uk_comparison, n = Inf)

# Check if China/EU move materially
china_eu_ukfloor <- origin_scenarios_ukfloor %>%
  filter(Fuel_Group == "BEV", Region %in% c("China", "EU"), Scenario == "Base") %>%
  group_by(Year, Region) %>%
  summarise(Share = sum(Share_exact, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Region, values_from = Share) %>%
  filter(Year %in% c(2025, 2030, 2035, 2037))

cat("\n=== CHINA/EU WITH UK FLOOR ===\n")
print(china_eu_ukfloor, n = Inf)


# ============================================================
# FIXED: Scenario Comparison Plot (China and EU)
# ============================================================

# First, convert from wide to long format
scenario_comparison_data <- origin_shares_weighted_all_scenarios %>%
  select(Scenario, Year, China, EU) %>%
  pivot_longer(
    cols = c(China, EU),
    names_to = "Region",
    values_to = "Share"
  )

# Now create the plot
scenario_comparison <- scenario_comparison_data %>%
  ggplot(aes(x = Year, y = Share, color = Scenario, linetype = Region)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  scale_color_manual(values = c("Base" = "#2E86AB", "Plus" = "#E41A1C", "Minus" = "#4DAF4A")) +
  scale_linetype_manual(values = c("China" = "solid", "EU" = "dashed")) +
  scale_x_continuous(breaks = seq(2025, 2037, 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 70)) +
  labs(
   # title = "Scenario Comparison: China and EU Origin Shares",
    #subtitle = "Solid = China, Dashed = EU",
    x = "Year",
    y = "Share of New Vehicle Sales (%)",
    color = "Scenario",
    linetype = "Region"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.key.size = unit(1, "cm"),  # Increase legend box size
    legend.key.width = unit(2, "cm"),   # Increase legend line width
    plot.title = element_text(face = "bold", size = 14)
  )+
  guides(
    linetype = guide_legend(override.aes = list(size = 2))  # Override legend line size
  )

print(scenario_comparison)



#=========================================================================================================================
#=========================================================================================================================

# Create explanation with visualizations
library(ggplot2)

# Plot 1: Show the discontinuity
p1 <- ggplot(fleet_targets, aes(x = Year)) +
  geom_line(aes(y = Predefined_Sales/1e6, color = "Model Sales"), size = 1.2) +
  geom_point(aes(y = Predefined_Sales/1e6), size = 2) +
  geom_line(data = smmt_sales_forecast, aes(x = Year, y = Total_Sales/1e6, color = "SMMT Forecast"), 
            linetype = "dashed", size = 1) +
  scale_y_continuous(labels = scales::comma_format(suffix = "M")) +
  labs(
    title = "Sales Projections: Model vs SMMT Forecast",
    subtitle = "Note the 2025 discontinuity",
    x = "Year", y = "New Vehicle Sales (millions)",
    color = "Scenario"
  ) +
  theme_minimal()

print(p1)

# Plot 2: Show the relationship with target growth
p2 <- ggplot(fleet_targets, aes(x = Year)) +
  geom_line(aes(y = Target_Growth/1e3, color = "Target Growth (thousands)"), size = 1) +
  geom_line(aes(y = Predefined_Sales/1e3, color = "New Sales (thousands)"), size = 1.2) +
  labs(
    title = "Sales vs Target Fleet Growth",
    subtitle = "Sales should roughly track target growth",
    x = "Year", y = "Thousands of Vehicles",
    color = "Metric"
  ) +
  theme_minimal()

print(p2)

#--------------------------------------------------
# Run sensitivity analysis for different max ages
# Using your existing project_fleet function
#--------------------------------------------------

# Modified sensitivity analysis function
sensitivity_analysis <- function(max_age) {
  
  cat("\n=== RUNNING SENSITIVITY FOR MAX AGE =", max_age, "===\n")
  
  # Filter data for this sensitivity run
  fleet_base <- fleet_2024_complete %>% filter(Vehicle_Age <= max_age)
  retire_rates <- retirement_avg %>%
    ungroup() %>%
    filter(Vehicle_Age <= max_age)
  
  # CRITICAL FIX: Recalculate base fleet for this scenario
  fleet_base_total <- sum(fleet_base$Fleet_Count)
  
  # Recalculate natcop_targets for this scenario
  natcop_targets_scenario <- inflow_unique %>%
    mutate(
      Target_Fleet = fleet_base_total * Cumulative_Growth
    ) %>%
    select(Year, Target_Fleet, Annual_Growth_Rate, Core_Model)
  
  # Run projection with scenario-specific targets
  results_temp <- project_fleet(
    base_fleet = fleet_base,
    retirement_rates = retire_rates,
    fuel_shares = fuel_shares_complete,
    natcop_targets = natcop_targets_scenario,
    engine_sales_distribution = engine_sales_distribution  # ← ADD THIS LINE
  )
  
  # Extract sales
  sales_temp <- bind_rows(results_temp$fleet) %>%
    filter(Vehicle_Age == 0) %>%
    group_by(Year) %>%
    summarise(Sales = sum(Fleet), .groups = "drop") %>%
    mutate(Max_Age = max_age)
  
  return(list(
    sales = sales_temp,
    results = results_temp
  ))
}
# Run for different age cutoffs
ages_to_test <- c(25, 30, 35)
sensitivity_results_list <- list()

for(age in ages_to_test) {
  sensitivity_results_list[[as.character(age)]] <- sensitivity_analysis(age)
}

# Combine sales results
sensitivity_sales <- bind_rows(
  lapply(sensitivity_results_list, function(x) x$sales)
)

# Combine accounting results
sensitivity_accounting <- bind_rows(
  lapply(sensitivity_results_list, function(x) x$accounting)
)

#--------------------------------------------------
# VISUALIZE RESULTS
#--------------------------------------------------

# Plot 1: Sales comparison by max age
library(ggplot2)

p1 <- ggplot(sensitivity_sales, aes(x = Year, y = Sales/1e6, color = factor(Max_Age))) +
  geom_line(size = 1.2) +
  geom_point(data = subset(sensitivity_sales, Year == 2025), size = 3) +
  scale_y_continuous(labels = scales::comma_format(suffix = "M")) +
  labs(
    title = "Sensitivity Analysis: Impact of Maximum Age Assumption",
    subtitle = "Testing age cut-offs at 25, 30, and 35 years",
    x = "Year",
    y = "New Vehicle Sales (millions)",
    color = "Max Age"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(p1)

# Plot 2: Show as percentage difference from baseline (age 30)
baseline_sales <- sensitivity_sales %>%
  filter(Max_Age == 30) %>%
  select(Year, Baseline_Sales = Sales)

p2 <- sensitivity_sales %>%
  left_join(baseline_sales, by = "Year") %>%
  mutate(Pct_Difference = (Sales - Baseline_Sales) / Baseline_Sales * 100) %>%
  ggplot(aes(x = Year, y = Pct_Difference, color = factor(Max_Age))) +
  geom_line(size = 1.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title = "Percentage Difference from Baseline (Max Age = 30)",
    x = "Year",
    y = "Percentage Difference",
    color = "Max Age"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(p2)

#--------------------------------------------------
# SUMMARY TABLE
#--------------------------------------------------

# Create summary table for key years
key_years <- c(2025, 2030, 2035, 2037)

sensitivity_summary <- sensitivity_sales %>%
  filter(Year %in% key_years) %>%
  pivot_wider(
    id_cols = Year,
    names_from = Max_Age,
    values_from = Sales,
    names_prefix = "Age_"
  ) %>%
  mutate(
    Age_30_vs_25 = (Age_30 - Age_25) / Age_25 * 100,
    Age_35_vs_30 = (Age_35 - Age_30) / Age_30 * 100
  )

cat("\n=== SENSITIVITY ANALYSIS SUMMARY ===\n")
print(sensitivity_summary)

#--------------------------------------------------
# TOTAL SALES OVER PROJECTION PERIOD
#--------------------------------------------------

total_sales_by_age <- sensitivity_sales %>%
  group_by(Max_Age) %>%
  summarise(
    Total_Sales_2025_2037 = sum(Sales),
    Avg_Annual_Sales = mean(Sales)
  ) %>%
  mutate(
    Diff_from_30 = Total_Sales_2025_2037 - Total_Sales_2025_2037[Max_Age == 30],
    Pct_Diff = (Total_Sales_2025_2037 / Total_Sales_2025_2037[Max_Age == 30] - 1) * 100
  )

cat("\n=== TOTAL SALES 2025-2037 BY MAX AGE ===\n")
print(total_sales_by_age)

#--------------------------------------------------
# CHECK MAXIMUM AGES IN RESULTS
#--------------------------------------------------

cat("\n=== VERIFYING MAXIMUM AGES IN EACH SCENARIO ===\n")
for(age in ages_to_test) {
  max_age_in_results <- max(sensitivity_results_list[[as.character(age)]]$results$fleet$`2037`$Vehicle_Age)
  cat("Max Age", age, "scenario - Actual max age in 2037:", max_age_in_results, "\n")
}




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



# Plot 2: Show the relationship with target growth
p2 <- ggplot(fleet_targets, aes(x = Year)) +
  geom_line(aes(y = Target_Growth/1e3, color = "Target Growth (thousands)"), size = 1) +
  geom_line(aes(y = Predefined_Sales/1e3, color = "New Sales (thousands)"), size = 1.2) +
  labs(
    title = "Sales vs Target Fleet Growth",
    subtitle = "Sales should roughly track target growth",
    x = "Year", y = "Thousands of Vehicles",
    color = "Metric"
  ) +
  theme_minimal()

print(p2)

#--------------------------------------------------
# Run sensitivity analysis for different max ages
# Using your existing project_fleet function
#--------------------------------------------------

# Modified sensitivity analysis function
sensitivity_analysis <- function(max_age) {
  
  cat("\n=== RUNNING SENSITIVITY FOR MAX AGE =", max_age, "===\n")
  
  # Filter data for this sensitivity run
  fleet_base <- fleet_2024_complete %>% filter(Vehicle_Age <= max_age)
  retire_rates <- retirement_avg %>% filter(Vehicle_Age <= max_age)
  
  # CRITICAL FIX: Recalculate base fleet for this scenario
  fleet_base_total <- sum(fleet_base$Fleet_Count)
  
  # Recalculate natcop_targets for this scenario
  natcop_targets_scenario <- inflow_unique %>%
    mutate(
      Target_Fleet = fleet_base_total * Cumulative_Growth
    ) %>%
    select(Year, Target_Fleet, Annual_Growth_Rate, Core_Model)
  
  # Run projection with scenario-specific targets
  results_temp <- project_fleet(
    base_fleet = fleet_base,
    retirement_rates = retire_rates,
    fuel_shares = fuel_shares_complete,
    natcop_targets = natcop_targets_scenario,
    engine_sales_distribution = engine_sales_distribution  # ← ADD THIS LINE
  )
  
  # Extract sales
  sales_temp <- bind_rows(results_temp$fleet) %>%
    filter(Vehicle_Age == 0) %>%
    group_by(Year) %>%
    summarise(Sales = sum(Fleet), .groups = "drop") %>%
    mutate(Max_Age = max_age)
  
  return(list(
    sales = sales_temp,
    results = results_temp
  ))
}
# Run for different age cutoffs
ages_to_test <- c(25, 30, 35)
sensitivity_results_list <- list()

for(age in ages_to_test) {
  sensitivity_results_list[[as.character(age)]] <- sensitivity_analysis(age)
}

# Combine sales results
sensitivity_sales <- bind_rows(
  lapply(sensitivity_results_list, function(x) x$sales)
)

# Combine accounting results
sensitivity_accounting <- bind_rows(
  lapply(sensitivity_results_list, function(x) x$accounting)
)

#--------------------------------------------------
# VISUALIZE RESULTS
#--------------------------------------------------

# Plot 1: Sales comparison by max age
library(ggplot2)

p1 <- ggplot(sensitivity_sales, aes(x = Year, y = Sales/1e6, color = factor(Max_Age))) +
  geom_line(size = 1.2) +
  geom_point(data = subset(sensitivity_sales, Year == 2025), size = 3) +
  scale_y_continuous(labels = scales::comma_format(suffix = "M")) +
  labs(
    title = "Sensitivity Analysis: Impact of Maximum Age Assumption",
    subtitle = "Testing age cut-offs at 25, 30, and 35 years",
    x = "Year", 
    y = "New Vehicle Sales (millions)",
    color = "Max Age"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(p1)

# Plot 2: Show as percentage difference from baseline (age 30)
baseline_sales <- sensitivity_sales %>%
  filter(Max_Age == 30) %>%
  select(Year, Baseline_Sales = Sales)

p2 <- sensitivity_sales %>%
  left_join(baseline_sales, by = "Year") %>%
  mutate(Pct_Difference = (Sales - Baseline_Sales) / Baseline_Sales * 100) %>%
  ggplot(aes(x = Year, y = Pct_Difference, color = factor(Max_Age))) +
  geom_line(size = 1.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title = "Percentage Difference from Baseline (Max Age = 30)",
    x = "Year",
    y = "Percentage Difference",
    color = "Max Age"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(p2)

#--------------------------------------------------
# SUMMARY TABLE
#--------------------------------------------------

# Create summary table for key years
key_years <- c(2025, 2030, 2035, 2037)

sensitivity_summary <- sensitivity_sales %>%
  filter(Year %in% key_years) %>%
  pivot_wider(
    id_cols = Year,
    names_from = Max_Age,
    values_from = Sales,
    names_prefix = "Age_"
  ) %>%
  mutate(
    Age_30_vs_25 = (Age_30 - Age_25) / Age_25 * 100,
    Age_35_vs_30 = (Age_35 - Age_30) / Age_30 * 100
  )

cat("\n=== SENSITIVITY ANALYSIS SUMMARY ===\n")
print(sensitivity_summary)

#--------------------------------------------------
# TOTAL SALES OVER PROJECTION PERIOD
#--------------------------------------------------

total_sales_by_age <- sensitivity_sales %>%
  group_by(Max_Age) %>%
  summarise(
    Total_Sales_2025_2037 = sum(Sales),
    Avg_Annual_Sales = mean(Sales)
  ) %>%
  mutate(
    Diff_from_30 = Total_Sales_2025_2037 - Total_Sales_2025_2037[Max_Age == 30],
    Pct_Diff = (Total_Sales_2025_2037 / Total_Sales_2025_2037[Max_Age == 30] - 1) * 100
  )

cat("\n=== TOTAL SALES 2025-2037 BY MAX AGE ===\n")
print(total_sales_by_age)

#--------------------------------------------------
# CHECK MAXIMUM AGES IN RESULTS
#--------------------------------------------------

cat("\n=== VERIFYING MAXIMUM AGES IN EACH SCENARIO ===\n")
for(age in ages_to_test) {
  max_age_in_results <- max(sensitivity_results_list[[as.character(age)]]$results$fleet$`2037`$Vehicle_Age)
  cat("Max Age", age, "scenario - Actual max age in 2037:", max_age_in_results, "\n")
}



# Accounting summary (now shows predicted sales)
cat("\n", strrep("=", 80), "\n")
cat("PROJECTION RESULTS WITH PREDICTED SALES (2025-2037)")
cat("\n", strrep("=", 80), "\n")
print(results$accounting)

# Fleet composition (still works)
fleet_evolution <- bind_rows(results$fleet) %>%
  group_by(Year, Fuel_Group) %>%
  summarise(Fleet = sum(Fleet), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(Share = Fleet / sum(Fleet) * 100)

cat("\n=== FLEET COMPOSITION OVER TIME ===\n")
fleet_wide <- fleet_evolution %>%
  select(Year, Fuel_Group, Fleet) %>%
  pivot_wider(names_from = Fuel_Group, values_from = Fleet, values_fill = 0)
print(fleet_wide)

# Average fleet age (still works)
avg_age <- bind_rows(results$fleet) %>% 
  group_by(Year) %>%
  summarise(
    Avg_Age = sum(Vehicle_Age * Fleet) / sum(Fleet),
    Max_Age = max(Vehicle_Age),
    .groups = "drop"
  )

cat("\n=== AVERAGE FLEET AGE ===\n")
print(avg_age)
