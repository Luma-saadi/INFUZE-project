# ============================================================================
# 03_origin_analysis.R
# ----------------------------------------------------------------------------
# 1. Vehicle dimensions (kerb weight, length, width, height, wheelbase) from
#    uk_fleet_enriched_v2.zip -> dimension_lookup.csv; fleet age/fuel imputation.
# 2. Vehicle mileage: MOT mileage (Mileage_CO2_data.csv, RAC Foundation) by fuel,
#    year and age; young/old-age extrapolation; BEV/HEV/PHEV old-age fix
#    (Mileage_Source) -> DVLA_collapsed_v3.rds; calibration to DfT road traffic
#    estimates 2015-2024; manufacturing origin -> join_final_complete.parquet.
#    Mileage, CO2 and vehicle-class figures (Figures 6, 8, 9, 10).
# 3. Fuel-share forecasts for new sales 2025-2037 -> fuel_forecasts_updated.csv.gz
#
# Depends on: 00_setup.R, 01_data_prep.R, 02_fleet_classification.R
# ============================================================================

# ============================================================================
# INPUTS
# ============================================================================

library(readxl)
library(arrow)

# Read the mileage / CO2 file
DVLA_1 <- read.csv(file.path(data_dir, "Mileage_CO2_data.csv"))

# Load the classified dataset
join_final_complete_classified <- readRDS(
  file.path(data_dir, "join_final_complete_classified.rds")
)

veh_origin <- read_parquet(file.path(data_dir, "veh_origin.parquet"))

# dimension_lookup.csv is built below (DIMENSION LOOKUP section)

Vcar_classified <- fread(
  file.path(data_dir, "Vcar_classified.zip")
)

join_final_complete <- read_parquet(file.path(data_dir, "join_final.parquet"))


# ============================================================================
# DIMENSION LOOKUP + KERB WEIGHT ADDITION
# ============================================================================
zip_path <- file.path(data_dir, "uk_fleet_enriched_v2.zip")

if (!file.exists(zip_path)) {
  stop("Zip file not found at: ", zip_path)
}

contents <- tryCatch({
  unzip(zip_path, list = TRUE)
}, error = function(e) {
  print(paste("Error listing zip contents:", e$message))
  NULL
})

if (!is.null(contents)) {
  print("Contents of zip file:")
  print(contents)
}

extract_dir <- file.path(data_dir, "extracted")
if (!dir.exists(extract_dir)) {
  dir.create(extract_dir)
}

tryCatch({
  unzip(zip_path, exdir = extract_dir, overwrite = TRUE)
  print("Extraction successful!")
}, error = function(e) {
  print(paste("Extraction error:", e$message))
})

parquet_files <- list.files(extract_dir, pattern = "\\.parquet$",
                            full.names = TRUE, recursive = TRUE)

if (length(parquet_files) > 0) {
  print(paste("Found parquet file:", parquet_files[1]))
  data_1 <- read_parquet(parquet_files[1])
  print(head(data_1))
  print(dim(data_1))
} else {
  print("No parquet file found in extraction directory")
}

parquet_data <- read_parquet(parquet_files[1])

# Build dimension lookup
dimension_lookup <- parquet_data %>%
  select(Make, Model, GenModel, YearManufacture, fuel_simple,
         rdw_length_mm, rdw_width_mm, rdw_height_mm,
         rdw_kerb_weight_kg, rdw_wheelbase_mm) %>%
  filter(!is.na(rdw_length_mm) | !is.na(rdw_width_mm) | !is.na(rdw_height_mm)) %>%
  distinct() %>%
  group_by(Make, Model, GenModel, YearManufacture, fuel_simple) %>%
  summarise(
    rdw_length_mm = median(rdw_length_mm, na.rm = TRUE),
    rdw_width_mm = median(rdw_width_mm, na.rm = TRUE),
    rdw_height_mm = median(rdw_height_mm, na.rm = TRUE),
    rdw_kerb_weight_kg = median(rdw_kerb_weight_kg, na.rm = TRUE),
    rdw_wheelbase_mm = median(rdw_wheelbase_mm, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Fuel_Group = case_when(
      fuel_simple %in% c("PETROL") ~ "Petrol",
      fuel_simple %in% c("BEV") ~ "BEV",
      fuel_simple %in% c("DIESEL") ~ "Diesel",
      fuel_simple %in% c("HEV", "HYBRID") ~ "HEV",
      fuel_simple %in% c("PHEV") ~ "PHEV",
      TRUE ~ "Other"
    )
  ) %>%
  select(-fuel_simple)

print(paste("Dimension lookup created with", nrow(dimension_lookup), "unique vehicles"))

write.csv(dimension_lookup, file.path(out_dir, "dimension_lookup.csv"), row.names = FALSE)

# Impute missing kerb weights
data_imputed <- data_1 %>%
  group_by(Make, Model) %>%
  mutate(
    rdw_kerb_weight_kg = ifelse(
      is.na(rdw_kerb_weight_kg),
      median(rdw_kerb_weight_kg, na.rm = TRUE),
      rdw_kerb_weight_kg
    )
  ) %>%
  ungroup()

data_imputed <- data_1 %>%
  group_by(fuel_simple) %>%
  mutate(
    rdw_kerb_weight_kg = ifelse(
      is.na(rdw_kerb_weight_kg),
      mean(rdw_kerb_weight_kg, na.rm = TRUE),
      rdw_kerb_weight_kg
    )
  ) %>%
  ungroup()

sum(is.na(data_imputed$rdw_kerb_weight_kg))

data_1 <- data_1 %>%
  filter(!is.na(rdw_kerb_weight_kg), LicenceStatus == "LICENSED")

# Build 6-level kerb-weight lookup
dt <- as.data.table(data_1)

lookup_level1 <- dt[
  !is.na(rdw_kerb_weight_kg) &
    rdw_kerb_weight_kg >= 500 &
    rdw_kerb_weight_kg <= 3000 &
    LicenceStatus == "LICENSED"
] %>%
  group_by(Make, Model, GenModel, YearManufacture, fuel_simple) %>%
  summarise(
    kerb_level1 = median(rdw_kerb_weight_kg, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(
    Fuel_Group = case_when(
      fuel_simple %in% c("PETROL") ~ "Petrol",
      fuel_simple %in% c("BEV") ~ "BEV",
      fuel_simple %in% c("DIESEL") ~ "Diesel",
      fuel_simple %in% c("HEV", "HYBRID") ~ "HEV",
      fuel_simple %in% c("PHEV") ~ "PHEV",
      fuel_simple %in% c("OTHER", "FCEV") ~ "Other",
      TRUE ~ "Other"
    )
  ) %>%
  select(-fuel_simple)

lookup_level1 <- lookup_level1 %>%
  group_by(Make, Model, GenModel, YearManufacture, Fuel_Group) %>%
  summarise(kerb_level1 = median(kerb_level1, na.rm = TRUE), .groups = "drop")

lookup_level2 <- dt[
  !is.na(rdw_kerb_weight_kg) &
    rdw_kerb_weight_kg >= 500 &
    rdw_kerb_weight_kg <= 3000 &
    LicenceStatus == "LICENSED"
] %>%
  group_by(Make, Model, GenModel, YearManufacture) %>%
  summarise(
    kerb_level2 = median(rdw_kerb_weight_kg, na.rm = TRUE),
    .groups = 'drop'
  )

lookup_level3 <- dt[
  !is.na(rdw_kerb_weight_kg) &
    rdw_kerb_weight_kg >= 500 &
    rdw_kerb_weight_kg <= 3000 &
    LicenceStatus == "LICENSED"
] %>%
  group_by(Make, Model, GenModel) %>%
  summarise(
    kerb_level3 = median(rdw_kerb_weight_kg, na.rm = TRUE),
    .groups = 'drop'
  )

lookup_level4 <- dt[
  !is.na(rdw_kerb_weight_kg) &
    rdw_kerb_weight_kg >= 500 &
    rdw_kerb_weight_kg <= 3000 &
    LicenceStatus == "LICENSED"
] %>%
  group_by(Make, Model) %>%
  summarise(
    kerb_level4 = median(rdw_kerb_weight_kg, na.rm = TRUE),
    .groups = 'drop'
  )

lookup_level5 <- dt[
  !is.na(rdw_kerb_weight_kg) &
    rdw_kerb_weight_kg >= 500 &
    rdw_kerb_weight_kg <= 3000 &
    LicenceStatus == "LICENSED"
] %>%
  group_by(Make) %>%
  summarise(
    kerb_level5 = median(rdw_kerb_weight_kg, na.rm = TRUE),
    .groups = 'drop'
  )

lookup_level6 <- dt[
  !is.na(rdw_kerb_weight_kg) &
    rdw_kerb_weight_kg >= 500 &
    rdw_kerb_weight_kg <= 3000 &
    LicenceStatus == "LICENSED"
] %>%
  mutate(
    Fuel_Group = case_when(
      fuel_simple %in% c("PETROL") ~ "Petrol",
      fuel_simple %in% c("BEV") ~ "BEV",
      fuel_simple %in% c("DIESEL") ~ "Diesel",
      fuel_simple %in% c("HEV", "HYBRID") ~ "HEV",
      fuel_simple %in% c("PHEV") ~ "PHEV",
      fuel_simple %in% c("OTHER", "FCEV") ~ "Other",
      TRUE ~ "Other"
    )
  ) %>%
  group_by(Fuel_Group) %>%
  summarise(
    kerb_level6 = median(rdw_kerb_weight_kg, na.rm = TRUE),
    .groups = 'drop'
  )

Fleet_complete <- Fleet_complete %>%
  select(-any_of(c("kerb_weight_kg", "kerb_weight_kg.x", "kerb_weight_kg.y")))

Fleet_complete <- Fleet_complete %>%
  left_join(lookup_level1, by = c("Make", "Model", "GenModel", "YearManufacture", "Fuel_Group")) %>%
  left_join(lookup_level2, by = c("Make", "Model", "GenModel", "YearManufacture")) %>%
  left_join(lookup_level3, by = c("Make", "Model", "GenModel")) %>%
  left_join(lookup_level4, by = c("Make", "Model")) %>%
  left_join(lookup_level5, by = "Make") %>%
  left_join(lookup_level6, by = "Fuel_Group") %>%
  mutate(
    kerb_weight_kg = coalesce(kerb_level1, kerb_level2, kerb_level3, kerb_level4, kerb_level5, kerb_level6),
    match_level = case_when(
      !is.na(kerb_level1) ~ "Level 1: Exact (Make+Model+GenModel+Year+Fuel)",
      !is.na(kerb_level2) & is.na(kerb_level1) ~ "Level 2: Make+Model+GenModel+Year (No Fuel)",
      !is.na(kerb_level3) & is.na(kerb_level2) & is.na(kerb_level1) ~ "Level 3: Make+Model+GenModel (No Year/Fuel)",
      !is.na(kerb_level4) & is.na(kerb_level3) & is.na(kerb_level2) & is.na(kerb_level1) ~ "Level 4: Make+Model Only",
      !is.na(kerb_level5) & is.na(kerb_level4) & is.na(kerb_level3) & is.na(kerb_level2) & is.na(kerb_level1) ~ "Level 5: Make Only",
      !is.na(kerb_level6) & is.na(kerb_level5) & is.na(kerb_level4) & is.na(kerb_level3) & is.na(kerb_level2) & is.na(kerb_level1) ~ "Level 6: Fuel Group Only",
      TRUE ~ "No Match"
    )
  ) %>%
  select(-kerb_level1, -kerb_level2, -kerb_level3, -kerb_level4, -kerb_level5, -kerb_level6)

cp_report(Fleet_complete, "Fleet_Count", "CP3: Fleet_complete after kerb-weight join")

names(Fleet_complete)

total_rows <- nrow(Fleet_complete)
matched_rows <- sum(!is.na(Fleet_complete$kerb_weight_kg))
match_rate <- matched_rows / total_rows * 100

cat(sprintf("Total rows: %d\n", total_rows))
cat(sprintf("Rows with kerb weight: %d\n", matched_rows))
cat(sprintf("Overall match rate: %.1f%%\n", match_rate))

match_level_summary <- Fleet_complete %>%
  count(match_level) %>%
  mutate(
    percentage = n / sum(n) * 100,
    cumulative = cumsum(percentage)
  ) %>%
  arrange(desc(percentage))

print("=== MATCH LEVEL SUMMARY ===")
print(match_level_summary)

kerb_by_fuel <- Fleet_complete %>%
  group_by(Fuel_Group) %>%
  summarise(
    n = n(),
    matched = sum(!is.na(kerb_weight_kg)),
    match_rate = matched / n * 100,
    mean_kerb = mean(kerb_weight_kg, na.rm = TRUE),
    median_kerb = median(kerb_weight_kg, na.rm = TRUE)
  )

print("=== KERB WEIGHT BY FUEL GROUP ===")
print(kerb_by_fuel)

total_rows <- nrow(Fleet_complete)
matched_rows <- sum(!is.na(Fleet_complete$kerb_weight_kg))
match_rate <- matched_rows / total_rows * 100

cat(sprintf("Total rows: %d\n", total_rows))
cat(sprintf("Rows with kerb weight: %d\n", matched_rows))
cat(sprintf("Match rate: %.1f%%\n", match_rate))

match_level_summary <- Fleet_complete %>%
  count(match_level) %>%
  mutate(
    percentage = n / sum(n) * 100,
    cumulative = cumsum(percentage)
  ) %>%
  arrange(desc(percentage))

print("=== MATCH LEVEL SUMMARY ===")
print(match_level_summary)

# ============================================================================
# FULL FLEET AGE / FUEL / KERB-WEIGHT IMPUTATION
# ============================================================================

fleet_known <- Fleet_complete %>%
  filter(!is.na(Vehicle_Age), Fuel_Group != "Other") %>%
  mutate(
    engine_size = as.character(engine_size),
    vehicle_class = as.character(vehicle_class)
  ) %>%
  group_by(
    Make, Model, GenModel,
    Vehicle_Age,
    Fuel,
    Fuel_Group,
    vehicle_class,
    engine_size,
    kerb_weight_kg,
    Data_Year
  ) %>%
  summarise(
    Fleet_Count = sum(Fleet_Count),
    .groups = "drop"
  )

age_shares_by_fuel <- fleet_known %>%
  filter(Fuel_Group %in% c("BEV", "Diesel", "HEV", "PHEV", "Petrol")) %>%
  group_by(Fuel_Group, Vehicle_Age, Data_Year) %>%
  summarise(n = sum(Fleet_Count), .groups = "drop") %>%
  group_by(Fuel_Group, Data_Year) %>%
  mutate(age_share = n / sum(n))

na_age_fuel_totals <- Fleet_complete %>%
  filter(is.na(Vehicle_Age), Fuel_Group %in% c("BEV", "Diesel", "HEV", "PHEV", "Petrol")) %>%
  group_by(Fuel_Group, Data_Year) %>%
  summarise(total_na = sum(Fleet_Count, na.rm = TRUE), .groups = "drop")

class_engine_profile_fuel <- fleet_known %>%
  filter(Fuel_Group %in% c("BEV", "Diesel", "HEV", "PHEV", "Petrol")) %>%
  group_by(Fuel_Group, Make, Model, GenModel, vehicle_class, engine_size, kerb_weight_kg, Data_Year) %>%
  summarise(
    profile_n = sum(Fleet_Count),
    .groups = "drop"
  ) %>%
  group_by(Fuel_Group, Data_Year) %>%
  mutate(profile_share = profile_n / sum(profile_n))

step1_base <- age_shares_by_fuel %>%
  left_join(na_age_fuel_totals, by = c("Fuel_Group", "Data_Year")) %>%
  filter(!is.na(total_na) & total_na > 0) %>%
  mutate(base_count = age_share * total_na) %>%
  filter(base_count > 0)

step1_allocated <- step1_base %>%
  left_join(class_engine_profile_fuel, by = c("Fuel_Group", "Data_Year")) %>%
  mutate(
    Fleet_Count = base_count * profile_share,
    Fuel = NA_character_
  ) %>%
  select(Make, Model, GenModel, Vehicle_Age, Fuel, Fuel_Group, vehicle_class, engine_size, kerb_weight_kg, Fleet_Count, Data_Year) %>%
  filter(!is.na(Fleet_Count) & Fleet_Count > 0)

fuel_shares_by_age <- fleet_known %>%
  group_by(Vehicle_Age, Fuel_Group, Data_Year) %>%
  summarise(n = sum(Fleet_Count), .groups = "drop") %>%
  group_by(Vehicle_Age, Data_Year) %>%
  mutate(fuel_share = n / sum(n))

other_fuel_by_age <- Fleet_complete %>%
  filter(Fuel_Group == "Other", !is.na(Vehicle_Age)) %>%
  group_by(Vehicle_Age, Data_Year) %>%
  summarise(total_other = sum(Fleet_Count), .groups = "drop")

class_engine_profile_age_fuel <- fleet_known %>%
  group_by(Vehicle_Age, Fuel_Group, Make, Model, GenModel, vehicle_class, engine_size, kerb_weight_kg, Data_Year) %>%
  summarise(
    profile_n = sum(Fleet_Count),
    .groups = "drop"
  ) %>%
  group_by(Vehicle_Age, Fuel_Group, Data_Year) %>%
  mutate(profile_share = profile_n / sum(profile_n))

step2_base <- fuel_shares_by_age %>%
  left_join(other_fuel_by_age, by = c("Vehicle_Age", "Data_Year")) %>%
  filter(!is.na(total_other) & total_other > 0) %>%
  mutate(base_count = fuel_share * total_other) %>%
  filter(base_count > 0)

step2_allocated <- step2_base %>%
  left_join(class_engine_profile_age_fuel, by = c("Vehicle_Age", "Fuel_Group", "Data_Year")) %>%
  mutate(
    Fleet_Count = base_count * profile_share,
    Fuel = NA_character_
  ) %>%
  select(Make, Model, GenModel, Vehicle_Age, Fuel, Fuel_Group, vehicle_class, engine_size, kerb_weight_kg, Fleet_Count, Data_Year) %>%
  filter(!is.na(Fleet_Count) & Fleet_Count > 0)

class_engine_profile_overall <- fleet_known %>%
  group_by(Fuel_Group, Make, Model, GenModel, vehicle_class, engine_size, kerb_weight_kg, Data_Year) %>%
  summarise(
    profile_n = sum(Fleet_Count),
    .groups = "drop"
  ) %>%
  group_by(Fuel_Group, Data_Year) %>%
  mutate(profile_share = profile_n / sum(profile_n))

total_unknown_by_year <- Fleet_complete %>%
  filter(is.na(Vehicle_Age), Fuel_Group == "Other") %>%
  group_by(Data_Year) %>%
  summarise(total_unknown = sum(Fleet_Count, na.rm = TRUE), .groups = "drop")

age_profile <- fleet_known %>%
  group_by(Vehicle_Age, Data_Year) %>%
  summarise(n = sum(Fleet_Count), .groups = "drop") %>%
  group_by(Data_Year) %>%
  mutate(age_share = n / sum(n))

fuel_profile <- fleet_known %>%
  group_by(Vehicle_Age, Fuel_Group, Data_Year) %>%
  summarise(n = sum(Fleet_Count), .groups = "drop") %>%
  group_by(Vehicle_Age, Data_Year) %>%
  mutate(fuel_share = n / sum(n))

if(sum(total_unknown_by_year$total_unknown) > 0) {
  step3_allocated_list <- list()

  for(year in unique(total_unknown_by_year$Data_Year)) {

    year_age_profile <- age_profile %>% filter(Data_Year == year)
    year_fuel_profile <- fuel_profile %>% filter(Data_Year == year)
    year_unknown <- total_unknown_by_year %>% filter(Data_Year == year)

    if(nrow(year_unknown) > 0 && year_unknown$total_unknown > 0) {

      step3_base_year <- expand.grid(
        Vehicle_Age = unique(year_age_profile$Vehicle_Age),
        Fuel_Group = unique(year_fuel_profile$Fuel_Group),
        stringsAsFactors = FALSE
      ) %>%
        left_join(year_age_profile %>% select(Vehicle_Age, age_share), by = "Vehicle_Age") %>%
        left_join(year_fuel_profile %>% select(Vehicle_Age, Fuel_Group, fuel_share),
                  by = c("Vehicle_Age", "Fuel_Group")) %>%
        mutate(
          total_unknown = year_unknown$total_unknown,
          base_count = age_share * fuel_share * total_unknown,
          Data_Year = year
        ) %>%
        filter(!is.na(base_count) & base_count > 0)

      year_class_profile <- class_engine_profile_overall %>% filter(Data_Year == year)

      step3_allocated_year <- step3_base_year %>%
        left_join(year_class_profile, by = c("Fuel_Group", "Data_Year")) %>%
        mutate(
          Fleet_Count = base_count * profile_share,
          Fuel = NA_character_
        ) %>%
        select(Make, Model, GenModel, Vehicle_Age, Fuel, Fuel_Group, vehicle_class, engine_size, kerb_weight_kg, Fleet_Count, Data_Year) %>%
        filter(!is.na(Fleet_Count) & Fleet_Count > 0)

      step3_allocated_list[[as.character(year)]] <- step3_allocated_year
    }
  }

  step3_allocated <- bind_rows(step3_allocated_list)
} else {
  step3_allocated <- data.frame(
    Make = character(),
    Model = character(),
    GenModel = character(),
    Vehicle_Age = integer(),
    Fuel = character(),
    Fuel_Group = character(),
    vehicle_class = character(),
    engine_size = character(),
    kerb_weight_kg = character(),
    Fleet_Count = numeric(),
    Data_Year = integer()
  )
}

final_complete <- bind_rows(
  fleet_known,
  step1_allocated,
  step2_allocated,
  step3_allocated
) %>%
  group_by(
    Make, Model, GenModel,
    Vehicle_Age,
    Fuel,
    Fuel_Group,
    vehicle_class,
    engine_size,
    kerb_weight_kg,
    Data_Year
  ) %>%
  summarise(
    Fleet_Count = sum(Fleet_Count),
    .groups = "drop"
  ) %>%
  mutate(
    Fleet_Count = ifelse(is.na(Fleet_Count) | is.nan(Fleet_Count), 0, Fleet_Count),
    engine_size = as.character(engine_size),
    kerb_weight_kg = as.character(kerb_weight_kg),
    vehicle_class = as.character(vehicle_class)
  )

cp_report(final_complete, "Fleet_Count", "CP4: final_complete after age/fuel imputation")

cat("\n=== FINAL_COMPLETE NOW HAS MAKE, MODEL, GENMODEL ===\n")
cat("Columns:", paste(names(final_complete), collapse = ", "), "\n")
cat("Unique Makes:", paste(head(unique(final_complete$Make), 10), collapse = ", "), "\n")

cat("\n--- FINAL VERIFICATION ---\n")
cat("Final total:", sum(final_complete$Fleet_Count), "\n")
cat("Original total:", sum(Fleet_complete$Fleet_Count, na.rm = TRUE), "\n\n")

sal_after <- final_complete %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Data_Year) %>%
  summarise(fleet = sum(Fleet_Count, na.rm = TRUE), .groups = "drop")

print("Sales AFTER imputation:")
print(sal_after)

# 2023 vs 2024 comparison
comparison_base <- bind_rows(
  final_complete %>%
    filter(Data_Year == 2023, Vehicle_Age == 0) %>%
    summarise(
      category = "2023 New Sales",
      vehicles = sum(Fleet_Count, na.rm = TRUE),
      .groups = "drop"
    ),
  final_complete %>%
    filter(Data_Year == 2024, Vehicle_Age == 1) %>%
    summarise(
      category = "2024 Age 1 Vehicles",
      vehicles = sum(Fleet_Count, na.rm = TRUE),
      .groups = "drop"
    )
)

comparison <- comparison_base %>%
  bind_rows(
    data.frame(
      category = "Difference (2024 Age 1 Vehicles - 2023 New Sales)",
      vehicles = comparison_base$vehicles[2] - comparison_base$vehicles[1]
    )
  )

cat("\n=== 2023 NEW VS 2024 AGE 1 ===\n")
print(comparison)

comparison_all_years <- bind_rows(
  map_dfr(2014:2023, function(year) {
    final_complete %>%
      filter(Data_Year == year, Vehicle_Age == 0) %>%
      summarise(
        category = paste0(year, " New Sales (Age 0)"),
        vehicles = sum(Fleet_Count, na.rm = TRUE),
        .groups = "drop"
      )
  }),

  map_dfr(2015:2024, function(year) {
    final_complete %>%
      filter(Data_Year == year, Vehicle_Age == 1) %>%
      summarise(
        category = paste0(year, " Age 1 Vehicles"),
        vehicles = sum(Fleet_Count, na.rm = TRUE),
        .groups = "drop"
      )
  })
) %>%
  arrange(category)

print(comparison_all_years)

paired_comparisons <- map_dfr(2014:2023, function(year) {

  age0 <- final_complete %>%
    filter(Data_Year == year, Vehicle_Age == 0) %>%
    summarise(vehicles = sum(Fleet_Count, na.rm = TRUE)) %>%
    pull(vehicles)

  age1_next <- final_complete %>%
    filter(Data_Year == year + 1, Vehicle_Age == 1) %>%
    summarise(vehicles = sum(Fleet_Count, na.rm = TRUE)) %>%
    pull(vehicles)

  data.frame(
    category = paste0(year, "-", year+1, " Comparison"),
    age0 = age0,
    age1_next = age1_next,
    difference = age1_next - age0,
    pct_change = round((age1_next - age0) / age0 * 100, 1)
  )
})

print(paired_comparisons)

# Detailed 2024 analysis
cat("\n=== DETAILED 2024 SALES ANALYSIS ===\n")

before_2024 <- sal_before %>% filter(Data_Year == 2024) %>% pull(fleet)
after_2024 <- sal_after %>% filter(Data_Year == 2024) %>% pull(fleet)
direct_increase <- after_2024 - before_2024

step1_2024 <- step1_allocated %>%
  filter(Data_Year == 2024, Vehicle_Age == 0) %>%
  pull(Fleet_Count) %>% sum()

step2_2024 <- step2_allocated %>%
  filter(Data_Year == 2024, Vehicle_Age == 0) %>%
  pull(Fleet_Count) %>% sum()

step3_2024 <- step3_allocated %>%
  filter(Data_Year == 2024, Vehicle_Age == 0) %>%
  pull(Fleet_Count) %>% sum()

step2_by_fuel <- step2_allocated %>%
  filter(Data_Year == 2024, Vehicle_Age == 0) %>%
  group_by(Fuel_Group) %>%
  summarise(vehicles = sum(Fleet_Count), .groups = "drop")

other_before <- Fleet_complete %>%
  filter(Data_Year == 2024, Fuel_Group == "Other", Vehicle_Age == 0) %>%
  summarise(total = sum(Fleet_Count)) %>% pull(total)

cat("\n2024 Sales Comparison:\n")
cat("  Before imputation:", before_2024, "\n")
cat("  After imputation: ", after_2024, "\n")
cat("  Direct increase:  ", direct_increase, "\n\n")

cat("Step Contributions (NEW vehicles only):\n")
cat("  Step 1 (NA age, known fuel):", step1_2024, "\n")
cat("  Step 3 (completely unknown):", step3_2024, "\n")
cat("  TOTAL NEW VEHICLES:         ", step1_2024 + step3_2024, "\n\n")

cat("Step 2 (Reclassification of 'Other' fuel):\n")
cat("  'Other' fuel before imputation:", other_before, "\n")
cat("  Step 2 total:                  ", step2_2024, "\n")
cat("  Step 2 distribution:\n")
print(step2_by_fuel)

cat("\nVerification:\n")
cat("  Before + Step1 + Step3 =", before_2024 + step1_2024 + step3_2024, "\n")
cat("  After imputation       =", after_2024, "\n")
cat("  Match?                 =",
    abs((before_2024 + step1_2024 + step3_2024) - after_2024) < 0.1, "\n")

# ---------------------------------------------------------------------------
# Final checks and clean-up
# ---------------------------------------------------------------------------
yearly_check <- final_complete %>%
  group_by(Data_Year) %>%
  summarise(imputed = sum(Fleet_Count)) %>%
  left_join(
    Fleet_complete %>%
      group_by(Data_Year) %>%
      summarise(original = sum(Fleet_Count, na.rm = TRUE)),
    by = "Data_Year"
  ) %>%
  mutate(difference = original - imputed)

print(yearly_check)

cat("\n--- NA CHECK ---\n")
na_summary <- final_complete %>%
  summarise(across(everything(), ~sum(is.na(.))))
print(na_summary)

cat("\n--- 2024 DISTRIBUTION BY FUEL GROUP ---\n")
final_complete %>%
  filter(Data_Year == 2024) %>%
  group_by(Fuel_Group) %>%
  summarise(total = sum(Fleet_Count)) %>%
  mutate(share = total / sum(total) * 100) %>%
  arrange(desc(total)) %>%
  print()

cat("\n--- SAMPLE OF FINAL DATA (2024) ---\n")
final_complete %>%
  filter(Data_Year == 2024) %>%
  sample_n(10) %>%
  print()

cat("\n=== 2024 FLEET COMPOSITION ===\n")
cat("Total vehicles:", format(sum(final_complete$Fleet_Count), big.mark = ","), "\n")
cat("Fuel types:", paste(unique(final_complete$Fuel_Group), collapse = ", "), "\n")
cat("Max age:", max(final_complete$Vehicle_Age), "\n")

sum(is.na(final_complete$Fleet_Count))
sum(final_complete$Fuel_Group == "Other", na.rm = TRUE)
sum(is.na(final_complete$Fuel_Group))
sum(is.na(final_complete$Vehicle_Age))
sum(is.na(final_complete$Data_Year))
sum(is.na(final_complete$engine_size))

# Handle NA engine sizes
cat("=== MISSING ENGINE SIZES BEFORE IMPUTATION ===\n")
missing_before <- final_complete %>%
  group_by(Fuel_Group) %>%
  summarise(
    total_rows = n(),
    na_count = sum(is.na(engine_size)),
    na_pct = round(mean(is.na(engine_size)) * 100, 2)
  ) %>%
  arrange(desc(na_count))
print(missing_before)

set.seed(123)

final_complete_imputed <- final_complete %>%
  group_by(Fuel_Group) %>%
  mutate(
    engine_size_numeric = as.numeric(as.character(engine_size)),
    engine_size_imputed = ifelse(
      is.na(engine_size_numeric) & n() > sum(is.na(engine_size_numeric)),
      sample(engine_size_numeric[!is.na(engine_size_numeric)],
             size = n(),
             replace = TRUE),
      engine_size_numeric
    )
  ) %>%
  ungroup() %>%
  mutate(
    engine_size = engine_size_imputed
  ) %>%
  select(-engine_size_numeric, -engine_size_imputed)

cat("\n=== MISSING ENGINE SIZES AFTER IMPUTATION ===\n")
missing_after <- final_complete_imputed %>%
  group_by(Fuel_Group) %>%
  summarise(
    total_rows = n(),
    na_count = sum(is.na(engine_size)),
    na_pct = round(mean(is.na(engine_size)) * 100, 2)
  ) %>%
  arrange(desc(na_count))
print(missing_after)

cat("\n=== IMPROVEMENT SUMMARY ===\n")
improvement <- missing_before %>%
  left_join(missing_after, by = "Fuel_Group", suffix = c("_before", "_after")) %>%
  mutate(
    nas_removed = na_count_before - na_count_after,
    pct_improvement = na_pct_before - na_pct_after
  ) %>%
  select(Fuel_Group, na_count_before, na_count_after, nas_removed, na_pct_before, na_pct_after)
print(improvement)

final_complete <- final_complete_imputed
join_final_complete_clean <- final_complete
cp_report(join_final_complete_clean, "Fleet_Count", "CP5: join_final_complete_clean")

cat("\n=== FINAL CHECK ===\n")
cat("Total NAs remaining:", sum(is.na(final_complete$engine_size)), "\n")

sum(is.na(join_final_complete_clean$engine_size))
sum(is.na(join_final_complete_clean$kerb_weight_kg))
unique(join_final_complete_clean$engine_size)

join_final_complete_clean <- join_final_complete_clean %>%
  mutate(
    kerb_weight_kg = as.numeric(as.character(kerb_weight_kg))
  )

cat("Rows with NA after conversion:", sum(is.na(join_final_complete_clean$kerb_weight_kg)), "\n")

hev_median <- join_final_complete_clean %>%
  filter(Fuel_Group == "HEV", !is.na(kerb_weight_kg)) %>%
  summarise(median_kerb = median(kerb_weight_kg, na.rm = TRUE)) %>%
  pull(median_kerb)

cat(sprintf("HEV median kerb weight: %.0f kg\n", hev_median))

join_final_complete_clean <- join_final_complete_clean %>%
  mutate(
    kerb_weight_kg = ifelse(
      Make == "COLEMAN MILNE" & is.na(kerb_weight_kg),
      hev_median,
      kerb_weight_kg
    )
  )

sum(is.na(join_final_complete_clean$kerb_weight_kg))

vehicel_numer <- join_final_complete_clean %>%
  group_by(Data_Year) %>%
  summarise(fleet = sum(Fleet_Count, na.rm = TRUE), .groups = "drop") %>%
  print

cat("Missing values BEFORE imputation:\n")
join_final_complete_clean %>%
  group_by(Fuel_Group) %>%
  summarise(
    total = n(),
    na_count = sum(is.na(engine_size)),
    na_pct = round(mean(is.na(engine_size)) * 100, 2)
  ) %>%
  print()

bev_known_values <- join_final_complete_clean %>%
  filter(Fuel_Group == "BEV", !is.na(engine_size)) %>%
  pull(engine_size)

cat("\nBEV known values for imputation:", length(bev_known_values), "\n")
cat("BEV missing values to impute:",
    sum(is.na(join_final_complete_clean$engine_size[join_final_complete_clean$Fuel_Group == "BEV"])), "\n")

set.seed(123)

Vcar_for_plotss <- join_final_complete_clean %>%
  mutate(
    engine_size = ifelse(
      Fuel_Group == "BEV" & is.na(engine_size),
      sample(bev_known_values, size = n(), replace = TRUE)[row_number()],
      engine_size
    ),
    engine_size_liters = engine_size / 1000
  )
cp_report(Vcar_for_plotss, "Fleet_Count", "CP6: after BEV engine-size imputation")

cat("\nMissing values AFTER imputation (BEV only):\n")
Vcar_for_plotss %>%
  group_by(Fuel_Group) %>%
  summarise(
    total = n(),
    na_count = sum(is.na(engine_size)),
    na_pct = round(mean(is.na(engine_size)) * 100, 2)
  ) %>%
  print()

cat("\nRange Extended Electric vehicles sample:\n")
Vcar_for_plotss %>%
  filter(Fuel == "Range Extended Electric") %>%
  head(10) %>%
  print()

sal <- Vcar_for_plotss %>%
  filter(Vehicle_Age == 0) %>%
  group_by(Data_Year) %>%
  summarise(fleet = sum(Fleet_Count, na.rm = TRUE), .groups = "drop")

print(sal)

join_final_complete_clean <- Vcar_for_plotss

join_final_complete_clean <- join_final_complete_clean %>%
  mutate(
    engine_size_clean = as.numeric(
      ifelse(engine_size %in% c("[x]", "[z]", "N/A", "NA", "", NA),
             NA,
             engine_size)
    ),
    engine_size_liters = engine_size_clean / 1000
  )

join_final_complete_clean_BEV <- join_final_complete_clean %>%
  filter(Fuel_Group == "BEV") %>%
  summarise(
    na_count = sum(is.na(engine_size)),
    x_code_count = sum(engine_size == "[x]", na.rm = TRUE),
    total_missing = sum(is.na(engine_size) | engine_size == "[x]", na.rm = TRUE)
  )

print(join_final_complete_clean_BEV)


# ============================================================================
# VEHICLE MILEAGE (latest version: BEV/HEV/PHEV old-age fix, Mileage_Source)
# ============================================================================
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(forecast)
library(patchwork)
library(lubridate)
library(stringr)
library(data.table)
library(readr)
library(readxl)

# Read the files
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(scales)
library(ggridges)
library(arrow)   # added: read_parquet() is used before arrow was loaded in the original

# Load data
DVLA_1 <- read.csv(file.path(data_dir, "Mileage_CO2_data.csv"))

#-----------------------------------
# update Fuel in all Files (Unified)
#------------------------------------


# First: Create the harmonized data
DVLA <- DVLA_1 %>% 
  mutate(fuel_harmonised = case_when(
    fuel == "Petrol" ~ "Petrol",
    fuel == "Diesel" ~ "Diesel",
    fuel == "BEV" ~ "BEV",
    fuel == "HEV" ~ "HEV",
    fuel == "FCEV" ~ "Other",
    fuel == "Other" ~ "Other",
    fuel == "FUEL CELLS" ~ "Other",
    fuel == "Fuel Cell Electric" ~ "Other",
    TRUE ~ "Unknown"
  ))

# Check the table results separately
fuel_table <- table(DVLA$fuel, DVLA$fuel_harmonised, useNA = "always")
print(fuel_table)

# Now filter your DATA (not the table)
DVLA<- DVLA %>%
  filter(Age >= 3 & Age <= 23) %>%
  arrange(EndDate, fuel_harmonised, Age) %>%
  select(EndDate, size, Age, fuel_harmonised, Total_Vehicles_stats, Avg_CO2_g_km, Avg_Mileage) %>%
  rename(
    Avg_CO2 =Avg_CO2_g_km,
    engine_size = size,
    Fuel_Group = fuel_harmonised,
    Data_Year = EndDate,
    `Total_Vehicles(mileage_data)` = Total_Vehicles_stats
  ) %>%
  mutate(
    Data_Year = as.numeric(str_sub(Data_Year, 1, 4)),
    Vehicle_Age = Age # this was age+1 i removed it as it can be wrong
  ) 

# Check data
cat("=== DATA CHECK ===\n")
cat("Years in data:", paste(sort(unique(DVLA$Data_Year)), collapse = ", "), "\n")
cat("Age range:", min(DVLA$Age), "-", max(DVLA$Age), "\n")
cat("Fuel groups:", paste(unique(DVLA$Fuel_Group), collapse = ", "), "\n")



# ==============================================
# MILEAGE ANALYSIS PIPELINE - CORRECTED
# ==============================================

# # Check if required dataset exists
# if(!exists("join_final_complete_classified")) {
#   cat("\nERROR: 'join_final_complete_classified' dataset not found!\n")
#   cat("Please load this dataset before running this code.\n")
#   stop("Missing required dataset: join_final_complete_classified")
# }
# Read the RDS file
join_final_complete_classified <- readRDS(file.path(data_dir, "join_final_complete_classified.rds"))


# Check column names
cat("\nAvailable columns in join_final_complete_classified:\n")
print(names(join_final_complete_classified))

# 1. Define engine size bands
engine_breaks <- c(0, 1000, 1400, 2000, 3000, Inf)

# 2. Prepare DVLA / MOT mileage data
DVLA_prepared <- DVLA %>%
  mutate(
    engine_size = as.numeric(engine_size),
    engine_band = cut(engine_size,
                      breaks = engine_breaks,
                      right = FALSE)
  )


# 3. Collapse MOT data with cleaning - CORRECTED
DVLA_collapsed <- DVLA_prepared %>%
  # DATA CLEANING: Remove impossible ANNUAL values
  # Based on your analysis, Avg_Mileage appears to be ANNUAL
  # UK typical range: 1,000-30,000 miles/YEAR
  filter(Avg_Mileage >= 1000, Avg_Mileage <= 30000) %>%
  
  # NO UNIT CONVERSION NEEDED - Data is already annual
  group_by(Fuel_Group, Data_Year, Vehicle_Age) %>%
  summarise(
    Avg_Mileage = weighted.mean(Avg_Mileage, `Total_Vehicles(mileage_data)`, na.rm = TRUE),
    Avg_CO2 = weighted.mean(Avg_CO2, `Total_Vehicles(mileage_data)`, na.rm = TRUE),
    MOT_Sample_Size = sum(`Total_Vehicles(mileage_data)`, na.rm = TRUE),
    .groups = "drop"
  )

# 4. Prepare GB stock data
# Check for correct column name
vehicle_count_col <- ifelse("Fleet_Count" %in% names(join_final_complete_classified), 
                            "Fleet_Count", 
                            names(join_final_complete_classified)[grepl("count|vehicle|stock|fleet", 
                                                                        names(join_final_complete_classified), 
                                                                        ignore.case = TRUE)][1])





# the trend-extrapolation method to estimate mileage for vehicle less than 3 years 
young_vehicle_mileage <- DVLA_collapsed %>%
  filter(Vehicle_Age == 3) %>%
  select(Fuel_Group, Data_Year, Avg_Mileage, Avg_CO2, MOT_Sample_Size) %>%
  tidyr::crossing(Vehicle_Age = c(1, 2)) %>%
  select(Fuel_Group, Data_Year, Vehicle_Age, Avg_Mileage, Avg_CO2, MOT_Sample_Size)

DVLA_collapsed_v2 <- bind_rows(DVLA_collapsed, young_vehicle_mileage) %>%
  arrange(Fuel_Group, Data_Year, Vehicle_Age)

# --- Method 3: trend extrapolation, fit ages 3-8, project to 1-2 ---
# --- Method 3: trend extrapolation, fit ages 3-8, project to 0-2 ---
extrapolate_young_ages <- function(df, max_fit_age = 8, target_ages = c(0, 1, 2)) {
  df %>%
    filter(Vehicle_Age >= 3, Vehicle_Age <= max_fit_age) %>%
    group_by(Fuel_Group, Data_Year) %>%
    group_modify(~ {
      if (nrow(.x) < 3) return(tibble())
      fit <- lm(Avg_Mileage ~ Vehicle_Age, data = .x)
      tibble(
        Vehicle_Age = target_ages,
        Avg_Mileage = pmax(predict(fit, newdata = tibble(Vehicle_Age = target_ages)), 0),
        Avg_CO2     = mean(.x$Avg_CO2, na.rm = TRUE)
      )
    }) %>%
    ungroup()
}

# --- NEW: trend extrapolation for old vehicles, fit ages 16-23, project to 24-30 ---
extrapolate_old_ages <- function(df, min_fit_age = 16, max_fit_age = 23,
                                 target_ages = 24:30, min_mileage_floor = 500) {
  df %>%
    filter(Vehicle_Age >= min_fit_age, Vehicle_Age <= max_fit_age) %>%
    group_by(Fuel_Group, Data_Year) %>%
    group_modify(~ {
      if (nrow(.x) < 3) return(tibble())
      fit <- lm(Avg_Mileage ~ Vehicle_Age, data = .x)
      tibble(
        Vehicle_Age = target_ages,
        # floored at min_mileage_floor rather than 0 — very old vehicles still on
        # the road tend to plateau at some minimum annual mileage, not trend to zero
        Avg_Mileage = pmax(predict(fit, newdata = tibble(Vehicle_Age = target_ages)), min_mileage_floor),
        Avg_CO2     = mean(.x$Avg_CO2, na.rm = TRUE)
      )
    }) %>%
    ungroup()
}



cat("\nUsing column '", vehicle_count_col, "' for vehicle counts\n", sep="")
library(data.table)

# Convert to data.table to make it faster 
setDT(join_final_complete_classified)
# Load dimension_lookup (CSV)
dimension_lookup <- read.csv(file.path(out_dir, "dimension_lookup.csv"))
library(data.table)
setDT(dimension_lookup)

# 1. Prep Stock_prepared FIRST, so we know which keys we actually need
Stock_prepared <- copy(join_final_complete_classified)
Stock_prepared[, engine_size := as.numeric(engine_size)]
Stock_prepared[, engine_band := cut(engine_size, breaks = engine_breaks, right = FALSE)]
setnames(Stock_prepared, vehicle_count_col, "Vehicle_Stock_GB")
Stock_prepared[, kerb_weight_kg := as.numeric(kerb_weight_kg)]

# 2. Restrict dimension_lookup to only the keys present in Stock_prepared
#    BEFORE collapsing — this can cut the group-by workload dramatically
needed_keys <- unique(Stock_prepared[, .(Make, Model, GenModel, Fuel_Group)])

dimension_lookup_small <- dimension_lookup[
  needed_keys, on = .(Make, Model, GenModel, Fuel_Group), nomatch = NULL
]

# 3. Collapse with data.table syntax (fast: sum/mean are GForce-optimized;
#    median isn't, but the table is now much smaller so it's fine)
dimension_lookup_collapsed <- dimension_lookup_small[
  , .(
    rdw_length_mm      = median(rdw_length_mm, na.rm = TRUE),
    rdw_width_mm       = median(rdw_width_mm, na.rm = TRUE),
    rdw_height_mm      = median(rdw_height_mm, na.rm = TRUE),
    rdw_kerb_weight_kg = median(rdw_kerb_weight_kg, na.rm = TRUE),
    rdw_wheelbase_mm   = median(rdw_wheelbase_mm, na.rm = TRUE)
  ),
  by = .(Make, Model, GenModel, Fuel_Group)
]

# 4. Fast keyed join — data.table binary-search merge instead of dplyr hash join
setkey(dimension_lookup_collapsed, Make, Model, GenModel, Fuel_Group)
setkey(Stock_prepared, Make, Model, GenModel, Fuel_Group)

n_before <- nrow(Stock_prepared)
Stock_prepared <- dimension_lookup_collapsed[Stock_prepared, on = .(Make, Model, GenModel, Fuel_Group)]


Stock_prepared_check <- Stock_prepared %>%
  group_by(Data_Year) %>%
  summarise(Total = sum(Vehicle_Stock_GB, na.rm = TRUE), .groups = "drop") %>%
  filter(Data_Year %in% c(2019, 2023))
cat("\n>>> CHECKPOINT: CP9: Stock_prepared final\n")
print(Stock_prepared_check)

cat("Rows before:", n_before, " after:", nrow(Stock_prepared), "\n")
stopifnot(nrow(Stock_prepared) == n_before)   # catches any fan-out immediately


save_checkpoint(Stock_prepared, "01_stock_prepared") 


cat("\nDimensions added to Stock_prepared:\n")
dimension_cols <- c("rdw_length_mm", "rdw_width_mm", "rdw_height_mm",
                    "rdw_kerb_weight_kg", "rdw_wheelbase_mm")
existing_dims <- dimension_cols[dimension_cols %in% names(Stock_prepared)]
cat(paste("  -", existing_dims, collapse = "\n"))


vehicel_numer <- Stock_prepared%>%
  group_by(Data_Year)%>%
  summarise(fleet = sum(Vehicle_Stock_GB, na.rm = TRUE), .groups = "drop")%>%
  print


cat("=== Stock_prepared just rebuilt at", Sys.time(), "===\n")
cat("BEV age 29 total:", Stock_prepared %>% filter(Fuel_Group == "BEV", Vehicle_Age == 29) %>% summarise(x = sum(Vehicle_Stock_GB, na.rm=TRUE)) %>% pull(x), "\n")
cat("Elapsed since run start:", round(difftime(Sys.time(), run_start_time, units = "secs"), 1), "sec\n")   # <-- ADD THIS LINE




#------------------------------------------------------------------------------------------
fleet_complete <- Stock_prepared %>%
  filter(Vehicle_Age >= 3 & Vehicle_Age <= 23)

# 5. Join mileage with GB stock (data.table — avoids repeated full-table copies)
library(data.table)

fleet_complete_dt   <- as.data.table(fleet_complete)   # copy; original tibble untouched
DVLA_collapsed_dt   <- as.data.table(DVLA_collapsed)

setkey(fleet_complete_dt, Fuel_Group, Data_Year, Vehicle_Age)
setkey(DVLA_collapsed_dt, Fuel_Group, Data_Year, Vehicle_Age)

Stock_model_dt <- DVLA_collapsed_dt[fleet_complete_dt, on = .(Fuel_Group, Data_Year, Vehicle_Age)]

# --- IMPUTE MISSING VALUES BEFORE ANY SUMMARY --- (in place, no extra copies)
Stock_model_dt[, Avg_Mileage := ifelse(
  is.na(Avg_Mileage),
  weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
  Avg_Mileage
), by = Fuel_Group]

Stock_model_dt[, Avg_CO2 := ifelse(
  is.na(Avg_CO2),
  weighted.mean(Avg_CO2, Vehicle_Stock_GB, na.rm = TRUE),
  Avg_CO2
), by = Fuel_Group]

Stock_model <- as_tibble(Stock_model_dt)   # same name, same type downstream expects
print(Stock_model)
# --------------------------------------------------


# here how to use the right method to estimate the mileage for vehicle less than 3 years. 
# --- Method 2: flat fill, Age 1-2 = Age 3 rate ---


young_vehicle_mileage_extrap <- extrapolate_young_ages(DVLA_collapsed)
old_vehicle_mileage_extrap   <- extrapolate_old_ages(DVLA_collapsed)

DVLA_collapsed_v3 <- bind_rows(
  DVLA_collapsed,
  young_vehicle_mileage_extrap,
  old_vehicle_mileage_extrap
) %>%
  arrange(Fuel_Group, Data_Year, Vehicle_Age)

cat("DVLA_collapsed_v2:", nrow(DVLA_collapsed_v2), "rows\n")
cat("DVLA_collapsed_v3:", nrow(DVLA_collapsed_v3), "rows\n\n")



#--------------------------------------------------------------
# Fix old-age mileage for young fleets (BEV, HEV, PHEV)
# Ages with thin/missing MOT data use the petrol age profile,
# scaled by the fuel/petrol ratio at the last reliable observed ages
#--------------------------------------------------------------
fix_old_age_mileage <- function(df, fuel, min_n = 500, n_boundary = 3) {
  
  petrol_profile <- df %>%
    filter(Fuel_Group == "Petrol") %>%
    select(Data_Year, Vehicle_Age, Petrol_Mileage = Avg_Mileage)
  
  fuel_obs <- df %>%
    filter(Fuel_Group == fuel) %>%
    select(Data_Year, Vehicle_Age, Obs = Avg_Mileage, MOT_Sample_Size, Avg_CO2)
  
  # Ratio fuel/petrol at the last n_boundary reliable observed ages, per year
  boundary_ratio <- fuel_obs %>%
    filter(Vehicle_Age >= 3, !is.na(MOT_Sample_Size), MOT_Sample_Size >= min_n) %>%
    inner_join(petrol_profile, by = c("Data_Year", "Vehicle_Age")) %>%
    group_by(Data_Year) %>%
    filter(Vehicle_Age >= max(Vehicle_Age) - (n_boundary - 1)) %>%
    summarise(Boundary_Ratio = weighted.mean(Obs / Petrol_Mileage, MOT_Sample_Size),
              .groups = "drop")
  
  fixed <- petrol_profile %>%
    filter(Data_Year %in% unique(fuel_obs$Data_Year)) %>%
    left_join(fuel_obs, by = c("Data_Year", "Vehicle_Age")) %>%
    left_join(boundary_ratio, by = "Data_Year") %>%
    mutate(
      keep_obs = !is.na(Obs) &
        (Vehicle_Age <= 2 | (!is.na(MOT_Sample_Size) & MOT_Sample_Size >= min_n)),
      Avg_Mileage = case_when(
        keep_obs                ~ Obs,
        !is.na(Boundary_Ratio)  ~ Petrol_Mileage * Boundary_Ratio,
        TRUE                    ~ Obs
      ),
      Mileage_Source = case_when(
        keep_obs                ~ "Observed/extrapolated",
        !is.na(Boundary_Ratio)  ~ "Petrol profile x boundary ratio",
        TRUE                    ~ "Unchanged (no reliable data)"
      ),
      Fuel_Group = fuel
    ) %>%
    filter(!is.na(Avg_Mileage)) %>%
    select(Fuel_Group, Data_Year, Vehicle_Age, Avg_Mileage, Avg_CO2,
           MOT_Sample_Size, Mileage_Source)
  
  df %>%
    filter(Fuel_Group != fuel) %>%
    bind_rows(fixed) %>%
    arrange(Fuel_Group, Data_Year, Vehicle_Age)
}

for (f in intersect(c("BEV", "HEV", "PHEV"), unique(DVLA_collapsed_v3$Fuel_Group))) {
  DVLA_collapsed_v3 <- fix_old_age_mileage(DVLA_collapsed_v3, f)
}

# Check the 2024 profiles
DVLA_collapsed_v3 %>%
  filter(Fuel_Group %in% c("BEV", "HEV", "PHEV"), Data_Year == 2024) %>%
  select(Fuel_Group, Vehicle_Age, Avg_Mileage, Mileage_Source) %>%
  print(n = Inf)


saveRDS(DVLA_collapsed_v3, file.path(out_dir, "DVLA_collapsed_v3.rds"))   # read by 11_workbook.R





















national_trend_no_age_uncalibrated <- Stock_prepared %>%
  left_join(DVLA_collapsed_v3, by = c("Fuel_Group", "Data_Year", "Vehicle_Age")) %>%
  group_by(Fuel_Group) %>%
  mutate(
    Avg_Mileage = ifelse(
      is.na(Avg_Mileage),
      weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
      Avg_Mileage
    )
  ) %>%
  ungroup() %>%
  group_by(Data_Year) %>%
  summarise(
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    Vehicles_with_Data = sum(Vehicle_Stock_GB[!is.na(Avg_Mileage)], na.rm = TRUE),
    GB_Total_Mileage = sum(Avg_Mileage * Vehicle_Stock_GB, na.rm = TRUE),
    Adjusted_Mileage = GB_Total_Mileage * (Total_Vehicles / Vehicles_with_Data),
    Avg_Mileage_Per_Vehicle = Adjusted_Mileage / Total_Vehicles,
    .groups = "drop"
  )
print(national_trend_no_age_uncalibrated)
#-------------------------------------------------
# mileage validation 
#--------------------------------------------------

# Create the DfT estimates dataframe https://roadtraffic.dft.gov.uk/
dft_estimates <- data.frame(
  Data_Year = c(2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022,2023, 2024),
  DfT_Estimate = c(250.3, 254.8, 257.9, 259.1, 262.9, 197.3, 221.4, 244,251.3, 256.1)
)


# Optional: Create a summary table for comparison
comparison_table <- national_trend_no_age_uncalibrated %>%
  select(Data_Year, GB_Total_Mileage) %>%
  mutate(
    my_Data_Billions = GB_Total_Mileage / 1e9,
    DfT_Estimate_Billions = dft_estimates$DfT_Estimate[match(Data_Year, dft_estimates$Data_Year)],
    Difference = my_Data_Billions - DfT_Estimate_Billions,
    Percent_Difference = round(Difference / DfT_Estimate_Billions * 100, 1)
  ) %>%
  filter(!is.na(DfT_Estimate_Billions))%>% select(-GB_Total_Mileage)

print("=== COMPARISON TABLE (Billions) ===")
print(comparison_table)

#===========================================================================
# SIMPLIFIED CALIBRATION - 50/50 SPLIT
#===========================================================================

# STEP 1: Get your current unfiltered trend (from your decomposition)
current_trend <- data.frame(
  Data_Year = 2015:2024,
  Your_Mileage = comparison_table$my_Data_Billions,  # Fixed typo
  DfT_Target = comparison_table$DfT_Estimate_Billions
) %>%
  mutate(
    Gap = DfT_Target - Your_Mileage,
    Gap_Pct = round(Gap / DfT_Target * 100, 1)
  )

print(current_trend)

decomposition <- national_trend_no_age_uncalibrated %>%
  filter(Data_Year >= 2015) %>%
  left_join(dft_estimates, by = "Data_Year") %>%
  mutate(
    Implied_DfT_Cars = (DfT_Estimate * 1e9) / Avg_Mileage_Per_Vehicle,
    Implied_DfT_AvgMileage = (DfT_Estimate * 1e9) / Total_Vehicles,
    Car_Count_Ratio = Total_Vehicles / Implied_DfT_Cars,
    Mileage_Rate_Ratio = Avg_Mileage_Per_Vehicle / Implied_DfT_AvgMileage
  )

# View decomposition results
print("=== DECOMPOSITION RESULTS ===")
decomposition %>% select(Data_Year, Car_Count_Ratio, Mileage_Rate_Ratio)

# STEP 2: Calculate calibration factors from decomposition
# From your output: Car_Count_Ratio = Mileage_Rate_Ratio = 0.901 for 2024
cal_factors <- decomposition %>%
  group_by(Data_Year) %>%
  mutate(
    cal_factor = 1 / Car_Count_Ratio  # Calculate factor for each year
  ) %>%
  ungroup() %>%
  select(Data_Year, cal_factor)

print(cal_factors)

# STEP 3: Apply year-specific calibration
calibrated_trend <- current_trend %>%
  left_join(cal_factors, by = "Data_Year") %>%
  mutate(
    # Apply year-specific factor
    Calibrated_Mileage = Your_Mileage * cal_factor,
    Error_Before = round((Your_Mileage - DfT_Target) / DfT_Target * 100, 1),
    Error_After = round((Calibrated_Mileage - DfT_Target) / DfT_Target * 100, 1),
    Improvement = abs(Error_Before) - abs(Error_After)
  )

# STEP 4: View results
print(calibrated_trend %>% 
        select(Data_Year, Your_Mileage, Calibrated_Mileage, DfT_Target, 
               cal_factor, Error_Before, Error_After, Improvement))

# STEP 5: Summary statistics
summary_stats <- calibrated_trend %>%
  filter(Data_Year != 2020) %>%  # Exclude pandemic year
  summarise(
    Avg_Error_Before = round(mean(abs(Error_Before)), 1),
    Avg_Error_After = round(mean(abs(Error_After)), 1),
    Avg_Improvement = round(mean(Improvement), 1),
    Years_Within_2pct = sum(abs(Error_After) <= 2)
  )

print(summary_stats)


calibration_factors <- decomposition %>%
  filter(Data_Year >= 2015) %>%
  mutate(
    Calibration_Multiplier = 1 / Car_Count_Ratio
  ) %>%
  select(Data_Year, Calibration_Multiplier)

print("=== CALIBRATION FACTORS ===")
print(calibration_factors)






# =========================================================
# Rebuild compare_three_methods() and its inputs, then run
# the final gap comparison across all three fill methods
# =========================================================
# =========================================================
# Rebuild compare_three_methods() and its inputs, then run
# the final gap comparison across all three fill methods
# (FIXED: pre-aggregated to Fuel_Group x Data_Year x Vehicle_Age
#  before joining, instead of joining at full Make/Model/GenModel
#  granularity — mathematically identical result, no memory blowup)
# =========================================================
stopifnot(
  "DVLA_collapsed does not exist" = exists("DVLA_collapsed"),
  "Stock_prepared does not exist" = exists("Stock_prepared"),
  "dft_estimates does not exist" = exists("dft_estimates")
)

library(data.table)

# Pre-aggregate ONCE — this table has thousands of rows instead of millions
Stock_prepared_agg <- Stock_prepared %>%
  group_by(Fuel_Group, Data_Year, Vehicle_Age) %>%
  summarise(
    Vehicle_Stock_GB = sum(Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  )

# --- The comparison function itself (same name, same inputs/outputs) ---
compare_three_methods <- function(dvla_variant, label) {
  
  dvla_dt  <- as.data.table(dvla_variant)      # local copy — original object untouched
  stock_dt <- as.data.table(Stock_prepared_agg) # local copy — original object untouched
  
  setkey(dvla_dt, Fuel_Group, Data_Year, Vehicle_Age)
  setkey(stock_dt, Fuel_Group, Data_Year, Vehicle_Age)
  
  # Keeps ALL rows of stock_dt, matches in Avg_Mileage from dvla_dt — same as left_join
  dt <- dvla_dt[stock_dt, on = .(Fuel_Group, Data_Year, Vehicle_Age)]
  
  dt[, Avg_Mileage := ifelse(
    is.na(Avg_Mileage),
    weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage
  ), by = Fuel_Group]
  
  result <- dt[, .(GB_Total_Mileage = sum(Avg_Mileage * Vehicle_Stock_GB, na.rm = TRUE)),
               by = Data_Year]
  result[, Method := label]
  as_tibble(result[])   # convert back to tibble, matches original output type
}

# --- Run all three, on the pre-aggregated Stock_prepared_agg ---
all_methods_final <- bind_rows(
  compare_three_methods(DVLA_collapsed,    "Current (fleet-wide avg fill)"),
  compare_three_methods(DVLA_collapsed_v2, "Flat: Age 1-2 = Age 3"),
  compare_three_methods(DVLA_collapsed_v3, "Trend extrapolation")
) %>%
  left_join(dft_estimates, by = "Data_Year") %>%
  mutate(
    Study_Bn = GB_Total_Mileage / 1e9,
    Pct_Diff_vs_DfT = round((Study_Bn - DfT_Estimate) / DfT_Estimate * 100, 1)
  )

print(all_methods_final, n = Inf)

cat("\n=== Average absolute % gap by method (excluding 2020) ===\n")
summary_final <- all_methods_final %>%
  filter(Data_Year != 2020) %>%
  group_by(Method) %>%
  summarise(Avg_Abs_Pct_Diff = round(mean(abs(Pct_Diff_vs_DfT), na.rm = TRUE), 1), .groups = "drop")

print(summary_final)



#===========================================================================
# OR - Even SIMPLER: Single factor calibration
#===========================================================================

# Create national trend WITHOUT age filter and without remove any vehicel 

national_trend_no_age <- Stock_prepared %>%
  # Join DVLA/mileage data
  left_join(DVLA_collapsed_v3, by = c("Fuel_Group", "Data_Year", "Vehicle_Age")) %>%
  filter(Data_Year >= 2015) %>%  # Add this line to exclude 2014
  # Impute missing mileage
  group_by(Fuel_Group) %>%
  mutate(
    Avg_Mileage = ifelse(
      is.na(Avg_Mileage),
      weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
      Avg_Mileage
    )
  ) %>%
  ungroup() %>%
  
  # Apply calibration factors
  left_join(calibration_factors, by = "Data_Year") %>%
  mutate(
    Avg_Mileage_Calibrated = ifelse(
      !is.na(Calibration_Multiplier),
      Avg_Mileage * Calibration_Multiplier,
      Avg_Mileage
    ),
    Total_Mileage_GB_Calibrated = Avg_Mileage_Calibrated * Vehicle_Stock_GB
  ) %>%
  select(-Calibration_Multiplier) %>%
  
  # Calculate totals for each year - USING CALIBRATED VALUES
  group_by(Data_Year) %>%
  summarise(
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    Vehicles_with_Data = sum(Vehicle_Stock_GB[!is.na(Avg_Mileage_Calibrated)], na.rm = TRUE),
    
    # ✅ Use calibrated mileage!
    GB_Total_Mileage = sum(Total_Mileage_GB_Calibrated, na.rm = TRUE),
    
    # Adjust for missing data
    Adjusted_Mileage = GB_Total_Mileage * (Total_Vehicles / Vehicles_with_Data),
    
    # Average mileage per vehicle (calibrated)
    Avg_Mileage_Per_Vehicle = Adjusted_Mileage / Total_Vehicles,
    
    .groups = "drop"
  )

print(national_trend_no_age)




# Optional: Create a summary table for comparison
comparison_table_cal <- national_trend_no_age %>%
  select(Data_Year, GB_Total_Mileage) %>%
  mutate(
    my_Data_Billions = GB_Total_Mileage / 1e9,
    DfT_Estimate_Billions = dft_estimates$DfT_Estimate[match(Data_Year, dft_estimates$Data_Year)],
    Difference = my_Data_Billions - DfT_Estimate_Billions,
    Percent_Difference = round(Difference / DfT_Estimate_Billions * 100, 1)
  ) %>%
  filter(!is.na(DfT_Estimate_Billions))%>% select(-GB_Total_Mileage)

print("=== COMPARISON TABLE (Billions) ===")
print(comparison_table_cal)

#CALIBRATION FRAMEWORK


# Decompose the difference
decomposition_cal <- national_trend_no_age %>%
  filter(Data_Year >= 2015) %>%
  left_join(dft_estimates, by = "Data_Year") %>%
  mutate(
    # Implied DfT total cars assuming their mileage estimate and your fleet size
    Implied_DfT_Cars = (DfT_Estimate * 1e9) / Avg_Mileage_Per_Vehicle,
    
    # Implied DfT average mileage assuming DfT estimate with your fleet size
    Implied_DfT_AvgMileage = (DfT_Estimate * 1e9) / Total_Vehicles,
    
    Car_Count_Ratio = Total_Vehicles / Implied_DfT_Cars, #Car_Count_Ratio (<1 means your fleet is smaller than the DfT-implied fleet, >1 means larger)
    Mileage_Rate_Ratio = Avg_Mileage_Per_Vehicle / Implied_DfT_AvgMileage #Mileage_Rate_Ratio (<1 means your average mileage is below DfT-implied mileage, >1 means above)
  )

decomposition_cal %>% select(Data_Year, Car_Count_Ratio, Mileage_Rate_Ratio)




# ============================================
# FULL STOCK MODEL - WITHOUT SUMMARIZING BY YEAR
# ============================================

# # rebuild from Stock_prepared to avoid compounding the earlier duplication
# full_stock_model <- Stock_prepared %>%
#   select(-any_of(c("Origin", "Region", "Make_key", "GenModel_key", "Build_Year"))) %>%
#   left_join(DVLA_collapsed, by = c("Fuel_Group", "Data_Year", "Vehicle_Age")) %>%
#   group_by(Fuel_Group) %>%
#   mutate(
#     Avg_Mileage = ifelse(is.na(Avg_Mileage),
#                          weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
#                          Avg_Mileage)
#   ) %>%
#   ungroup() %>%
#   left_join(calibration_factors, by = "Data_Year") %>%
#   mutate(
#     Avg_Mileage_Calibrated = ifelse(!is.na(Calibration_Multiplier),
#                                     Avg_Mileage * Calibration_Multiplier,
#                                     Avg_Mileage),
#     Total_Mileage_GB_Calibrated = Avg_Mileage_Calibrated * Vehicle_Stock_GB,
#     Build_Year = Data_Year - Vehicle_Age
#   ) %>%
#   select(-Calibration_Multiplier)
# 
# n_before <- nrow(full_stock_model)
# 
# cat("\n Dimensions:", dim(full_stock_model))
# cat("\n Number of unique years:", n_distinct(full_stock_model$Data_Year))
# cat("\n Number of unique fuel groups:", n_distinct(full_stock_model$Fuel_Group))
# 
# # 1. Clean up - remove any existing origin columns
# full_stock_model <- full_stock_model %>%
#   select(-any_of(c("Origin", "Region", "Origin.x", "Origin.y", "Region.x", "Region.y")))
# 
# # 2. Primary lookup: Make + GenModel + Build_Year (most specific)
# origin_lookup <- veh_origin %>%
#   distinct(Make, GenModel, Build_Year, Origin, Region)
# # 2. Confirm the key is now unique — if this isn't 0, there's a deeper
# #    inconsistency in veh_origin itself that needs resolving before joining
# dup_check <- origin_lookup %>%
#   count(Make, GenModel, Fuel_Group, Build_Year) %>%
#   filter(n > 1)
# cat("Remaining ambiguous keys:", nrow(dup_check), "\n")
# if (nrow(dup_check) > 0) print(head(dup_check, 20))
# 
# # 3. Make-level fallback: one origin per make (for the 0.22% that don't match)
# origin_make_fallback <- veh_origin %>%
#   count(Make, Origin, Region) %>%
#   group_by(Make) %>%
#   slice_max(n, n = 1, with_ties = FALSE) %>%
#   ungroup() %>%
#   select(Make, Origin_mk = Origin, Region_mk = Region)
# 
# # 4. Join with fallback
# full_stock_model <- full_stock_model %>%
#   mutate(
#     Make_key     = toupper(str_trim(Make)),
#     GenModel_key = toupper(str_trim(GenModel)),
#     Build_Year   = Data_Year - Vehicle_Age  # Calculate from existing columns
#   )
# full_stock_model <- full_stock_model %>%
#   # First try exact match: Make + GenModel + Build_Year
#   left_join(origin_lookup, by = c("Make", "GenModel", "Build_Year")) %>%
#   # Then fallback to Make-level (for unmatched rows)
#   left_join(origin_make_fallback, by = "Make") %>%
#   mutate(
#     Origin = coalesce(Origin, Origin_mk, "Other (unmapped)"),
#     Region = coalesce(Region, Region_mk, "Other")
#   ) %>%
#   # Remove temporary columns
#   select(-Origin_mk, -Region_mk)
# 
# # 5. HARD check — this must hold, or you still have duplication
# stopifnot(nrow(full_stock_model) == n_before)
# cat("Row count preserved:", nrow(full_stock_model) == n_before, "\n")
# rebuild from Stock_prepared to avoid compounding the earlier duplication

full_stock_model <- Stock_prepared %>%
  select(-any_of(c("Origin", "Region", "Make_key", "GenModel_key", "Build_Year"))) %>%
  left_join(DVLA_collapsed_v3, by = c("Fuel_Group", "Data_Year", "Vehicle_Age")) %>%
  group_by(Fuel_Group) %>%
  mutate(
    Avg_Mileage = ifelse(is.na(Avg_Mileage),
                         weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
                         Avg_Mileage)
  ) %>%
  ungroup() %>%
  left_join(calibration_factors, by = "Data_Year") %>%
  mutate(
    Avg_Mileage_Calibrated = ifelse(!is.na(Calibration_Multiplier),
                                    Avg_Mileage * Calibration_Multiplier,
                                    Avg_Mileage),
    Total_Mileage_GB_Calibrated = Avg_Mileage_Calibrated * Vehicle_Stock_GB,
    Build_Year = Data_Year - Vehicle_Age
  ) %>%
  select(-Calibration_Multiplier)

n_before <- nrow(full_stock_model)

# 1. Primary lookup NOW includes Fuel_Group

veh_origin <-  read_parquet(file.path(data_dir, "veh_origin.parquet"))

origin_lookup <- veh_origin %>%
  distinct(Make, GenModel, Fuel_Group, Build_Year, Origin, Region)

# 2. Confirm the key is now unique — if this isn't 0, there's a deeper
#    inconsistency in veh_origin itself that needs resolving before joining
dup_check <- origin_lookup %>%
  count(Make, GenModel, Fuel_Group, Build_Year) %>%
  filter(n > 1)
cat("Remaining ambiguous keys:", nrow(dup_check), "\n")
if (nrow(dup_check) > 0) print(head(dup_check, 20))

# 3. Make-level fallback (unchanged)
origin_make_fallback <- veh_origin %>%
  count(Make, Origin, Region) %>%
  group_by(Make) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(Make, Origin_mk = Origin, Region_mk = Region)

# 4. Join — now matches 1:1 (or safely falls back)
full_stock_model <- full_stock_model %>%
  left_join(origin_lookup, by = c("Make", "GenModel", "Fuel_Group", "Build_Year")) %>%
  left_join(origin_make_fallback, by = "Make") %>%
  mutate(
    Origin = coalesce(Origin, Origin_mk, "Other (unmapped)"),
    Region = coalesce(Region, Region_mk, "Other")
  ) %>%
  select(-Origin_mk, -Region_mk)

# 5. HARD check — this must hold, or you still have duplication
stopifnot(nrow(full_stock_model) == n_before)

cat("Row count preserved:", nrow(full_stock_model) == n_before, "\n")
save_checkpoint(full_stock_model, "02_full_stock_model")

# 5. Check coverage
cat("\n=== FINAL ORIGIN COVERAGE ===\n")
cat("Total rows:", nrow(full_stock_model), "\n")
cat("NA Origin count:", sum(is.na(full_stock_model$Origin)), "\n")
cat("NA Origin percentage:", 
    round(100 * sum(is.na(full_stock_model$Origin)) / nrow(full_stock_model), 2), "%\n")

# 6. Verify ABARTH and AIXAM now have origins
cat("\n=== CHECK ABARTH AND AIXAM ===\n")
full_stock_model %>%
  filter(Make %in% c("ABARTH", "AIXAM")) %>%
  select(Make, Origin, Region) %>%
  distinct() %>%
  print()
cat("Stock_prepared total vehicles:", sum(Stock_prepared$Vehicle_Stock_GB, na.rm = TRUE), "\n")
cat("full_stock_model total vehicles:", sum(full_stock_model$Vehicle_Stock_GB, na.rm = TRUE), "\n")

# 7. Check the origin distribution (should show China 27.6%, Germany 27.8%, etc.)
cat("\n=== ORIGIN DISTRIBUTION (2024 BEV) ===\n")
bev_origin_2024 <- full_stock_model %>%
  filter(Fuel_Group == "BEV", Data_Year == 2024) %>%
  group_by(Origin) %>%
  summarise(
    Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Share = round(100 * Vehicles / sum(Vehicles), 1)
  ) %>%
  arrange(desc(Share))

print(bev_origin_2024, n=Inf)

# Check coverage
cat("Origin coverage:", 
    round(100 * sum(!is.na(full_stock_model$Origin)) / nrow(full_stock_model), 1), "%\n")

full_stock_model_export <- full_stock_model %>%
  mutate(
    Avg_Mileage = round(Avg_Mileage, 1),
    Avg_Mileage_Calibrated = round(Avg_Mileage_Calibrated, 1),
    Total_Mileage_GB_Calibrated = round(Total_Mileage_GB_Calibrated, 0),
    Avg_CO2 = round(Avg_CO2, 2),
    across(starts_with("rdw_"), ~ round(.x, 1))
    # Vehicle_Stock_GB intentionally left at full precision
  )

cat("Unrounded total, 2019:",
    full_stock_model %>% filter(Data_Year == 2019) %>% summarise(x = sum(Vehicle_Stock_GB, na.rm = TRUE)) %>% pull(x), "\n")
cat("Rounded total, 2019:",
    full_stock_model_export %>% filter(Data_Year == 2019) %>% summarise(x = sum(Vehicle_Stock_GB, na.rm = TRUE)) %>% pull(x), "\n")

vehicel_numer <- full_stock_model_export%>%
  group_by(Data_Year)%>%
  summarise(fleet = sum(Vehicle_Stock_GB, na.rm = TRUE), .groups = "drop")%>%
  print


#setDT(full_stock_model)
library(arrow)
write_parquet(
  full_stock_model_export,
  file.path(data_dir, "join_final_complete.parquet"),   # read by 04 and 11
  compression = "zstd",
  compression_level = 22   # range ~1-22; higher = smaller file, slower write
)

# fwrite(full_stock_model, 
#        "join_final_complete.csv.gz",   # .gz extension triggers streaming compression
#        row.names = FALSE,
#        sep = ",", 
#        dec = ".",
#        nThread = 4,
#        verbose = FALSE,
#        showProgress = FALSE,
#        scipen = 999,
#        compress = "gzip")              # was "auto" — "auto" only compresses if extension is already .gz

#--------------------------------------------------------
# After Stock_model is created and before any summaries
#--------------------------------------------------------
Stock_model_calibrated <- Stock_model %>%
  # Join calibration factors
  left_join(calibration_factors, by = "Data_Year") %>%
  mutate(
    # Apply calibration to mileage
    Avg_Mileage_Calibrated = ifelse(
      !is.na(Calibration_Multiplier),
      Avg_Mileage * Calibration_Multiplier,
      Avg_Mileage  # Keep original if no calibration factor
    ),
    
    # Recalculate totals with calibrated mileage
    Total_Mileage_GB_Calibrated = Avg_Mileage_Calibrated * Vehicle_Stock_GB,
    Total_CO2_GB_Calibrated = ifelse(
      !is.na(Avg_CO2),
      Avg_CO2 * Vehicle_Stock_GB,
      NA
    ),
    
    # Flag for calibrated data availability
    Has_Calibrated_Mileage = !is.na(Avg_Mileage_Calibrated)
  ) %>%
  # Optional: Drop the temporary calibration factor column if you want
  select(-Calibration_Multiplier)

Stock_model <- Stock_model_calibrated %>%
  mutate(
    # Replace original with calibrated
    Avg_Mileage = Avg_Mileage_Calibrated,
    
    # Calculate totals using the calibrated Avg_Mileage
    Total_Mileage_GB = ifelse(is.na(Avg_Mileage), NA, Avg_Mileage * Vehicle_Stock_GB),
    Total_CO2_GB = ifelse(is.na(Avg_CO2), NA, Avg_CO2 * Vehicle_Stock_GB),
    
    # Add flag for data availability
    Has_Mileage_Data = !is.na(Avg_Mileage)
  )

#print(Stock_model$Has_Mileage_Data)


# 7. Validation checks
cat("\n=== VALIDATION CHECKS ===\n")

# Check if results are realistic
cat("\nChecking if mileage values are realistic (should be ~7,000 miles/year average):\n")
summary_stats <- Stock_model %>%
  filter(Has_Mileage_Data==TRUE) %>%
  summarise(
    min_mileage = min(Avg_Mileage, na.rm = TRUE),
    max_mileage = max(Avg_Mileage, na.rm = TRUE),
    mean_mileage = mean(Avg_Mileage, na.rm = TRUE),
    median_mileage = median(Avg_Mileage, na.rm = TRUE)
  )
print(summary_stats)


# 7. Validation checks

# 7.1 Average ANNUAL mileage per vehicle for 2024
mileage_2024 <- Stock_model %>%
  filter(Data_Year == 2024) %>%
  summarise(
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    Vehicles_with_Data = sum(Vehicle_Stock_GB[!is.na(Avg_Mileage)], na.rm = TRUE),
    Total_Mileage = sum(Total_Mileage_GB, na.rm = TRUE),
    
    Adjusted_Total_Mileage = Total_Mileage * (Total_Vehicles / Vehicles_with_Data),#This corrects for missing mileage within your dataset
    
    # ✅ ADD THIS LINE
    avg_mileage_per_vehicle = Adjusted_Total_Mileage / Total_Vehicles
  )

cat("\n=== 2024 ANNUAL MILEAGE SUMMARY ===\n")
print(mileage_2024)


# 7.2 National total trend
cat("\n=== NATIONAL MILEAGE TREND (2014-2024) ===\n")
national_trend <- Stock_model %>%
  filter(Data_Year >= 2015) %>%
  group_by(Data_Year) %>%
  summarise(
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    Vehicles_with_Data = sum(Vehicle_Stock_GB[!is.na(Avg_Mileage)], na.rm = TRUE),
    GB_Total_Mileage = sum(Total_Mileage_GB, na.rm = TRUE),
    
    Adjusted_Mileage = ifelse(
      Vehicles_with_Data > 0,
      GB_Total_Mileage * (Total_Vehicles / Vehicles_with_Data),
      NA
    ),
    
    Avg_Mileage_Per_Vehicle = Adjusted_Mileage / Total_Vehicles,
    .groups = "drop"
  )

#print(national_trend,width=Inf)






# Just multiply everything by the year-specific calibration factors


simple_calibration <- current_trend %>%
  left_join(cal_factors, by = "Data_Year") %>%
  mutate(
    Calibrated_Mileage = Your_Mileage * cal_factor,
    Error_Before = round((Your_Mileage - DfT_Target) / DfT_Target * 100, 1),
    Error_After = round((Calibrated_Mileage - DfT_Target) / DfT_Target * 100, 1)
  )

print(simple_calibration %>% 
        select(Data_Year, Your_Mileage, Calibrated_Mileage, DfT_Target, Error_Before, Error_After))


#plot them with calibrated Mileage
p3 <- ggplot() +
  #actual data
  geom_line(data = simple_calibration, 
            aes(x = Data_Year, y = Your_Mileage, color = "This Study"), 
            size = 1.2) +
  geom_point(data = simple_calibration, 
             aes(x = Data_Year, y = Your_Mileage , color = "This Study"), 
             size = 3) +
  # calibrated
  geom_line(data = simple_calibration, 
            aes(x = Data_Year, y = Calibrated_Mileage , color = "Calibrated"), 
            size = 1.2) +
  geom_point(data = simple_calibration, 
             aes(x = Data_Year, y = Calibrated_Mileage , color = "Calibrated"), 
             size = 3) +
  # DfT estimates
  geom_line(data = dft_estimates, 
            aes(x = Data_Year, y = DfT_Estimate, color = "DfT Estimates"), 
            size = 1.2, linetype = "dashed") +
  geom_point(data = dft_estimates, 
             aes(x = Data_Year, y = DfT_Estimate, color = "DfT Estimates"), 
             size = 3, shape = 17) +
  labs(
    #title = "GB Total Vehicle Mileage: This Study vs DfT Estimates",
    x = "Year",
    y = "Mileage (Billions)",
    color = "Source"
  ) +
  scale_y_continuous(labels = scales::comma) +
  scale_color_manual(values = c(
    "Calibrated" = "blue",
    "DfT Estimates" = "red",
    "This Study" = "pink"   # instead of pink
  )) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    legend.position = "right",
    legend.title = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 10)
  )
print(p3)

ggsave(
  filename = file.path(out_dir, "Figure_6.png"),
  plot     = p3,
  width    = 7.48,
  height   = 6.5,
  units    = "in",
  dpi      = 300,
  bg       = "white"
)




#----------------------------------
#visualize vehicle _mileage
#-------------------------------------

DVLA_calibrated <- DVLA %>%
  left_join(calibration_factors, by = "Data_Year") %>%
  mutate(
    # Apply calibration to mileage
    Avg_Mileage_Calibrated = ifelse(
      !is.na(Calibration_Multiplier),
      Avg_Mileage * Calibration_Multiplier,
      Avg_Mileage
    ),
    # Keep original for comparison if needed
    Avg_Mileage_Original = Avg_Mileage
  ) %>%
  select(-Calibration_Multiplier)

dff <- DVLA_calibrated %>%
  filter(Fuel_Group != "Other") %>%
  group_by(Fuel_Group, engine_size, Age, Data_Year) %>%
  summarise(
    # Use the calibrated mileage
    Avg_Mileage = weighted.mean(Avg_Mileage_Calibrated, `Total_Vehicles(mileage_data)`, na.rm = TRUE),
    Avg_CO2 = weighted.mean(Avg_CO2, `Total_Vehicles(mileage_data)`, na.rm = TRUE),
    Total_Vehicles = sum(`Total_Vehicles(mileage_data)`, na.rm = TRUE),
    .groups = "drop"
  )


# Check what we have
cat("\nSummary of dff:\n")
cat("Years:", paste(sort(unique(dff$Data_Year)), collapse = ", "), "\n")
cat("Ages:", paste(sort(unique(dff$Age)), collapse = ", "), "\n")
cat("Fuel groups:", paste(unique(dff$Fuel_Group), collapse = ", "), "\n")
cat("Engine size range:", min(dff$engine_size, na.rm = TRUE), "-", max(dff$engine_size, na.rm = TRUE), "\n")
cat("Total vehicles in dff:", format(sum(dff$Total_Vehicles, na.rm = TRUE), big.mark = ","), "\n")

# Now filter and plot
filtered_df <- dff%>%
  filter(engine_size > 500 & engine_size < 5000,
         Age <= 8,
         Data_Year == 2024,
         Avg_Mileage >= 1000 & Avg_Mileage <= 20000,
         Total_Vehicles >= 0)  # Added minimum vehicle count

# Create size categories for better visualization
filtered_df <- filtered_df%>%
  mutate(
    size_category = cut(engine_size,
                        breaks = c(500, 1000, 1500, 2000, 2500, 3000, 3500, 4000, 4500, 5000),
                        labels = c("500-1000", "1001-1500", "1501-2000", "2001-2500",
                                   "2501-3000", "3001-3500", "3501-4000", "4001-4500", "4501-5000"))
  ) %>%
  group_by(size_category, Age, Fuel_Group,Data_Year,engine_size) %>%
  summarise(
    Avg_Mileage = weighted.mean(Avg_Mileage, Total_Vehicles, na.rm = TRUE),
    Total_Vehicles = sum(Total_Vehicles, na.rm = TRUE),
    .groups = "drop"
  )

simple_table <- filtered_df %>%
  group_by(Age, Fuel_Group) %>%
  summarise(
    Avg_Mileage = round(weighted.mean(Avg_Mileage, Total_Vehicles, na.rm = TRUE), 1),
    Total_Vehicles = sum(Total_Vehicles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    id_cols = Age,
    names_from = Fuel_Group,
    values_from = c(Avg_Mileage, Total_Vehicles),
    values_fill = 0
  )

# View the simple table
print(simple_table,width = Inf)

# Enhanced table with additional metrics
enhanced_table <- simple_table %>%
  mutate(
    # Calculate mileage differences between fuel types
    Diesel_vs_Petrol = Avg_Mileage_Diesel - Avg_Mileage_Petrol,
    BEV_vs_Petrol = Avg_Mileage_BEV - Avg_Mileage_Petrol,
    HEV_vs_Petrol = Avg_Mileage_HEV - Avg_Mileage_Petrol,
    
    # Calculate percentage differences
    Diesel_pct_higher = round((Avg_Mileage_Diesel / Avg_Mileage_Petrol - 1) * 100, 1),
    BEV_pct_higher = round((Avg_Mileage_BEV / Avg_Mileage_Petrol - 1) * 100, 1),
    HEV_pct_higher = round((Avg_Mileage_HEV / Avg_Mileage_Petrol - 1) * 100, 1),
    
    # Calculate market share percentages
    Total_All = Total_Vehicles_BEV + Total_Vehicles_Diesel + 
      Total_Vehicles_HEV + Total_Vehicles_Petrol,
    BEV_share = round(Total_Vehicles_BEV / Total_All * 100, 1),
    Diesel_share = round(Total_Vehicles_Diesel / Total_All * 100, 1),
    HEV_share = round(Total_Vehicles_HEV / Total_All * 100, 1),
    Petrol_share = round(Total_Vehicles_Petrol / Total_All * 100, 1)
  ) %>%
  select(Age, 
         starts_with("Avg_Mileage"),
         Diesel_vs_Petrol, Diesel_pct_higher,
         BEV_vs_Petrol, BEV_pct_higher,
         HEV_vs_Petrol, HEV_pct_higher,
         starts_with("Total_Vehicles"),
         BEV_share, Diesel_share, HEV_share, Petrol_share)

# View the enhanced table
print(enhanced_table, width = Inf)

# Create a summary table focusing on mileage trends
mileage_trends <- enhanced_table %>%
  select(Age, ends_with("_pct_higher")) %>%
  rename_with(~str_remove(., "_pct_higher"), ends_with("_pct_higher"))

print(mileage_trends, width = Inf)

# Create a market share table
market_share <- enhanced_table %>%
  select(Age, ends_with("_share")) %>%
  rename_with(~str_remove(., "_share"), ends_with("_share"))

print(market_share, width = Inf)
#----------------------------------------------------
# 1. BAR PLOT - Exact same figure, updated variables
#---------------------------------------------------
# df<-filtered_df
# ggplot(df, aes(x = size_category, y = Avg_Mileage, fill = Fuel_Group)) +
#   geom_bar(stat = "identity", position = "dodge") +
#   facet_grid(Age ~ Fuel_Group, scales = "free_y") +
#   scale_y_continuous(labels = comma) +
#   scale_fill_brewer(palette = "Set1") +
#   theme_classic() +
#   labs(
#     title = "Mileage by Size Category, Age, and Fuel Type (2024)",
#     subtitle = "Filtered: 1000-20000 miles/year, min 10 vehicles per category",
#     y = "Average Annual Mileage", 
#     x = "Vehicle Size (cc)"
#   ) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         legend.position = "bottom")





#----------------------------------------------------------
# 2. RIDGELINE PLOT - Exact same figure, updated variables
#----------------------------------------------------------
# 
# # Ridgeline plot (requires ggridges)
# library(ggridges)
# 
# ggplot(df, 
#        aes(x = Avg_Mileage, y = as.factor(Age), fill = Fuel_Group)) +
#   geom_density_ridges(alpha = 0.7, scale = 0.9) +
#   facet_wrap(~ Fuel_Group) +
#   scale_x_continuous(labels = comma) +
#   theme_classic() +
#   labs(
#     title = "Mileage Distribution by Age and Fuel Type",
#     x = "Annual Mileage",
#     y = "Vehicle Age",
#     fill = "Fuel Type"
#   )

#-------------------------------------------------------
# 3. VIOLIN PLOT - Exact same figure, updated variables
#------------------------------------------------------
# 
# # Instead of density ridges, use violin plots or boxplots with averages
# ggplot(df, 
#        aes(x = as.factor(Age), y = Avg_Mileage, fill = Fuel_Group)) +
#   geom_violin() +
#   facet_wrap(~ Fuel_Group) +
#   scale_y_continuous(labels = comma) +
#   theme_classic() +
#   labs(
#     title = "Average Mileage Distribution by Age and Fuel Type",
#     x = "Vehicle Age",
#     y = "Average Annual Mileage"
#   )


#-----------------------
#correct the data
#---------------------

# Fix the syntax error first
cat("\n", strrep("=", 60), "\n", sep="")
cat("FINAL RECOMMENDED VALUES (PROPER Weighted Average)\n")
cat(strrep("=", 60), "\n")

# CRITICAL INSIGHT: You have Total_Vehicles column!
# The extreme values come from engine sizes with very few vehicles

# Check vehicle counts for extreme values
extreme_counts <- dff %>%
  filter(Data_Year == 2024, Age <= 8) %>%
  filter(Avg_Mileage < 1000 | Avg_Mileage > 20000) %>%
  group_by(Fuel_Group, engine_size) %>%
  summarise(
    extreme_cases = n(),
    total_vehicles = sum(Total_Vehicles, na.rm = TRUE),
    avg_mileage = mean(Avg_Mileage, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(desc(avg_mileage))

cat("\nExtreme values with vehicle counts:\n")
print(extreme_counts)

# SOLUTION: Use PROPER weighted average with Total_Vehicles
# This is the CORRECT way to calculate fleet averages
weighted_correct <- dff %>%
  filter(Data_Year == 2024, Age <= 8) %>%
  # Optional: Filter extreme values that distort averages
  # filter(Avg_Mileage >= 1000 & Avg_Mileage <= 20000) %>%
  group_by(Age, Fuel_Group) %>%
  summarise(
    total_miles = sum(Avg_Mileage * Total_Vehicles, na.rm = TRUE),
    total_vehicles = sum(Total_Vehicles, na.rm = TRUE),
    weighted_avg = total_miles / total_vehicles,
    .groups = 'drop'
  )

cat("\nPROPER weighted averages (using Total_Vehicles):\n")
#print(weighted_correct,n=Inf)

# Compare weighted vs simple average
comparison_weighted <- dff %>%
  filter(Data_Year == 2024, Age <= 8) %>%
  group_by(Age, Fuel_Group) %>%
  summarise(
    simple_avg = weighted.mean(Avg_Mileage, Total_Vehicles, na.rm = TRUE),
    weighted_avg = sum(Avg_Mileage * Total_Vehicles, na.rm = TRUE) / sum(Total_Vehicles, na.rm = TRUE),
    total_vehicles = sum(Total_Vehicles, na.rm = TRUE),
    .groups = 'drop'
  )

cat("\nComparison: Simple Average vs Weighted Average:\n")
#print(comparison_weighted)

# Show the impact of weighting
impact <- comparison_weighted %>%
  mutate(
    difference = weighted_avg - simple_avg,
    pct_difference = difference / simple_avg * 100
  )

cat("\nImpact of using weighted average:\n")
print(impact)

# Plot the CORRECT weighted averages
p_weighted <- ggplot(weighted_correct, aes(x = Age, y = weighted_avg, color = Fuel_Group)) +
  geom_line(size = 1.5) +
  geom_point(size = 3) +
  scale_y_continuous(
    labels = comma,
    limits = c(5500, 12000),
    breaks = seq(5500, 12000, 1000)
  ) +
  scale_color_brewer(palette = "Set1") +
  theme_minimal() +
  labs(
    #  title = " Average Annual Mileage by Age and Fuel Type (2024)",
    #subtitle = "Properly weighted by vehicle counts - accounts for fleet composition",
    y = "Average Annual Mileage (miles)",
    x = "Vehicle Age (years)",
    color = "Fuel Type"
    # caption = paste("Data based on", format(sum(weighted_correct$total_vehicles), big.mark=","), 
    #                "vehicles in 2024")
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "gray50")
  ) +
  # Add value labels
  geom_text(aes(label = paste0(round(weighted_avg/1000, 1), "k")),
            vjust = -0.8, size = 3, fontface = "bold", show.legend  =FALSE,check_overlap = TRUE)
print(p_weighted )

ggsave(
  filename = file.path(out_dir, "Figure_8.png"),
  plot     = p_weighted,
  width    = 7.48,
  height   = 6.5,
  units    = "in",
  dpi      = 300,
  bg       = "white"
)
# Additional analysis: Check why simple average gives wrong results
# Look at distribution of vehicle counts
vehicle_distribution <- dff %>%
  filter(Data_Year == 2024, Age <= 8) %>%
  group_by(Fuel_Group) %>%
  summarise(
    total_rows = n(),
    total_vehicles = sum(Total_Vehicles, na.rm = TRUE),
    avg_vehicles_per_row = mean(Total_Vehicles, na.rm = TRUE),
    median_vehicles_per_row = median(Total_Vehicles, na.rm = TRUE),
    rows_with_few_vehicles = sum(Total_Vehicles < 10, na.rm = TRUE),
    .groups = 'drop'
  )

cat("\nVehicle distribution analysis:\n")
print(vehicle_distribution)

# # Check specific problematic cases
# problem_cases <- df %>%
#   filter(Data_Year == 2024, Age <= 8) %>%
#   filter(Total_Vehicles < 10) %>%
#   select(Fuel_Group, Age, engine_size, Avg_Mileage, Total_Vehicles) %>%
#   arrange(Total_Vehicles) %>%
#   head(20)
# 
# cat("\nRows with very few vehicles (causing distortion):\n")
# print(problem_cases)

# FINAL CLEAN SOLUTION: Weighted average with minimum vehicle count threshold
final_correct <- dff %>%
  filter(Data_Year == 2024, Age <= 8) %>%
  # Exclude rows with very few vehicles (statistically unreliable)
  filter(Total_Vehicles >= 10) %>%
  # Optional: Also filter extreme mileage values
  filter(Avg_Mileage >= 1000 & Avg_Mileage <= 20000) %>%
  group_by(Age, Fuel_Group) %>%
  summarise(
    total_miles = sum(Avg_Mileage * Total_Vehicles, na.rm = TRUE),
    total_vehicles = sum(Total_Vehicles, na.rm = TRUE),
    weighted_avg = total_miles / total_vehicles,
    contributing_rows = n(),
    .groups = 'drop'
  )

cat("\n", strrep("=", 70), "\n", sep="")
cat("FINAL ROBUST ESTIMATES (Weighted avg, min 10 vehicles, 1000-20000 miles range)\n")
cat(strrep("=", 70), "\n")
print(final_correct)

# Create final table in the format you showed earlier
final_table <- final_correct %>%
  pivot_wider(
    id_cols = Age,
    names_from = Fuel_Group,
    values_from = weighted_avg,
    names_glue = "{Fuel_Group} Average Mileage (miles)"
  ) %>%
  rename(`Vehicle Age (years)` = Age) %>%
  arrange(`Vehicle Age (years)`)

cat("\nFinal corrected table:\n")
print(final_table, width = Inf)



#-----------------------------------------------

#visualization

library(ggplot2)
library(scales)

# Plot total mileage trend
p1_main<- ggplot(national_trend %>% filter(Data_Year >= 2015), 
                 aes(x = Data_Year, y = Avg_Mileage_Per_Vehicle )) +
  geom_line(color = "steelblue", size = 1.5) +
  geom_point(color = "darkblue", size = 3) +
  scale_y_continuous(
    labels = comma,  # Use comma for thousands separator
    # limits = c(6000, 8500),  # Set appropriate limits for your data
    breaks = seq(6000, 11500, by = 1000))+
  labs(
    title = "Average Annual Mileage per Vehicle (2015-2024)",
    #subtitle = "Based on DVLA/MOT data ",
    x = "Year",
    y = "Average Mileage(miles)",
    # caption = paste("2024: ", round(mileage_2024$Total_Mileage / 1e9, 1), 
    #                 " billion miles | Average: ", 
    #                 round(mileage_2024$avg_mileage_per_vehicle), " miles/vehicle")
  ) +
  theme_minimal() +
  theme(
    # plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "gray50")
  ) +
  # Add value labels
  geom_text(aes(label = paste0(round(Avg_Mileage_Per_Vehicle  / 1e3,2), "k")),
            vjust = -1, size = 3, color = "darkblue")+
  scale_x_continuous(
    limits = c(2015, 2024),  # Use c() for limits
    breaks = seq(2015, 2024, by = 3)  # Use seq() with by parameter
  )
print(p1_main)
print(national_trend,n=Inf)


# Calculate mileage by fuel type for 2024
mileage_by_fuel_2024 <- Stock_model %>%
  filter(Data_Year == 2024, !is.na(Total_Mileage_GB)) %>%
  group_by(Fuel_Group) %>%
  summarise(
    Total_Mileage = sum(Total_Mileage_GB, na.rm = TRUE),
    Vehicle_Count = sum(Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage = Total_Mileage / Vehicle_Count,
    .groups = "drop"
  ) 
mileage_by_fuel_2024 <- mileage_by_fuel_2024 %>%
  mutate(
    Pct_of_Total = round(100 * Total_Mileage / sum(Total_Mileage), 1),
    Fuel_Group = factor(Fuel_Group, 
                        levels = mileage_by_fuel_2024$Fuel_Group[order(-mileage_by_fuel_2024$Total_Mileage)])
  )
print(mileage_by_fuel_2024,n=Inf)
# Bar chart
ggplot(mileage_by_fuel_2024, aes(x = reorder(Fuel_Group, -Total_Mileage), 
                                 y = Total_Mileage / 1e9, fill = Fuel_Group)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(round(Total_Mileage / 1e9, 1), "B\n(", Pct_of_Total, "%)")),
            vjust = -0.5, size = 3) +
  scale_y_continuous(labels = label_number(suffix = "B", scale = 1e-9)) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "2024 Annual Mileage by Fuel Type",
    x = "Fuel Type",
    y = "Total Annual Mileage (Billion miles)",
    fill = "Fuel Type"
  ) +
  theme_minimal() +
  theme(legend.position = "none")




# Average mileage by fuel type
ggplot(mileage_by_fuel_2024, aes(x = reorder(Fuel_Group, -Avg_Mileage), 
                                 y = Avg_Mileage, fill = Fuel_Group)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(round(Avg_Mileage), " miles")),
            vjust = -0.5, size = 3) +
  geom_hline(yintercept = mileage_2024$avg_mileage_per_vehicle, 
             linetype = "dashed", color = "red", size = 1) +
  annotate("text", x = 5.5, y = mileage_2024$avg_mileage_per_vehicle * 1.05,
           label = paste("Fleet Average:", round(mileage_2024$avg_mileage_per_vehicle), "miles"),
           color = "red", size = 3) +
  labs(
    title = "2024 Average Annual Mileage by Fuel Type",
    x = "Fuel Type",
    y = "Average Annual Mileage (miles)",
    caption = "Dashed line shows overall fleet average"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


# Mileage by vehicle age
mileage_by_age_2024 <- Stock_model %>%
  filter(Data_Year == 2024, !is.na(Avg_Mileage)) %>%
  group_by(Vehicle_Age) %>%
  summarise(
    Total_Mileage = sum(Total_Mileage_GB, na.rm = TRUE),
    Vehicle_Count = sum(Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage = Total_Mileage / Vehicle_Count,
    .groups = "drop"
  )
print(mileage_by_age_2024,n=Inf)

# Line plot
p3<- ggplot(mileage_by_age_2024 %>% filter(Vehicle_Age <= 25), 
            aes(x = Vehicle_Age, y = Avg_Mileage)) +
  geom_line(color = "darkgreen", size = 1.2) +
  geom_point(color = "darkgreen", size = 2) +
  geom_smooth(method = "loess", se = TRUE, color = "orange", alpha = 0.2) +
  labs(
    title = " Mileage by Vehicle Age (2024)",
    #subtitle = "Mileage typically declines as vehicles age",
    x = "Vehicle Age (years)",
    y = "Average Mileage (miles)"
  ) +
  theme_minimal()
print(p3)

# Multi-panel dashboard
library(patchwork)

# p1 <- ggplot(national_trend %>% filter(Data_Year >= 2015), 
#              aes(x = Data_Year, y = GB_Total_Mileage / 1e9)) +
#   geom_line(color = "steelblue", size = 1) +
#   geom_point(color = "darkblue", size = 2) +
#   labs(title = "Total Mileage Trend", x = "", y = "Billion miles") +
#   theme_minimal()

p2 <- ggplot(mileage_by_fuel_2024,
             aes(x = reorder(Fuel_Group, -Total_Mileage),
                 y = Total_Mileage / 1e9, fill = Fuel_Group)) +
  geom_bar(stat = "identity") +
  labs(title = "Mileage by Fuel Type", x = "", y = "Billion miles") +
  theme_minimal() +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

# p3 <- ggplot(mileage_by_age_2024 %>% filter(Vehicle_Age <= 25), 
#              aes(x = Vehicle_Age, y = Avg_Mileage)) +
#   geom_line(color = "darkgreen", size = 1) +
#   labs(title = "Mileage by Vehicle Age", x = "Age (years)", y = "Miles") +
#   theme_minimal()

# Combine plots
combaine <- (p1_main ) / p3 +
  plot_annotation(
    #title = "UK Vehicle Mileage Analysis 2024",
    #subtitle = paste("Total: ", round(mileage_2024$Total_Mileage / 1e9, 1), 
    # "B miles | Average: ", round(mileage_2024$avg_mileage_per_vehicle), 
    #   " miles/vehicle"),
    theme = theme(plot.title = element_text(face = "bold", size = 16))
  )



ggsave(
  filename = file.path(out_dir, "Figure_9.png"),
  plot     = combaine,
  width    = 7.48,
  height   = 6.5,
  units    = "in",
  dpi      = 300,
  bg       = "white"
)

# Create a publication-ready summary table
library(kableExtra)

summary_table <- mileage_by_fuel_2024 %>%
  select(Fuel_Group, 
         `Total Mileage (B miles)` = Total_Mileage,
         `Vehicle Count` = Vehicle_Count,
         `Avg Mileage` = Avg_Mileage,
         `Share (%)` = Pct_of_Total) %>%
  mutate(
    `Total Mileage (B miles)` = round(`Total Mileage (B miles)` / 1e9, 1),
    `Vehicle Count` = round(`Vehicle Count` / 1e6, 2),
    `Avg Mileage` = round(`Avg Mileage`),
    `Share (%)` = round(`Share (%)`, 1)
  ) %>%
  add_row(Fuel_Group = "TOTAL",
          `Total Mileage (B miles)` = round(mileage_2024$Total_Mileage / 1e9, 1),
          `Vehicle Count` = round(mileage_2024$Total_Vehicles / 1e6, 2),
          `Avg Mileage` = round(mileage_2024$avg_mileage_per_vehicle),
          `Share (%)` = 100)

kable(summary_table, align = "c") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed"),
                full_width = FALSE) %>%
  row_spec(nrow(summary_table), bold = TRUE, color = "white", background = "steelblue") %>%
  column_spec(1, bold = TRUE) %>%
  add_header_above(c(" " = 1, "2024 UK Vehicle Mileage Summary" = 4))







#========================================
# CO2 VISUALIZATIONS - LINKED WITH MILEAGE
#========================================

#----------------------------------------------------------------------------------
#Co2
#------------------------------------------------------------------------------------

# Step 1: Calculate CO2 with calibrated mileage and proper units
Stock_model <- Stock_model %>%
  mutate(
    # Convert calibrated mileage from miles to km (1 mile = 1.60934 km)
    Avg_Mileage_km = Avg_Mileage * 1.60934,
    
    # Calculate annual CO2 per vehicle (kg)
    # Formula: (Avg_CO2 in g/km * Avg_Mileage_km) / 1000 = kg CO2
    Annual_CO2_kg = (Avg_CO2 * Avg_Mileage_km) / 1000,
    
    # Recalculate total CO2 with proper units (tonnes = kg/1000)
    Total_CO2_GB_corrected = (Annual_CO2_kg * Vehicle_Stock_GB) / 1000
  )


# Step 2: CO2 trend over time with calibrated mileage
CO2_trend <- Stock_model %>%
  filter(!is.na(Avg_CO2), Vehicle_Stock_GB > 0) %>%
  group_by(Data_Year) %>%
  summarise(
    GB_Total_CO2 = sum(Total_CO2_GB_corrected, na.rm = TRUE),  # Now in tonnes
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    Avge_CO2 = weighted.mean(Avg_CO2, Vehicle_Stock_GB, na.rm = TRUE),  # This stays as g/km
    Avg_Mileage_miles = weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage_km = weighted.mean(Avg_Mileage_km, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Annual_CO2_kg = weighted.mean(Annual_CO2_kg, Vehicle_Stock_GB, na.rm = TRUE),
    Rows_Used = n(),
    .groups = "drop"
  )

print("=== UPDATED CO2 TREND WITH CORRECT UNITS ===")
print(CO2_trend)

# Step 3: CO2 by fuel type over time
co2_trend_by_fuel <- Stock_model %>%
  filter(!is.na(Avg_CO2), Vehicle_Stock_GB > 0) %>%
  group_by(Data_Year, Fuel_Group) %>%
  summarise(
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    Avg_CO2 = weighted.mean(Avg_CO2, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage_miles = weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage_km = weighted.mean(Avg_Mileage_km, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Annual_CO2_kg = weighted.mean(Annual_CO2_kg, Vehicle_Stock_GB, na.rm = TRUE),
    Total_Annual_CO2_tonnes = sum(Total_CO2_GB_corrected, na.rm = TRUE),
    .groups = "drop"
  )
#print(co2_trend_by_fuel,n=Inf,width = Inf)

# Step 4: Data coverage analysis
cat("\n=== 2024 DATA COVERAGE ANALYSIS ===\n")
coverage_2024 <- Stock_model %>%
  filter(Data_Year == 2024) %>%
  summarise(
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    Vehicles_with_Data = sum(Vehicle_Stock_GB * Has_Mileage_Data, na.rm = TRUE),
    Coverage_Pct = round(100 * Vehicles_with_Data / Total_Vehicles, 1),
    .groups = "drop"
  )

#print(coverage_2024)


# Step 5: Validation against Greg's data
validation_data <- data.frame(
  Data_Year = c(2019, 2020, 2021, 2022, 2023, 2024),
  Greg_CO2 = c(175.79, 174.69, 173.44, 172.43, 171.29, 170.13)
)

co2_validation <- CO2_trend %>%
  filter(Data_Year >= 2019) %>%
  left_join(validation_data, by = "Data_Year") %>%
  mutate(
    Difference = Avge_CO2 - Greg_CO2,
    Pct_Difference = round(Difference / Greg_CO2 * 100, 1),
    Within_2pct = abs(Pct_Difference) <= 2
  )

cat("\n=== CO2 VALIDATION vs GREG'S DATA ===\n")
#print(co2_validation, width = Inf)



# Step 6: Create scatter data for visualizations
scatter_data <- Stock_model %>%
  filter(!is.na(Avg_CO2), !is.na(Avg_Mileage), Vehicle_Stock_GB > 0, Data_Year == 2024) %>%
  group_by(Fuel_Group, Vehicle_Age) %>%
  summarise(
    Avg_CO2 = weighted.mean(Avg_CO2, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage = weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  )
#print(scatter_data,n=Inf)




# Step 7: Age 3 data with corrected annual CO2 calculation
age3_data <- scatter_data %>%
  filter(Vehicle_Age == 3) %>%
  mutate(
    # Calculate annual CO2 per vehicle (kg) - using calibrated mileage
    Annual_CO2_kg = (Avg_CO2 * Avg_Mileage) / 1000,
    # Format for labels
    CO2_label = paste0(round(Annual_CO2_kg), " kg"),
    Mileage_label = paste0(round(Avg_Mileage/1000, 1), "k km"),
    CO2_rate_label = paste0(round(Avg_CO2), " g/km")
  )

#print(age3_data, n = Inf)

# Step 8: Age 3 comparison table
age3_table <- age3_data %>%
  select(Fuel_Group, Avg_Mileage, Avg_CO2, Total_Vehicles, Annual_CO2_kg) %>%
  mutate(
    Avg_Mileage = round(Avg_Mileage),
    Avg_CO2 = round(Avg_CO2, 1),
    Annual_CO2_kg = round(Annual_CO2_kg),
    `vs Petrol` = ifelse(Fuel_Group == "Petrol", "Baseline",
                         paste0(round((Annual_CO2_kg / 
                                         age3_data$Annual_CO2_kg[age3_data$Fuel_Group == "Petrol"] - 1) * 100, 
                                      1), "%"))
  ) %>%
  arrange(desc(Annual_CO2_kg))

print(age3_table)



# Step 9: Save the results
Stock_model_2024 <- Stock_model %>% 
  filter(Data_Year == 2024) %>% 
  select(-c(Has_Mileage_Data, MOT_Sample_Size))

#write_csv_zipped(Stock_model_2024, "Stock_model(all).csv", row.names = FALSE)




#-------------------------
#visulisation
#-------------------------

# Create age 3 comparison plot
ggplot(age3_data, aes(x = reorder(Fuel_Group, -Annual_CO2_kg), y = Annual_CO2_kg, fill = Fuel_Group)) +
  geom_col(width = 0.7, alpha = 0.9) +
  geom_text(aes(label = CO2_label), vjust = -0.5, size = 4, fontface = "bold") +
  # Add mileage information as secondary annotation
  geom_text(aes(label = paste0("Mileage: ", Mileage_label, "\nRate: ", CO2_rate_label)), 
            vjust = 1.5, color = "white", size = 3.5, fontface = "bold") +
  scale_fill_brewer(palette = "Set1") +
  scale_y_continuous(labels = comma_format(suffix = " kg"), 
                     limits = c(0, max(age3_data$Annual_CO2_kg) * 1.2)) +
  labs(
    title = "Annual CO2 Emissions per Vehicle at Age 3",
    #  subtitle = "Diesel emits 60% more CO₂ than petrol due to higher mileage and emission rate",
    x = "Fuel Type",
    y = "Annual CO2 Emissions (kg per vehicle)",
    # caption = "Note: BEV shows zero tailpipe emissions (excludes electricity generation)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(color = "gray30", size = 12),
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 12),
    panel.grid.major.x = element_blank()
  )


# Create a decomposition of what drives CO2 differences at age 3
decomp_data <- age3_data %>%
  filter(Fuel_Group != "Other") %>%
  mutate(
    # Baseline is petrol
    Emission_effect = Avg_CO2 / age3_data$Avg_CO2[age3_data$Fuel_Group == "Petrol"] - 1,
    Mileage_effect = Avg_Mileage / age3_data$Avg_Mileage[age3_data$Fuel_Group == "Petrol"] - 1,
    Combined_effect = (Emission_effect + 1) * (Mileage_effect + 1) - 1
  )

# Create a waterfall-style visualization
decomp_long <- decomp_data %>%
  select(Fuel_Group, Emission_effect, Mileage_effect, Combined_effect) %>%
  pivot_longer(cols = c(Emission_effect, Mileage_effect, Combined_effect),
               names_to = "Effect_Type",
               values_to = "Percent_Difference") %>%
  mutate(
    Effect_Type = factor(Effect_Type, 
                         levels = c("Emission_effect", "Mileage_effect", "Combined_effect"),
                         labels = c("Emission Rate Effect", "Mileage Effect", "Combined Impact"))
  )

ggplot(decomp_long, aes(x = Fuel_Group, y = Percent_Difference * 100, fill = Effect_Type)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_text(aes(label = paste0(round(Percent_Difference * 100, 1), "%")),
            position = position_dodge(width = 0.7), vjust = -0.5, size = 3.5) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "What Drives CO₂ Differences vs Petrol? (Age 3 Vehicles)",
    subtitle = "Diesel: Higher mileage (41%) + higher emission rate (13%) = 59% more CO₂",
    x = "Fuel Type",
    y = "Percent Difference from Petrol",
    fill = "Effect Type"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(color = "gray30", size = 11),
    legend.position = "bottom"
  )


# Scatter plot: CO2 vs Mileage
library(ggpubr)
ggplot(scatter_data, aes(x = Avg_Mileage, y = Avg_CO2, color = Fuel_Group, size = Total_Vehicles)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, aes(group = Fuel_Group), size = 0.5) +
  facet_wrap(~ Fuel_Group, scales = "free") +
  scale_size_continuous(range = c(1, 10), 
                        breaks = c(10000, 100000, 1000000),
                        labels = scales::label_number(scale = 1e-3, suffix = "k")) +
  labs(
    title = "Relationship Between Annual Mileage and CO2 Emissions by Fuel Type (2024)",
    subtitle = "Point size represents number of vehicles. BEVs show 0 CO2 regardless of mileage.",
    x = "Average Annual Mileage (miles)",
    y = "Average CO2 Emissions (g/km)",
    size = "Number of\nVehicles",
    color = "Fuel Type"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  ) +
  # Add trend line statistics
  stat_cor(aes(label = paste(..rr.label.., ..p.label.., sep = "~`,`~")), 
           label.x.npc = "left", label.y.npc = "top", size = 3)

# 2. CO2 Intensity (CO2 per mile) by Fuel Type
# Calculate CO2 per mile (conversion: 1 km = 0.621371 miles)
co2_intensity_data <- Stock_model %>%
  filter(!is.na(Avg_CO2), !is.na(Avg_Mileage), Vehicle_Stock_GB > 0, Data_Year == 2024) %>%
  mutate(
    # Convert g/km to g/mile (1 km = 0.621371 miles)
    CO2_per_mile = Avg_CO2 / 0.621371,
    # Calculate annual CO2 per vehicle
    Annual_CO2_per_vehicle = CO2_per_mile * Avg_Mileage
  ) %>%
  group_by(Fuel_Group, Vehicle_Age) %>%
  summarise(
    CO2_per_mile = weighted.mean(CO2_per_mile, Vehicle_Stock_GB, na.rm = TRUE),
    Annual_CO2_per_vehicle = weighted.mean(Annual_CO2_per_vehicle, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage = weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  )

# Plot CO2 intensity (g/mile)
ggplot(co2_intensity_data, aes(x = Vehicle_Age, y = CO2_per_mile, color = Fuel_Group)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  scale_y_continuous(labels = scales::label_number(suffix = " g/mile")) +
  labs(
    title = "CO2 Emission Intensity by Vehicle Age and Fuel Type (2024)",
    subtitle = "CO2 per mile driven - BEVs show 0 emissions",
    x = "Vehicle Age (years)",
    y = "CO2 Emissions per Mile (g/mile)",
    color = "Fuel Type"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  ) +
  facet_wrap(~ Fuel_Group, scales = "free_y")

# 3. Annual CO2 per Vehicle vs Mileage
ggplot(co2_intensity_data, aes(x = Avg_Mileage, y = Annual_CO2_per_vehicle, color = Fuel_Group)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, aes(group = Fuel_Group)) +
  scale_y_continuous(labels = scales::label_number(scale = 1e-3, suffix = " kg")) +
  labs(
    title = "Annual CO2 Emissions vs Annual Mileage by Fuel Type (2024)",
    subtitle = "Higher mileage leads to higher total annual CO2 emissions",
    x = "Average Annual Mileage (miles)",
    y = "Annual CO2 per Vehicle (kg)",
    color = "Fuel Type"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  ) +
  # Highlight BEVs with 0 emissions
  annotate("text", x = max(co2_intensity_data$Avg_Mileage) * 0.8, y = 0,
           label = "BEVs: Zero tailpipe emissions\nregardless of mileage",
           color = "green", size = 3.5, fontface = "bold")

# 4. CO2 Efficiency Dashboard (Multi-panel)
library(patchwork)

# Panel A: CO2 trend over time
p_co2_trend <- ggplot(CO2_trend %>% filter(Data_Year >= 2015), 
                      aes(x = Data_Year, y = Avge_CO2)) +
  geom_line(color = "darkred", size = 1.5) +
  geom_point(color = "darkred", size = 3) +
  labs(
    title = "Average CO2 Emissions Trend",
    x = "Year",
    y = "Average CO2 (g/km)"
  ) +scale_x_continuous(
    limits = c(2015, 2024),
    breaks = seq(2015, 2024, by = 3),
    expand = c(0.05, 0.05)
  )+
  theme_minimal()
print(p_co2_trend)

# Panel B: CO2 by fuel type (2024)
co2_by_fuel_2024 <- Stock_model %>%
  filter(Data_Year == 2024, !is.na(Avg_CO2), Vehicle_Stock_GB > 0) %>%
  group_by(Fuel_Group) %>%
  summarise(
    Avg_CO2 = weighted.mean(Avg_CO2, Vehicle_Stock_GB, na.rm = TRUE),
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  )

print(co2_by_fuel_2024,n=Inf)


p_co2_fuel <- ggplot(co2_by_fuel_2024, 
                     aes(x = reorder(Fuel_Group, -Avg_CO2), y = Avg_CO2, fill = Fuel_Group)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(round(Avg_CO2), " g/km")), 
            vjust = -0.5, size = 3.5, fontface = "bold") +
  labs(
    title = "Average CO2 by Fuel Type(2024)",
    x = "Fuel Type",
    y = "Average CO2 (g/km)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
print(p_co2_fuel)

# Panel C: CO2 vs Age
co2_age_2024 <- Stock_model %>%
  filter(Data_Year == 2024, !is.na(Avg_CO2), Vehicle_Stock_GB > 0) %>%
  group_by(Vehicle_Age) %>%
  summarise(
    Avg_CO2 = weighted.mean(Avg_CO2, Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  )
print(co2_age_2024,n=Inf)
p_co2_age <- ggplot(co2_age_2024 %>% filter(Vehicle_Age <= 25), 
                    aes(x = Vehicle_Age, y = Avg_CO2)) +
  geom_line(color = "purple", size = 1.2) +
  geom_smooth(method = "loess", se = FALSE, color = "orange", linetype = "dashed") +
  labs(
    title = "CO2 Emissions by Vehicle Age(2024)",
    x = "Vehicle Age (years)",
    y = "Average CO2 (g/km)"
  ) +
  theme_minimal()
print(p_co2_age)
# Panel D: Mileage vs CO2 correlation
p_correlation <- ggplot(scatter_data, 
                        aes(x = Avg_Mileage, y = Avg_CO2, color = Fuel_Group)) +
  geom_point(size = 3, alpha = 0.7) +
  stat_ellipse(level = 0.68) +  # Show 1 standard deviation ellipse
  labs(
    title = "Mileage-CO2 Relationship(2024)",
    x = "Average Mileage (miles)",
    y = "Average CO2 (g/km)",
    color = "Fuel Type"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")
print(p_correlation)

# Combine all CO2 visualizations
co2_dashboard <- (p_co2_trend | p_co2_fuel) / (p_co2_age | p_correlation)
print(co2_dashboard)



ggsave(
  filename = file.path(out_dir, "Figure_10.png"),
  plot     = co2_dashboard,
  width    = 7.48,
  height   = 6.5,
  units    = "in",
  dpi      = 300,
  bg       = "white"
)



# 5. CO2 Efficiency by Engine Size and Fuel Type
# Prepare data for engine size analysis



# Create CO2 engine data with proper NA handling
co2_engine_data <- Stock_model %>%
  filter(Data_Year == 2024, !is.na(Avg_Mileage), Vehicle_Stock_GB > 0) %>%
  mutate(
    engine_size_category = cut(engine_size,
                               breaks = c(0, 1000, 1500, 2000, 2500, 3000, 4000, 5000, Inf),
                               labels = c("<1L", "1-1.5L", "1.5-2L", "2-2.5L", 
                                          "2.5-3L", "3-4L", "4-5L", ">5L"))
  ) %>%
  filter(!is.na(engine_size_category)) %>%
  group_by(Fuel_Group, engine_size_category) %>%
  summarise(
    Avg_CO2_gkm = if(all(is.na(Avg_CO2))) NA_real_ else 
      weighted.mean(Avg_CO2, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage_miles = weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_CO2_gmile = Avg_CO2_gkm / 0.621371,  # Convert g/km to g/mile
    Vehicle_Count = sum(Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  )

# Alternative: Simpler approach without CO2_per_mile for BEVs
co2_engine_data <- Stock_model %>%
  filter(Data_Year == 2024, !is.na(Avg_Mileage), Vehicle_Stock_GB > 0) %>%
  mutate(
    engine_size_category = cut(engine_size,
                               breaks = c(0, 1000, 1500, 2000, 2500, 3000, 4000, 5000, Inf),
                               labels = c("<1L", "1-1.5L", "1.5-2L", "2-2.5L", 
                                          "2.5-3L", "3-4L", "4-5L", ">5L"))
  ) %>%
  filter(!is.na(engine_size_category)) %>%
  group_by(Fuel_Group, engine_size_category) %>%
  summarise(
    Avg_CO2 = weighted.mean(Avg_CO2, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage = weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
    Vehicle_Count = sum(Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Calculate CO2 per mile only for non-BEV vehicles
  mutate(
    CO2_per_mile = ifelse(Fuel_Group == "BEV", 0, Avg_CO2 / 0.621371),
    # Ensure BEVs show 0 for Avg_CO2 instead of NaN
    Avg_CO2 = ifelse(Fuel_Group == "BEV", 0, Avg_CO2)
  )

# Heatmap: CO2 by Engine Size and Fuel (with improved color scaling)
# ggplot(co2_engine_data, aes(x = engine_size_category, y = Fuel_Group, fill = Avg_CO2)) +
#   geom_tile(color = "white", size = 0.5) +
#   geom_text(aes(label = ifelse(Fuel_Group == "BEV", 
#                                "0 g/km\nBEV",
#                                paste0(round(Avg_CO2), " g/km\n(", round(Avg_Mileage/1000,1), "k)"))), 
#             color = "white", size = 3, fontface = "bold") +
#   scale_fill_gradientn(
#     colors = c("green", "yellow", "orange", "red"),
#     na.value = "gray90",  # For NA values
#     name = "Avg CO2 (g/km)",
#     limits = c(0, max(co2_engine_data$Avg_CO2[!is.na(co2_engine_data$Avg_CO2)], na.rm = TRUE))
#   ) +
#   labs(
#     title = "CO2 Emissions by Engine Size and Fuel Type (2024)",
#     subtitle = "Numbers show: CO2 (g/km) and Annual Mileage (k miles)\nBEVs show 0 tailpipe emissions",
#     x = "Engine Size Category",
#     y = "Fuel Type"
#   ) +
#   theme_minimal() +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust = 1),
#     plot.title = element_text(face = "bold"),
#     plot.subtitle = element_text(size = 10)
#   )

# Alternative visualization: Faceted bar chart
# ggplot(co2_engine_data, aes(x = engine_size_category, y = Avg_CO2, fill = Fuel_Group)) +
#   geom_bar(stat = "identity", position = "dodge") +
#   geom_text(aes(label = paste0(round(Avg_CO2), " g/km")), 
#             position = position_dodge(width = 0.9), 
#             vjust = -0.5, size = 3) +
#   facet_wrap(~ Fuel_Group, scales = "free_y") +
#   scale_fill_brewer(palette = "Set2") +
#   labs(
#     title = "CO2 Emissions by Engine Size and Fuel Type (2024)",
#     subtitle = "BEVs show 0 emissions across all engine sizes",
#     x = "Engine Size Category",
#     y = "Average CO2 (g/km)"
#   ) +
#   theme_minimal() +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust = 1),
#     legend.position = "none"
#   )

# # Scatter plot: CO2 vs Engine Size with mileage as bubble size
# ggplot(co2_engine_data %>% filter(Fuel_Group != "BEV"), 
#        aes(x = engine_size_category, y = Avg_CO2, color = Fuel_Group)) +
#   geom_point(aes(size = Vehicle_Count), alpha = 0.7) +
#   geom_line(aes(group = Fuel_Group), size = 0.5, alpha = 0.5) +
#   scale_size_continuous(range = c(3, 12), 
#                         breaks = c(10000, 100000, 1000000),
#                         labels = scales::label_number(scale = 1e-3, suffix = "k")) +
#   labs(
#     title = "CO2 Emissions by Engine Size and Fuel Type (2024)",
#     subtitle = "Bubble size represents number of vehicles. BEVs excluded (0 emissions).",
#     x = "Engine Size Category",
#     y = "Average CO2 (g/km)",
#     size = "Number of Vehicles",
#     color = "Fuel Type"
#   ) +
#   theme_minimal() +
#   theme(
#     legend.position = "bottom",
#     axis.text.x = element_text(angle = 45, hjust = 1)
#   ) +
#   # Add BEV annotation
#   annotate("text", x = 4, y = max(co2_engine_data$Avg_CO2, na.rm = TRUE) * 0.9,
#            label = "BEVs: 0 g/km\nfor all engine sizes",
#            color = "darkgreen", size = 4, fontface = "bold")
# 


# 6. Cumulative CO2 Impact Analysis
# Calculate total annual CO2 emissions by fuel type
total_co2_impact <- Stock_model %>%
  filter(Data_Year == 2024, !is.na(Avg_CO2), !is.na(Avg_Mileage), Vehicle_Stock_GB > 0) %>%
  mutate(
    Annual_CO2_per_vehicle = (Avg_CO2 / 0.621371) * Avg_Mileage,  # g/mile * miles = g
    Total_Annual_CO2 = Annual_CO2_per_vehicle * Vehicle_Stock_GB  # Total g
  ) %>%
  group_by(Fuel_Group) %>%
  summarise(
    Total_CO2_tonnes = sum(Total_Annual_CO2, na.rm = TRUE) / 1e6,  # Convert to tonnes
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    Avg_CO2_per_vehicle_tonnes = Total_CO2_tonnes / Total_Vehicles,
    .groups = "drop"
  )

# Bar plot of total CO2 impact
ggplot(total_co2_impact, aes(x = reorder(Fuel_Group, -Total_CO2_tonnes), 
                             y = Total_CO2_tonnes / 1e6, fill = Fuel_Group)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(round(Total_CO2_tonnes / 1e6, 1), "M tonnes\n",
                               round(Avg_CO2_per_vehicle_tonnes, 1), " t/veh")),
            vjust = -0.3, size = 3) +
  scale_y_continuous(labels = scales::label_number(suffix = "M tonnes")) +
  labs(
    title = "Total Annual CO2 Emissions by Fuel Type (2024)",
    subtitle = "Includes both emission rate and mileage impact",
    x = "Fuel Type",
    y = "Total Annual CO2 Emissions (Million tonnes)",
    caption = "BEVs contribute 0 tailpipe emissions despite higher average mileage"
  ) +
  theme_minimal() +
  theme(legend.position = "none")







#===============================================
# VEHICLE CLASS ANALYSIS: MILEAGE & CO2 PATTERNS
#===============================================

# Check unique vehicle classes
vehicle_classes <- unique(Stock_model$vehicle_class)
cat("Number of vehicle classes:", length(vehicle_classes), "\n")
print(vehicle_classes)

# 1. Extract size category from vehicle_class for better ordering
Stock_model_plot <- Stock_model %>%
  mutate(
    # Extract size category (Small, Medium, Large, Very Large, Unsized, Unclassified)
    size_category = case_when(
      grepl("Small", vehicle_class) ~ "Small",
      grepl("Medium", vehicle_class) ~ "Medium", 
      grepl("Large", vehicle_class) & !grepl("Very Large", vehicle_class) ~ "Large",
      grepl("Very Large", vehicle_class) ~ "Very Large",
      grepl("Unsized", vehicle_class) ~ "Unsized",
      grepl("Unclassified", vehicle_class) ~ "Unclassified",
      TRUE ~ "Other"
    ),
    # Extract fuel type
    fuel_type = case_when(
      grepl("Petrol", vehicle_class) ~ "Petrol",
      grepl("Diesel", vehicle_class) ~ "Diesel",
      grepl("BEV", vehicle_class) ~ "BEV",
      grepl("HEV", vehicle_class) ~ "HEV",
      grepl("PHEV", vehicle_class) ~ "PHEV",
      TRUE ~ "Other"
    ),
    # Create ordered factor for size
    size_category = factor(size_category, 
                           levels = c("Small", "Medium", "Large", "Very Large", "Unsized", "Unclassified"))
  )%>%filter(size_category != "Unclassified" & !str_detect(size_category, "Unsized"),fuel_type !="Other") 

# 2. Summary by Vehicle Class (2024 data)
class_summary_2024 <- Stock_model_plot %>%
  filter(Data_Year == 2024, !is.na(Avg_Mileage), Vehicle_Stock_GB > 0,
         vehicle_class != "Unclassified" & !grepl("Unsized", vehicle_class)) %>%
  group_by(vehicle_class, size_category, Fuel_Group) %>%
  summarise(
    Avg_CO2 = if(all(is.na(Avg_CO2))) 0 else 
      weighted.mean(Avg_CO2, Vehicle_Stock_GB, na.rm = TRUE),
    Avg_Mileage = weighted.mean(Avg_Mileage, Vehicle_Stock_GB, na.rm = TRUE),
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),  # RENAMED FROM Vehicle_Count
    Total_Mileage = sum(Total_Mileage_GB, na.rm = TRUE),
    Avg_Engine_Size = weighted.mean(engine_size, Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    CO2_per_mile = ifelse(Fuel_Group == "BEV", 0, Avg_CO2 / 0.621371),
    Annual_CO2_per_vehicle = CO2_per_mile * Avg_Mileage,
    # Calculate share of total
    Share_of_Vehicles = Total_Vehicles / sum(Total_Vehicles) * 100,
    Share_of_Mileage = Total_Mileage / sum(Total_Mileage) * 100
  )
#print(class_summary_2024)
# Print summary table
# cat("\n=== VEHICLE CLASS SUMMARY (2024) ===\n")
# print(class_summary_2024 %>% 
#         select(vehicle_class, size_category, Fuel_Group, 
#                Total_Vehicles, Avg_Mileage, Avg_CO2, 
#                Share_of_Vehicles, Share_of_Mileage) %>%
#         arrange(desc(Total_Vehicles)), n = 30)



paper_emissions_table <- class_summary_2024 %>%
  filter(Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV","BEV")) %>%
  group_by(Fuel_Group, size_category) %>%
  summarise(
    Avg_CO2_gkm       = weighted.mean(Avg_CO2, Total_Vehicles, na.rm = TRUE),
    Avg_Mileage_miles = weighted.mean(Avg_Mileage, Total_Vehicles, na.rm = TRUE),
    Annual_CO2_tonnes = weighted.mean(Annual_CO2_per_vehicle, Total_Vehicles, na.rm = TRUE) / 10^6,
    N_Vehicles        = sum(Total_Vehicles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(size_category = factor(size_category, levels = c("Small","Medium","Large","Very Large"))) %>%
  arrange(Fuel_Group, size_category)

#print(paper_emissions_table, n = Inf)



paper_emissions_table %>% filter(N_Vehicles < 1000) %>% print()

paper_age_table <- scatter_data %>%   # or Stock_model filtered to 2024
  mutate(age_band = cut(Vehicle_Age, breaks = c(-1,5,10,15,23),
                        labels = c("0-5","6-10","11-15","16-23"))) %>%
  group_by(Fuel_Group, age_band) %>%
  summarise(
    Avg_CO2_gkm = weighted.mean(Avg_CO2, Total_Vehicles, na.rm = TRUE),
    Avg_Mileage = weighted.mean(Avg_Mileage, Total_Vehicles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Fuel_Group, age_band)



paper_age_size_table <- Stock_model_plot %>%   # or whichever object has Vehicle_Age + size_category + Fuel_Group
  filter(Data_Year == 2024, Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV")) %>%
  mutate(age_band = cut(Vehicle_Age, breaks = c(-1,5,10,15,23),
                        labels = c("0-5","6-10","11-15","16-23"))) %>%
  group_by(Fuel_Group, age_band, size_category) %>%
  summarise(
    Avg_CO2 = weighted.mean(Avg_CO2, Vehicle_Stock_GB, na.rm = TRUE),
    N = sum(Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(N >= 1000) %>%    # drop thin cells at this finer grain
  arrange(Fuel_Group, age_band, size_category)

#print(paper_age_size_table, n = Inf)






# 1. Check what's using memory
sort(sapply(ls(), function(x) format(object.size(get(x)), units = "MB")), decreasing = TRUE)
# Or more readable:
library(pryr)
mem_used()
object_size(Stock_prepared)
object_size(Stock_model)
object_size(full_stock_model)

# 2. Remove objects you no longer need
rm(Stock_prepared, Stock_model_calibrated, DVLA, DVLA_prepared, DVLA_collapsed_v2)
gc()  # force garbage collection

# 3. Then run the chunk


# Directly test the size-mix story: has the size distribution shifted toward
# larger vehicles in the newest cohort vs the middle-aged one?
size_mix_by_age <- Stock_model_plot %>%
  filter(Data_Year == 2024, Fuel_Group %in% c("Petrol","Diesel")) %>%
  mutate(age_band = cut(Vehicle_Age, breaks = c(-1,5,10,15,23),
                        labels = c("0-5","6-10","11-15","16-23"))) %>%
  group_by(Fuel_Group, age_band, size_category) %>%
  summarise(N = sum(Vehicle_Stock_GB, na.rm = TRUE), .groups = "drop") %>%
  group_by(Fuel_Group, age_band) %>%
  mutate(Share = round(100 * N / sum(N), 1)) %>%
  ungroup() %>%
  select(Fuel_Group, age_band, size_category, Share) %>%
  pivot_wider(names_from = size_category, values_from = Share, values_fill = 0)

#print(size_mix_by_age, n = Inf)


# 
# 
# # 3. HEATMAP: CO2 by Vehicle Class and Size
# ggplot(class_summary_2024, 
#        aes(x = size_category, y = reorder(Fuel_Group, Avg_CO2), fill = Avg_CO2)) +
#   geom_tile(color = "white", size = 0.8) +
#   geom_text(aes(label = paste0(round(Avg_CO2), "\n", round(Avg_Mileage/1000,1), "k")),
#             color = "white", size = 3.5, fontface = "bold") +
#   scale_fill_gradientn(
#     colors = c("green", "yellow", "orange", "red", "darkred"),
#     na.value = "gray90",
#     name = "Avg CO2 (g/km)",
#     limits = c(0, max(class_summary_2024$Avg_CO2, na.rm = TRUE))
#   ) +
#   labs(
#     title = "CO2 Emissions and Mileage by Vehicle Size and Fuel Type (2024)",
#     subtitle = "Numbers show: CO2 (g/km) and Annual Mileage (thousands)\nTile size represents number of vehicles",
#     x = "Vehicle Size Category",
#     y = "Fuel Type"
#   ) +
#   theme_minimal() +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust = 1, face = "bold"),
#     axis.text.y = element_text(face = "bold"),
#     plot.title = element_text(face = "bold", size = 14),
#     plot.subtitle = element_text(size = 10),
#     panel.grid = element_blank()
#   )

# # 4. BUBBLE CHART: CO2 vs Mileage by Vehicle Class
# ggplot(class_summary_2024, 
#        aes(x = Avg_Mileage, y = Avg_CO2, color = size_category, size = Total_Vehicles)) +
#   geom_point(alpha = 0.8) +
#   geom_text(aes(label = Fuel_Group), 
#             size = 3, vjust = -1.2, fontface = "bold", check_overlap = TRUE) +
#   scale_size_continuous(
#     range = c(2, 20),
#     breaks = c(10000, 100000, 1000000, 5000000),
#     labels = scales::label_number(scale = 1e-3, suffix = "k"),
#     name = "Number of Vehicles"
#   ) +
#   scale_color_brewer(palette = "Set1", name = "Vehicle Size") +
#   labs(
#     title = "CO2 vs Annual Mileage by Vehicle Class (2024)",
#     subtitle = "Bubble size = Number of vehicles. BEVs cluster at bottom left (0 CO2).",
#     x = "Average Annual Mileage (miles)",
#     y = "Average CO2 Emissions (g/km)",
#     caption = "Note: Higher mileage + higher CO2 = greater environmental impact"
#   ) +
#   theme_minimal() +
#   theme(
#     legend.position = "bottom",
#     plot.title = element_text(face = "bold", size = 14),
#     panel.grid.major = element_line(color = "gray90")
#   ) +
#   # Highlight key areas
#   annotate("rect", xmin = 5000, xmax = 15000, ymin = 0, ymax = 50,
#            alpha = 0.1, fill = "green") +
#   annotate("text", x = 10000, y = 25, 
#            label = "Low Impact:\nLow CO2, Moderate Mileage", 
#            color = "darkgreen", size = 3) +
#   annotate("rect", xmin = 8000, xmax = 15000, ymin = 150, ymax = 250,
#            alpha = 0.1, fill = "red") +
#   annotate("text", x = 11500, y = 200, 
#            label = "High Impact:\nHigh CO2, High Mileage", 
#            color = "darkred", size = 3)

# 5. FACETED BAR CHART: Mileage by Vehicle Class
ggplot(class_summary_2024 %>% filter(!size_category %in% c("Unsized", "Unclassified")),
       aes(x = reorder(vehicle_class, Avg_Mileage), y = Avg_Mileage, fill = Fuel_Group)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(round(Avg_Mileage), " mi\n", 
                               round(Total_Vehicles/1000, 0), "k veh")),
            size = 2.8, hjust = 0.5, vjust = -0.3) +
  facet_wrap(~ size_category, scales = "free", nrow = 1) +
  scale_fill_brewer(palette = "Set2", name = "Fuel Type") +
  scale_y_continuous(labels = scales::comma, limits = c(0, NA)) +
  labs(
    title = "Annual Mileage by Vehicle Class and Size (2024)",
    subtitle = "Numbers show: Average mileage and vehicle count (thousands)",
    x = "Vehicle Class",
    y = "Average Annual Mileage (miles)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    strip.text = element_text(face = "bold", size = 11),
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14)
  )

# # If you want to keep the original vehicle_class but show just the fuel
# class_summary_2024_simple <- class_summary_2024 %>%
#   filter(!size_category %in% c("Unsized", "Unclassified"),Fuel_Group !="BEV") %>%
#   mutate(
#     # Remove size prefix from vehicle_class
#     fuel_simple = gsub("(Small |Medium |Large |Very Large )", "", vehicle_class),
#     fuel_simple = factor(fuel_simple, levels = c("BEV", "HEV", "PHEV", "Petrol", "Diesel"))
#   )
# 
# p_class_simple <- ggplot(class_summary_2024_simple,
#                          aes(x = size_category, y = Avg_CO2, fill = fuel_simple)) +
#   geom_bar(stat = "identity", position = "stack") +
#   geom_text(aes(label = paste0(round(Avg_CO2), " g/km")),
#             position = position_stack(vjust = 0.5),   # centre label in each segment
#             size = 3) +
#   scale_fill_manual(values = c(
#     "BEV"    = "#4DAF4A",
#     "HEV"    = "#F18F01",
#     "PHEV"   = "#984EA3",
#     "Petrol" = "#377EB8",
#     "Diesel" = "#E41A1C"
#   ), name = "Fuel Type") +
#   labs(
#     x = "Vehicle Size",
#     y = "Average CO2 Emissions (g/km)"
#   ) +
#   theme_minimal() +
#   theme(
#     axis.text.x = element_text(angle = 0, hjust = 0.5, size = 10, face = "bold"),
#     legend.position = "bottom",
#     plot.title = element_text(face = "bold", size = 14),
#     panel.grid.major.x = element_blank()
#   )
# 
# print(p_class_simple)
# #a grouped (dodged) bar
# p_class_simple <- ggplot(class_summary_2024_simple,
#                          aes(x = size_category, y = Avg_CO2, fill = fuel_simple)) +
#   geom_col(position = position_dodge(width = 0.8), width = 0.7) +
#   geom_text(aes(label = round(Avg_CO2)),
#             position = position_dodge(width = 0.8),
#             vjust = -0.4, size = 3) +
#   scale_fill_manual(values = c(
#     "BEV"    = "#4DAF4A",
#     "HEV"    = "#F18F01",
#     "PHEV"   = "#984EA3",
#     "Petrol" = "#377EB8",
#     "Diesel" = "#E41A1C"
#   ), name = "Fuel Type") +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
#   labs(x = "Vehicle Size", y = "Average CO2 Emissions (g/km)") +
#   theme_minimal() +
#   theme(
#     axis.text.x = element_text(size = 10, face = "bold"),
#     legend.position = "bottom",
#     panel.grid.major.x = element_blank()
#   )
# 
# print(p_class_simple)

# 7. STACKED AREA: Vehicle Distribution by Class
vehicle_distribution <- Stock_model_plot %>%
  filter(Data_Year == 2024, Vehicle_Stock_GB > 0) %>%
  mutate(
    simple_class = case_when(
      grepl("Petrol", vehicle_class) ~ "Petrol",
      grepl("Diesel", vehicle_class) ~ "Diesel",
      grepl("BEV", vehicle_class) ~ "BEV",
      grepl("HEV", vehicle_class) ~ "HEV",
      grepl("PHEV", vehicle_class) ~ "PHEV",
      TRUE ~ "Other"
    )
  ) %>%
  group_by(size_category, simple_class) %>%
  summarise(
    Total_Vehicles = sum(Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  )

# ggplot(vehicle_distribution %>% filter(!size_category %in% c("Unsized", "Unclassified")),
#        aes(x = size_category, y = Total_Vehicles, fill = simple_class)) +
#   geom_bar(stat = "identity", position = "fill") +
#   geom_text(aes(label = paste0(round(Total_Vehicles/sum(Total_Vehicles)*100,0), "%")),
#             position = position_fill(vjust = 0.5), size = 3, color = "white") +
#   scale_fill_brewer(palette = "Set3", name = "Fuel Type") +
#   scale_y_continuous(labels = scales::percent_format()) +
#   labs(
#     title = "Vehicle Fleet Composition by Size Category (2024)",
#     subtitle = "Percentage distribution of fuel types within each vehicle size",
#     x = "Vehicle Size Category",
#     y = "Percentage of Vehicles"
#   ) +
#   theme_minimal() +
#   theme(
#     legend.position = "bottom",
#     plot.title = element_text(face = "bold", size = 14)
#   )

# 8. DUAL-AXIS PLOT: Mileage and CO2 by Size Category
size_summary <- class_summary_2024 %>%
  filter(!size_category %in% c("Unsized", "Unclassified")) %>%
  group_by(size_category) %>%
  summarise(
    Weighted_Avg_CO2 = weighted.mean(Avg_CO2, Total_Vehicles, na.rm = TRUE),
    Weighted_Avg_Mileage = weighted.mean(Avg_Mileage, Total_Vehicles, na.rm = TRUE),
    Total_Vehicles = sum(Total_Vehicles, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(size_summary) +
  geom_bar(aes(x = size_category, y = Weighted_Avg_Mileage), 
           stat = "identity", fill = "steelblue", alpha = 0.7, width = 0.6) +
  geom_line(aes(x = size_category, y = Weighted_Avg_CO2 * 50, group = 1), 
            color = "darkred", size = 2) +
  geom_point(aes(x = size_category, y = Weighted_Avg_CO2 * 50), 
             color = "darkred", size = 4) +
  scale_y_continuous(
    name = "Average Annual Mileage (miles)",
    sec.axis = sec_axis(~./50, name = "Average CO2 (g/km)")
  ) +
  labs(
    # title = "Mileage and CO2 Trends by Vehicle Size (2024)",
    # subtitle = "Bars: Average Mileage | Line: Average CO2 (right axis)\nLarger vehicles have higher CO2 but similar or lower mileage",
    x = "Vehicle Size Category"
  ) +
  theme_minimal() +
  theme(
    axis.title.y = element_text(color = "steelblue", size = 12, face = "bold"),
    axis.title.y.right = element_text(color = "darkred", size = 12, face = "bold"),
    axis.text.y = element_text(color = "steelblue"),
    axis.text.y.right = element_text(color = "darkred"),
    plot.title = element_text(face = "bold", size = 14)
  ) +
  geom_text(aes(x = size_category, y = Weighted_Avg_Mileage, 
                label = paste0(round(Weighted_Avg_Mileage))),
            vjust = -0.5, color = "steelblue", fontface = "bold") +
  geom_text(aes(x = size_category, y = Weighted_Avg_CO2 * 50, 
                label = paste0(round(Weighted_Avg_CO2))),
            vjust = -1.5, color = "darkred", fontface = "bold")

# 9. RADAR/SPIDER CHART for comprehensive comparison
# Install and load fmsb package if needed
if (!require(fmsb)) install.packages("fmsb")
library(fmsb)

# Prepare data for radar chart (top 10 vehicle classes by count)
top_classes <- class_summary_2024 %>%
  arrange(desc(Total_Vehicles)) %>%
  head(10) %>%
  select(vehicle_class, Avg_Mileage, Avg_CO2, Total_Vehicles) %>%
  mutate(
    # Normalize values for radar chart (0-100 scale)
    Mileage_Score = (Avg_Mileage - min(Avg_Mileage)) / 
      (max(Avg_Mileage) - min(Avg_Mileage)) * 100,
    CO2_Score = (Avg_CO2 - min(Avg_CO2)) / 
      (max(Avg_CO2) - min(Avg_CO2)) * 100,
    Vehicle_Score = (Total_Vehicles - min(Total_Vehicles)) / 
      (max(Total_Vehicles) - min(Total_Vehicles)) * 100
  )

# Print top classes table
cat("\n=== TOP 10 VEHICLE CLASSES BY COUNT (2024) ===\n")
print(top_classes %>% 
        select(vehicle_class, Total_Vehicles, Avg_Mileage, Avg_CO2) %>%
        arrange(desc(Total_Vehicles)))

# 10. DENSITY PLOT: Mileage Distribution by Vehicle Class
# Sample data for density plot (using individual rows weighted by vehicle count)
set.seed(123)
density_data <- Stock_model_plot %>%
  filter(Data_Year == 2024, !is.na(Avg_Mileage), Vehicle_Stock_GB > 0) %>%
  # Take top 8 most common classes for clarity
  group_by(vehicle_class) %>%
  filter(sum(Vehicle_Stock_GB, na.rm = TRUE) > 100000) %>%
  ungroup() %>%
  # Sample rows weighted by vehicle count
  sample_n(min(10000, nrow(.)), weight = Vehicle_Stock_GB, replace = TRUE)
#print(density_data,n=Inf)

# Create mileage table by age group, size category, and fuel type
library(dplyr)
library(tidyr)

mileage_table <- density_data %>%
  # Create age groups
  mutate(
    age_group = case_when(
      Vehicle_Age >= 0 & Vehicle_Age <= 5 ~ "0-5 years",
      Vehicle_Age >= 6 & Vehicle_Age <= 10 ~ "6-10 years",
      Vehicle_Age >= 11 & Vehicle_Age <= 15 ~ "11-15 years",
      Vehicle_Age >= 16 & Vehicle_Age <= 23 ~ "16-23 years",
      TRUE ~ "Other"
    )
  ) %>%
  filter(age_group != "Other", !is.na(fuel_type)) %>%
  
  # Group and calculate average mileage
  group_by(age_group, size_category, fuel_type) %>%
  summarise(
    avg_mileage = round(mean(Avg_Mileage, na.rm = TRUE), 0),
    vehicle_count = sum(Vehicle_Stock_GB, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  
  # Create the wide format table - MILEAGE ONLY
  pivot_wider(
    id_cols = c(age_group, size_category),
    names_from = fuel_type,
    values_from = avg_mileage,
    values_fill = 0
  ) %>%
  
  # Sort by age group and size category
  arrange(
    factor(age_group, levels = c("0-5 years", "6-10 years", "11-15 years", "16-23 years")),
    factor(size_category, levels = c("Small", "Medium", "Large", "Very Large"))
  )

# View the mileage table
cat("\n=== AVERAGE MILEAGE BY AGE GROUP, SIZE CATEGORY, AND FUEL TYPE ===\n")
#print(mileage_table, n = Inf)


# First get baseline (Small Petrol) for each age group
baseline_data <- density_data %>%
  mutate(
    age_group = case_when(
      Vehicle_Age >= 0 & Vehicle_Age <= 5 ~ "0-5 years",
      Vehicle_Age >= 6 & Vehicle_Age <= 10 ~ "6-10 years",
      Vehicle_Age >= 11 & Vehicle_Age <= 15 ~ "11-15 years",
      Vehicle_Age >= 16 & Vehicle_Age <= 23 ~ "16-23 years",
      TRUE ~ "Other"
    )
  ) %>%
  filter(age_group != "Other", fuel_type == "Petrol", size_category == "Small") %>%
  group_by(age_group) %>%
  summarise(baseline_mileage = mean(Avg_Mileage, na.rm = TRUE), .groups = "drop")

# Calculate ratios
ratio_table <- density_data %>%
  mutate(
    age_group = case_when(
      Vehicle_Age >= 0 & Vehicle_Age <= 5 ~ "0-5 years",
      Vehicle_Age >= 6 & Vehicle_Age <= 10 ~ "6-10 years",
      Vehicle_Age >= 11 & Vehicle_Age <= 15 ~ "11-15 years",
      Vehicle_Age >= 16 & Vehicle_Age <= 23 ~ "16-23 years",
      TRUE ~ "Other"
    )
  ) %>%
  filter(age_group != "Other", !is.na(fuel_type)) %>%
  group_by(age_group, size_category, fuel_type) %>%
  summarise(
    avg_mileage = mean(Avg_Mileage, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(baseline_data, by = "age_group") %>%
  mutate(
    mileage_ratio = round(avg_mileage / baseline_mileage, 2),
    display = paste0(round(avg_mileage, 0), " (", mileage_ratio, "x)")
  ) %>%
  select(age_group, size_category, fuel_type, display) %>%
  pivot_wider(
    id_cols = c(age_group, size_category),
    names_from = fuel_type,
    values_from = display,
    values_fill = "0 (0x)"
  ) %>%
  arrange(
    factor(age_group, levels = c("0-5 years", "6-10 years", "11-15 years", "16-23 years")),
    factor(size_category, levels = c("Small", "Medium", "Large", "Very Large"))
  )

#print(ratio_table, n = Inf)




#visualization 

ggplot(density_data, aes(x = Avg_Mileage, fill = fuel_type)) +
  geom_density(alpha = 0.6) +
  facet_wrap(~ size_category, scales = "free_y") +
  scale_fill_brewer(palette = "Set2", name = "Fuel Type") +
  labs(
    # title = "Mileage Distribution by Vehicle Size Category (2024)",
    # subtitle = "Density plots show mileage patterns for different vehicle sizes",
    x = "Annual Mileage (miles)",
    y = "Density"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14)
  )
#Option B — ECDF
ggplot(density_data, aes(x = Avg_Mileage, color = fuel_type, weight = Vehicle_Stock_GB)) +
  stat_ecdf(size = 1) +
  facet_wrap(~ size_category) +
  scale_y_continuous(labels = scales::percent) +
  scale_color_brewer(palette = "Set2", name = "Fuel Type") +
  labs(
    x = "Annual Mileage (miles)",
    y = "Cumulative % of Vehicles"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

#Option C —
# 
# ggplot(density_data, aes(x = fuel_type, y = Avg_Mileage, fill = fuel_type)) +
#   geom_violin(alpha = 0.6, scale = "width") +
#   geom_boxplot(width = 0.15, alpha = 0.7, outlier.shape = NA) +
#   facet_wrap(~ size_category) +
#   scale_fill_brewer(palette = "Set2") +
#   scale_y_continuous(labels = scales::comma) +
#   labs(x = "Fuel Type", y = "Annual Mileage (miles)") +
#   theme_minimal() +
#   theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))

#4-8 years
density_data_peak <- density_data %>%
  filter(Vehicle_Age >= 4, Vehicle_Age <= 8)

ggplot(density_data_peak, aes(x = Avg_Mileage, fill = fuel_type)) +
  geom_density(alpha = 0.6) +
  facet_wrap(~ size_category, scales = "free_y") +
  scale_fill_brewer(palette = "Set2", name = "Fuel Type") +
  labs(
    # title = "Mileage Distribution by Vehicle Size (Peak Usage: 4-8 Years)",
    #subtitle = "Clearest view of size-mileage relationship",
    x = "Annual Mileage (miles)",
    y = "Density"
  ) +
  theme_minimal()+
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14))


# #(0-3 years) 
# 
# density_data_new <- density_data %>%
#   filter(Vehicle_Age <= 3)
# print(density_data_new,n=Inf)
# ggplot(density_data_new, aes(x = Avg_Mileage, fill = fuel_type)) +
#   geom_density(alpha = 0.6) +
#   facet_wrap(~ size_category, scales = "free_y") +
#   labs(title = "Mileage Distribution by Vehicle Size (New: 0-3 Years)")


# 
# 
# #(9-15 years)
# 
# density_data_mature <- density_data %>%
#   filter(Vehicle_Age >= 9, Vehicle_Age <= 15)
# 
# ggplot(density_data_mature, aes(x = Avg_Mileage, fill = fuel_type)) +
#   geom_density(alpha = 0.6) +
#   facet_wrap(~ size_category, scales = "free_y") +
#   labs(title = "Mileage Distribution by Vehicle Size (Mature: 9-15 Years)")


#Three-Panel Comparison
# 
# # Create age-filtered datasets
# density_data %>%
#   mutate(age_group = case_when(
#     Vehicle_Age <= 3 ~ "New (0-3 yrs)",
#     Vehicle_Age >= 4 & Vehicle_Age <= 8 ~ "Peak (4-8 yrs)",
#     Vehicle_Age >= 9 ~ "Mature (9+ yrs)"
#   )) %>%
#   filter(!is.na(age_group)) %>%
#   
#   ggplot(aes(x = Avg_Mileage, fill = fuel_type)) +
#   geom_density(alpha = 0.6) +
#   facet_grid(age_group ~ size_category, scales = "free_y") +
#   scale_fill_brewer(palette = "Set2", name = "Fuel Type") +
#   labs(
#     title = "Mileage Distribution by Vehicle Size and Age",
#     subtitle = "The size-mileage relationship changes dramatically with vehicle age",
#     x = "Annual Mileage (miles)",
#     y = "Density"
#   ) +
#   theme_minimal() +
#   theme(
#     legend.position = "bottom",
#     strip.text = element_text(face = "bold"),
#     axis.text.x = element_text(angle = 45, hjust = 1)
#   )
# 
# 


# 11. SUMMARY TABLE with kableExtra
library(kableExtra)

summary_table_formatted <- class_summary_2024 %>%
  mutate(
    `Vehicles (k)` = round(Total_Vehicles / 1000, 0),
    `Avg Mileage` = round(Avg_Mileage, 0),
    `Avg CO2 (g/km)` = round(Avg_CO2, 0),
    `Share of Fleet %` = round(Share_of_Vehicles, 1),
    `Share of Mileage %` = round(Share_of_Mileage, 1)
  ) %>%
  select(
    `Vehicle Class` = vehicle_class,
    Size = size_category,
    Fuel = Fuel_Group,
    `Vehicles (k)`,
    `Avg Mileage`,
    `Avg CO2 (g/km)`,
    `Share of Fleet %`,
    `Share of Mileage %`
  ) %>%
  arrange(desc(`Vehicles (k)`))


kable(summary_table_formatted, align = c("l", "l", "l", "c", "c", "c", "c", "c")) %>%
  kable_styling(
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width = FALSE,
    font_size = 12
  ) %>%
  row_spec(0, bold = TRUE, background = "#2c3e50", color = "white") %>%
  column_spec(1, bold = TRUE) %>%
  column_spec(4:8, background = "#ecf0f1") %>%
  add_header_above(c(" " = 3, "Key Metrics" = 5)) %>%
  footnote(
    general = "BEVs show 0 g/km CO2 emissions. Vehicle count in thousands.",
    general_title = "Note:"
  )


#########################################################################################################################################
# ============================================================
# 🚗 FUEL TYPE FORECASTING MODEL (IMPROVED VERSION)
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(forecast)
library(stringr)
library(nls2)
library(purrr)

# ------------------------------------------------------------
# 1️⃣ PREPARE INPUT DATA
# ------------------------------------------------------------
library(arrow)

join_final_complete <- read_parquet(file.path(data_dir, "join_final_complete.parquet"))
join_final_complete <- join_final_complete %>%
  rename(Fleet_Count = Vehicle_Stock_GB)

summary_table <- join_final_complete %>%
  group_by(Fuel_Group, Data_Year) %>%
  summarise(
    total_fleet = sum(Fleet_Count, na.rm = TRUE),
    Avg_Vehicle_Age = weighted.mean(Vehicle_Age, Fleet_Count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Data_Year, desc(total_fleet))

print(summary_table)

# Filter out "Other" if not needed
fuel_percentages <- summary_table %>%
  
  group_by(Data_Year) %>%
  mutate(
    yearly_total = sum(total_fleet, na.rm = TRUE),
    percentage = (total_fleet / yearly_total) * 100
  ) %>%
  ungroup()
print(fuel_percentages )

# ------------------------------------------------------------

fuel_summary_table <- fuel_percentages %>%
  select(Data_Year, Fuel_Group, percentage) %>%
  # ADD THIS: Group and sum any duplicates
  group_by(Data_Year, Fuel_Group) %>%
  summarise(
    percentage = sum(percentage, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  
  pivot_wider(
    names_from = Fuel_Group,
    values_from = percentage,
    values_fill = 0
  ) %>%
  # Calculate row sums to verify they equal 1
  mutate(
    Total_Sum = rowSums(select(., -Data_Year)),
    Check = round(Total_Sum, 10) == 100  # Allow for tiny floating-point errors
  ) %>%
  select(Data_Year,BEV, Diesel, HEV,PHEV, Petrol, Total_Sum, Check)

# Print the summary table
cat("Fuel Type Composition Summary (Proportions Summing to 1):\n")
print(fuel_summary_table, n = 20)



cars_Numbers <-fuel_percentages %>% select(Data_Year,Fuel_Group,total_fleet)%>%
  pivot_wider(
    names_from = Fuel_Group,
    values_from = total_fleet,
    values_fill = 0,
    values_fn = sum  # This tells pivot_wider how to handle duplicates
  )%>%
  mutate(Total_Nu=rowSums(select(.,-Data_Year)))

cat("total_numer of vehicles")
print(cars_Numbers,n=30)
##########################################################
#------------------------------------------------------------
# 2️⃣ DEFINE FORECAST FUNCTION (auto-detect model type)
# ------------------------------------------------------------

#=======================
#create liner forecast
#=======================
forecast_fuel <- function(fuel_data, years_ahead = 10) {
  # Defensive extraction
  fuel_name <- unique(na.omit(fuel_data$Fuel))
  if (length(fuel_name) == 0) fuel_name <- "Unknown"
  
  # Time series
  ts_data <- ts(fuel_data$percentage, start = min(fuel_data$Data_Year, na.rm = TRUE))
  
  # Models
  model_linear <- lm(percentage ~ Data_Year, data = fuel_data)
  model_ets <- ets(ts_data)
  
  # Optional logistic model
  logistic_fit <- NULL
  if (nrow(fuel_data) >= 5 && diff(range(fuel_data$percentage, na.rm = TRUE)) > 1) {
    logistic_fit <- tryCatch(
      nls(percentage ~ SSlogis(Data_Year, Asym, xmid, scal), data = fuel_data),
      error = function(e) NULL
    )
  }
  
  # Future years
  future_years <- data.frame(
    Data_Year = seq(max(fuel_data$Data_Year, na.rm = TRUE) + 1,
                    max(fuel_data$Data_Year, na.rm = TRUE) + years_ahead)
  )
  
  # Predictions
  linear_pred <- predict(model_linear, newdata = future_years)
  ets_pred <- forecast(model_ets, h = years_ahead)$mean
  
  # Choose model
  use_logistic <- !is.null(logistic_fit) &&
    fuel_name[1] %in% c("Battery electric",
                        "Plug-in hybrid electric (Petrol)",
                        "Plug-in hybrid electric (Diesel)")
  
  if (use_logistic) {
    logistic_pred <- predict(logistic_fit, newdata = future_years)
    final_pred <- 0.5 * logistic_pred + 0.5 * ets_pred
    model_used <- "Hybrid Logistic+ETS"
  } else {
    final_pred <- 0.5 * linear_pred + 0.5 * ets_pred
    model_used <- "Hybrid Linear+ETS"
  }
  
  # Keep between 0–100%
  final_pred <- pmin(pmax(final_pred, 0), 100)
  
  # Return WITHOUT Fuel (it will be added by group_modify)
  tibble(
    Data_Year = future_years$Data_Year,
    Predicted_Percentage = as.numeric(final_pred),
    Model_Used = model_used
  )
}


# Forecast all fuels EXCEPT BEV,PHEV
fuel_forecasts <- fuel_percentages %>% 
  filter(! Fuel_Group %in%c("Other")) %>%
  group_by(Fuel_Group) %>%
  group_modify(~ forecast_fuel(.x)) %>%
  ungroup()


#==============================================================================================
# Create manual forecasts for BEV, PHEV, ZEV based on the data from The Sixth Carbon Budget
#Methodology Report
#=============================================================================================
manual_forecasts <- tibble(
  Data_Year = rep(2025:2037, each = 5),
  Fuel_Group = rep(c("BEV", "Diesel", "HEV", "PHEV", "Petrol"), times = 13),
  Predicted_Percentage = c(
    # 2025
    23.31013917, 5.168986083, 14.11530815, 11.23260437, 46.17296223,
    # 2026
    28.24803150, 4.281496063, 15.45275591, 12.05708661, 39.96062992,
    # 2027
    32.21574344, 3.644314869, 16.61807580, 12.92517007, 34.59669582,
    # 2028
    36.63330802, 2.881979261, 15.69464022, 15.36669198, 29.42338052,
    # 2029
    58, 1.357308, 15, 15, 10.64271007,
    # 2030
    80, 0, 5, 15, 0,
    # 2031
    84, 0, 0, 16, 0,
    # 2032
    88, 0, 0, 12, 0,
    # 2033
    92, 0, 0, 8, 0,
    # 2034
    96, 0, 0, 4, 0,
    # 2035
    100, 0, 0, 0, 0,
    # 2036
    100, 0, 0, 0, 0,
    # 2037
    100, 0, 0, 0, 0
  ),
  Model_Used = "Manual (CCC)"
)

# Check the sums
cat("=== CHECKING YEARLY SUMS ===\n")
yearly_sums <- manual_forecasts %>%
  group_by(Data_Year) %>%
  summarise(
    Total = sum(Predicted_Percentage),
    .groups = "drop"
  )

print(yearly_sums)


# Now adjust the forecasts using your Excel formula logic
# For each year, adjust Diesel, Petrol, HEV proportionally
adjusted_forecasts <- fuel_forecasts %>%
  bind_rows(manual_forecasts) %>%
  group_by(Data_Year) %>%
  # No need for adjusting since all % are entered manually based on the outlook forecast (2025-2027) and
  # since 2028-2034 not given, the ZEV mandate used to estimate BEV and PHEV while other values (diesel, HEV) 
  # were estimated based on the grow/year from outlook data for (2025-2027), the remaining data adjusted to be logical
  # is the petrol and the HEV recalculated based on the original data get from outlook grow rate and adjusted to get 100% for total
  ungroup()

# View the adjusted forecasts
cat("=== ADJUSTED FORECASTS ===\n")
print(adjusted_forecasts, n = 50)

# Optional: Create final dataset with only adjusted percentages
fuel_forecasts_updated <- adjusted_forecasts %>%
  select(Data_Year, Fuel_Group, Percentage = Predicted_Percentage, Model_Used)

# Set working directory

library(readr)
fwrite(fuel_forecasts_updated, file.path(out_dir, "fuel_forecasts_updated.csv.gz"),
       compress = "gzip", row.names = FALSE)

cat("\n=== FILE SAVED SUCCESSFULLY ===\n")
cat("Saved to: fuel_forecasts_updated.csv\n")


# ==========================================================
# 8. COMPREHENSIVE VISUALIZATION - ALL FUELS IN ONE FIGURE
# ==========================================================

# Get historical data (2024 and before) - RENAME FCEV to ZEV
historical_data <- fuel_percentages %>%
  filter(Data_Year == "2024",
         Avg_Vehicle_Age == "0",
         !is.na(Avg_Vehicle_Age)) %>%
  select(Data_Year, Fuel_Group, yearly_total, total_fleet) %>%
  mutate(Model_Used = "Historical") %>%
  ungroup() %>%                                # <-- remove all grouping
  mutate(
    total = sum(total_fleet, na.rm = TRUE),    # calculate total across all fuels
    Percentage = 100 * total_fleet / total ,    # compute proper percentage
    Data_Year = as.numeric(Data_Year))


# For forecasts: Ensure ZEV is included
forecast_data <- fuel_forecasts_updated 
# mutate(
#   # If forecasts use FCEV name, rename to ZEV
#   Fuel = ifelse(Fuel == "HEV", "HEV", Fuel)
# )

# Combine historical data with forecasts
plot_data <- bind_rows(
  historical_data,
  forecast_data
) %>%
  filter(Data_Year >= 2024, Data_Year <= 2034)
plot_data <- plot_data %>%
  group_by(Data_Year) %>%
  mutate(Percentage = 100 * Percentage / sum(Percentage, na.rm = TRUE)) %>%
  ungroup()

# Convert to wide format for stacked area plot
# First, aggregate any duplicate Data_Year + Fuel combinations
plot_data_aggregated <- plot_data %>%
  group_by(Data_Year, Fuel_Group) %>%
  summarise(
    Percentage = sum(Percentage, na.rm = TRUE),
    .groups = "drop"
  )

# Now convert to wide format
plot_data_wide <- plot_data_aggregated %>%
  pivot_wider(
    names_from = Fuel_Group,
    values_from = Percentage,
    values_fill = 0
  ) %>%
  arrange(Data_Year)

# Define the desired stacking order: Traditional at bottom, EVs on top
# Order matters: First in list = bottom of stack, last = top of stack
fuel_order <- c("Petrol", "Diesel", "HEV", "PHEV",  "BEV")

# Reorder columns in the wide data according to our stacking order
existing_fuels <- fuel_order[fuel_order %in% names(plot_data_wide)]
plot_data_wide <- plot_data_wide %>%
  select(Data_Year, all_of(existing_fuels))

# Convert back to long format with proper factor levels

#===============
#plot-1
#================

plot_data_long <- plot_data_wide %>%
  pivot_longer(
    cols = -Data_Year,
    names_to = "Fuel",
    values_to = "Percentage"
  ) %>%
  mutate(
    Fuel = factor(Fuel, levels = fuel_order)
  )

# Create STACKED AREA CHART with reordered stacking

plot_data_long <- plot_data_long %>%
  mutate(
    Fuel = factor(Fuel, levels = fuel_order),
    Percentage = ifelse(Percentage <= 0, 1e-9, Percentage)
  ) %>%
  arrange(Data_Year, Fuel)

p_comprehensive <- ggplot(plot_data_long,
                          aes(x = Data_Year, y = Percentage,
                              fill = Fuel, group = Fuel)) +
  geom_area(position = "stack", alpha = 0.85, size = 0.3, color = "white") +
  scale_x_continuous(breaks = seq(2023, 2034, 2)) +
  scale_y_continuous(breaks = seq(0, 100, 20)) +   # ← NO limits
  scale_fill_manual(values = c(
    Petrol = "#DC143C", Diesel = "#696969", HEV = "#FFD700",
    PHEV = "#FFA500", ZEV = "#8B4513", BEV = "#2E8B57"
  )) +
  theme_minimal(base_size = 15)

print(p_comprehensive)

# ==========================================================
# ALTERNATIVE: STACKED BAR CHART with same ordering
# ==========================================================
p_stacked_bar <- ggplot(plot_data_long, aes(x = Data_Year, y = Percentage, fill = Fuel)) +
  geom_bar(stat = "identity", position = "stack", width = 0.8) +
  scale_x_continuous(breaks = seq(2023, 2034, 2)) +
  scale_y_continuous(breaks = seq(0, 100, 20)) +
  scale_fill_manual(values = c(
    Petrol = "#DC143C", Diesel = "#696969", HEV = "#FFD700",
    PHEV = "#FFA500", ZEV = "#8B4513", BEV = "#2E8B57"
  )) +
  labs(
    #title = "Sales of Fleet Composition  (2024–2034)",
    # subtitle = "Stacked from bottom: Traditional → Transition → Electric",
    x = "Year", y = "Fleet Share (%)",
    fill = "Fuel Type"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_stacked_bar)

# ==========================================================
# VERIFICATION: Show the stacking order
# ==========================================================
cat("\nStacking order (bottom to top):\n")
for(i in seq_along(fuel_order)) {
  cat(i, ":", fuel_order[i], "\n")
}

# Check yearly totals
yearly_totals <- plot_data_long %>%
  group_by(Data_Year) %>%
  summarise(
    Total = sum(Percentage, na.rm = TRUE),
    .groups = "drop"
  )

cat("\nYearly percentage totals (should be 100%):\n")
print(yearly_totals)

# Show a sample year to verify stacking
cat("\nSample: Composition for 2030:\n")
sample_2030 <- plot_data_long %>%
  filter(Data_Year == 2030) %>%
  arrange(desc(Fuel))  # Show from top to bottom
print(sample_2030)
