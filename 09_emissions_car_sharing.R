# ============================================================================
# 09_emissions_car_sharing.R
# ----------------------------------------------------------------------------
# Exhaust-emissions model vs the CCC target; car-sharing scenarios and sensitivity.
# Run after 00_setup.R and the previous scripts, in the SAME R session.
# ============================================================================

# ============================================
# COMPLETE ORGANISED CODE
# ============================================
# 
# library(tidyr)
# library(ggplot2)
# 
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
# print(paper_age_table %>% filter(Fuel_Group != "BEV"), n = Inf)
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
# 
#   arrange(vehicle_class_clean, Fuel_Group)
# 
# print(paper_emissions_table, n = Inf)
# 
# 
# 
# # Create the lookup table with annual_km per fuel type and vehicle class
# annual_km_lookup <- paper_emissions_table %>%
#   filter(Fuel_Group != "BEV") %>%
#   select(Fuel_Group, vehicle_class = vehicle_class_clean, annual_km = Avg_Mileage_miles) %>%
#   # Convert miles to km (multiply by 1.60934)
#   mutate(annual_km = annual_km * 1.60934) %>%
#   # Round for cleaner numbers
#   mutate(annual_km = round(annual_km, 0))
# 
# # View the lookup
# print(annual_km_lookup, n = Inf)
# 
# 
# annual_km_avg <- annual_km_lookup %>%
#   group_by(Fuel_Group) %>%
#   summarise(annual_km_avg = mean(annual_km, na.rm = TRUE), .groups = "drop")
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
#     fuel_avg_Mi=weighted.mean(Avg_Mileage_miles,N_Vehicles,na.rm=TRUE),
#     size_multiplier_Co2 = Avg_CO2_gkm / fuel_avg_CO2,
#     size_multiper_Mileage = Avg_Mileage_miles/ fuel_avg_Mi
#   ) %>%
#   ungroup() %>%
#   select(Fuel_Group, vehicle_class = vehicle_class_clean, size_multiplier_Co2,size_multiper_Mileage)
# 
# print(size_multiplier_from_data %>% filter(Fuel_Group != "BEV"), n = Inf)
# 
# 
# 
# # # ============================================
# # # CORRECTED EMISSIONS FACTORS — addressing Greg's review
# # # ============================================
# # # Sources:
# # #  - T&E (2025) "Smoke Screen: The Growing PHEV Emissions Scandal" — real-world
# # #    PHEV average ~139 g/km vs ~28 g/km official (5x gap)
# # #  - European Commission (2024) — 2021 PHEV registrations: 139.5 g/km real-world
# # #    vs 180.3 g/km for conventional ICE (only 23% lower, not ~78% as WLTP implies)
# # #  - ICCT (2024) — HEVs grouped with conventional ICE in real-world analysis;
# # #    the distinct benefit of non-plug-in hybrids is modest and not separately
# # #    quantified in available EU fleet data
# # #
# # # APPROACH: keep Greg's original blended new-car target unchanged, then split
# # # it across fuel types using SMALL, literature-anchored relative differences.
# # # Petrol/Diesel are scaled UP to compensate for any HEV/PHEV discount, so the
# # # sales-weighted average always equals the original blended target — no
# # # double-counting of favourable assumptions.
# 
# # 
# # 
# # 
# 
# 
# # ============================================================================
# # EMISSIONS MODEL — FULLY CORRECTED + PERFORMANCE-FIXED VERSION
# # ============================================================================
# library(dplyr); library(tidyr); library(zoo); library(ggplot2)
# 
# # ----------------------------------------------------------------------------
# # CONSTANTS — every non-measured number here has a citation
# # ----------------------------------------------------------------------------
# HEV_REALWORLD_UPLIFT <- 1.15   # ICCT (2024): 14-20% real-world gap for ICE+HEV, midpoint used
# PHEV_REALWORLD_GKM   <- 139    # T&E (2025) "Smoke Screen" / EC (2024) OBFCM data — real-world
# # PHEV average; held CONSTANT (no age/size trajectory: no data exists)
# fuel_level_avg <- paper_emissions_table %>%
#   filter(Fuel_Group %in% c("Petrol", "Diesel", "HEV")) %>%
#   group_by(Fuel_Group) %>%
#   summarise(fuel_avg_CO2 = weighted.mean(Avg_CO2_gkm, N_Vehicles), .groups = "drop") %>%
#   mutate(fuel_avg_CO2_corrected = ifelse(Fuel_Group == "HEV",
#                                          fuel_avg_CO2 * HEV_REALWORLD_UPLIFT,
#                                          fuel_avg_CO2))
# 
# ice_baseline <- fuel_level_avg %>% filter(Fuel_Group %in% c("Petrol","Diesel")) %>%
#   summarise(ice_avg = weighted.mean(fuel_avg_CO2_corrected,
#                                     paper_emissions_table %>% filter(Fuel_Group %in% c("Petrol","Diesel")) %>%
#                                       group_by(Fuel_Group) %>% summarise(n=sum(N_Vehicles)) %>% pull(n))) %>% pull(ice_avg)
# 
# fuel_level_multiplier <- fuel_level_avg %>%
#   mutate(multiplier = fuel_avg_CO2_corrected / ice_baseline) %>%
#   select(Fuel_Group, multiplier)
# 
# print(fuel_level_multiplier)
# 
# greg_ice_trajectory <- tibble(
#   Year = 2027:2035,
#   Target_blend = c(147, 145, 139, 130, 130, 130, 130, 130, 130)
# )
# 
# reconcile_year <- function(target_blend, year, shares) {
#   s <- shares %>%
#     filter(Year == year, Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV")) %>%
#     mutate(sale_percentage = sale_percentage / sum(sale_percentage))   # <- restored
#   
#   w_phev <- s$sale_percentage[s$Fuel_Group == "PHEV"]
#   scaled <- s %>% filter(Fuel_Group != "PHEV") %>% left_join(fuel_level_multiplier, by = "Fuel_Group")
#   k <- (target_blend - w_phev * PHEV_REALWORLD_GKM) / sum(scaled$sale_percentage * scaled$multiplier)
#   scaled %>% mutate(CO2 = multiplier * k) %>% select(Fuel_Group, CO2) %>%
#     bind_rows(tibble(Fuel_Group = "PHEV", CO2 = PHEV_REALWORLD_GKM)) %>%
#     mutate(Year = year)
# }
# 
# 
# 
# fuel_trajectory_by_year <- purrr::map2_dfr(
#   greg_ice_trajectory$Target_blend, greg_ice_trajectory$Year,
#   ~ reconcile_year(.x, .y, fuel_shares_complete)   # real object, not the extended duplicate
# )
# 
# # Re-verify — should now be clean for every year, 2027-2037, no warning
# fuel_trajectory_by_year %>%
#   left_join(fuel_shares_complete, by = c("Fuel_Group","Year")) %>%
#   group_by(Year) %>% summarise(check = weighted.mean(CO2, sale_percentage)) %>%
#   left_join(greg_ice_trajectory, by = "Year") %>%
#   mutate(diff = round(check - Target_blend, 4)) %>%
#   print(n = Inf)
# 
# ccc_surface_residual <- data.frame(
#   Year = 2024:2035,
#   CCC_Surface_CO2_Mt = c(98, 92, 87, 81, 76, 69, 62, 55, 49, 43, 38, 32)
# )
# 
# blended_target_2030 <- 130   # Greg's original blended new-car target — reconciliation anchor only
# 
# relative_multiplier <- tribble(
#   ~Fuel_Group, ~multiplier,
#   "Diesel", 1.03,   # EC (2024): diesel real-world runs slightly above petrol
#   "Petrol", 0.98,
#   "HEV",    0.92    # modest assumed benefit vs ICE — explicitly a judgement call, flagged in text
# )
# 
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
# # STEP 1: REAL 2024 NEW-CAR ANCHOR (extrapolated to age 0 — no MOT data below age 3)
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
# extrapolate_to_age0 <- function(df) {
#   fit_data <- df %>% filter(Vehicle_Age <= 6)
#   if (nrow(fit_data) < 2) return(df$CO2[which.min(df$Vehicle_Age)])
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
# # Plausibility guard — new cars shouldn't be extrapolated ABOVE the age-3 figure
# real_2024_anchor <- real_2024_anchor %>%
#   left_join(real_new_car_anchor %>% filter(Vehicle_Age == 3) %>% select(Fuel_Group, CO2_age3 = CO2),
#             by = "Fuel_Group") %>%
#   mutate(
#     CO2_2024_raw = pmin(CO2_2024_raw, CO2_age3, na.rm = TRUE),
#     CO2_2024 = ifelse(Fuel_Group == "HEV", CO2_2024_raw * HEV_REALWORLD_UPLIFT, CO2_2024_raw)
#   ) %>%
#   select(-CO2_age3)
# 
# # ============================================================================
# # STEP 2: HISTORICAL g/km BY BUILD YEAR (already-registered fleet, real data)
# # ============================================================================
# # STEP 2 (CORRECTED — closes the real 2022-2024 gap using the Step 1 anchor)
# historical_measured <- results$fleet[["2024"]] %>%
#   filter(Fuel_Group %in% c("Petrol","Diesel","HEV"), !is.na(Avg_CO2)) %>%
#   group_by(Fuel_Group, Vehicle_Age) %>%
#   summarise(Real_CO2 = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE), .groups = "drop") %>%
#   mutate(Build_Year = 2024 - Vehicle_Age)
# 
# cat("=== RAW MOT-MEASURED BUILD-YEAR RANGE (before any filling) ===\n")
# print(range(historical_measured$Build_Year))   # should show max around 2021, confirming the gap
# 
# # Bridge point: the extrapolated age-0 anchor from Step 1, at Build_Year = 2024
# bridge_point <- real_2024_anchor %>%
#   transmute(Fuel_Group, Build_Year = 2024, Real_CO2 = CO2_2024_raw)   # pre-HEV-uplift; uplift applied once, below
# 
# historical_co2_by_buildyear <- bind_rows(historical_measured, bridge_point) %>%
#   group_by(Fuel_Group) %>%
#   tidyr::complete(Build_Year = min(historical_measured$Build_Year):2024) %>%
#   arrange(Build_Year, .by_group = TRUE) %>%
#   mutate(
#     Real_CO2 = zoo::na.approx(Real_CO2, x = Build_Year, na.rm = FALSE),  # interpolates 2022-2023 between age-3 & the 2024 bridge point
#     Real_CO2 = zoo::na.locf(Real_CO2, na.rm = FALSE),
#     Real_CO2 = zoo::na.locf(Real_CO2, fromLast = TRUE, na.rm = FALSE),
#     Real_CO2 = ifelse(Fuel_Group == "HEV", Real_CO2 * HEV_REALWORLD_UPLIFT, Real_CO2)
#   ) %>%
#   ungroup() %>%
#   select(Fuel_Group, Build_Year, g_per_km = Real_CO2)
# 
# cat("\n=== GAP CHECK: Build_Year 2021-2025, all three fuels ===\n")
# print(historical_co2_by_buildyear %>% filter(Build_Year %in% 2021:2024) %>% arrange(Fuel_Group, Build_Year))
# 
# # ============================================================================
# # STEP 3: SIZE MULTIPLIERS FROM REAL 2024 FLEET DATA
# # ============================================================================
# paper_emissions_table <- results$fleet[["2024"]] %>%
#   filter(Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV","BEV"), !is.na(Avg_CO2)) %>%
#   mutate(vehicle_class_clean = extract_size_class(vehicle_class)) %>%
#   filter(!is.na(vehicle_class_clean)) %>%
#   group_by(vehicle_class_clean, Fuel_Group) %>%
#   summarise(Avg_CO2_gkm = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE),
#             N_Vehicles  = sum(Fleet, na.rm = TRUE), .groups = "drop")
# 
# size_multiplier_gkm <- paper_emissions_table %>%
#   mutate(vehicle_class_clean = ifelse(
#     Fuel_Group == "HEV" & vehicle_class_clean == "Large", "Very Large", vehicle_class_clean
#   )) %>%
#   group_by(vehicle_class_clean, Fuel_Group) %>%
#   summarise(Avg_CO2_gkm = weighted.mean(Avg_CO2_gkm, N_Vehicles, na.rm = TRUE),
#             N_Vehicles  = sum(N_Vehicles, na.rm = TRUE), .groups = "drop") %>%
#   group_by(Fuel_Group) %>%
#   mutate(fuel_avg_CO2 = weighted.mean(Avg_CO2_gkm, N_Vehicles, na.rm = TRUE),
#          size_multiplier = Avg_CO2_gkm / fuel_avg_CO2) %>%
#   ungroup() %>%
#   select(Fuel_Group, vehicle_class = vehicle_class_clean, size_multiplier)
# 
# cat("\n=== SIZE MULTIPLIERS (thin Large/HEV cell merged into Very Large) ===\n")
# print(size_multiplier_gkm, n = Inf)
# # ============================================================================
# # STEP 4: RECONCILED 2030 ENDPOINT — sales-weighted average hits 130 exactly
# # ============================================================================
# shares_2030 <- fuel_shares_complete %>%
#   filter(Year == 2030, Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV")) %>%
#   mutate(sale_percentage = sale_percentage / sum(sale_percentage))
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
# check_2030 <- shares_2030 %>%
#   left_join(fuel_2030_target, by = "Fuel_Group") %>%
#   summarise(weighted_avg = weighted.mean(CO2_2030, sale_percentage))
# cat("\n=== RECONCILIATION CHECK (must equal 130.0) ===\n")
# print(check_2030)
# stopifnot(abs(check_2030$weighted_avg - blended_target_2030) < 0.01)
# 
# # ============================================================================
# # STEP 5: FORWARD TRAJECTORY (Build_Year 2025-2037)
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
# print(forward_co2_by_buildyear,n=Inf)
# 
# # ============================================================================
# # STEP 6: COMBINE HISTORICAL + FORWARD (Petrol/Diesel/HEV — PHEV is separate/flat)
# # ============================================================================
# base_gkm_by_buildyear <- bind_rows(historical_co2_by_buildyear, forward_co2_by_buildyear)
# 
# cat("\n=== SAMPLE: HEV g/km BY BUILD YEAR ===\n")
# print(base_gkm_by_buildyear %>% filter(Fuel_Group == "HEV") %>%
#         filter(Build_Year %in% c(2000, 2010, 2020, 2024, 2025, 2030, 2037)))
# 
# 
# 
# historical_co2_by_buildyear <- bind_rows(historical_measured, bridge_point) %>%
#   group_by(Fuel_Group) %>%
#   tidyr::complete(Build_Year = min(historical_measured$Build_Year):2024) %>%
#   arrange(Build_Year, .by_group = TRUE) %>%
#   mutate(
#     Real_CO2 = zoo::na.approx(Real_CO2, x = Build_Year, na.rm = FALSE),
#     Real_CO2 = zoo::na.locf(Real_CO2, na.rm = FALSE),
#     Real_CO2 = zoo::na.locf(Real_CO2, fromLast = TRUE, na.rm = FALSE),
#     Real_CO2 = ifelse(Fuel_Group == "HEV", Real_CO2 * HEV_REALWORLD_UPLIFT, Real_CO2)
#   ) %>%
#   ungroup() %>%
#   select(Fuel_Group, Build_Year, g_per_km = Real_CO2)
# print(historical_co2_by_buildyear,n=Inf)
# 
# # ============================================================================
# # STEP 7a: SLOW rowwise version — KEPT ONLY as a one-time correctness check
# # ============================================================================
# create_emissions_lookup_slow <- function(build_year, fuel, target_class, annual_km_row) {
#   if (fuel == "PHEV") { base_gkm <- PHEV_REALWORLD_GKM }
#   else if (fuel == "BEV") { return(0) }
#   else {
#     clamped_year <- pmin(pmax(build_year, min(base_gkm_by_buildyear$Build_Year)),
#                          max(base_gkm_by_buildyear$Build_Year))
#     base_gkm <- base_gkm_by_buildyear %>%
#       filter(Fuel_Group == fuel, Build_Year == clamped_year) %>% pull(g_per_km)
#     if (length(base_gkm) == 0) base_gkm <- ifelse(build_year < 2025, 150, 130)
#   }
#   
#   size_mult <- size_multiplier_gkm %>%                     # renamed object
#     filter(Fuel_Group == fuel, vehicle_class == target_class) %>% pull(size_multiplier)
#   if (length(size_mult) == 0) size_mult <- 1.0
#   
#   list(g_per_km = base_gkm * size_mult, annual_km = annual_km_row)  # mileage now passed through, not looked up
# }
# 
# calculate_emissions_size_fuel_SLOW <- function(fleet_data, scenario_name) {
#   fleet_data %>%
#     filter(Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV")) %>%
#     mutate(
#       vehicle_class_clean = coalesce(extract_size_class(vehicle_class), "Medium"),
#       annual_km_final = coalesce(Final_Mileage, Predicted_Mileage, 11000)   # real per-row mileage
#     ) %>%
#     rowwise() %>%
#     mutate(
#       lookup_result = list(create_emissions_lookup_slow(Build_Year, Fuel_Group, vehicle_class_clean, annual_km_final)),
#       g_per_km = lookup_result$g_per_km,
#       annual_km_used = lookup_result$annual_km,
#       emissions_Mt = Fleet * g_per_km * annual_km_used / 1e12
#     ) %>%
#     ungroup() %>%
#     group_by(Year) %>%
#     summarise(Car_CO2_Mt = sum(emissions_Mt, na.rm = TRUE), .groups = "drop") %>%
#     mutate(Scenario = scenario_name)
# }
# 
# # ============================================================================
# # STEP 7b: FAST vectorized version — this is what actually runs, everywhere
# # ============================================================================
# min_by <- min(base_gkm_by_buildyear$Build_Year)
# max_by <- max(base_gkm_by_buildyear$Build_Year)
# 
# phev_lookup <- base_gkm_by_buildyear %>%
#   distinct(Build_Year) %>%
#   mutate(Fuel_Group = "PHEV", g_per_km = PHEV_REALWORLD_GKM)
# 
# full_lookup_fuelyear <- bind_rows(base_gkm_by_buildyear, phev_lookup)
# 
# # expand fuel×year base figures across all four size classes, then apply the
# # size multiplier ONCE, vectorized — same math as the slow version, just batched
# full_lookup <- full_lookup_fuelyear %>%
#   tidyr::crossing(vehicle_class = unique(size_multiplier_from_data$vehicle_class)) %>%
#   left_join(size_multiplier_from_data, by = c("Fuel_Group", "vehicle_class")) %>%
#   mutate(size_multiplier = coalesce(size_multiplier_Co2, 1.0),
#          g_per_km = g_per_km * size_multiplier) %>%
#   select(Fuel_Group, Build_Year, vehicle_class, g_per_km)
# 
# dup_check <- full_lookup %>% count(Fuel_Group, Build_Year, vehicle_class) %>% filter(n > 1)
# stopifnot(nrow(dup_check) == 0)   # must be empty, or the join below would silently duplicate rows
# 
# full_lookup_avg <- full_lookup %>%
#   group_by(Fuel_Group, Build_Year) %>%
#   summarise(g_per_km_avg = mean(g_per_km, na.rm = TRUE), .groups = "drop")
# 
# calculate_emissions_size_fuel_fast <- function(fleet_data, scenario_name) {
#   fleet_data %>%
#     filter(Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV")) %>%
#     mutate(
#       Build_Year_clamped = pmin(pmax(Build_Year, min_by), max_by),
#       vehicle_class_clean = coalesce(extract_size_class(vehicle_class), "Medium")
#     ) %>%
#     left_join(full_lookup, by = c("Fuel_Group","Build_Year_clamped"="Build_Year","vehicle_class_clean"="vehicle_class")) %>%
#     left_join(full_lookup_avg, by = c("Fuel_Group","Build_Year_clamped"="Build_Year")) %>%
#     mutate(
#       g_per_km = coalesce(g_per_km, g_per_km_avg, ifelse(Build_Year < 2025, 150, 130)),
#       annual_km_final = coalesce(Final_Mileage, Predicted_Mileage, 11000),   # real per-row mileage, no join needed
#       emissions_Mt = Fleet * g_per_km * annual_km_final / 1e12
#     ) %>%
#     group_by(Year) %>%
#     summarise(Car_CO2_Mt = sum(emissions_Mt, na.rm = TRUE), .groups = "drop") %>%
#     mutate(Scenario = scenario_name)
# }
# 
# # Confirm every Build_Year the fleet could actually produce is covered — no silent fallback hits
# all_possible_build_years <- (2024 - 30):2037   # Vehicle_Age up to 30, projection through 2037
# coverage_gaps <- expand.grid(Fuel_Group = c("Petrol","Diesel","HEV"), Build_Year = all_possible_build_years) %>%
#   anti_join(base_gkm_by_buildyear, by = c("Fuel_Group", "Build_Year"))
# 
# cat("\n=== ANY REMAINING BUILD-YEAR GAPS? (should be empty) ===\n")
# print(coverage_gaps)
# 
# 
# 
# # ============================================================================
# # STEP 9: SIZE-CLASS FALLBACK CHECK (Fleet-weighted, all years)
# # ============================================================================
# all_baseline_fleet <- bind_rows(results_baseline$fleet)
# 
# fallback_by_year <- all_baseline_fleet %>%
#   mutate(vehicle_class_clean = extract_size_class(vehicle_class)) %>%
#   group_by(Year) %>%
#   summarise(
#     Total_Fleet   = sum(Fleet, na.rm = TRUE),
#     Missing_Class = sum(Fleet[is.na(vehicle_class_clean)], na.rm = TRUE),
#     Pct_Missing   = round(100 * Missing_Class / Total_Fleet, 2),
#     .groups = "drop"
#   )
# cat("\n=== 'MEDIUM' FALLBACK SHARE BY YEAR ===\n")
# print(fallback_by_year, n = Inf)
# 
# # ============================================================================
# # STEP 10: RUN ALL FOUR SCENARIOS — fast version, timed
# # ============================================================================
# 
# #Collapse to the granularity the calculation actually uses, first
# fleet_for_emissions <- bind_rows(results_baseline$fleet) %>%
#   group_by(Year, Vehicle_Age, Fuel_Group, vehicle_class) %>%
#   summarise(Fleet = sum(Fleet, na.rm = TRUE), .groups = "drop")
# 
# cat("Rows before collapsing:", nrow(bind_rows(results_baseline$fleet)), "\n")
# cat("Rows after collapsing: ", nrow(fleet_for_emissions), "\n")
# 
# #Re-run the verification on the collapsed data
# cat("\n=== VERIFYING FAST VERSION AGAINST SLOW (collapsed baseline, one-time check) ===\n")
# system.time({
#   slow_check <- calculate_emissions_size_fuel_SLOW(fleet_for_emissions, "Baseline")
# })
# fast_check <- calculate_emissions_size_fuel_fast(fleet_for_emissions, "Baseline")
# 
# verification <- slow_check %>% rename(Slow = Car_CO2_Mt) %>%
#   left_join(fast_check %>% rename(Fast = Car_CO2_Mt), by = "Year") %>%
#   mutate(diff = round(Slow - Fast, 6))
# print(verification, n = Inf)
# stopifnot(all(abs(verification$diff) < 1e-6))
# cat("Verification passed.\n")
# 
# collapse_for_emissions <- function(results_obj) {
#   bind_rows(results_obj$fleet) %>%
#     group_by(Year, Vehicle_Age, Fuel_Group, vehicle_class) %>%
#     summarise(Fleet = sum(Fleet, na.rm = TRUE), .groups = "drop")
# }
# 
# system.time({
#   em_baseline_revised <- calculate_emissions_size_fuel_fast(collapse_for_emissions(results_baseline), "Baseline")
#   em_70_revised       <- calculate_emissions_size_fuel_fast(collapse_for_emissions(results_70pct), "70% by 2030")
#   em_60_revised        <- calculate_emissions_size_fuel_fast(collapse_for_emissions(results_60pct), "60% by 2030")
#   em_s4_revised        <- calculate_emissions_size_fuel_fast(collapse_for_emissions(results_scenario4), "Scenario 4")
# }) %>% print()
# 
# all_car_emissions_revised <- bind_rows(em_baseline_revised, em_70_revised, em_60_revised, em_s4_revised)
# 
# cat("\n=== REVISED EMISSIONS — 2035 ===\n")
# print(all_car_emissions_revised %>% filter(Year == 2035))
# 
# # ============================================================================
# # STEP 9: ORIGINAL (uncorrected) VERSION, reproduced exactly, for comparison only
# # ============================================================================
# emissions_new_cars_original <- data.frame(
#   Year = 2027:2035,
#   g_per_km = c(147, 145, 139, 130, 130, 130, 130, 130, 130)
# )
# 
# get_emissions_factor_original <- function(build_year, fuel) {
#   if (fuel %in% c("Petrol","Diesel","HEV","PHEV")) {
#     val <- emissions_new_cars_original$g_per_km[emissions_new_cars_original$Year == build_year]
#     if (length(val) > 0) return(val)
#     if (build_year < 2027) return(150)
#     return(130)
#   }
#   return(0)
# }
# 
# calculate_emissions_original <- function(fleet_data, scenario_name) {
#   fleet_data %>%
#     filter(Fuel_Group %in% c("Petrol","Diesel","HEV","PHEV")) %>%
#     mutate(Build_Year = Year - Vehicle_Age) %>%
#     rowwise() %>%
#     mutate(g_per_km = get_emissions_factor_original(Build_Year, Fuel_Group),
#            emissions_Mt = Fleet * g_per_km * 11000 / 1e12) %>%
#     ungroup() %>%
#     group_by(Year) %>%
#     summarise(Car_CO2_Mt = sum(emissions_Mt, na.rm = TRUE), .groups = "drop") %>%
#     mutate(Scenario = scenario_name)
# }
# 
# all_car_emissions_original <- bind_rows(
#   calculate_emissions_original(collapse_for_emissions(results_baseline), "Baseline"),
#   calculate_emissions_original(collapse_for_emissions(results_70pct), "70% by 2030"),
#   calculate_emissions_original(collapse_for_emissions(results_60pct), "60% by 2030"),
#   calculate_emissions_original(collapse_for_emissions(results_scenario4), "Scenario 4")
# )
# 
# 
# # ============================================================================
# # REVISED (corrected) VERSION — CORRECTLY NAMED this time
# # ============================================================================
# all_car_emissions_revised <- bind_rows(em_baseline_revised, em_70_revised, em_60_revised, em_s4_revised)
# 
# cat("\n=== REVISED EMISSIONS — 2035 ===\n")
# print(all_car_emissions_revised %>% filter(Year == 2035))
# 
# # ============================================================================
# # STEP 11: COMPARE WITH CCC TARGET
# # ============================================================================
# ccc_car_target_2035 <- 19.3
# 
# comparison_full <- all_car_emissions_revised %>%
#   left_join(ccc_surface_residual, by = "Year") %>%
#   mutate(Car_Share_of_Target_pct = round(100 * Car_CO2_Mt / CCC_Surface_CO2_Mt, 1))
# 
# cat("\n=== EMISSIONS VS CCC TARGET, ALL SCENARIOS ===\n")
# print(comparison_full %>% arrange(Scenario, Year), n = Inf)
# 
# all_car_emissions_original %>%
#   filter(Year == 2035) %>%
#   mutate(Overshoot = Car_CO2_Mt - ccc_car_target_2035,
#          Pct_Overshoot = round(100 * Overshoot / ccc_car_target_2035, 1)) %>%
#   print()
# 
# 
# 
# 
# # ============================================================================
# # STEP 10: COMPARISON
# # ============================================================================
# comparison_2035 <- all_car_emissions_original %>%
#   filter(Year == 2035) %>% rename(Original = Car_CO2_Mt) %>%
#   left_join(all_car_emissions_revised %>% filter(Year == 2035) %>% rename(Revised = Car_CO2_Mt),
#             by = "Scenario") %>%
#   mutate(Difference = Revised - Original, Pct_Change = round(100 * Difference / Original, 1))
# 
# cat("\n=== ORIGINAL VS REVISED — 2035 ===\n")
# print(comparison_2035)
# 
# comparison_full <- all_car_emissions_revised %>%
#   left_join(ccc_surface_residual, by = "Year") %>%
#   mutate(Car_Share_of_Target_pct = round(100 * Car_CO2_Mt / CCC_Surface_CO2_Mt, 1))
# cat("\n=== REVISED VS CCC TARGET ===\n")
# print(comparison_full %>% arrange(Scenario, Year), n = Inf)
# 
# # ============================================================================
# # STEP 11: VISUALIZATION
# # ============================================================================
# comparison_plot_data <- all_car_emissions_original %>% rename(Original = Car_CO2_Mt) %>%
#   left_join(all_car_emissions_revised %>% rename(Revised = Car_CO2_Mt), by = c("Year","Scenario")) %>%
#   filter(Year >= 2025) %>%
#   pivot_longer(cols = c(Original, Revised), names_to = "Version", values_to = "Emissions")
# 
# p_comparison_revised <- ggplot(comparison_plot_data, aes(x = Year, y = Emissions, color = Version, linetype = Scenario)) +
#   geom_line(size = 1.2) +
#   geom_hline(yintercept = 19.3, linetype = "dashed", color = "red", size = 1) +
#   annotate("text", x = 2035, y = 20.5, label = "CCC Car Target (19.3 Mt)", color = "red", hjust = 1, fontface = "bold") +
#   scale_color_manual(values = c("Original" = "#2E86AB", "Revised" = "#C73E1D")) +
#   labs(title = "Original vs Revised Emissions — Real-Data-Anchored, Reconciled",
#        subtitle = "Revised: real 2024 MOT data + size multiplier + T&E/ICCT-corrected HEV/PHEV, reconciled to blended target",
#        x = "Year", y = "CO2 Emissions (Mt)", color = "Method", linetype = "Scenario") +
#   theme_minimal() + theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 14))
# print(p_comparison_revised)
# 
# # ============================================================================
# # STEP 12: PAPER SUMMARY TABLE + EXPORT
# # ============================================================================
# emissions_table_paper <- all_car_emissions_revised %>%
#   filter(Year %in% c(2025, 2030, 2035)) %>%
#   pivot_wider(id_cols = Scenario, names_from = Year, values_from = Car_CO2_Mt, names_prefix = "Emissions_") %>%
#   left_join(
#     all_car_emissions_original %>% filter(Year %in% c(2025, 2030, 2035)) %>%
#       pivot_wider(id_cols = Scenario, names_from = Year, values_from = Car_CO2_Mt, names_prefix = "Original_"),
#     by = "Scenario"
#   ) %>%
#   mutate(
#     Diff_2035 = Emissions_2035 - Original_2035,
#     Pct_Change_2035 = round(100 * Diff_2035 / Original_2035, 1),
#     Meets_Target = ifelse(Emissions_2035 <= 19.3, "Yes", "No")
#   )
# 
# cat("\n=== FINAL PAPER TABLE ===\n")
# print(emissions_table_paper)
# 
# # write.csv(all_car_emissions_revised, "Emissions_Revised_Size_Fuel_All_Scenarios.csv", row.names = FALSE)
# # write.csv(comparison_2035, "Emissions_Comparison_2035_Revised.csv", row.names = FALSE)
# # write.csv(emissions_table_paper, "Emissions_Paper_Table_Revised.csv", row.names = FALSE)
# # write.csv(size_multiplier_from_data, "Size_Multipliers_Used.csv", row.names = FALSE)
# # write.csv(base_gkm_by_buildyear, "Base_gkm_By_BuildYear.csv", row.names = FALSE)
# 
# cat("\n=== EXPORTED: 5 CSV files ===\n")
# 
# 
# # Compare with CCC target
# comparison <- all_car_emissions_revised %>%
#   left_join(ccc_surface_residual, by = "Year") %>%
#   mutate(
#     Remaining_for_Other_Modes_Mt = CCC_Surface_CO2_Mt - Car_CO2_Mt,
#     Car_Share_of_Target_pct = (Car_CO2_Mt / CCC_Surface_CO2_Mt) * 100
#   )
# 
# cat("\n=== COMPARISON WITH CCC TARGET ===\n")
# print(comparison %>% 
#         select(Scenario, Year, Car_CO2_Mt, CCC_Surface_CO2_Mt, 
#                Remaining_for_Other_Modes_Mt, Car_Share_of_Target_pct) %>%
#         arrange(Scenario, Year))
# 
# 
# 
# 
# 
# # ============================================
# # CORRECTED: Get FOSSIL ONLY fleet sizes (not total fleet)
# # ============================================
# 
# # # First, get baseline 2035 emissions from your detailed model
# 
# # Annual mileage
# annual_km = coalesce(Predicted_Mileage * 1.60934, Final_Mileage * 1.60934, 11000)  # ✅ Dynamic
# 
# baseline_2035_emissions <- all_car_emissions_revised %>%
#   filter(Scenario == "Baseline", Year == 2035) %>%
#   pull(Car_CO2_Mt)
# 
# fossil_fleet_baseline_2035 <- bind_rows(results_baseline$fleet) %>%
#   filter(Year == 2035, Fuel_Group %in% c("Petrol", "Diesel", "HEV", "PHEV")) %>%
#   summarise(total_fleet = sum(Fleet, na.rm = TRUE)) %>%
#   pull(total_fleet)
# 
# fossil_fleet_70pct_2035 <- bind_rows(results_70pct$fleet) %>%
#   filter(Year == 2035, Fuel_Group %in% c("Petrol", "Diesel", "HEV", "PHEV")) %>%
#   summarise(total_fleet = sum(Fleet, na.rm = TRUE)) %>%
#   pull(total_fleet)
# 
# fossil_fleet_60pct_2035 <- bind_rows(results_60pct$fleet) %>%
#   filter(Year == 2035, Fuel_Group %in% c("Petrol", "Diesel", "HEV", "PHEV")) %>%
#   summarise(total_fleet = sum(Fleet, na.rm = TRUE)) %>%
#   pull(total_fleet)
# 
# fossil_fleet_s4_2035 <- bind_rows(results_scenario4$fleet) %>%
#   filter(Year == 2035, Fuel_Group %in% c("Petrol", "Diesel", "HEV", "PHEV")) %>%
#   summarise(total_fleet = sum(Fleet, na.rm = TRUE)) %>%
#   pull(total_fleet)
# 
# cat("\n=== FOSSIL ONLY FLEET SIZES IN 2035 ===\n")
# cat("Baseline fossil fleet:", format(fossil_fleet_baseline_2035, big.mark = ","), "vehicles\n")
# cat("70% scenario fossil fleet:", format(fossil_fleet_70pct_2035, big.mark = ","), "vehicles\n")
# cat("60% scenario fossil fleet:", format(fossil_fleet_60pct_2035, big.mark = ","), "vehicles\n")
# cat("Scenario 4 fossil fleet:", format(fossil_fleet_s4_2035, big.mark = ","), "vehicles\n")
# 
# # Calculate required g/km using FOSSIL ONLY fleet size
# required_gkm_baseline <- (baseline_2035_emissions * 1e12) / (fossil_fleet_baseline_2035 * annual_km)
# required_gkm_70 <- (baseline_2035_emissions * 1e12) / (fossil_fleet_70pct_2035 * annual_km)
# required_gkm_60 <- (baseline_2035_emissions * 1e12) / (fossil_fleet_60pct_2035 * annual_km)
# required_gkm_s4 <- (baseline_2035_emissions * 1e12) / (fossil_fleet_s4_2035 * annual_km)
# 
# # Create corrected summary table
# efficiency_summary <- data.frame(
#   Scenario = c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4"),
#   `Fossil Fleet Size (2035)` = c(fossil_fleet_baseline_2035, fossil_fleet_70pct_2035, fossil_fleet_60pct_2035, fossil_fleet_s4_2035),
#   `Current g/km` = c(130, 130, 130, 130),
#   `Required g/km` = c(round(required_gkm_baseline, 0), 
#                       round(required_gkm_70, 0), 
#                       round(required_gkm_60, 0), 
#                       round(required_gkm_s4, 0)),
#   `Reduction Needed` = c(130 - round(required_gkm_baseline, 0), 
#                          130 - round(required_gkm_70, 0), 
#                          130 - round(required_gkm_60, 0), 
#                          130 - round(required_gkm_s4, 0)),
#   `% Reduction` = c(round((1 - required_gkm_baseline/130) * 100, 1), 
#                     round((1 - required_gkm_70/130) * 100, 1),
#                     round((1 - required_gkm_60/130) * 100, 1),
#                     round((1 - required_gkm_s4/130) * 100, 1))
# )
# 
# cat("\n=== CORRECTED SUMMARY TABLE (FOSSIL ONLY FLEET) ===\n")
# print(efficiency_summary)
# 
# 
# # ============================================
# # TABLE: ACTUAL EMISSIONS & REQUIRED g/km FOR 2035
# # ============================================
# 
# # Get 2035 emissions for each scenario (from your comparison data)
# emissions_2035 <- comparison %>%
#   filter(Year == 2035) %>%
#   select(Scenario, Car_CO2_Mt) %>%
#   distinct()
# 
# # Get fossil fleet sizes
# fossil_fleet_data <- data.frame(
#   Scenario = c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4"),
#   Fossil_Fleet = c(fossil_fleet_baseline_2035, 
#                    fossil_fleet_70pct_2035, 
#                    fossil_fleet_60pct_2035, 
#                    fossil_fleet_s4_2035)
# )
# 
# # Get Baseline 2035 emissions as target
# baseline_2035_emission <- emissions_2035 %>%
#   filter(Scenario == "Baseline") %>%
#   pull(Car_CO2_Mt)
# 
# 
# 
# # Calculate current average g/km (fleet average, not just new cars)
# current_avg_gkm <- emissions_2035 %>%
#   left_join(fossil_fleet_data, by = "Scenario") %>%
#   mutate(
#     Current_Avg_gkm = round((Car_CO2_Mt * 1e12) / (Fossil_Fleet * annual_km), 0)
#   )
# 
# # Calculate required g/km to match Baseline emissions
# required_gkm_data <- fossil_fleet_data %>%
#   mutate(
#     Baseline_Target_Mt = baseline_2035_emission,
#     Required_gkm = round((baseline_2035_emission * 1e12) / (Fossil_Fleet * annual_km), 0),
#     Current_gkm_assumption = 130,  # Greg's assumption for NEW cars
#     Reduction_Needed = Current_gkm_assumption - Required_gkm,
#     Reduction_Percent = round((1 - Required_gkm/130) * 100, 1)
#   )
# 
# # Create final summary table
# final_2035_table <- data.frame(
#   Scenario = c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4"),
#   `Non-zero emission fleet (2035)` = paste0(round(fossil_fleet_data$Fossil_Fleet / 1e6, 2), "M"),
#   `Actual Emissions (MtCO₂)` = round(emissions_2035$Car_CO2_Mt, 1),
#   `Current Avg g/km` = current_avg_gkm$Current_Avg_gkm,
#   `Greg's New Car g/km` = c(130, 130, 130, 130),
#   `Required Avg g/km to Match Baseline` = required_gkm_data$Required_gkm,
#   `Reduction Needed (g/km)` = required_gkm_data$Reduction_Needed,
#   `% Reduction` = required_gkm_data$Reduction_Percent
# )
# 
# cat("\n", strrep("=", 80), "\n")
# cat("TABLE: 2035 FOSSIL CAR EMISSIONS AND REQUIRED EFFICIENCY")
# cat("\n", strrep("=", 80), "\n")
# print(final_2035_table)
# 
# # Explanation note
# cat("\n", strrep("-", 80), "\n")
# cat("EXPLANATION:\n")
# cat("- 'Actual Emissions' = Total CO₂ from ALL non-zero emission vehicles (Petrol + Diesel + HEV + PHEV)\n")
# cat("- 'Current Avg g/km' = Fleet average (all non-zero emission vehicles, old + new)\n")
# cat("- 'Greg's New Car g/km' = Assumption for NEW non-zero emission vehicles only\n")
# cat("- 'Required Avg g/km' = What fleet average needs to be to match Baseline emissions\n")
# cat(strrep("-", 80), "\n")
# 
# 
# 
# 
# 
# # ============================================
# # SIMPLE PROPORTIONAL ESTIMATE FOR 70% AND 60% SCENARIOS
# # ============================================
# # ============================================
# # SIMPLE PROPORTIONAL ESTIMATE (CALIBRATED TO MATCH ACTUAL MODEL)
# # ============================================
# 
# # Use ACTUAL emissions from your model (not estimated)
# actual_emissions <- emissions_2035 %>%
#   filter(Scenario %in% c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4")) %>%
#   select(Scenario, Actual_Emissions = Car_CO2_Mt)
# 
# # Get fleet sizes from actual data
# fleet_data_clean <- data.frame(
#   Scenario = c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4"),
#   Fleet = c(fossil_fleet_baseline_2035, 
#             fossil_fleet_70pct_2035, 
#             fossil_fleet_60pct_2035, 
#             fossil_fleet_s4_2035) / 1e6
# )
# 
# # BEV targets
# bev_targets <- data.frame(
#   Scenario = c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4"),
#   BEV_2030 = c(0.8, 0.7, 0.6, 0.8)
# )
# 
# # Combine actual emissions with fleet data
# comparison_actual <- actual_emissions %>%
#   left_join(fleet_data_clean, by = "Scenario") %>%
#   left_join(bev_targets, by = "Scenario")
# 
# # Calculate implied sensitivity from actual data
# baseline_actual <- comparison_actual %>%
#   filter(Scenario == "Baseline") %>%
#   pull(Actual_Emissions)
# 
# # Estimate what emissions would be if only BEV share changed (holding fleet constant)
# comparison_actual <- comparison_actual %>%
#   mutate(
#     `2030 BEV Target` = paste0(BEV_2030 * 100, "%"),
#     `Actual 2035 Emissions (Mt)` = round(Actual_Emissions, 1),
#     `Fleet Size (M)` = round(Fleet, 2),
#     `vs Baseline` = ifelse(Scenario == "Baseline", "-", 
#                            paste0("+", round(Actual_Emissions - baseline_actual, 1))),
#     `% Difference from Baseline` = ifelse(Scenario == "Baseline", "-",
#                                           round((Actual_Emissions / baseline_actual - 1) * 100, 1))
#   )
# 
# cat("\n", strrep("=", 80), "\n")
# cat("ACTUAL MODEL RESULTS (Consistent with Table 1)")
# cat("\n", strrep("=", 80), "\n")
# print(comparison_actual %>% 
#         select(Scenario, `2030 BEV Target`, `Fleet Size (M)`, 
#                `Actual 2035 Emissions (Mt)`, `vs Baseline`, `% Difference from Baseline`))
# 
# # ============================================
# # SIMPLE PROPORTIONAL ESTIMATE (EXPLANATION)
# # ============================================
# 
# cat("\n", strrep("-", 80), "\n")
# cat("EXPLANATION OF DIFFERENCES BETWEEN TABLES:\n")
# cat("- Table 1 shows ACTUAL calculated emissions from your fleet model\n")
# cat("- The proportional estimate attempts to isolate BEV share impact\n")
# cat("- Differences arise because fleet size also changes between scenarios\n")
# cat("- Heavier fossil fleets (more vehicles) increase emissions independently of BEV share\n")
# cat(strrep("-", 80), "\n")
# 
# 
# 
# 
# 
# 
# # ============================================
# # VISUALISATION WITH ADJUSTED VALUES
# # ============================================
# 
# # ============================================
# # UPDATED FIGURE: DYNAMIC EMISSIONS FROM ACTUAL MODEL RESULTS
# # ============================================
# 
# library(ggplot2)
# 
# # Get actual emissions from your model results (from comparison_actual)
# plot_data_dynamic <- comparison_actual %>%
#   mutate(
#     Emissions = Actual_Emissions,
#     # Add uncertainty range (±5% for illustration, or use model-derived ranges)
#     Lower = Actual_Emissions * 0.95,
#     Upper = Actual_Emissions * 1.05
#   ) %>%
#   select(Scenario, Emissions, Lower, Upper)
# 
# # Ensure correct order of scenarios
# plot_data_dynamic$Scenario <- factor(plot_data_dynamic$Scenario, 
#                                      levels = c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4"))
# 
# cat("\n=== PLOT DATA (FROM ACTUAL MODEL) ===\n")
# print(plot_data_dynamic)
# 
# # Create the updated plot
# p_emissions_dynamic <- ggplot(plot_data_dynamic, aes(x = Scenario, y = Emissions, fill = Scenario)) +
#   geom_col(width = 0.6) +
#   geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.2, size = 0.8) +
#   geom_hline(yintercept = 19.26, linetype = "dashed", color = "red", size = 1) +
#   annotate("text", x = 0.2, y = 20.5, label = "CCC Target", size = 3, color = "red", hjust = 0) +
#   # Add value labels on top of bars
#   geom_text(aes(label = round(Emissions, 1)), vjust = -0.8, size = 4, fontface = "bold") +
#   scale_fill_manual(values = c("Baseline" = "#2E86AB",
#                                "70% by 2030" = "#F18F01",
#                                "60% by 2030" = "#C73E1D",
#                                "Scenario 4" = "#4DAF4A")) +
#   labs(
#     #title = "2035 Car CO₂ Emissions by Scenario",
#    # subtitle = paste("Based on actual fleet model calculations | CCC Target: 19.3 Mt CO₂"),
#     x = "",
#     y = "CO2 Emissions (MtCO2)"
#   ) +
#   theme_minimal(base_size = 12) +
#   theme(
#     legend.position = "none",
#     plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
#     plot.subtitle = element_text(size = 10, color = "gray40", hjust = 0.5),
#     axis.title = element_text(face = "bold"),
#     panel.grid.major.x = element_blank()
#   )
# 
# print(p_emissions_dynamic)
# ##ggsave("Figure_Emissions_Dynamic.png", p_emissions_dynamic, width = 8, height = 6, dpi = 300, bg = "white")
# 
# # ============================================
# # ALTERNATIVE: BAR CHART WITH BASELINE REFERENCE LINE
# # ============================================
# 
# p_emissions_comparison <- ggplot(plot_data_dynamic, aes(x = Scenario, y = Emissions, fill = Scenario)) +
#   geom_col(width = 0.6) +
#   geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.2, size = 0.8) +
#   # Add baseline reference line
#   geom_hline(yintercept = plot_data_dynamic$Emissions[plot_data_dynamic$Scenario == "Baseline"], 
#              linetype = "dashed", color = "black", size = 0.8) +
#   annotate("text", x = 4.5, y = plot_data_dynamic$Emissions[1] + 0.5, 
#            label = "Baseline Level", size = 3, color = "black", hjust = 0) +
#   # Add value labels
#   geom_text(aes(label = round(Emissions, 1)), vjust = -0.8, size = 4, fontface = "bold") +
#   scale_fill_manual(values = c("Baseline" = "#2E86AB",
#                                "70% by 2030" = "#F18F01",
#                                "60% by 2030" = "#C73E1D",
#                                "Scenario 4" = "#4DAF4A")) +
#   labs(
#     #title = "2035 Car CO₂ Emissions by Scenario",
#    # subtitle = "Comparison of ZEV mandate scenarios vs Baseline",
#     x = "",
#     y = "CO2 Emissions (MtCO2)"
#   ) +
#   theme_minimal(base_size = 12) +
#   theme(
#     legend.position = "none",
#     plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
#     plot.subtitle = element_text(size = 10, color = "gray40", hjust = 0.5),
#     axis.title = element_text(face = "bold"),
#     panel.grid.major.x = element_blank()
#   )
# 
# print(p_emissions_comparison)
# ##ggsave("Figure_Emissions_Comparison.png", p_emissions_comparison, width = 8, height = 6, dpi = 300, bg = "white")
# 
# 
# 
# 


# ============================================================================
# SIMPLE EMISSIONS CALCULATION - CORRECTED
# ============================================================================

library(tidyr)
library(dplyr)
library(ggplot2)
library(zoo)

# ----------------------------------------------------------------------------
# PART 1: GET EMISSIONS DATA FROM 2024 FLEET
# ----------------------------------------------------------------------------

# 1.1 Get age-based emissions and mileage
paper_age_table <- results$fleet[["2024"]] %>%
  mutate(age_band = case_when(
    Vehicle_Age <= 5 ~ "0-5",
    Vehicle_Age <= 10 ~ "6-10",
    Vehicle_Age <= 15 ~ "11-15",
    Vehicle_Age <= 20 ~ "16-20",
    Vehicle_Age <= 25 ~ "21-25",
    TRUE ~ "26-30"
  )) %>%
  filter(!is.na(Avg_CO2)) %>%
  group_by(Fuel_Group, age_band) %>%
  summarise(
    Avg_CO2_gkm = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE),
    Avg_Mileage = weighted.mean(Avg_Mileage_Calibrated, Fleet, na.rm = TRUE),
    .groups = "drop"
  )

print(paper_age_table %>% filter(Fuel_Group != "BEV"), n = Inf)

# 1.2 Get emissions by fuel and vehicle class
paper_emissions_table <- results$fleet[["2024"]] %>%
  filter(Fuel_Group %in% c("Petrol", "Diesel", "HEV", "PHEV", "BEV"), !is.na(Avg_CO2)) %>%
  mutate(
    vehicle_class_clean = case_when(
      grepl("^Small", vehicle_class) ~ "Small",
      grepl("^Medium", vehicle_class) ~ "Medium",
      grepl("^Large", vehicle_class) ~ "Large",
      grepl("^Very Large", vehicle_class) ~ "Very Large",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(vehicle_class_clean)) %>%
  group_by(vehicle_class_clean, Fuel_Group) %>%
  summarise(
    Avg_CO2_gkm = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE),
    Avg_Mileage_miles = weighted.mean(Avg_Mileage_Calibrated, Fleet, na.rm = TRUE),
    N_Vehicles = sum(Fleet, na.rm = TRUE),
    .groups = "drop"
  )

print(paper_emissions_table, n = Inf)

# ----------------------------------------------------------------------------
# PART 2: CREATE LOOKUP TABLES
# ----------------------------------------------------------------------------

# 2.1 Annual mileage lookup (km per fuel + vehicle class)
annual_km_lookup <- paper_emissions_table %>%
  filter(Fuel_Group != "BEV") %>%
  select(Fuel_Group, vehicle_class = vehicle_class_clean, annual_km = Avg_Mileage_miles) %>%
  mutate(annual_km = round(annual_km * 1.60934, 0))

print(annual_km_lookup, n = Inf)

# 2.2 Size multipliers (per fuel + vehicle class)
size_multiplier_from_data <- paper_emissions_table %>%
  mutate(vehicle_class_clean = ifelse(
    Fuel_Group == "HEV" & vehicle_class_clean == "Large", "Very Large", vehicle_class_clean
  )) %>%
  group_by(vehicle_class_clean, Fuel_Group) %>%
  summarise(
    Avg_CO2_gkm = weighted.mean(Avg_CO2_gkm, N_Vehicles, na.rm = TRUE),
    Avg_Mileage_miles = weighted.mean(Avg_Mileage_miles, N_Vehicles, na.rm = TRUE),
    N_Vehicles = sum(N_Vehicles),
    .groups = "drop"
  ) %>%
  group_by(Fuel_Group) %>%
  mutate(
    fuel_avg_CO2 = weighted.mean(Avg_CO2_gkm, N_Vehicles, na.rm = TRUE),
    fuel_avg_Mi = weighted.mean(Avg_Mileage_miles, N_Vehicles, na.rm = TRUE),
    size_multiplier_Co2 = Avg_CO2_gkm / fuel_avg_CO2,
    size_multiper_Mileage = Avg_Mileage_miles / fuel_avg_Mi
  ) %>%
  ungroup() %>%
  select(Fuel_Group, vehicle_class = vehicle_class_clean, 
         size_multiplier_Co2, size_multiper_Mileage)

print(size_multiplier_from_data %>% filter(Fuel_Group != "BEV"), n = Inf)

# ----------------------------------------------------------------------------
# PART 3: EMISSION FACTORS AND TRAJECTORY
# ----------------------------------------------------------------------------

# 3.1 Constants
HEV_REALWORLD_UPLIFT <- 1.15
PHEV_REALWORLD_GKM <- 139

# 3.2 Greg's ICE trajectory (new car targets)
greg_ice_trajectory <- tibble(
  Year = 2027:2035,
  Target_blend = c(147, 145, 139, 130, 130, 130, 130, 130, 130)
)

# 3.3 Fuel-level multipliers from 2024 data
fuel_level_avg <- paper_emissions_table %>%
  filter(Fuel_Group %in% c("Petrol", "Diesel", "HEV")) %>%
  group_by(Fuel_Group) %>%
  summarise(fuel_avg_CO2 = weighted.mean(Avg_CO2_gkm, N_Vehicles), .groups = "drop") %>%
  mutate(fuel_avg_CO2_corrected = ifelse(Fuel_Group == "HEV",
                                         fuel_avg_CO2 * HEV_REALWORLD_UPLIFT,
                                         fuel_avg_CO2))

ice_baseline <- fuel_level_avg %>%
  filter(Fuel_Group %in% c("Petrol", "Diesel")) %>%
  summarise(ice_avg = weighted.mean(fuel_avg_CO2_corrected,
                                    paper_emissions_table %>%
                                      filter(Fuel_Group %in% c("Petrol", "Diesel")) %>%
                                      group_by(Fuel_Group) %>%
                                      summarise(n = sum(N_Vehicles)) %>%
                                      pull(n))) %>%
  pull(ice_avg)

fuel_level_multiplier <- fuel_level_avg %>%
  mutate(multiplier = fuel_avg_CO2_corrected / ice_baseline) %>%
  select(Fuel_Group, multiplier)

print(fuel_level_multiplier)

# 3.4 Reconcile targets for each year (with zero-share guard)
reconcile_year <- function(target_blend, year, shares) {
  s_raw <- shares %>% 
    filter(Year == year, Fuel_Group %in% c("Petrol", "Diesel", "HEV", "PHEV"))
  
  total_share <- sum(s_raw$sale_percentage, na.rm = TRUE)
  
  # If no shares exist for this year, return NA
  if (total_share <= 0) {
    return(tibble(Fuel_Group = c("Petrol", "Diesel", "HEV", "PHEV"), 
                  CO2 = NA_real_, 
                  Year = year))
  }
  
  s <- s_raw %>% mutate(sale_percentage = sale_percentage / total_share)
  w_phev <- s$sale_percentage[s$Fuel_Group == "PHEV"]
  scaled <- s %>% 
    filter(Fuel_Group != "PHEV") %>% 
    left_join(fuel_level_multiplier, by = "Fuel_Group")
  
  denom <- sum(scaled$sale_percentage * scaled$multiplier, na.rm = TRUE)
  
  if (denom <= 0) {
    scaled_co2 <- tibble(Fuel_Group = scaled$Fuel_Group, CO2 = NA_real_)
  } else {
    k <- (target_blend - w_phev * PHEV_REALWORLD_GKM) / denom
    scaled_co2 <- scaled %>% 
      mutate(CO2 = multiplier * k) %>% 
      select(Fuel_Group, CO2)
  }
  
  scaled_co2 %>%
    bind_rows(tibble(Fuel_Group = "PHEV", 
                     CO2 = ifelse(w_phev > 0, PHEV_REALWORLD_GKM, NA_real_))) %>%
    mutate(Year = year)
}

# Generate fuel trajectory by year
fuel_trajectory_by_year <- purrr::map2_dfr(
  greg_ice_trajectory$Target_blend, 
  greg_ice_trajectory$Year,
  ~ reconcile_year(.x, .y, fuel_shares_complete)
) %>%
  group_by(Fuel_Group) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(CO2 = zoo::na.locf(CO2, na.rm = FALSE)) %>%
  ungroup()

print(fuel_trajectory_by_year, n = Inf)

# ============================================================================
# STEP 1: REAL 2024 NEW-CAR ANCHOR
# ============================================================================
real_new_car_anchor <- results$fleet[["2024"]] %>%
  filter(Fuel_Group %in% c("Petrol","Diesel","HEV"), !is.na(Avg_CO2), Vehicle_Age <= 10) %>%
  group_by(Fuel_Group, Vehicle_Age) %>%
  summarise(CO2 = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE),
            N   = sum(Fleet, na.rm = TRUE), .groups = "drop") %>%
  group_by(Fuel_Group) %>%
  arrange(Vehicle_Age, .by_group = TRUE)
print(real_new_car_anchor,n=Inf)
extrapolate_to_age0 <- function(df) {
  fit_data <- df %>% filter(Vehicle_Age <= 6)
  if (nrow(fit_data) < 2) return(df$CO2[which.min(df$Vehicle_Age)])
  model <- lm(CO2 ~ Vehicle_Age, data = fit_data, weights = N)
  predict(model, newdata = data.frame(Vehicle_Age = 0))
}

real_2024_anchor <- real_new_car_anchor %>%
  group_by(Fuel_Group) %>%
  group_modify(~ tibble(CO2_2024_raw = extrapolate_to_age0(.x))) %>%
  ungroup() %>%
  mutate(
    Anchor_Method = "Extrapolated to age 0 from ages 3-6 (no MOT data below age 3)",
    CO2_2024 = ifelse(Fuel_Group == "HEV", CO2_2024_raw * HEV_REALWORLD_UPLIFT, CO2_2024_raw)
  )
print(real_2024_anchor)
# Plausibility guard
real_2024_anchor <- real_2024_anchor %>%
  left_join(real_new_car_anchor %>% filter(Vehicle_Age == 3) %>% select(Fuel_Group, CO2_age3 = CO2),
            by = "Fuel_Group") %>%
  mutate(
    CO2_2024_raw = pmin(CO2_2024_raw, CO2_age3, na.rm = TRUE),
    CO2_2024 = ifelse(Fuel_Group == "HEV", CO2_2024_raw * HEV_REALWORLD_UPLIFT, CO2_2024_raw)
  ) %>%
  select(-CO2_age3)
print(real_2024_anchor)
# ----------------------------------------------------------------------------
# PART 4: BUILD HISTORICAL AND FORWARD EMISSION FACTORS
# ----------------------------------------------------------------------------

# 4.1 Historical CO2 from 2024 MOT data
historical_co2_by_buildyear <- results$fleet[["2024"]] %>%
  filter(Fuel_Group %in% c("Petrol", "Diesel", "HEV"), !is.na(Avg_CO2)) %>%
  group_by(Fuel_Group, Vehicle_Age) %>%
  summarise(Real_CO2 = weighted.mean(Avg_CO2, Fleet, na.rm = TRUE), .groups = "drop") %>%
  mutate(Build_Year = 2024 - Vehicle_Age) %>%
  mutate(Real_CO2 = ifelse(Fuel_Group == "HEV", Real_CO2 * HEV_REALWORLD_UPLIFT, Real_CO2)) %>%
  select(Fuel_Group, Build_Year, g_per_km = Real_CO2)

# 4.2 Forward 2027-2035 (from trajectory)
forward_2027_2035 <- fuel_trajectory_by_year %>%
  rename(Build_Year = Year, g_per_km = CO2)

# 4.3 Forward 2036-2037 (flat from 2035)
forward_2036_2037 <- fuel_trajectory_by_year %>%
  filter(Year == 2035) %>%
  select(Fuel_Group, g_per_km = CO2) %>%
  crossing(Build_Year = 2036:2037)

# 4.4 Bridge 2025-2026 (interpolate from 2024 to 2027 using real_2024_anchor)
bridge_2025_2026 <- real_2024_anchor %>%
  select(Fuel_Group, CO2_2024 = CO2_2024) %>%
  left_join(
    fuel_trajectory_by_year %>% 
      filter(Year == 2027) %>% 
      select(Fuel_Group, CO2_2027 = CO2),
    by = "Fuel_Group"
  ) %>%
  crossing(Build_Year = 2025:2026) %>%
  mutate(g_per_km = CO2_2024 + (CO2_2027 - CO2_2024) * (Build_Year - 2024) / 3) %>%
  select(Fuel_Group, Build_Year, g_per_km)

# 4.5 Combine all forward components
forward_co2_by_buildyear <- bind_rows(
  bridge_2025_2026,
  forward_2027_2035,
  forward_2036_2037
)

# 4.6 Combine historical + forward
base_gkm_by_buildyear <- bind_rows(historical_co2_by_buildyear, forward_co2_by_buildyear)

# 4.7 Confirm 2025-2026 are now covered
cat("\n=== CHECKING 2025-2026 COVERAGE ===\n")
print(base_gkm_by_buildyear %>% 
        filter(Build_Year %in% 2025:2026) %>% 
        arrange(Fuel_Group, Build_Year))

# 4.8 Apply size multipliers to get g/km by vehicle class
full_lookup <- base_gkm_by_buildyear %>%
  crossing(vehicle_class = unique(size_multiplier_from_data$vehicle_class)) %>%
  left_join(size_multiplier_from_data, by = c("Fuel_Group", "vehicle_class")) %>%
  mutate(
    size_multiplier = coalesce(size_multiplier_Co2, 1.0),
    g_per_km = g_per_km * size_multiplier
  ) %>%
  select(Fuel_Group, Build_Year, vehicle_class, g_per_km)

# 4.9 Average lookup for fallback
full_lookup_avg <- full_lookup %>%
  group_by(Fuel_Group, Build_Year) %>%
  summarise(g_per_km_avg = mean(g_per_km, na.rm = TRUE), .groups = "drop")

# 4.10 Set min/max years for lookup
min_by <- min(base_gkm_by_buildyear$Build_Year)
max_by <- max(base_gkm_by_buildyear$Build_Year)

cat("\n=== BUILD YEAR RANGE ===\n")
cat("Min:", min_by, "| Max:", max_by, "\n")



# ----------------------------------------------------------------------------
# PART 5: RECONCILIATION CHECK (must be added back!)
# ----------------------------------------------------------------------------

cat("\n=== RECONCILIATION CHECK ===\n")

fuel_trajectory_by_year %>%
  left_join(fuel_shares_complete, by = c("Fuel_Group", "Year")) %>%
  group_by(Year) %>%
  summarise(check = weighted.mean(CO2, sale_percentage), .groups = "drop") %>%
  left_join(greg_ice_trajectory, by = "Year") %>%
  mutate(diff = round(check - Target_blend, 4)) %>%
  print(n = Inf)

# ----------------------------------------------------------------------------
# PART 6: EMISSIONS CALCULATION FUNCTION
# ----------------------------------------------------------------------------

# Helper function to extract size class
extract_size_class <- function(vehicle_class_vec) {
  case_when(
    grepl("^Small", vehicle_class_vec) ~ "Small",
    grepl("^Medium", vehicle_class_vec) ~ "Medium",
    grepl("^Very Large", vehicle_class_vec) ~ "Very Large",
    grepl("^Large", vehicle_class_vec) ~ "Large",
    TRUE ~ NA_character_
  )
}

# Set min/max years for lookup
min_by <- min(base_gkm_by_buildyear$Build_Year)
max_by <- max(base_gkm_by_buildyear$Build_Year)

# Fast emissions calculation function
calculate_emissions_size_fuel_fast <- function(fleet_data, scenario_name) {
  fleet_data %>%
    filter(Fuel_Group %in% c("Petrol", "Diesel", "HEV", "PHEV")) %>%
    mutate(
      Build_Year = Year - Vehicle_Age,
      Build_Year_clamped = pmin(pmax(Build_Year, min_by), max_by),
      vehicle_class_clean = coalesce(extract_size_class(vehicle_class), "Medium")
    ) %>%
    left_join(full_lookup, 
              by = c("Fuel_Group", "Build_Year_clamped" = "Build_Year",
                     "vehicle_class_clean" = "vehicle_class")) %>%
    left_join(full_lookup_avg, 
              by = c("Fuel_Group", "Build_Year_clamped" = "Build_Year")) %>%
    left_join(annual_km_lookup, 
              by = c("Fuel_Group", "vehicle_class_clean" = "vehicle_class")) %>%
    mutate(
      g_per_km = coalesce(g_per_km, g_per_km_avg, ifelse(Build_Year < 2025, 150, 130)),
      annual_km = coalesce(annual_km, 11000),
      emissions_Mt = Fleet * g_per_km * annual_km / 1e12
    ) %>%
    group_by(Year) %>%
    summarise(
      Car_CO2_Mt = sum(emissions_Mt, na.rm = TRUE),
      Avg_gkm = weighted.mean(g_per_km, Fleet, na.rm = TRUE),
      Avg_Mileage_km = weighted.mean(annual_km, Fleet, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(Scenario = scenario_name)
}

# Collapse function
collapse_for_emissions <- function(results_obj) {
  bind_rows(results_obj$fleet) %>%
    group_by(Year, Vehicle_Age, Fuel_Group, vehicle_class) %>%
    summarise(Fleet = sum(Fleet, na.rm = TRUE), .groups = "drop")
}

# ----------------------------------------------------------------------------
# PART 7: RUN EMISSIONS FOR ALL SCENARIOS
# ----------------------------------------------------------------------------

system.time({
  em_baseline_revised <- calculate_emissions_size_fuel_fast(
    collapse_for_emissions(results_baseline), "Baseline"
  )
  em_70_revised <- calculate_emissions_size_fuel_fast(
    collapse_for_emissions(results_70pct), "70% by 2030"
  )
  em_60_revised <- calculate_emissions_size_fuel_fast(
    collapse_for_emissions(results_60pct), "60% by 2030"
  )
  em_s4_revised <- calculate_emissions_size_fuel_fast(
    collapse_for_emissions(results_scenario4), "Scenario 4"
  )
}) %>% print()

all_car_emissions_revised <- bind_rows(
  em_baseline_revised,
  em_70_revised,
  em_60_revised,
  em_s4_revised
)

cat("\n=== REVISED EMISSIONS — 2035 ===\n")
print(all_car_emissions_revised %>% filter(Year == 2035))

# ----------------------------------------------------------------------------
# PART 8: COMPARE WITH CCC TARGET
# ----------------------------------------------------------------------------

ccc_car_target_2035 <- 19.3

all_car_emissions_revised %>%
  filter(Year == 2035) %>%
  mutate(
    CCC_Target = ccc_car_target_2035,
    Overshoot = round(Car_CO2_Mt - ccc_car_target_2035, 1),
    Pct_Overshoot = round(100 * Overshoot / ccc_car_target_2035, 1)
  ) %>%
  print()



# ============================================
# UPDATED FIGURE: Car Emissions vs CCC Total Surface Transport Target
# ============================================

library(ggplot2)

# CCC Total Surface Transport target for 2035 (from Balanced Net Zero Pathway)
ccc_surface_total_2035 <- 32.0  # MtCO₂

# CCC Car allocation (60.2% of surface target based on 2020 share)
ccc_car_allocation_2035 <- 19.3  # MtCO₂

# Your actual car emissions from model
car_emissions <- data.frame(
  Scenario = c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4"),
  Emissions = c(all_car_emissions_revised$Car_CO2_Mt[all_car_emissions_revised$Year == 2035 & 
                                                       all_car_emissions_revised$Scenario == "Baseline"],
                all_car_emissions_revised$Car_CO2_Mt[all_car_emissions_revised$Year == 2035 & 
                                                       all_car_emissions_revised$Scenario == "70% by 2030"],
                all_car_emissions_revised$Car_CO2_Mt[all_car_emissions_revised$Year == 2035 & 
                                                       all_car_emissions_revised$Scenario == "60% by 2030"],
                all_car_emissions_revised$Car_CO2_Mt[all_car_emissions_revised$Year == 2035 & 
                                                       all_car_emissions_revised$Scenario == "Scenario 4"]
  ))

# Ensure the Scenario column is a factor with the correct order
car_emissions$Scenario <- factor(car_emissions$Scenario, 
                                 levels = c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4"))
# Create plot comparing car emissions to CCC targets
# p_ccc_comparison <- ggplot(car_emissions, aes(x = Scenario, y = Emissions, fill = Scenario)) +
#   geom_col(width = 0.6) +
#   # CCC Total Surface Transport target (red dashed line)
#  # geom_hline(yintercept = ccc_surface_total_2035, linetype = "dashed", color = "black", size = 1) +
#   # CCC Car Allocation target (orange dotted line)
#   geom_hline(yintercept = ccc_car_allocation_2035, linetype = "dashed", color = "black", size = 1) +
#   # Add value labels on bars
#   geom_text(aes(label = round(Emissions, 1)), vjust = -0.5, size = 5, fontface = "bold") +
#   # Add annotations for target lines
#   # annotate("text", x = 4.5, y = ccc_surface_total_2035 - 1, 
#   #          label = paste("CCC Total Surface Target:", ccc_surface_total_2035, "Mt"), 
#   #          size = 3, color = "black", hjust = 1,fontface="bold") +
#   annotate("text", x = 4.5, y = ccc_car_allocation_2035 + 1,
#            label = paste("CCC Car Allocation (60.2%):", ccc_car_allocation_2035, "Mt"),
#            size = 3, color = "black", hjust = 1,fontface="bold") +
#   scale_fill_manual(values = c("Baseline" = "#2E86AB",
#                                "Mild ZEV Rowback" = "#F18F01",
#                                "Medium ZEV Rowback" = "#C73E1D",
#                                "Slow sales" = "#4DAF4A")) +
#   labs(
#    # title = "2035 Car CO₂ Emissions vs CCC Targets",
#    # subtitle = paste("CCC Total Surface Transport:", ccc_surface_total_2035, "Mt | CCC Car Allocation (60.2%):", ccc_car_allocation_2035, "Mt"),
#     x = "",
#     y = "CO2 Emissions (MtCO2)"
#   ) +
#   theme_minimal(base_size = 12) +
#   theme(
#     legend.position = "none",
#     plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
#     plot.subtitle = element_text(size = 10, color = "gray40", hjust = 0.5),
#     axis.title = element_text(face = "bold"),
#     panel.grid.major.x = element_blank()
#   )
# 
# print(p_ccc_comparison)

# Rename the scenarios in your data to match what you want displayed
car_emissions$Scenario <- factor(car_emissions$Scenario, 
                                 levels = c("Baseline", "70% by 2030", "60% by 2030", "Scenario 4"),
                                 labels = c("Baseline", "Mild ZEV Rowback", "Medium ZEV Rowback", "Slow sales"))

# Now create the plot with your original color scheme
p_ccc_comparison <- ggplot(car_emissions, aes(x = Scenario, y = Emissions, fill = Scenario)) +
  geom_col(width = 0.6) +
  geom_hline(yintercept = ccc_car_allocation_2035, linetype = "dashed", color = "black", size = 1) +
  geom_text(aes(label = round(Emissions, 1)), vjust = -0.5, size = 5, fontface = "bold") +
  annotate("text", x = 4.5, y = ccc_car_allocation_2035 + 1,
           label = paste("CCC Car Allocation (60.2%):", ccc_car_allocation_2035, "Mt"),
           size = 3, color = "black", hjust = 1, fontface = "bold") +
  scale_fill_manual(values = c("Baseline" = "#2E86AB",
                               "Mild ZEV Rowback" = "#F18F01",
                               "Medium ZEV Rowback" = "#C73E1D",
                               "Slow sales" = "#4DAF4A")) +
  labs(
    x = "",
    y = "CO2 Emissions (MtCO2)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, color = "gray40", hjust = 0.5),
    axis.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank()
  )

print(p_ccc_comparison)
##ggsave("Figure_Car_Emissions_vs_CCC.png", p_ccc_comparison, width = 8, height = 6, dpi = 300, bg = "white")






# ============================================
# CORRECTED CAR SHARING SCENARIO 
# USING ONLY ACTUAL VEHICLE NUMBERS FROM YOUR MODEL
# BEV EMISSIONS BASED ON UK GRID INTENSITY
# ============================================

library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(patchwork)

# -------------------------------------------------------------------
# STEP 1: Get Actual Vehicle Numbers from Your Model ONLY
# -------------------------------------------------------------------

# Baseline non-zero fleet (Petrol, Diesel, HEV, PHEV) from your model
non_zero_fleet <- bind_rows(results_baseline$fleet) %>%
  filter(Year == 2035, Fuel_Group %in% c("Petrol", "Diesel", "HEV", "PHEV")) %>%
  summarise(total = sum(Fleet, na.rm = TRUE)) %>%
  pull(total)


print(non_zero_fleet)
# Baseline emissions from your detailed model
baseline_emissions <- all_car_emissions_revised$Car_CO2_Mt[all_car_emissions_revised$Year == 2035 & 
                                                             all_car_emissions_revised$Scenario == "Baseline"]  # Mt CO₂

cat("\n=== ACTUAL VEHICLE NUMBERS FROM YOUR MODEL ===\n")
cat("Baseline non-zero fleet:", format(non_zero_fleet, big.mark = ","), "vehicles\n")
cat("Baseline emissions:", baseline_emissions, "Mt CO₂\n")

# -------------------------------------------------------------------
# STEP 2: UK Grid Intensity for BEV Emissions
# -------------------------------------------------------------------

# UK Grid Carbon Intensity (January 2026 data)
uk_grid_intensity <- 129  # gCO₂/kWh

# BEV efficiency (average consumption)
bev_efficiency_kwh_per_km <- 0.18  # 18 kWh/100km = 0.18 kWh/km
annual_km <- 11000  # km per year

# Calculate BEV emissions per vehicle per year
bev_annual_kwh <- bev_efficiency_kwh_per_km * annual_km  # 1,980 kWh
bev_annual_g <- bev_annual_kwh * uk_grid_intensity  # 255,420 g
bev_annual_kg <- bev_annual_g / 1000  # 255.4 kg
bev_tonnes_per_vehicle <- bev_annual_kg / 1000  # 0.255 tonnes/year

# Calculate petrol emissions per vehicle (for comparison)
petrol_tonnes_per_vehicle <- baseline_emissions * 1e6 / non_zero_fleet  # 1.62 tonnes/year

cat("\n=== UK GRID INTENSITY CALCULATION ===\n")
cat("Grid intensity:", uk_grid_intensity, "gCO₂/kWh\n")
cat("BEV efficiency:", bev_efficiency_kwh_per_km * 100, "kWh/100km\n")
cat("Annual BEV electricity consumption:", bev_annual_kwh, "kWh\n")
cat("Annual BEV CO₂ per vehicle:", round(bev_annual_kg, 0), "kg (", round(bev_tonnes_per_vehicle, 2), "tonnes)\n")
cat("Annual Petrol CO₂ per vehicle:", round(petrol_tonnes_per_vehicle, 2), "tonnes\n")
cat("BEV reduction vs Petrol:", round((1 - bev_tonnes_per_vehicle/petrol_tonnes_per_vehicle)*100, 1), "%\n")

# -------------------------------------------------------------------
# STEP 3: Define Sharing Scenarios (Direct Vehicle Reduction)
# -------------------------------------------------------------------

# Sharing reduces number of vehicles needed (same total mileage)
# Assumptions:
# - Hybrid (30% sharing): 10% fewer vehicles
# - 100% sharing: 35% fewer vehicles

sharing_scenarios <- data.frame(
  Scenario = c(
    "Baseline (Private)",
    "Hybrid (30% Shared)",
    "100% Shared (Petrol)",
    "100% Shared (BEV - Grid)"
  ),
  Vehicle_Reduction_Pct = c(0, 0.10, 0.35, 0.35)
)

# Calculate fleet size and emissions based ONLY on vehicle numbers
sharing_scenarios <- sharing_scenarios %>%
  mutate(
    # Fleet size from baseline vehicles
    Fleet_Size = non_zero_fleet * (1 - Vehicle_Reduction_Pct),
    Fleet_Size_M = round(Fleet_Size / 1e6, 1),
    # Emissions for petrol/hybrid: scale directly with fleet size
    Emissions_Mt = baseline_emissions * (1 - Vehicle_Reduction_Pct),
    # For BEV: use grid intensity emissions
    Emissions_Mt = ifelse(Scenario == "100% Shared (BEV - Grid)", 
                          (Fleet_Size * bev_tonnes_per_vehicle) / 1e6, 
                          Emissions_Mt),
    # Reduction percentage
    Reduction_vs_Baseline = round((1 - Emissions_Mt / baseline_emissions) * 100, 1),
    # Check if meets CCC car target (19.3 Mt)
    Meets_Car_Target = ifelse(Emissions_Mt <= 19.3, "✅ Yes", "❌ No")
  )

# -------------------------------------------------------------------
# STEP 4: Display Results
# -------------------------------------------------------------------

cat("\n", strrep("=", 80), "\n")
cat("CAR SHARING RESULTS (Using ONLY Vehicle Numbers + BEV Grid)")
cat("\n", strrep("=", 80), "\n")

results_table <- sharing_scenarios %>%
  select(Scenario, Fleet_Size_M, Emissions_Mt, Reduction_vs_Baseline, Meets_Car_Target)

print(results_table)

# -------------------------------------------------------------------
# STEP 5: Create Figure
# -------------------------------------------------------------------

p_emissions <- ggplot(sharing_scenarios, aes(x = Scenario, y = Emissions_Mt, fill = Scenario)) +
  geom_col(width = 0.7, alpha = 0.85) +
  geom_hline(yintercept = 19.3, linetype = "dotted", color = "orange", size = 1.2) +
  geom_hline(yintercept = 32.0, linetype = "dashed", color = "red", size = 1.2) +
  geom_text(aes(label = paste0(round(Emissions_Mt, 1), " Mt")), 
            vjust = -0.5, size = 4.5, fontface = "bold") +
  geom_text(aes(label = paste0("-", Vehicle_Reduction_Pct * 100, "% vehicles")), 
            vjust = 1.2, size = 3.5, color = "white") +
  annotate("text", x = 4.2, y = 20.5, label = "CCC Car Target (19.3 Mt)", 
           size = 3.5, color = "orange", fontface = "bold", hjust = 1) +
  annotate("text", x = 4.2, y = 33.7, label = "CCC Surface Target (32 Mt)", 
           size = 3.5, color = "red", fontface = "bold", hjust = 1) +
  scale_fill_manual(values = c("Baseline (Private)" = "#2E86AB",
                               "Hybrid (30% Shared)" = "#F18F01",
                               "100% Shared (Petrol)" = "#C73E1D",
                               "100% Shared (BEV - Grid)" = "#4DAF4A")) +
  scale_y_continuous(limits = c(0, 38), breaks = seq(0, 35, 5)) +
  labs(title = "Car Sharing Impact on 2035 CO₂ Emissions",
       subtitle = paste0("BEV emissions based on UK grid intensity (", uk_grid_intensity, " gCO₂/kWh)"),
       x = "", y = "CO₂ Emissions (MtCO₂ per year)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none", axis.text.x = element_text(angle = 20, hjust = 0.8))

print(p_emissions)
#ggsave("Figure_Car_Sharing_BEV_Grid.png", p_emissions, width = 8, height = 6, dpi = 300, bg = "white")

# -------------------------------------------------------------------
# STEP 6: Summary Table
# -------------------------------------------------------------------

cat("\n", strrep("=", 80), "\n")
cat("FINAL SUMMARY")
cat("\n", strrep("=", 80), "\n")
cat("\n")
cat("| Scenario                    | Vehicles (M) | CO₂ Emissions (Mt) | Meets CCC Target? |\n")
cat("|-----------------------------|--------------|---------------------|-------------------|\n")
for(i in 1:nrow(sharing_scenarios)) {
  cat("| ", sprintf("%-27s", sharing_scenarios$Scenario[i]), 
      "| ", sprintf("%10.1f", sharing_scenarios$Fleet_Size_M[i]), 
      "| ", sprintf("%17.1f", sharing_scenarios$Emissions_Mt[i]), 
      "| ", sharing_scenarios$Meets_Car_Target[i], " |\n", sep="")
}





# Sensitivity Analysis Ranges
# Parameter	Low	Medium	High	Justification
# People per shared vehicle	2 people (50% reduction)	3 people (67% reduction)	6 people (83% reduction)	Car clubs: 3-5 households per car
# BEV share in shared fleet	0% (all petrol)	50% (mixed)	100% (all BEV)	Policy-driven transition
# Mileage behavior	Same mileage (no change)	Reduced mileage (20% less)	Increased mileage (20% more)	Induced demand effect



# ============================================
# CAR SHARING SENSITIVITY ANALYSIS
# ============================================

library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(patchwork)

# -------------------------------------------------------------------
# STEP 1: Base Data from Your Model
# -------------------------------------------------------------------

# Baseline non-zero fleet (Petrol, Diesel, HEV, PHEV) from your model
non_zero_fleet <- non_zero_fleet  # 19,999,033 vehicles (20.0M)

# Baseline emissions from your detailed model
baseline_emissions <- all_car_emissions_revised$Car_CO2_Mt[all_car_emissions_revised$Year == 2035 & 
                                                             all_car_emissions_revised$Scenario == "Baseline"]  # Mt CO₂

# UK Grid Intensity for BEV
uk_grid_intensity <- 129  # gCO₂/kWh
bev_efficiency_kwh_per_km <- 0.18  # 18 kWh/100km
# Calculate weighted average annual km from your lookup
annual_km <- annual_km_lookup %>%
  left_join(
    paper_emissions_table %>%
      filter(Fuel_Group != "BEV") %>%
      select(Fuel_Group, vehicle_class = vehicle_class_clean, N_Vehicles),
    by = c("Fuel_Group", "vehicle_class")
  ) %>%
  summarise(weighted_avg = weighted.mean(annual_km, N_Vehicles, na.rm = TRUE)) %>%
  pull(weighted_avg)

# If the above fails, use a fallback
if(length(annual_km) == 0 || is.na(annual_km)) annual_km <- 11000


# BEV emissions per vehicle per year (tonnes)
bev_annual_kwh <- bev_efficiency_kwh_per_km * annual_km
bev_annual_kg <- bev_annual_kwh * uk_grid_intensity / 1000
bev_tonnes_per_vehicle <- bev_annual_kg / 1000  # 0.255 tonnes/year

# Petrol emissions per vehicle per year (tonnes)
petrol_tonnes_per_vehicle <- baseline_emissions * 1e6 / non_zero_fleet  # 1.62 tonnes/year

cat("\n=== BASE ASSUMPTIONS ===\n")
cat("Petrol emissions per vehicle:", round(petrol_tonnes_per_vehicle, 2), "tonnes/year\n")
cat("BEV emissions per vehicle (grid):", round(bev_tonnes_per_vehicle, 2), "tonnes/year\n")
cat("BEV reduction vs petrol:", round((1 - bev_tonnes_per_vehicle/petrol_tonnes_per_vehicle)*100, 1), "%\n")

# -------------------------------------------------------------------
# STEP 2: Define Sensitivity Scenarios
# -------------------------------------------------------------------

# Scenario 1: Different Sharing Intensities (People per vehicle)
sharing_intensity <- data.frame(
  Scenario = c("Private (Baseline)", "Light Sharing", "Moderate Sharing", "Heavy Sharing"),
  People_per_Vehicle = c(1.5, 1.9, 2.2, 2.5),
  Vehicle_Reduction_Pct = c(0, 1 - (1.5/1.9), 1 - (1.5/2.2), 1 - (1.5/2.5))
)

# Calculate emissions for different sharing intensities (petrol only)
sharing_intensity <- sharing_intensity %>%
  mutate(
    Fleet_Size = non_zero_fleet * (1 - Vehicle_Reduction_Pct),
    Fleet_Size_M = round(Fleet_Size / 1e6, 1),
    Emissions_Mt = baseline_emissions * (1 - Vehicle_Reduction_Pct),
    Meets_Car_Target = ifelse(Emissions_Mt <= 19.3, "✅ Yes", "❌ No")
  )%>%print()

# -------------------------------------------------------------------
# STEP 3: Scenario 2 - BEV Mix in Shared Fleet (0%, 50%, 100% BEV)
# -------------------------------------------------------------------

bev_mix <- data.frame(
  BEV_Share = c(0, 0.25, 0.50, 0.75, 1.00),
  Description = c("0% BEV (all petrol)", "25% BEV, 75% petrol", 
                  "50% BEV, 50% petrol", "75% BEV, 25% petrol", "100% BEV")
)

# Assume 21% vehicle reduction (100% sharing)
vehicle_reduction <- 0.21
shared_fleet <- non_zero_fleet * (1 - vehicle_reduction)  # 15.8M vehicles

bev_mix <- bev_mix %>%
  mutate(
    BEV_Fleet = shared_fleet * BEV_Share,
    Petrol_Fleet = shared_fleet * (1 - BEV_Share),
    # Emissions = BEV_fleet * BEV_rate + Petrol_fleet * Petrol_rate
    Emissions_Mt = (BEV_Fleet * bev_tonnes_per_vehicle + Petrol_Fleet * petrol_tonnes_per_vehicle) / 1e6,
    Reduction_vs_Baseline = round((1 - Emissions_Mt / baseline_emissions) * 100, 1),
    Meets_Car_Target = ifelse(Emissions_Mt <= 19.3, "✅ Yes", "❌ No")
  )


# -------------------------------------------------------------------
# STEP 5: Scenario 4 - Mixed Sharing + BEV (2x2 matrix)
# --------------------------------------------------------------------

# Create combination of sharing intensity and BEV mix
sharing_levels <- c(0, 0.21)  # 0% and 21% reduction
bev_shares <- c(0, 0.5, 1.0)

mixed_scenarios <- expand.grid(
  Vehicle_Reduction_Pct = sharing_levels,
  BEV_Share = bev_shares
) %>%
  mutate(
    Scenario = case_when(
      Vehicle_Reduction_Pct == 0 & BEV_Share == 0 ~ "Private (Petrol)",
      Vehicle_Reduction_Pct == 0 & BEV_Share == 0.5 ~ "Private (50% BEV)",
      Vehicle_Reduction_Pct == 0 & BEV_Share == 1 ~ "Private (100% BEV)",
      Vehicle_Reduction_Pct == 0.21 & BEV_Share == 0 ~ "Shared (Petrol)",
      Vehicle_Reduction_Pct == 0.21 & BEV_Share == 0.5 ~ "Shared (50% BEV)",
      Vehicle_Reduction_Pct == 0.21 & BEV_Share == 1 ~ "Shared (100% BEV)",
      TRUE ~ "Other"
    ),
    Fleet_Size = non_zero_fleet * (1 - Vehicle_Reduction_Pct),
    Fleet_Size_M = round(Fleet_Size / 1e6, 1),
    BEV_Fleet = Fleet_Size * BEV_Share,
    Petrol_Fleet = Fleet_Size * (1 - BEV_Share),
    Emissions_Mt = (BEV_Fleet * bev_tonnes_per_vehicle + Petrol_Fleet * petrol_tonnes_per_vehicle) / 1e6,
    Reduction_vs_Baseline = round((1 - Emissions_Mt / baseline_emissions) * 100, 1),
    Meets_Car_Target = ifelse(Emissions_Mt <= 19.3, "✅ Yes", "❌ No")
  )

# -------------------------------------------------------------------
# STEP 6: Visualisation - All Sensitivity Results
# -------------------------------------------------------------------

# Plot 1: Sharing Intensity Impact
p1 <- ggplot(sharing_intensity, aes(x = factor(People_per_Vehicle), y = Emissions_Mt, 
                                    fill = factor(People_per_Vehicle))) +
  geom_col(width = 0.7, alpha = 0.85) +
  geom_hline(yintercept = 19.3, linetype = "dashed", color = "red", size = 1) +
  annotate("text", x = 1.5, y = 19.3 + 1,  # Above the line
           label = paste("CCC Target:", 19.3, "Mt"), 
           size = 3, color = "red", hjust = 1, fontface = "bold") +
  geom_text(aes(label = paste0(round(Emissions_Mt, 1), " Mt")), vjust = -0.5, size = 4) +
  geom_text(aes(label = paste0(round(Vehicle_Reduction_Pct*100, 0), "% fewer cars")), 
            vjust = 2.5, size = 3, color = "black") +
  scale_fill_brewer(palette = "OrRd", name = "People per vehicle") +
  labs(
    #title = "A) Impact of Sharing Intensity on CO₂ Emissions",
       #subtitle = "Assuming petrol vehicles only",
       x = "People per shared vehicle", y = "CO2 Emissions (Mt)") +
  theme_minimal() +
  theme(legend.position = "none")

print(p1)

# -------------------------------------------------------------------
# STEP 5: Scenario 3 - Mileage Behaviour Change
# -------------------------------------------------------------------

# Shared vehicles may be used more intensively (induced demand)
mileage_scenarios <- data.frame(
  Scenario = c("Reduced mileage (-50%)", "Reduced mileage (-40%)", "Reduced mileage (-30%)", 
               "Reduced mileage (-20%)", "Reduced mileage (-10%)", "Same mileage (0%)",
               "Increased mileage (+10%)", "Increased mileage (+20%)", "Increased mileage (+30%)",
               "Increased mileage (+40%)", "Increased mileage (+50%)"),
  Mileage_Factor = c(0.5, 0.6, 0.7, 0.8, 0.9, 1.0, 1.1, 1.2, 1.3, 1.4, 1.5),
  Description = c("50% less travel", "40% less travel", "30% less travel", 
                  "20% less travel", "10% less travel", "Same total distance travelled",
                  "10% more travel", "20% more travel (induced demand)", 
                  "30% more travel", "40% more travel", "50% more travel (high induced demand)")
)


#assume 0% reduction , petrol only 


mileage_scenarios_1 <- mileage_scenarios %>%
  mutate(
    Fleet_Size = non_zero_fleet ,
    Fleet_Size_M = round(Fleet_Size / 1e6, 1),
    # Emissions scale with mileage factor
    Emissions_Mt = baseline_emissions  * Mileage_Factor,
    Reduction_vs_Baseline = round((1 - Emissions_Mt / baseline_emissions) * 100, 1),
    Meets_Car_Target = ifelse(Emissions_Mt <= 19.3, "✅ Yes", "❌ No")
  )



# Assume 21% vehicle reduction, petrol only
mileage_scenarios <- mileage_scenarios %>%
  mutate(
    Fleet_Size = non_zero_fleet * (1 - vehicle_reduction),
    Fleet_Size_M = round(Fleet_Size / 1e6, 1),
    # Emissions scale with mileage factor
    Emissions_Mt = baseline_emissions * (1 - vehicle_reduction) * Mileage_Factor,
    Reduction_vs_Baseline = round((1 - Emissions_Mt / baseline_emissions) * 100, 1),
    Meets_Car_Target = ifelse(Emissions_Mt <= 19.3, "✅ Yes", "❌ No")
  )


# Plot 3: Mileage Behaviour Impact
p3 <- ggplot(mileage_scenarios, aes(x = Scenario, y = Emissions_Mt, fill = Scenario)) +
  geom_col(width = 0.7, alpha = 0.85) +
  geom_hline(yintercept = 19.3, linetype = "dashed", color = "red", size = 1) +
  geom_text(aes(label = paste0(round(Emissions_Mt, 1), " Mt")), vjust = -0.5, size = 3.5) +
  scale_fill_brewer(palette = "Oranges") +
  labs(title = "C) Mileage Behaviour Impact (21% reduction, petrol)",
       x = "", y = "CO₂ Emissions (Mt)") +
  theme_minimal() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 20, hjust = 0.8))
print(p3)



# Prepare data for butterfly plot
mileage_scenarios_butterfly <- mileage_scenarios %>%
  mutate(
    # Create simpler labels
    Simple_Label = case_when(
      Mileage_Factor == 0.5 ~ "-50%",
      Mileage_Factor == 0.6 ~ "-40%",
      Mileage_Factor == 0.7 ~ "-30%",
      Mileage_Factor == 0.8 ~ "-20%",
      Mileage_Factor == 0.9 ~ "-10%",
      Mileage_Factor == 1.0 ~ "0%",
      Mileage_Factor == 1.1 ~ "+10%",
      Mileage_Factor == 1.2 ~ "+20%",
      Mileage_Factor == 1.3 ~ "+30%",
      Mileage_Factor == 1.4 ~ "+40%",
      Mileage_Factor == 1.5 ~ "+50%"
    ),
    # Create positive and negative values for butterfly plot
    Emissions_Above_Target = ifelse(Emissions_Mt > 19.3, Emissions_Mt - 19.3, 0),
    Emissions_Below_Target = ifelse(Emissions_Mt < 19.3, 19.3 - Emissions_Mt, 0),
    # Direction for plotting (negative values go left, positive go right)
    Emissions_Diff = Emissions_Mt - 19.3
  ) %>%
  # Order by mileage factor (ascending)
  arrange(Mileage_Factor)

# Butterfly plot (diverging from CCC target)


library(dplyr); library(ggplot2)

# Pivot point: emissions at 0% mileage change (Mileage_Factor == 1.0)
zero_change_emissions <- mileage_scenarios_butterfly$Emissions_Mt[
  mileage_scenarios_butterfly$Mileage_Factor == 1.0
]

mileage_scenarios_butterfly <- mileage_scenarios_butterfly %>%
  arrange(Mileage_Factor) %>%
  mutate(
    # Build the label from Mileage_Factor instead of relying on Simple_Label
    Pct          = round((Mileage_Factor - 1) * 100),
    Simple_Label = ifelse(Pct >= 0, paste0("+", Pct, "%"), paste0(Pct, "%")),
    Emissions_Diff = Emissions_Mt - zero_change_emissions,
    Direction      = ifelse(Emissions_Diff >= 0, "More emissions", "Fewer emissions")
  )

# Lock x-axis order (ascending mileage) — set levels OUTSIDE the column self-reference
mileage_scenarios_butterfly$Simple_Label <- factor(
  mileage_scenarios_butterfly$Simple_Label,
  levels = mileage_scenarios_butterfly$Simple_Label
)

target_offset <- 19.3 - zero_change_emissions

p31 <- ggplot(mileage_scenarios_butterfly,
             aes(x = Simple_Label, y = Emissions_Diff, fill = Direction)) +
  geom_col(width = 0.7, alpha = 0.85) +
  geom_hline(yintercept = 0, color = "grey40") +
  geom_hline(yintercept = target_offset, linetype = "dashed",
             color = "red", size = 1) +
  annotate("text", x = 8, y = target_offset, label = "CCC Target: 19.3 Mt",
           vjust = -0.6, hjust = 0, size = 3, color = "red", fontface = "bold") +
  geom_text(aes(label = paste0(round(Emissions_Mt, 1), " Mt")),
            vjust = ifelse(mileage_scenarios_butterfly$Emissions_Diff >= 0, -0.4, 1.3),
            size = 3.3) +
  #scale_fill_manual(values = c("More emissions" = "coral",
                  #             "Fewer emissions" = "steelblue")) +
  labs(
    title = "B) Light Sharing (1.9 people:1 vehicle, 21% reduction)",
   x = NULL, # "Change in vehicle mileage (vs same-mileage scenario)",
    y = "Change in CO2 emissions vs 0% (Mt)") +
  theme_minimal() +
  theme(legend.position = "none", plot.title = element_text(size = 10, face = "bold", hjust = 0.5))

print(p31)

#-------
#plot with no sharing


# Prepare data for butterfly plot
mileage_scenarios_butterfly_1 <- mileage_scenarios_1 %>%
  mutate(
    # Create simpler labels
    Simple_Label = case_when(
      Mileage_Factor == 0.5 ~ "-50%",
      Mileage_Factor == 0.6 ~ "-40%",
      Mileage_Factor == 0.7 ~ "-30%",
      Mileage_Factor == 0.8 ~ "-20%",
      Mileage_Factor == 0.9 ~ "-10%",
      Mileage_Factor == 1.0 ~ "0%",
      Mileage_Factor == 1.1 ~ "+10%",
      Mileage_Factor == 1.2 ~ "+20%",
      Mileage_Factor == 1.3 ~ "+30%",
      Mileage_Factor == 1.4 ~ "+40%",
      Mileage_Factor == 1.5 ~ "+50%"
    ),
    # Create positive and negative values for butterfly plot
    Emissions_Above_Target = ifelse(Emissions_Mt > 19.3, Emissions_Mt - 19.3, 0),
    Emissions_Below_Target = ifelse(Emissions_Mt < 19.3, 19.3 - Emissions_Mt, 0),
    # Direction for plotting (negative values go left, positive go right)
    Emissions_Diff = Emissions_Mt - 19.3
  ) %>%
  # Order by mileage factor (ascending)
  arrange(Mileage_Factor)

# Butterfly plot (diverging from CCC target)


library(dplyr); library(ggplot2)

# Pivot point: emissions at 0% mileage change (Mileage_Factor == 1.0)
zero_change_emissions_1 <- mileage_scenarios_butterfly_1$Emissions_Mt[
  mileage_scenarios_butterfly_1$Mileage_Factor == 1.0
]

mileage_scenarios_butterfly_1 <- mileage_scenarios_butterfly_1 %>%
  arrange(Mileage_Factor) %>%
  mutate(
    # Build the label from Mileage_Factor instead of relying on Simple_Label
    Pct          = round((Mileage_Factor - 1) * 100),
    Simple_Label = ifelse(Pct >= 0, paste0("+", Pct, "%"), paste0(Pct, "%")),
    Emissions_Diff = Emissions_Mt - zero_change_emissions_1,
    Direction      = ifelse(Emissions_Diff >= 0, "More emissions", "Fewer emissions")
  )

# Lock x-axis order (ascending mileage) — set levels OUTSIDE the column self-reference
mileage_scenarios_butterfly_1$Simple_Label <- factor(
  mileage_scenarios_butterfly_1$Simple_Label,
  levels = mileage_scenarios_butterfly_1$Simple_Label
)

target_offset <- 19.3 - zero_change_emissions_1

p33 <- ggplot(mileage_scenarios_butterfly_1,
             aes(x = Simple_Label, y = Emissions_Diff, fill = Direction)) +
  geom_col(width = 0.7, alpha = 0.85) +
  geom_hline(yintercept = 0, color = "grey40") +
  geom_hline(yintercept = target_offset, linetype = "dashed",
             color = "red", size = 1) +
  annotate("text", x = 8, y = target_offset, label = "CCC Target: 19.3 Mt",
           vjust = -0.6, hjust = 0, size = 3, color = "red", fontface = "bold") +
  geom_text(aes(label = paste0(round(Emissions_Mt, 1), " Mt")),
            vjust = ifelse(mileage_scenarios_butterfly_1$Emissions_Diff >= 0, -0.4, 1.3),
            size = 3.3) +
 # scale_fill_manual(values = c("More emissions" = "coral",
     #                          "Fewer emissions" = "steelblue")) +
  labs( title = "A) Without Sharing (1.5 people:1 vehicle)",
    x = NULL, # "Change in vehicle mileage (vs same-mileage scenario)",
       y = "Change in CO2 emissions vs 0% (Mt)") +
  theme_minimal() +
  theme(legend.position = "none", plot.title = element_text(size = 10, face = "bold", hjust = 0.5))

print(p33)
# -------------------------------------------------------------------
# Create plots for moderate and heavy sharing
# -------------------------------------------------------------------

# Moderate Sharing (32% reduction)
vehicle_reduction_moderate <- 1 - (1.5/2.2)  # 0.318 or 32%

mileage_scenarios_moderate <- mileage_scenarios %>%
  mutate(
    Fleet_Size = non_zero_fleet * (1 - vehicle_reduction_moderate),
    Fleet_Size_M = round(Fleet_Size / 1e6, 1),
    Emissions_Mt = baseline_emissions * (1 - vehicle_reduction_moderate) * Mileage_Factor,
    Reduction_vs_Baseline = round((1 - Emissions_Mt / baseline_emissions) * 100, 1),
    Meets_Car_Target = ifelse(Emissions_Mt <= 19.3, "✅ Yes", "❌ No")
  )

# Prepare butterfly data for moderate
mileage_scenarios_butterfly_moderate <- mileage_scenarios_moderate %>%
  mutate(
    Simple_Label = case_when(
      Mileage_Factor == 0.5 ~ "-50%",
      Mileage_Factor == 0.6 ~ "-40%",
      Mileage_Factor == 0.7 ~ "-30%",
      Mileage_Factor == 0.8 ~ "-20%",
      Mileage_Factor == 0.9 ~ "-10%",
      Mileage_Factor == 1.0 ~ "0%",
      Mileage_Factor == 1.1 ~ "+10%",
      Mileage_Factor == 1.2 ~ "+20%",
      Mileage_Factor == 1.3 ~ "+30%",
      Mileage_Factor == 1.4 ~ "+40%",
      Mileage_Factor == 1.5 ~ "+50%"
    ),
    Emissions_Diff = Emissions_Mt - 19.3
  ) %>%
  arrange(Mileage_Factor)

zero_change_moderate <- mileage_scenarios_butterfly_moderate$Emissions_Mt[
  mileage_scenarios_butterfly_moderate$Mileage_Factor == 1.0
]

mileage_scenarios_butterfly_moderate <- mileage_scenarios_butterfly_moderate %>%
  arrange(Mileage_Factor) %>%
  mutate(
    Pct = round((Mileage_Factor - 1) * 100),
    Simple_Label = ifelse(Pct >= 0, paste0("+", Pct, "%"), paste0(Pct, "%")),
    Emissions_Diff = Emissions_Mt - zero_change_moderate,
    Direction = ifelse(Emissions_Diff >= 0, "More emissions", "Fewer emissions")
  )

mileage_scenarios_butterfly_moderate$Simple_Label <- factor(
  mileage_scenarios_butterfly_moderate$Simple_Label,
  levels = mileage_scenarios_butterfly_moderate$Simple_Label
)

target_offset_moderate <- 19.3 - zero_change_moderate

p_moderate <- ggplot(mileage_scenarios_butterfly_moderate,
                     aes(x = Simple_Label, y = Emissions_Diff, fill = Direction)) +
  geom_col(width = 0.7, alpha = 0.85) +
  geom_hline(yintercept = 0, color = "grey40") +
  geom_hline(yintercept = target_offset_moderate, linetype = "dashed",
             color = "red", size = 1) +
  annotate("text", x = 8, y = target_offset_moderate, label = "CCC Target: 19.3 Mt",
           vjust = -0.6, hjust = 0, size = 3, color = "red", fontface = "bold") +
  geom_text(aes(label = paste0(round(Emissions_Mt, 1), " Mt")),
            vjust = ifelse(mileage_scenarios_butterfly_moderate$Emissions_Diff >= 0, -0.4, 1.3),
            size = 3.3) +
  scale_fill_manual(values = c("More emissions" = "coral",
                               "Fewer emissions" = "steelblue")) +
  labs(
    title = "C) Moderate Sharing (2.2 people:1 vehicle, 32% reduction)",
    x = "Change in vehicle mileage",
    y = "Change in CO2 emissions vs 0% (Mt)"
  ) +
  theme_minimal() +
  theme(legend.position = "none", plot.title = element_text(size = 10, face = "bold", hjust = 0.5))

print(p_moderate)

# -------------------------------------------------------------------
# Heavy Sharing (40% reduction)
# -------------------------------------------------------------------

vehicle_reduction_heavy <- 1 - (1.5/2.5)  # 0.40 or 40%

mileage_scenarios_heavy <- mileage_scenarios %>%
  mutate(
    Fleet_Size = non_zero_fleet * (1 - vehicle_reduction_heavy),
    Fleet_Size_M = round(Fleet_Size / 1e6, 1),
    Emissions_Mt = baseline_emissions * (1 - vehicle_reduction_heavy) * Mileage_Factor,
    Reduction_vs_Baseline = round((1 - Emissions_Mt / baseline_emissions) * 100, 1),
    Meets_Car_Target = ifelse(Emissions_Mt <= 19.3, "✅ Yes", "❌ No")
  )

mileage_scenarios_butterfly_heavy <- mileage_scenarios_heavy %>%
  mutate(
    Simple_Label = case_when(
      Mileage_Factor == 0.5 ~ "-50%",
      Mileage_Factor == 0.6 ~ "-40%",
      Mileage_Factor == 0.7 ~ "-30%",
      Mileage_Factor == 0.8 ~ "-20%",
      Mileage_Factor == 0.9 ~ "-10%",
      Mileage_Factor == 1.0 ~ "0%",
      Mileage_Factor == 1.1 ~ "+10%",
      Mileage_Factor == 1.2 ~ "+20%",
      Mileage_Factor == 1.3 ~ "+30%",
      Mileage_Factor == 1.4 ~ "+40%",
      Mileage_Factor == 1.5 ~ "+50%"
    ),
    Emissions_Diff = Emissions_Mt - 19.3
  ) %>%
  arrange(Mileage_Factor)

zero_change_heavy <- mileage_scenarios_butterfly_heavy$Emissions_Mt[
  mileage_scenarios_butterfly_heavy$Mileage_Factor == 1.0
]

mileage_scenarios_butterfly_heavy <- mileage_scenarios_butterfly_heavy %>%
  arrange(Mileage_Factor) %>%
  mutate(
    Pct = round((Mileage_Factor - 1) * 100),
    Simple_Label = ifelse(Pct >= 0, paste0("+", Pct, "%"), paste0(Pct, "%")),
    Emissions_Diff = Emissions_Mt - zero_change_heavy,
    Direction = ifelse(Emissions_Diff >= 0, "More emissions", "Fewer emissions")
  )

mileage_scenarios_butterfly_heavy$Simple_Label <- factor(
  mileage_scenarios_butterfly_heavy$Simple_Label,
  levels = mileage_scenarios_butterfly_heavy$Simple_Label
)

target_offset_heavy <- 19.3 - zero_change_heavy

p_heavy <- ggplot(mileage_scenarios_butterfly_heavy,
                  aes(x = Simple_Label, y = Emissions_Diff, fill = Direction)) +
  geom_col(width = 0.7, alpha = 0.85) +
  geom_hline(yintercept = 0, color = "grey40") +
  geom_hline(yintercept = target_offset_heavy, linetype = "dashed",
             color = "red", size = 1) +
  annotate("text", x = 8, y = target_offset_heavy-2, label = "CCC Target: 19.3 Mt",
           vjust = -0.6, hjust = 0, size = 3, color = "red", fontface = "bold") +
  geom_text(aes(label = paste0(round(Emissions_Mt, 1), " Mt")),
            vjust = ifelse(mileage_scenarios_butterfly_heavy$Emissions_Diff >= 0, -0.4, 1.3),
            size = 3.3) +
  scale_fill_manual(values = c("More emissions" = "coral",
                               "Fewer emissions" = "steelblue")) +
  labs(
    title = "D) Heavy Sharing (2.5 people:1 vehicle, 40% reduction)",
    x = "Change in vehicle mileage",
    y = "Change in CO2 emissions vs 0% (Mt)"
  ) +
  theme_minimal() +
  theme(legend.position = "none", plot.title = element_text(size = 10, face = "bold", hjust = 0.5))

print(p_heavy)

# -------------------------------------------------------------------
# Combine ALL plots (2 columns x 2 rows OR 1 column x 4 rows)
# -------------------------------------------------------------------

library(patchwork)

# Option 1: 2x2 grid
combined_all_2x2 <- (p33 | p31) / (p_moderate | p_heavy) +
  plot_annotation(
   # title = "Mileage Change Impact on CO₂ Emissions Across Sharing Intensities",
    #caption = "Red dashed line = CCC Car Target (19.3 Mt)"
  ) +
 plot_layout(guides = "collect") &
  theme(legend.position = "none")

print(combined_all_2x2)








# -------------------------------------------------------------------
# STEP 7: Summary Tables for Paper
# -------------------------------------------------------------------

cat("\n\n", strrep("=", 90), "\n")
cat("SENSITIVITY ANALYSIS SUMMARY")
cat("\n", strrep("=", 90), "\n")

cat("\n1. SHARING INTENSITY (Petrol only):\n")
print(sharing_intensity %>% select(Scenario, People_per_Vehicle, Fleet_Size_M, Emissions_Mt, Meets_Car_Target))

cat("\n2. BEV MIX IN SHARED FLEET (35% reduction):\n")
print(bev_mix %>% select(BEV_Share, Emissions_Mt, Reduction_vs_Baseline, Meets_Car_Target))

cat("\n3. MILEAGE BEHAVIOUR (35% reduction, petrol):\n")
print(mileage_scenarios %>% select(Scenario, Mileage_Factor, Emissions_Mt, Meets_Car_Target))

cat("\n4. MIXED SCENARIOS (Sharing + BEV):\n")
print(mixed_scenarios %>% select(Scenario, Fleet_Size_M, Emissions_Mt, Reduction_vs_Baseline, Meets_Car_Target))

# -------------------------------------------------------------------
# STEP 8: Key Findings for Paper
# -------------------------------------------------------------------

cat("\n\n", strrep("=", 90), "\n")
cat("KEY FINDINGS FROM SENSITIVITY ANALYSIS")
cat("\n", strrep("=", 90), "\n")

cat("\n• Sharing Intensity:\n")
cat("  - Light sharing (2:1): 29.3 Mt → ❌ Does NOT meet CCC target\n")
cat("  - Moderate sharing (3:1): 21.1 Mt → ❌ Does NOT meet CCC target\n")
cat("  - Heavy sharing (6:1): 10.8 Mt → ✅ Meets CCC target\n")

cat("\n• BEV Mix (35% reduction):\n")
cat("  - 0% BEV (all petrol): 21.1 Mt → ❌ Does NOT meet target\n")
cat("  - 50% BEV: 11.2 Mt → ✅ Meets target\n")
cat("  - 100% BEV: 1.7 Mt → ✅ Meets target\n")

cat("\n• Mileage Behaviour (35% reduction, petrol):\n")
cat("  - Reduced mileage (-20%): 16.9 Mt → ✅ Meets target\n")
cat("  - Same mileage: 21.1 Mt → ❌ Does NOT meet target\n")
cat("  - Increased mileage (+20%): 25.3 Mt → ❌ Does NOT meet target\n")

cat("\n• Combined Impact (Sharing + BEV):\n")
cat("  - Private (petrol): 33.7 Mt → ❌ Does NOT meet target\n")
cat("  - Shared (petrol): 21.1 Mt → ❌ Does NOT meet target\n")
cat("  - Shared (50% BEV): 11.2 Mt → ✅ Meets target\n")
cat("  - Shared (100% BEV): 1.7 Mt → ✅ Meets target\n")






# ============================================
# BUTTERFLY PLOT: Private vs Shared Fleet Emissions
# 0%, 25%, 50%, 75%, 100% BEV Share (Ordered Correctly)
# Only CCC Car Target (19.3 Mt)
# ============================================

library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)

# -------------------------------------------------------------------
# STEP 1: Create expanded mixed scenarios with 0%, 25%, 50%, 75%, 100% BEV
# -------------------------------------------------------------------

sharing_levels <- c(0, 1 - (1.5/1.9))  # 0% reduction (Private) and 21% reduction (Shared)
bev_shares <- c(0, 0.25, 0.50, 0.75, 1.00)  # 0%, 25%, 50%, 75%, 100% BEV

mixed_scenarios_expanded <- expand.grid(
  Vehicle_Reduction_Pct = sharing_levels,
  BEV_Share = bev_shares
) %>%
  mutate(
    Fleet_Type = ifelse(Vehicle_Reduction_Pct == 0, "Private", "Shared"),
    # Order BEV shares correctly
    BEV_Share_Label = factor(
      paste0(BEV_Share * 100, "% BEV"),
      levels = c("0% BEV", "25% BEV", "50% BEV", "75% BEV", "100% BEV")
    ),
    Fleet_Size = non_zero_fleet * (1 - Vehicle_Reduction_Pct),
    Fleet_Size_M = round(Fleet_Size / 1e6, 1),
    BEV_Fleet = Fleet_Size * BEV_Share,
    Petrol_Fleet = Fleet_Size * (1 - BEV_Share),
    Emissions_Mt = (BEV_Fleet * bev_tonnes_per_vehicle + Petrol_Fleet * petrol_tonnes_per_vehicle) / 1e6,
    Reduction_vs_Baseline = round((1 - Emissions_Mt / baseline_emissions) * 100, 1),
    Meets_Car_Target = ifelse(Emissions_Mt <= 19.3, "✅ Yes", "❌ No")
  )

# -------------------------------------------------------------------
# STEP 2 (UPDATED): No butterfly transformation
# -------------------------------------------------------------------

plot_data <- mixed_scenarios_expanded %>%
  mutate(
    Bar_Label = paste0(round(Emissions_Mt, 1), " Mt"),
    Fleet_Label = paste0(Fleet_Size_M, "M vehicles"),
    Fleet_Type = factor(Fleet_Type, levels = c("Private", "Shared"))
  )
print(plot_data)
# -------------------------------------------------------------------
# STEP 3 (UPDATED): Two-panel plot (side-by-side)
# -------------------------------------------------------------------
bev_colors <- c(
  "0% BEV" = "#D73027",      # Red
  "25% BEV" = "#FC8D59",     # Orange
  "50% BEV" = "#FEE08B",     # Yellow
  "75% BEV" = "#91BFDB",     # Light blue
  "100% BEV" = "#4575B4"     # Dark blue
)
p_split <- ggplot(plot_data, 
                  aes(x = BEV_Share_Label, y = Emissions_Mt, fill = BEV_Share_Label)) +
  
  geom_col(width = 0.6, alpha = 0.9) +
  
  # CCC Target in BOTH plots
  geom_hline(yintercept = 19.3, linetype = "dashed", 
             color = "red", size = 1) +
  # 👇 Text label ONLY for Shared facet (Fleet_Type == "Shared")
  geom_text(data = subset(plot_data, Fleet_Type == "Shared"),
            aes(x = 5.5, y = 20.8, label = "CCC Car Target (19.3 Mt)"),
            size = 3.5, color = "red", fontface = "bold", hjust = 1,
            inherit.aes = FALSE) +
  
  # Labels above bars
  geom_text(aes(label = Bar_Label, y = Emissions_Mt + 1),
            size = 3.5, fontface = "bold") +
  
  # Fleet size inside bars
  geom_text(aes(label = Fleet_Label, y = Emissions_Mt / 2),
            size = 3, color = "black", fontface = "bold") +
  
  # 👇 THE KEY: split into two plots
  facet_wrap(~Fleet_Type, nrow = 1) +
  
  scale_fill_manual(values = bev_colors, name = "BEV Share") +
  
  scale_y_continuous(
    limits = c(0, 35),
    breaks = seq(0, 35, 10)
  ) +
  
  labs(
    # title = "Private vs Shared Fleet CO₂ Emissions (2035)",
    # subtitle = "Private fleet (0% reduction) vs Shared fleet (35% reduction)",
    x = "BEV Share in Fleet",
    y = "CO2 Emissions (Mt per year)",
    #caption = "Red dashed line = CCC Car Target (19.3 Mt)"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "non",
    strip.text = element_text(size = 12, face = "bold"),
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, color = "gray40", hjust = 0.5),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(p_split)

# #ggsave("Figure_Split_Private_vs_Shared.png",
#        p_split, width = 12, height = 6, dpi = 300, bg = "white")

# -------------------------------------------------------------------
# STEP 4: Summary Table
# -------------------------------------------------------------------

cat("\n\n", strrep("=", 90), "\n")
cat("MIXED SCENARIOS SUMMARY (Ordered by BEV Share)")
cat("\n", strrep("=", 90), "\n")

summary_expanded <- mixed_scenarios_expanded %>%
  arrange(Fleet_Type, BEV_Share) %>%
  mutate(
    BEV_Share_Pct = paste0(BEV_Share * 100, "%"),
    Emissions_Mt = round(Emissions_Mt, 1),
    BEV_Fleet_M = round(BEV_Fleet / 1e6, 1),
    Petrol_Fleet_M = round(Petrol_Fleet / 1e6, 1)
  ) %>%
  select(Fleet_Type, BEV_Share_Pct, Fleet_Size_M, BEV_Fleet_M, Petrol_Fleet_M, 
         Emissions_Mt, Meets_Car_Target)

print(summary_expanded)

# -------------------------------------------------------------------
# STEP 5: Key Finding
# -------------------------------------------------------------------

cat("\n\n", strrep("=", 90), "\n")
cat("KEY INSIGHTS")
cat("\n", strrep("=", 90), "\n")

cat("\n📊 Private Fleet (20.0M vehicles, 0% reduction):\n")
cat("   • 0% BEV: 33.7 Mt → ❌ Does NOT meet CCC target\n")
cat("   • 25% BEV: 25.7 Mt → ❌ Does NOT meet CCC target\n")
cat("   • 50% BEV: 18.8 Mt → ✅ Meets CCC target\n")
cat("   • 75% BEV: 11.9 Mt → ✅ Meets CCC target\n")
cat("   • 100% BEV: 5.1 Mt → ✅ Meets CCC target\n")

cat("\n🚗 Shared Fleet (13.0M vehicles, 35% reduction):\n")
cat("   • 0% BEV: 21.1 Mt → ❌ Does NOT meet CCC target\n")
cat("   • 25% BEV: 16.7 Mt → ✅ Meets CCC target\n")
cat("   • 50% BEV: 12.2 Mt → ✅ Meets CCC target\n")
cat("   • 75% BEV: 7.8 Mt → ✅ Meets CCC target\n")
cat("   • 100% BEV: 3.3 Mt → ✅ Meets CCC target\n")

cat("\n💡 INSIGHT: Shared fleet requires only 25% BEV to meet CCC target,\n")
cat("   while private fleet requires 50% BEV. Sharing halves the electrification burden!\n")




# Alternative: Horizontal butterfly plot (often easier to read)
p3_horizontal <- ggplot(mileage_scenarios_butterfly, 
                        aes(x = Emissions_Diff, 
                            y = factor(Simple_Label, levels = Simple_Label),
                            fill = ifelse(Emissions_Diff > 0, "Above Target", "Below Target"))) +
  geom_col(width = 0.7, alpha = 0.85) +
  geom_vline(xintercept = 0, linetype = "solid", color = "red", size = 1) +
  geom_text(aes(label = paste0(round(Emissions_Mt, 1), " Mt"), 
                x = Emissions_Diff + ifelse(Emissions_Diff > 0, 0.5, -0.5)), 
            hjust = ifelse(mileage_scenarios_butterfly$Emissions_Diff > 0, -0.2, 1.2), 
            size = 3.5) +
  annotate("text", x = 2, y = 6, label = "CCC Target: 19.3 Mt", 
           size = 3, color = "red", fontface = "bold") +
  scale_fill_manual(values = c("Above Target" = "coral", "Below Target" = "steelblue")) +
  labs(title = "C) Mileage Behaviour Impact (35% reduction, petrol)",
       x = "Distance from CCC Target (Mt)", 
       y = "Change in vehicle mileage") +
  theme_minimal() +
  theme(legend.position = "none")

print(p3_horizontal)
