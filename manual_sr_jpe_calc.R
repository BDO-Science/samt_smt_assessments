# Pulling out code to calc s-r jpe before SacPAS has online

library(tidyverse)
library(rvest)
library(janitor)
library(busdater)
library(here)
library(lubridate)

project <- here()
wy <- 2027
by <- wy-1
url <- 'https://filelib.wildlife.ca.gov/Public/salvage/Salmon%20Monitoring%20Team%20and%20Sturgeon/' #site with salvage files
season_start <- ymd(paste0(wy-1,'-10-01'))
season_end <- ymd(paste0(wy,'-06-30'))
jpe <- NA#1057452
livingston_jpe <- NA #130096


# OPERATIONAL LOSS THRESHOLDS (trigger Action 5 management actions)
# Note: Action 5 only tracks natural WR and Livingston Stone Sac River releases
# Battle Creek releases are NOT subject to Action 5 operational thresholds
wr_loss_threshold <- 0.01        # 1% of JPE for natural winter-run
wr_hatch_loss_threshold <- 0.01  # 1% of JPE for hatchery winter-run (Sac River only)
sh_hatch_loss_threshold <- 0.01  # 1% of JPE for hatchery steelhead
sr_surrogate_threshold <- 0.01   # 1% of JPE for spring-run surrogates

# INCIDENTAL TAKE LIMITS (BiOp Table 184) - for reporting/compliance
# These are the maximum anticipated annual amount and extent of take
itl_wr_natural_single <- 0.0056      # 0.56% of JPE single year
itl_wr_natural_3yr <- 0.0036         # 0.36% of JPE 3-year rolling
itl_wr_hatch_single <- 0.01          # 1.0% of hatchery JPE single year (Sac River)
itl_wr_hatch_3yr <- 0.008            # 0.8% of hatchery JPE 3-year rolling (Sac River)
itl_wr_batt_single <- 0.01           # 1.0% of hatchery JPE single year (Battle Creek)
itl_wr_batt_3yr <- 0.008             # 0.8% of hatchery JPE 3-year rolling (Battle Creek)
itl_sr_surrogate <- 0.005            # 0.5% of each surrogate release group
itl_sh_natural_single <- 5294        # 5,294 juveniles single year
itl_sh_natural_3yr <- 2319           # 2,319 juveniles 3-year rolling



###########################################
# spring-run surrogate releases (PRODUCTION ONLY per regulations)
###########################################

# Per regulations:
# - Yearling surrogates = Coleman Late-Fall PRODUCTION releases
# - Young-of-year surrogates = Feather River Spring-Run PRODUCTION releases
# Pull from SacPAS CWT tables (not experimental releases)

# 2. Fetch Spring-Run Surrogates from SacPAS Spring Surrogate Page
# Per regulations: ALL Coleman Late-Fall releases (both production and experimental)
sr_surrogate_url <- paste0('https://www.cbr.washington.edu/sacramento/workgroups/include_gen/WY',wy,'/cwt_spring_surrogates.html')

# Initialize with empty data frame
lfr_data_clean <- data.frame(
  `Tag Code`=character(), 
  `Hatchery`=character(), 
  `Stock`=character(), 
  `Life Stage`=character(),
  `Release Date`=character(), 
  `Type`=character(), 
  `# of CWT Fish Released`=numeric(), 
  `Confirmed Loss`=numeric(), 
  check.names=FALSE
)

# Not working because

# # Try to fetch surrogate data
# lfr_data_clean <- tryCatch({
#   sr_page <- read_html(sr_surrogate_url)
#   tables <- sr_page %>% html_table(fill = TRUE)
#   
#   message("Found ", length(tables), " tables on spring surrogate page")
#   
#   if (length(tables) == 0) {
#     message("WARNING: No tables found on spring surrogate page")
#     return(lfr_data_clean)
#   }
#   
#   # Get the main table
#   sr_table <- tables[[1]] %>%
#     clean_names()
#   
#   message("Spring surrogate table has ", nrow(sr_table), " rows and columns: ", 
#           paste(names(sr_table), collapse = ", "))
#   
#   # Take ALL releases (both Production and Experimental)
#   sr_all <- sr_table %>%
#     filter(!is.na(number_of_cwt_fish_released), number_of_cwt_fish_released != "")
#   
#   message("Found ", nrow(sr_all), " total releases (production + experimental)")
#   
#   if (nrow(sr_all) == 0) {
#     message("WARNING: No releases found")
#     return(lfr_data_clean)
#   }
#   
#   # Process all releases
#   sr_processed <- sr_all %>%
#     mutate(
#       release_date = release_start,
#       tag_codes_str = tag_codes,
#       num_released = as.numeric(gsub(",", "", as.character(number_of_cwt_fish_released))),
#       loss = as.numeric(gsub(",", "", as.character(confirmed_loss))),
#       hatch = hatchery,
#       rel_type = release_type
#     ) %>%
#     select(hatch, release_date, rel_type, tag_codes_str, num_released, loss) %>%
#     filter(!is.na(num_released), num_released > 0)
#   
#   # Split multiple CWT tags and divide releases/loss proportionally
#   sr_final <- sr_processed %>%
#     rowwise() %>%
#     mutate(
#       n_tags = if_else(is.na(tag_codes_str) | tag_codes_str == "", 
#                        0L, 
#                        as.integer(length(strsplit(gsub(" ", "", tag_codes_str), ",")[[1]])))
#     ) %>%
#     ungroup() %>%
#     filter(n_tags > 0) %>%
#     separate_rows(tag_codes_str, sep = ",\\s*") %>%
#     group_by(hatch, release_date, rel_type, num_released, loss, n_tags) %>%
#     mutate(
#       num_per_tag = num_released / n_tags,
#       loss_per_tag = loss / n_tags
#     ) %>%
#     ungroup() %>%
#     mutate(
#       `Tag Code` = tag_codes_str,
#       `Hatchery` = hatch,
#       `Stock` = case_when(
#         grepl("Coleman", hatch, ignore.case = TRUE) ~ "Late-Fall",
#         grepl("Feather", hatch, ignore.case = TRUE) ~ "Spring-Run",
#         TRUE ~ "Unknown"
#       ),
#       `Life Stage` = case_when(
#         grepl("Coleman", hatch, ignore.case = TRUE) ~ "Yearling",
#         grepl("Feather", hatch, ignore.case = TRUE) ~ "YOY",
#         TRUE ~ "Unknown"
#       ),
#       `Release Date` = release_date,
#       `Type` = if_else(grepl("Experimental", rel_type, ignore.case = TRUE), "Experimental", "Production"),
#       `# of CWT Fish Released` = num_per_tag,
#       `Confirmed Loss` = loss_per_tag
#     ) %>%
#     select(`Tag Code`, `Hatchery`, `Stock`, `Life Stage`, `Release Date`, `Type`, 
#            `# of CWT Fish Released`, `Confirmed Loss`) %>%
#     distinct()
#   
#   message("Successfully processed ", nrow(sr_final), " CWT groups (production + experimental)")
#   
#   sr_final
#   
# }, error = function(e) {
#   message("ERROR fetching surrogate data: ", e$message)
#   message("Traceback: ", paste(capture.output(traceback()), collapse = "\n"))
#   lfr_data_clean
# })
# 3. Process Spring-Run Surrogate Releases (PRODUCTION ONLY)
# All data comes from SacPAS CWT tables - includes both Coleman Late-Fall and Feather River Spring-Run PRODUCTION

# Edit lfr_data_clean table to include most current release
release <- cbind.data.frame("054000", "Coleman", "Late-Fall", "Yearling", "2026-11-23", "Experimental", "79963", "NA")

colnames(release) <- c("Tag Code", "Hatchery", "Stock", "Life Stage", "Release Date", "Type", "# of CWT Fish Released", "Confirmed Loss")

lfr_data_clean <- release

# Change class of cols
lfr_data_clean <- lfr_data_clean %>% 
  mutate(`Tag Code`= as.character(`Tag Code`),
         Hatchery = as.character(Hatchery),
         Stock = as.character(Stock),
         `Life Stage`= as.character(`Life Stage`),
         `Release Date`= as.character(`Release Date`),
         Type = as.character(Type),
         `# of CWT Fish Released`=as.numeric(`# of CWT Fish Released`),
         `Confirmed Loss`= as.numeric(`Confirmed Loss`))



sr_all_releases <- lfr_data_clean %>%
  # Remove any malformed rows
  filter(
    !is.na(`# of CWT Fish Released`),
    `# of CWT Fish Released` > 0,
    !is.na(`Tag Code`),
    `Tag Code` != ""
  ) %>%
  # Set NA loss values to 0 for calculations
  mutate(`Confirmed Loss` = if_else(is.na(`Confirmed Loss`), 0, `Confirmed Loss`))

# 4. Calculate JPE (Juvenile Production Estimate) for Spring-Run Surrogates
# JPE = Number Released × Survival Rate
# Per regulations: "The JPE shall be determined by the historical average survival"

# # Survival lookup table - ONLY values from sr_hatchery_survival.csv OLD HAD SOME INCORRECT VALUES
# surv_lookup <- tibble(
#   Hatchery     = c(rep("Feather River Hatchery", 6), rep("Coleman NFH", 4)),
#   run          = c(rep("Spring", 6), rep("Late-Fall", 4)),
#   WY           = c(2025, 2024, 2023, 2021, 2020, 2019, 2026, 2021, 2020, 2019), # maybe remove 2026, 11.5
#   survival_est = c(40.5, 30.8, 40.6, 49.4, 26.8, 28.6, 11.5, 14.3, 60.4, 23.0)
# )

# Survival lookup table - ONLY values from sr_hatchery_survival.csv OLD HAD SOME INCORRECT VALUES
surv_lookup <- tibble(
  Hatchery     = c(rep("Feather River Hatchery", 7), rep("Coleman NFH", 4)),
  run          = c(rep("Spring", 7), rep("Late-Fall", 4)),
  WY           = c(2026, 2025, 2024, 2023, 2021, 2020, 2019, 2026, 2021, 2020, 2019), # maybe remove 2026, 11.5
  survival_est = c(9.4, 40.5, 30.8, 40.6, 28.6, 26.8, 26.2, 11.5, 14.3, 60.4, 23.0)
)

# Calculate historical average survival rates
# Use ALL years including current year (2027) per scenario 1
cnfh_survival <- surv_lookup %>%
  filter(Hatchery == "Coleman NFH") %>%
  summarise(mean_survival = mean(survival_est, na.rm = TRUE)) %>%
  pull(mean_survival)

# Feather River - use historical average (all years available)
frfh_survival <- surv_lookup %>%
  filter(Hatchery == "Feather River Hatchery") %>%
  summarise(mean_survival = mean(survival_est, na.rm = TRUE)) %>%
  pull(mean_survival)

# Convert to proportions (from percentages)
cnfh_survival_prop <- cnfh_survival / 100
frfh_survival_prop <- frfh_survival / 100

message("Using survival rates: Coleman Late-Fall = ", round(cnfh_survival, 1), 
        "% (all years 2019-2021, 2027 from sr_hatchery_survival.csv), Feather River Spring = ", 
        round(frfh_survival, 1), "% (all years from sr_hatchery_survival.csv)")

# Apply survival rates to surrogate releases
sr_all_releases_jpe <- sr_all_releases %>%
  mutate(
    survival = case_when(
      grepl("Coleman", Hatchery, ignore.case = TRUE) ~ cnfh_survival_prop,
      grepl("Feather", Hatchery, ignore.case = TRUE) ~ frfh_survival_prop,
      TRUE ~ 0.35  # Default fallback
    ),
    jpe = round(`# of CWT Fish Released` * survival, 0)
  )

# 5. Calculate Combined Metrics using JPE
total_sr_released <- sum(sr_all_releases$`# of CWT Fish Released`, na.rm = TRUE)
total_sr_jpe <- sum(sr_all_releases_jpe$jpe, na.rm = TRUE)
sr_threshold_val <- total_sr_jpe * 0.01  # 1% of JPE (operational threshold)
sr_loss_total <- sum(sr_all_releases$`Confirmed Loss`, na.rm = TRUE)

# Action 5: Separate cumulative tracking for Yearling and YOY
# Yearling = Coleman Late-Fall Production releases
sr_yearling_releases <- sr_all_releases_jpe %>%
  filter(`Life Stage` == "Yearling")
sr_yearling_released <- sum(sr_yearling_releases$`# of CWT Fish Released`, na.rm = TRUE)
sr_yearling_jpe <- sum(sr_yearling_releases$jpe, na.rm = TRUE)
sr_yearling_loss <- sum(sr_yearling_releases$`Confirmed Loss`, na.rm = TRUE)
sr_yearling_threshold <- sr_yearling_jpe * 0.01  # 1% of yearling JPE
sr_yearling_loss_perc <- if(sr_yearling_threshold > 0) {
  paste0(sprintf("%.2f", (sr_yearling_loss / sr_yearling_threshold) * 100), "%")
} else { "0.00%" }




# Not valid for 12/1/26- no FR releases yet

# YOY = Feather River Spring-Run Production releases
sr_yoy_releases <- sr_all_releases_jpe %>%
  filter(`Life Stage` == "YOY")
sr_yoy_released <- sum(sr_yoy_releases$`# of CWT Fish Released`, na.rm = TRUE)
sr_yoy_jpe <- sum(sr_yoy_releases$jpe, na.rm = TRUE)
sr_yoy_loss <- sum(sr_yoy_releases$`Confirmed Loss`, na.rm = TRUE)
sr_yoy_threshold <- sr_yoy_jpe * 0.01  # 1% of YOY JPE
sr_yoy_loss_perc <- if(sr_yoy_threshold > 0) {
  paste0(sprintf("%.2f", (sr_yoy_loss / sr_yoy_threshold) * 100), "%")
} else { "0.00%" }

# # Calculate ITL comparison (0.5% per BiOp Table 184)
# sr_itl_val <- total_sr_jpe * 0.005  # 0.5% ITL per BiOp Table 184   WRONG??? CHECK WITH ALEX

sr_loss_perc <- if(sr_threshold_val > 0) {
  paste0(sprintf("%.2f", (sr_loss_total / sr_threshold_val) * 100), "%")
} else {
  "0.00%"
}

# 6. Summary Variables by Source for Text
# Feather River (spring-run production if any)
fr_releases <- sr_all_releases_jpe %>%
  filter(grepl("Feather|FRFH", Hatchery, ignore.case = TRUE))
fr_yearling_count <- fr_releases %>% filter(Type == 'Yearling') %>% nrow()
fr_yoy_count <- fr_releases %>% filter(Type == 'Young-of-year') %>% nrow()
fr_yearling_total <- fr_releases %>% filter(Type == 'Yearling') %>% 
  summarize(total = sum(`# of CWT Fish Released`, na.rm = TRUE)) %>% pull()
fr_yoy_total <- fr_releases %>% filter(Type == 'Young-of-year') %>% 
  summarize(total = sum(`# of CWT Fish Released`, na.rm = TRUE)) %>% pull()
fr_jpe_total <- sum(fr_releases$jpe, na.rm = TRUE)

# Coleman (late-fall production)
coleman_releases <- sr_all_releases_jpe %>%
  filter(grepl("Coleman", Hatchery, ignore.case = TRUE))
coleman_total <- sum(coleman_releases$`# of CWT Fish Released`, na.rm = TRUE)
coleman_loss <- sum(coleman_releases$`Confirmed Loss`, na.rm = TRUE)
coleman_n_groups <- nrow(coleman_releases)
coleman_jpe_total <- sum(coleman_releases$jpe, na.rm = TRUE)

# Formatted values for display
total_sr_released_fmt <- prettyNum(total_sr_released, big.mark = ",")
total_sr_jpe_fmt <- prettyNum(total_sr_jpe, big.mark = ",")
sr_threshold_fmt <- prettyNum(round(sr_threshold_val, 0), big.mark = ",")
sr_loss_total_fmt <- prettyNum(sr_loss_total, big.mark = ",")
fr_yearling_fmt <- prettyNum(fr_yearling_total, big.mark = ",")
fr_yoy_fmt <- prettyNum(fr_yoy_total, big.mark = ",")
coleman_total_fmt <- prettyNum(coleman_total, big.mark = ",")
coleman_loss_fmt <- prettyNum(coleman_loss, big.mark = ",")
coleman_jpe_fmt <- prettyNum(coleman_jpe_total, big.mark = ",")

# Action 5 formatted values for yearling and YOY
sr_yearling_released_fmt <- prettyNum(round(sr_yearling_released, 0), big.mark = ",")
sr_yearling_jpe_fmt <- prettyNum(round(sr_yearling_jpe, 0), big.mark = ",")
sr_yearling_loss_fmt <- prettyNum(round(sr_yearling_loss, 0), big.mark = ",")
sr_yearling_threshold_fmt <- prettyNum(round(sr_yearling_threshold, 0), big.mark = ",")
sr_yoy_released_fmt <- prettyNum(round(sr_yoy_released, 0), big.mark = ",")
sr_yoy_jpe_fmt <- prettyNum(round(sr_yoy_jpe, 0), big.mark = ",")
sr_yoy_loss_fmt <- prettyNum(round(sr_yoy_loss, 0), big.mark = ",")
sr_yoy_threshold_fmt <- prettyNum(round(sr_yoy_threshold, 0), big.mark = ",")

# Feather River summary
fr_total <- sum(fr_releases$`# of CWT Fish Released`, na.rm = TRUE)
fr_loss <- sum(fr_releases$`Confirmed Loss`, na.rm = TRUE)
fr_n_groups <- nrow(fr_releases)
fr_total_fmt <- prettyNum(round(fr_total, 0), big.mark = ",")
fr_loss_fmt <- prettyNum(round(fr_loss, 0), big.mark = ",")
fr_jpe_fmt <- prettyNum(round(fr_jpe_total, 0), big.mark = ",")

# 7. Calculate ITLs by individual release group (0.5% of each group per BiOp Table 184)
# ITL applies to ALL surrogate release groups (both production and experimental)
sr_all_itl <- if(nrow(sr_all_releases_jpe) > 0) {
  sr_all_releases_jpe %>%
    group_by(`Hatchery`, `Release Date`, `Life Stage`, `Type`) %>%
    summarize(
      fish_released = sum(`# of CWT Fish Released`, na.rm = TRUE),
      confirmed_loss = sum(`Confirmed Loss`, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      itl = round(fish_released * 0.005, 0),  # 0.5% ITL per release group
      itl_perc = if_else(itl > 0, round((confirmed_loss / itl) * 100, 2), 0)
    ) %>%
    arrange(`Life Stage`, `Release Date`)
} else {
  data.frame(`Hatchery` = character(), `Release Date` = character(),
             `Life Stage` = character(), `Type` = character(),
             fish_released = numeric(), confirmed_loss = numeric(), 
             itl = numeric(), itl_perc = numeric(), check.names = FALSE)
}

# Legacy: keep experimental-only subset for backward compatibility
sr_experimental_itl <- sr_all_itl %>%
  filter(Type == "Experimental")

# Create ITL summary text for ALL release groups
sr_itl_text <- if(nrow(sr_all_itl) > 0) {
  itl_lines <- sr_all_itl %>%
    mutate(text = paste0(`Life Stage`, " - ", `Hatchery`, " (", `Release Date`, ", ", `Type`, "): ",
                         round(confirmed_loss, 0), " loss of ", prettyNum(itl, big.mark = ","),
                         " ITL (", itl_perc, "%)")) %>%
    pull(text)
  paste(itl_lines, collapse = "; ")
} else {
  "No surrogate release groups available."
}

# 8. Clean Table for Report Display
# Group by release date and hatchery since individual CWT codes don't matter for assessment
sr_surrogate_table_clean <- if(nrow(sr_all_releases_jpe) > 0) {
  sr_all_releases_jpe %>%
    # Final validation - remove any remaining bad rows
    filter(
      !is.na(`Tag Code`),
      `Tag Code` != "",
      !is.na(`# of CWT Fish Released`),
      `# of CWT Fish Released` > 0
    ) %>%
    # Group by release event (date + hatchery + type + life stage)
    group_by(`Hatchery`, `Release Date`, `Stock`, `Life Stage`, `Type`) %>%
    summarize(
      fish_released_raw = sum(`# of CWT Fish Released`, na.rm = TRUE),
      `JPE` = sum(jpe, na.rm = TRUE),
      `Confirmed Loss` = sum(`Confirmed Loss`, na.rm = TRUE),
      `CWT Codes` = paste(sort(unique(`Tag Code`)), collapse = ", "),
      .groups = "drop"
    ) %>%
    # Add ITL column (0.5% per release group per BiOp Table 184)
    mutate(
      `ITL (0.5%)` = round(fish_released_raw * 0.005, 0),
      `# of CWT Fish Released` = prettyNum(round(fish_released_raw, 0), big.mark = ","),
      `JPE` = prettyNum(round(JPE, 0), big.mark = ","),
      `Confirmed Loss` = round(`Confirmed Loss`, 0)
    ) %>%
    # Select and order columns
    select(`Hatchery`, `Release Date`, `Stock`, `Life Stage`, `Type`, `# of CWT Fish Released`, `JPE`, `ITL (0.5%)`, `Confirmed Loss`, `CWT Codes`) %>%
    # Sort by life stage then release date
    arrange(`Life Stage`, `Release Date`)
} else {
  # Return empty data frame with correct structure
  data.frame(
    `Hatchery` = character(),
    `Release Date` = character(),
    `Stock` = character(),
    `Life Stage` = character(),
    `Type` = character(),
    `# of CWT Fish Released` = character(),
    `JPE` = character(),
    `ITL (0.5%)` = numeric(),
    `Confirmed Loss` = numeric(),
    `CWT Codes` = character(),
    check.names = FALSE
  )
}

# Legacy variable names for compatibility
sr_surrogate_threshold_val <- sr_threshold_val
sr_surrogate_loss_total <- sr_loss_total
sr_surrogate_perc <- sr_loss_perc
yearling <- fr_yearling_fmt
yoy <- fr_yoy_fmt
n_surrogate_yearling <- fr_yearling_count
n_surrogate_yoy <- fr_yoy_count