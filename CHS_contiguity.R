# Working directory -------------------------------------------------------
# Please set working directory to the location of the inventory file.

# Required libraries ------------------------------------------------------
# Files and data
library(here)
library(readr)
library(readxl)
# Data manipulation
library(dplyr)
library(tidyr)
library(stringr)
# Data functions
library(lubridate)
library(forcats)
library(purrr)
library(janitor)
# Viz
library(hiervis)
library(htmlwidgets)
library(htmltools)
library(rlang)
library(ggplot2)
library(skimr)
library(ggthemes)
library(paletteer)
library(ggblend)
library(ggbeeswarm)

# Setup ----------------------------------------------------------

# Remember to set your working directory! :)



# Not implemented yet
unimplemented_directory_Teams <- "Unimplemented" # Location of the root directory of the Shalev lab Teams folder
# You can sync this via the onedrive client
# This will be used to ensure you always pull the latest copy of shared files

unimplemented_directory_Personal <- "Unimplemented" # Location of root directory of your personal work folder
# You decide how this is organized!

# Date of the oldest, least recently updated file.
#
# This will set the day the demarcates "past" and "future" visits.
# Setting this to today() without updating your calendar data, PAX/EDTA inventory,
# and freezerworks data will result in "overhangs," ex. the calendar reports
# a visit as completed, but you didn't scan the sample into the inventory yet,
# falsely flagging it as NO BLOOD.
#
unimplemented_input_date <- as_date("2026-05-19")

# Data directory location
# store all required/input data files here
# make this more cross-machine friendly later
directory_data <- "C:/Users/jmk6869/OneDrive - The Pennsylvania State University/Documents/SHALEV LAB/PROJECTS/P50/PAXgene & McGill EDTA blood/data"

# File locations
file_PAX_EDTA_inventory <- here(directory_data, "P50_PAXgene_and_EDTA_inventory.xlsx")
file_McGill_remaining_inventory <- here(directory_data, "P50_EDTA_samples_still_at_McGill.xlsx")
file_maltreatment_status <- here(directory_data, "chs_data_for_John.RData")
file_participant_calendar_visits <- here(directory_data, "P50_calendar_visits.RDS")
file_freezerworks_samples <- here(directory_data, "freezerworks_P50_samples.txt")

# List of P50 visits
visits_list <- c("V1", "V2", "V3", "V4", "V5")

# Filter to V1 - V3 only
visits_list_filtered <- visits_list[1:3]

# Import data -------------------------------------------------------------

# Inventory of samples physically present at lab
data_inventory_Shalev <- read_excel(path = file_PAX_EDTA_inventory,
                   sheet = "inventory_long") %>%
  rename(sampleType = `Sample Type`,
         visit = `Visit`,
         subjectID = `Subject ID - 2^`,
         date = `Collection Date`) %>%
  mutate(subjectID = as.double(subjectID)) %>%
  select(sampleType, visit, subjectID) %>%
  drop_na() %>%
  mutate(location = "Shalev lab",
         available = 1)

# Samples at McGill, NOT currently listed in the main inventory
data_inventory_McGill <- read_excel(path = file_McGill_remaining_inventory) %>%
  # Only the third shipment (2021) is still at McGill
  filter(Shipment == "3_2021") %>%
  rename(subjectID = `Subject ID`,
         visit = Visit,
         date = Date,
         shipment = Shipment) %>%
    mutate(sampleType = "McGill/EDTA",
           location = "McGill",
           available = 1) %>%
    select(subjectID, visit, sampleType, shipment, location, available)

# Maltreatment status
load(file_maltreatment_status)
data_CM <- chs_data_demo %>%
  mutate(cohort = if_else(cm_cat_comp == "Comparison", "Comparison", "Maltreatment"), # Any CM?
         g2id = as.double(g2id)) %>% # Char -> double
  select(g2id, cohort)

# Completed particiapnts visits (from Shalev lab calendar)
# Note - Early V1s did not include participant ID in calendar event title.
# Therefore, most V1 visits for participants are missing.
# V1 is already complete, so we've gotten all the samples we can get.
# Impute any mnissing V1s as "visit completed, not logged" or smth similar.
#
# Contains info on when a subject had a visit, what timepoint, and if it was
# completed already, will be in the future
data_visits <- readRDS(file_participant_calendar_visits) %>%
  mutate(visit = case_when(
            visit == 1 ~ "V1",
            visit == 2 ~ "V2",
            visit == 3 ~ "V3",
            visit == 4 ~ "V4",
            visit == 5 ~ "V5",
            TRUE ~ "Invalid visit")
         )

# Import freezerworks data
# Need some way to handle duplicates of subject ID & visit :(
data_fw <- read_delim(file_freezerworks_samples, 
                                delim = "\t", escape_double = FALSE, 
                                col_types = cols(`Research Project...1` = col_skip(),
                                                 `Session-Time Point:` = col_skip(), 
                                                 `Research Project...7` = col_skip(), 
                                                 `P50 Salivette Time Point - 5^` = col_skip(), 
                                                 `Salivette Collection Time` = col_skip(), 
                                                 `Sample Creation Time` = col_skip(), 
                                                 `Freezerworks ID` = col_skip(), `Sample Creation Date` = col_skip()), 
                                trim_ws = TRUE) %>%
  rename(subjectID = `Subject ID - 3^`,
         sampleType = `Sample Type - 4^`,
         date = `Collection Date - 2^`,
         visit = `Visit Number - 1^`,
         globalID = `Globally Unique Sample ID`) %>%
  mutate(date = mdy(date),
         subjectID = if_else(str_length(as.character(subjectID)) == 5, as.numeric(paste0(subjectID, "1")), subjectID),
         visit = paste0("V", substr(visit, 2, 2)))


# Data cleaning / QC ------------------------------------------------------


## Duplicates --------------------------------------------------------------

# Duplicate detection will use a combination of the subjectID and visit.

### Calendar ----------------------------------------------------------------

# As of 2026-06-04, no duplicates!
#
# (The genuine duplicate visit for 203771 V2 on 2022-03-25
# is dropped due to kid going home early and rescheduling later)
QC_data_visits_duplicated <- data_visits %>% group_by(subjectID, visit) %>% filter(n() > 1)

### Freezerworks ---------------------------------------------------------

# Use urine sample as a proxy to create a list of all completed visits
# (Should be one urine sample per subjectID/timepoint)
# This unfortunately WILL miss visits that refused urine, but this is very rare
data_fw_subjects <- data_fw %>%
  filter(sampleType == "Urine") %>% select(-sampleType)

# Freezerworks duplicate identification
# Likely, old visits were not deleted
QC_data_fw_subjects_duplicated <- data_fw_subjects %>% group_by(subjectID, visit) %>% filter(n() > 1) %>% arrange(subjectID) %>%
  left_join(data_visits, by = c("subjectID", "visit")) %>%
  mutate(retain = if_else(date.x == date.y, TRUE, FALSE))

# Remove duplicates
#
# Identify duplicates, and:
# 1. Remove duplicates whose date doesn't match calendar date
# 2. Remove duplicates with older globalID if both dups match calendar date
# Unfortunately, this removes duplicates if BOTH dups fail to match calendar date.
# Realistically, that issue should be rectified separately.
#
# Additionally, non-duplicated samples with a mismatched date are not fixed.
data_fw_subjects_deduplicated <- data_fw_subjects %>% 
  group_by(subjectID, visit) %>% left_join(data_visits, by = c("subjectID", "visit"), suffix = c(".fw", ".cal")) %>%
  filter_out(status == "FUTURE-SCHEDULED") %>% # Remove future visits to avoid confusion
  mutate(duplicated = if_else(n() > 1, TRUE, FALSE),
         dateMismatch = if_else(date.fw != date.cal, TRUE, FALSE)) %>%
  filter_out(duplicated == TRUE & dateMismatch == TRUE) %>% # Drop duplicated FW entries that don't match the calendar
  arrange(globalID) %>% slice_tail(n = 1) %>% # For duplicates that BOTH match calendar visit date, choose the latest/newest one (higher global ID)
  rename(duplicate_removed = duplicated) %>%
  mutate(status = "COMPLETED") # Set status of all to COOMPLETED

# Trimmed-down version to merge with other data later 
data_fw_subjects_deduplicated_toMerge <- data_fw_subjects_deduplicated %>%
  select(subjectID, visit, date.fw, status) %>%
  rename(date = date.fw)

  # Verify no duplicates remain...
  data_fw_subjects_deduplicated %>% group_by(subjectID, visit) %>% filter(n() > 1) %>% arrange(subjectID)
  
### McGill inventory -------------------------------------------------------

# Since I can't fix the labels on the samples at McGill, I'm just going to drop
# one of each duplicate, and fix the samples in FreezerWorks once we have the
# samples back.
# There are two of 200081 and 201241 in the V2 section of shipment 3 (2021).

# Log what we're removing
QC_duplicated_McGill <- data_inventory_McGill %>% 
  group_by(sampleType, subjectID, visit) %>%
  filter(n() > 1) %>%
  ungroup()

# Remove duplicates
data_inventory_McGill <- data_inventory_McGill %>% distinct(subjectID, visit, shipment,
                                                            .keep_all = TRUE)


## Visit mismatches -------------------------------------------------

  # Entries in calendar/freezerworks that are missing a corresponding visit
  # in the other.
  #
  # No action is taken for now - these are only logged.
  
# Freezerworks entries missing a corresponding calendar entry
data_fw_subjects_missingCalendar <- data_fw_subjects %>%
  anti_join(data_visits, by = c("subjectID", "visit")) %>%
  mutate(earlyV1 = if_else(visit == "V1" & date < as_date("2021-03-19"), TRUE, FALSE)) # Flag V1s prior to inclusion of V1 subject ID on calendar

# Calendar entries that are missing a freezerworks entry
# These need to be fixed in freezerworks...
data_calendar_missing_freezerworks <- data_visits %>%
  anti_join(data_fw_subjects, by = c("subjectID", "visit")) %>%
  filter_out(status == "FUTURE-SCHEDULED") # Remove future visits, these won't have freezerworks data yet




# Data prep ---------------------------------------------------------------


## Merge Shalev + McGill inventories --------------------------------------------------------------

# Merge McGill/EDTA samples at Shalev lab + samples at McGill lab
data_inventory_all <- bind_rows(data_inventory_Shalev, data_inventory_McGill) %>%
#   # Convert 5-digit IDs to 6-digit IDs
  mutate(subjectID = ifelse(str_length(subjectID) == 5, as.numeric(paste0(subjectID, "1")), subjectID),
         visit = factor(visit, levels = visits_list))# Convert to factor

## Merge in calendar, FW, & CM data ---------------------------------------------------


# Combine the sample inventory with the P50 calendar visits list
# This gives us a list of ALL McGill/EDTA samples
#
# Merge in FW data to add missing dates, but ONLY for visit 1 samples
data_visit_status_preImpute_long <- data_inventory_all %>%
  filter(sampleType == "McGill/EDTA") %>% # "McGill/EDTA" for Laura, "PAXgene" for me
  select(subjectID, visit) %>%
  mutate(status = "COMPLETED_BLOOD") %>%
  full_join({data_visits %>% rename(date.cal = date)},
            by = c("subjectID", "visit"), suffix = c(".inv", ".cal")) %>%
  full_join({data_fw_subjects_deduplicated_toMerge %>% rename(status.fw = status, date.fw = date)},
            by = c("subjectID", "visit"), suffix = c(".inv", ".FW")) %>%
  # Prefer inventory, then calendar, then freezerworks data
  mutate(status = if_else(visit == "V1",
                          coalesce(status.inv, status.cal, status.fw), # V1 = coalesce inventory -> calendar -> freezerworks
                          coalesce(status.inv, status.cal)), # Don't consider fw for V2 onwards...
         date = if_else(visit == "V1",
                        coalesce(date.cal, date.fw), # V1 = coalesce inventory -> calendar -> freezerworks
                        date.cal) # Don't consider fw for V2 onwards...)
         ) %>%
  filter_out(is.na(status) & !is.na(date.fw) & visit != "V1") %>% # Drop ununsed entries from freezerworks (these are samples that were likely forgotten to be deleted from freezerworks)
  select(-contains(".")) %>% # Remove intermediate columns
  arrange(subjectID, visit) %>% 
  mutate(status = case_when(
    status == "COMPLETED" ~ "COMPLETED_NO-BLOOD", # If visit complete but no blood is logged, no blood
    TRUE ~ status # Everything else, keep as is - should either be COMPLETED_BLOOD or SCHEDULED_FUTURE
        )
    ) %>%
  left_join(data_CM, by = c("subjectID" = "g2id")) %>%
  mutate(cohort = if_else(is.na(cohort), "Unknown", cohort))
  # filter_out(cohort == "Unknown") # These kids probably withdrew from the study, so remove for now


## Filter visits --------------------------------------------------------

# Because we're only concerned with V1 - V3 right now -
# (And because I haven't implemented modular/scalable imputation for
# multiple/a dynamic list of visits yet)
# - filter only to V1 - V3.

data_visit_status_preImpute_long <- data_visit_status_preImpute_long %>%
  filter(visit %in% visits_list_filtered)


# Pivot data --------------------------------------------------------------

# Pivot wide
data_visit_status_preImpute_wide <- data_visit_status_preImpute_long %>%
  pivot_wider(id_cols = c(subjectID, cohort),
              names_from = visit,
              values_from = c(status, date),
              values_fill = list(status = "NO-DATA")
              ) %>%
  arrange(subjectID)


# Impute status -----------------------------------------------------------
#
# This section should get turned into a function that iterates over each visit
# column sequentially, looking back row-wise at previous visits and future visits
# as reference.
#
# Ex. If any timepoint is missing data while a following timepoint DOES have data,
# we can assume all prior timepoints missing data are skipped.
#
# This would also allow for treating all visits differently following a TOO_EARLY visit.
# Ex. for a participant with an upcoming V3, we know that they will be 
# TOO_EARLY for all following visits.
#
#
#

# # Set up list of previous visits - we'll need this for later
# prev_visits_list <- visits_list[1:length(visits_list)-1]
# names(prev_visits_list) <- visits_list[2:length(visits_list)]

data_visit_status_postImpute_wide_verboseStatus <- data_visit_status_preImpute_wide %>%
  # V1 and V2 are completed, so missing data means visit was skipped.
  #
  # Early V1s may be somewhat inaccurate because a subject ID was not recorded
  # on the P50 calendar, so I had to cross-reference freezerworks data for the
  # existence and date of the visits. The FW data kinda fucking sucks so
  # I don't trust it to be 100% accurate.
  mutate(across(status_V1:status_V2, ~ if_else(.x == "NO-DATA", "SKIPPED", .x))) %>%
  # V3 in progress, so if missing data and it's been over 2.75 since V2 or 4.75 years since V1
  # assume V3 is skipped
  #
  # In order to determine if a V3 is skipped or just has no data yet, we need
  # AT LEAST ONE date between V1 and V2
  #
  # Since unnamed V1's on cal ended on 2020 March, all of these SHOULD have 
  # done their V3 by now - so let's assume any COMPLETED or COMPLETED_BLOOD V1s
  # that have NO-DATA for V3 skipped their V3. Implement later?
  #
  # This would narrow the issue down only to kids with no date/skipped V1,
  # AND a skipped V2, who haven't completed V3 yet
  #
  # For now - for QC just check how many kids have NO-DATA in V1, V2, or V3,
  # meaning something is missing and we can't make assumptions
  #
  # Implement modularity here later... for now, it's only on V3
  mutate(status_V3 = case_when(
    # When no visit data found
    status_V3 == "NO-DATA" & !is.na(date_V2) & today() - date_V2 > years(2) + months(9) ~ "SKIPPED", # V2 > 2.75 years ago = skipped V3
    status_V3 == "NO-DATA" & !is.na(date_V2) & today() - date_V2 < years(2) + months(9) ~ "FUTURE-UNSCHEDULED", # V2 < 2.75 years ago = future V3
    status_V3 == "NO-DATA" & !is.na(date_V1) & today() - date_V1 > years(4) + months(9) ~ "SKIPPED", # V1 > 4.75 years ago = skipped V3
    status_V3 == "NO-DATA" & !is.na(date_V1) & today() - date_V1 < years(4) + months(9) ~ "FUTURE-UNSCHEDULED", # V1 < 4.75 years ago = future V3
    status_V3 == "NO-DATA" & is.na(date_V1) & is.na(date_V2) ~ "UNKNOWN_NO-DATES", # Can't guess V3 status bc no visit dates are available
    TRUE ~ status_V3 # If not NO-DATA, keep as is)
  ))

# Simplify statuses
# (for contiguity dteermination)
# All we need to know is if blood is, isn't, or potentially available.
data_visit_status_postImpute_wide_simpleStatus <- data_visit_status_postImpute_wide_verboseStatus %>%
  mutate(across(status_V1:status_V3, ~ case_when(
    .x %in% c("COMPLETED_BLOOD") ~ "AVAILABLE",
    .x %in% c("COMPLETED_NO-BLOOD", "SKIPPED") ~ "UNAVAILABLE",
    .x %in% c("FUTURE-SCHEDULED","FUTURE-UNSCHEDULED") ~ "POTENTIAL",
    .x %in% c("NO-DATA", "UNKNOWN_NO-DATES") ~ "UNKNOWN", # Any kids missing a V1 date are probably early, and thus an UNKNOWN V3 is probably SKIPPED at this point....I'm logging this separately, but I'll treat them the same later on
    TRUE ~ .x) 
               )
        )
# write_csv(data_wide, "PAX_availability_wide.csv")

# Unpivot back to long format
# Unused for now, maybe useful for later!

data_visit_status_postImpute_long_verboseStatus <- data_visit_status_postImpute_wide_verboseStatus %>%
  pivot_longer(
    cols = -c(subjectID, cohort),
    names_to = c(".value", "visit"),
    names_sep = "_"
  )

data_visit_status_postImpute_long_simpleStatus <- data_visit_status_postImpute_wide_simpleStatus %>%
  pivot_longer(
    cols = -c(subjectID, cohort),
    names_to = c(".value", "visit"),
    names_sep = "_"
  )


# Filter to V1 - V3
# data_visit_status_postImpute_long_filtered <- data_visit_status_postImpute_long %>%
  



# Sample availability -----------------------------------------------------

# For percent blood per time point calc
#
# skip & future visits will fuck up the % of blood at visits (skipped visit will always be 0)
# we don't want to calculate a skip %, we want to calc a blood draw %
data_wide_current_ONLYcomplete_noSkips <- data_visit_status_postImpute_wide_verboseStatus %>%
  mutate(across(status_V1:status_V3, ~ case_when(
    .x %in% c("COMPLETED_BLOOD") ~ 1,
    .x %in% c("COMPLETED_NO-BLOOD") ~ 0,
    .x %in% c("SKIPPED", "FUTURE-SCHEDULED","FUTURE-UNSCHEDULED", "NO-DATA") ~ NA,
    TRUE ~ NA
  ))
  ) %>%
  drop_na(status_V1:status_V3) %>%
  select(-starts_with("date_")) %>%
  rename_with(~ str_replace(., "^status_", ""), starts_with("status_"))

# What samples do kids have available RIGHT NOW?
data_wide_current <- data_visit_status_postImpute_wide_simpleStatus %>%
  mutate(across(status_V1:status_V3, ~ case_when(
    .x %in% c("AVAILABLE") ~ 1,
    .x %in% c("POTENTIAL", "UNAVAILABLE", "UNKNOWN") ~ 0,
    TRUE ~ 0
    ))
  ) %>%
  select(-starts_with("date_")) %>%
  rename_with(~ str_replace(., "^status_", ""), starts_with("status_"))

# What kids will receive NO MORE samples?  (collection complete)
data_wide_current_ONLYcomplete <- data_visit_status_postImpute_wide_simpleStatus %>%
  mutate(across(status_V1:status_V3, ~ case_when(
    .x %in% c("AVAILABLE") ~ 1,
    .x %in% c("UNAVAILABLE", "UNKNOWN") ~ 0,
    .x %in% c("POTENTIAL") ~ NA,
    TRUE ~ 0
  ))
  ) %>%
  drop_na(status_V1:status_V3) %>%
  select(-starts_with("date_")) %>%
  rename_with(~ str_replace(., "^status_", ""), starts_with("status_"))
  
# What samples do kids have or could POTENTIALLY have?
data_wide_potential <- data_visit_status_postImpute_wide_simpleStatus %>%
  mutate(across(status_V1:status_V3, ~ case_when(
    .x %in% c("AVAILABLE", "POTENTIAL") ~ 1,
    .x %in% c("UNAVAILABLE", "UNKNOWN") ~ 0,
    TRUE ~ 0
  ))
  ) %>%
  select(-starts_with("date_")) %>%
  rename_with(~ str_replace(., "^status_", ""), starts_with("status_"))

# What kids have or could POTENTIALLY have all samples? (drop any with definitively missing samples!)
data_wide_potential_ONLYpossible <- data_visit_status_postImpute_wide_simpleStatus %>%
  mutate(across(status_V1:status_V3, ~ case_when(
    .x %in% c("AVAILABLE", "POTENTIAL") ~ 1,
    .x %in% c("UNAVAILABLE", "UNKNOWN") ~ NA,
    TRUE ~ NA
  ))
  ) %>%
  drop_na(status_V1:status_V3) %>%
  select(-starts_with("date_")) %>%
  rename_with(~ str_replace(., "^status_", ""), starts_with("status_"))
  


# Statuses
#
# COMPLETED: Visit completed. Blood status unknown. You shouldn't see this after merging inventory/calendar/fw data because it will turn into one of the next two:
  # COMPLETED_BLOOD: Visit completed. EDTA blood provided as indicated by inventory.
  # COMPLETED_NO-BLOOD: Visit completed. EDTA blood was NOT provided.
# NO-DATA: Couldn't find calendar entry or inventory entry. Ideally, this converts to one of the following:
  # FUTURE-SCHEDULED: Visit is scheduled on the calendar for a future date.
  # FUTURE-UNSCHEDULED: No calendar or inventory entry yet, but visit is still within 2.75 years of previous timepoint. Maybe be scheduled at some point in the future.
  # SKIPPED: Timepoint is in the past, so it's safe to assume the visit was skipped.
    # Need to also code a way to check if a future visit was completed, then mark the past visit as assumed skipped.
    # Ex. NO-DATA on V3, but COMPLETED on V4. We can assume V3 was skipped.  
  # NO-DATA*: If visit is for an in-progress timepoint, and there is no previous visit date to reference, there is no way to tell if it's within 2.75 years of prior timepoint. Thus, we can't tell if it's still eligible for a visit or not, so it remains NO-DATA.


# Calc timepoint completion -----------------------------------------------

# Helper function to compute max TRUE/1 run length
max_run <- function(x_logical) {
  y <- as.integer(x_logical %in% TRUE)    # handle NA as FALSE
  if (!any(y == 1)) return(0L)
  r <- rle(y)
  max(r$lengths[r$values == 1])
}

# For V1 - V3 samples, will need to be update to include V4+ at a later date
calc_contig_status <- function(x) {
  x %>% rowwise() %>%
    mutate(
      max_contig = max_run(c_across(all_of(visits_list_filtered))),
      total_samples = sum(c_across(all_of(visits_list_filtered))),
      samples_status = case_when(
        # 3
        max_contig == 3                         ~ "V1_V2_V3",
        # total_samples == 1                      ~ "SINGLE",
        # 0
        total_samples == 0                      ~ "XX_XX_XX",
        # 2
        identical(c_across(V1:V3), c(1, 1, 0))  ~ "V1_V2_XX",
        identical(c_across(V1:V3), c(0, 1, 1))  ~ "XX_V2_V3",
        identical(c_across(V1:V3), c(1, 0, 1))  ~ "V1_XX_V3",
        # 1
        identical(c_across(V1:V3), c(1, 0, 0))  ~ "V1_XX_XX",
        identical(c_across(V1:V3), c(0, 1, 0))  ~ "XX_V2_XX",
        identical(c_across(V1:V3), c(0, 0, 1))  ~ "XX_XX_V3",
        TRUE                                    ~ "OTHER"
      ),
      V1_V2_contig_status = case_when(
        identical(c_across(V1:V2), c(1,1)) ~ "V1_V2",
        identical(c_across(V1:V2), c(1,0)) ~ "V1_XX",
        identical(c_across(V1:V2), c(0,1)) ~ "XX_V2",
        identical(c_across(V1:V2), c(0,0)) ~ "XX_XX"
      ),
      atLeast_0 = if_else(total_samples >= 0, "All subjects", NA),
      atLeast_1 = if_else(total_samples >= 1, "≥ 1 sample", NA),
      atLeast_2 = if_else(total_samples >= 2, "≥ 2 samples", NA),
      atLeast_3 = if_else(total_samples >= 3, "≥ 3 samples", NA),
      atLeast_4 = if_else(total_samples >= 4, "≥ 4 samples", NA),
      contig_through_V1 = if_else(V1 == 1, "V1", "V1 unavailable"),
      contig_through_V2 = case_when(
        contig_through_V1 == "V1 unavailable" | is.na(contig_through_V1) ~ NA,
        identical(c_across(V1:V2), c(1, 1)) ~ "V1_V2",
        TRUE ~ "V2 unavailable"
      ),
      contig_through_V3  = case_when(
        contig_through_V2 == "V2 unavailable" | is.na(contig_through_V2) ~ NA,
        identical(c_across(V1:V3), c(1, 1, 1)) ~ "V1_V2_V3",
        TRUE ~ "V3 unavailable"
      ),
      contig_status = case_when(
        identical(c_across(V1:V3), c(1, 1, 1)) ~ "V1_V2_V3",
        identical(c_across(V1:V2), c(1, 1)) ~ "V1_V2",
        V1 == 1 ~ "V1",
        TRUE ~ "V1 unabailable"
      )
      
      #, # come back to this idea later - for laura contig
      # max_contig_w_impute = case_when(
      #   total_samples == 3 ~ 3,
      #   total_samples == 2 ~ 3,
      #   total_samples == 1 ~ 2,
      #   total_samples == 0 ~ 0,
      #   TRUE ~ 0
      # ),
      # longest_study = case_when(
      #   max_contig_w_impute == 3 ~ "V1_V2_V3",
      #   max_contig_w_impute == 2 & V2 = 0 ~ "V1_V2",
      #   max_contig_w_impute == 2 & V1 = 0 ~ "V2_V3",
      #   max_contig_w_impute ==
      # )
    ) %>% ungroup() %>%
    arrange(desc(max_contig), desc(total_samples), subjectID)
}

data_wide_current_contiguous <- calc_contig_status(data_wide_current)
data_wide_current_ONLYcomplete_noSkips_contiguous <- calc_contig_status(data_wide_current_ONLYcomplete_noSkips)
data_wide_potential_contiguous <- calc_contig_status(data_wide_potential)

# Append contig info to visit status sheet
data_visit_status_postImpute_wide_verboseStatus_contig <- data_visit_status_postImpute_wide_verboseStatus %>%
  left_join(data_wide_current_contiguous %>% select(subjectID, c(max_contig:V1_V2_contig_status)),
            by = "subjectID")

# Pivot the wide current only complete no skips contig data long in for 
# blood draw rate calc
data_long_current_ONLYcomplete_noSkips_contiguous <- data_wide_current_ONLYcomplete_noSkips_contiguous %>%
  pivot_longer(
    cols = V1:V3,
    names_to = "visit",
    values_to = "blood_status"
  )





# Join V1_V2_contig_status back into long table
# This is for calculating blood draw rate per visit status
# 
data_long_current_contiguous <- data_visit_status_postImpute_long_verboseStatus %>%
left_join(data_wide_current_contiguous %>% select(subjectID, samples_status), by = "subjectID")

# Calc blood completion rate at a level of sample contiguity
# shold be more accurate than just at a visit level
# Ex. a person who refused V1 and refused V2 will probably refuse @ V3
# But a person who gave blood at V1 and V2 wilil probably give blood @ V3

blood_completion_rates_contig_V3 <- data_long_current_ONLYcomplete_noSkips_contiguous %>%
  group_by(cohort, visit, V1_V2_contig_status) %>% summarize(blood_pct = sum(blood_status) / n()) %>%
  filter(visit == "V3")
  
  
  # For percent blood per time point calc
  blood_completion_rates <- data_visit_status_postImpute_long_verboseStatus %>%
  filter(status %in% c("COMPLETED_BLOOD", "COMPLETED_NO-BLOOD")) %>%
  mutate(status = if_else(status == "COMPLETED_BLOOD", 1, 0)) %>%
  group_by(cohort, visit) %>% summarize(blood_pct = sum(status) / n())


# V3 skip rates
V3_skip_rates_contig <- data_visit_status_postImpute_wide_verboseStatus_contig %>%
  filter_out(status_V3 %in% c("FUTURE-SCHEDULED", "FUTURE-UNSCHEDULED")) %>%
  mutate(status_V3 = if_else(status_V3 == "SKIPPED", 0, 1)) %>%
  group_by(cohort, V1_V2_contig_status) %>% summarize(completion_pct = sum(status_V3) / n()) 
  
  
# Potential samples
# summary_contig_and_total <- data_wide_contiguous %>%
#   count(max_contig, total_samples, name = "n") %>%
#   arrange(desc(max_contig), desc(total_samples))

# summary_contig_forLaura <- data_wide_contiguous %>%
#   group_by(sampleType) %>%
  


# Stats -------------------------------------------------------------------

# Note for later - store these in variables, then reference both the CURRENT
# and POTENTIAL versions to give a range.
# Ex. We'll have between 28 - 65 kids with PAX at all 3 timepoints.

# Would also be nice to have a way to do both EDTA & PAX at the same time.

# Probably just write a function here, and loop through all combos of info,
# then smash it all together in some usable way.

# V1_V2_contig_status of upcoming/future V3s...
# Note - many of these visits have skips
  # The V1/V2_contig_status treats a skip the same way as a refusal/fail
  # this isn't accurate
  #
  # however, the % chance of providing blood at V3 per V1_V2_contig_status was
  # calculated without factoring in skipped visits, so it should NOT be biased.
  #
  # the issue is that a kid with a skipped V2 is treated the same as a refused V2.
  # this isn't right - because if that kid would have provided blood at V2, they'd 
  # be a V1_V2, which has a very high chance of providing blood at V3.
  #
  #
  #
  # This now takes into account visit skip rate, as well as blood refusal/fail rate
futureV3_status_projections <- data_visit_status_postImpute_wide_verboseStatus %>%
  left_join(data_wide_current_contiguous %>% select(subjectID, V1_V2_contig_status), 
            by = "subjectID") %>%
    # for filtering to skipped V2s, I was looking at V3 blood rate of kids who skipped V2
    # filter(status_V2 == "SKIPPED", !(status_V3 %in% c("FUTURE-SCHEDULED", "FUTURE-UNSCHEDULED", "SKIPPED"))) %>%
  filter(status_V3 %in% c("FUTURE-SCHEDULED", "FUTURE-UNSCHEDULED")) %>%
  # filter_out(if_any(status_V1:status_V3, ~ .x == "SKIPPED")) %>%
  group_by(cohort, V1_V2_contig_status) %>% summarize(n = n()) %>%
  mutate(n_group_pct = n / sum(n) * 100) %>% ungroup() %>%
  mutate(n_total_pct = n / sum(n) * 100) %>%
  arrange(cohort, V1_V2_contig_status) %>%
    left_join(blood_completion_rates_contig_V3 %>% select(cohort, V1_V2_contig_status, blood_pct),
              by = c("cohort", "V1_V2_contig_status")) %>%
    mutate(blood_pct = if_else(is.na(blood_pct), 0, blood_pct),
           visit = if_else(is.na(visit), "V3", visit)) %>%
    left_join(V3_skip_rates_contig, by = c("cohort", "V1_V2_contig_status")) %>%
    mutate(completion_pct = if_else(is.na(completion_pct), 0, completion_pct),
           visit = if_else(is.na(visit), "V3", visit)) %>%
    mutate(n_est = floor(n * completion_pct * blood_pct),
           contig_status_addTo = paste0(V1_V2_contig_status, "_V3") , # contig status to add projected V3s to
           contig_status_removeFrom = paste0(V1_V2_contig_status, "_XX") # contig status to remove projected V3s from
             )
  
  projectedV3s_toAdd <- futureV3_status_projections %>% select(cohort, contig_status_addTo, n_est)
  projectedV3s_toRemove <- futureV3_status_projections %>% select(cohort, contig_status_removeFrom, n_est) %>%
    mutate(n_est = n_est*-1)
  
  projectedV3s_netChange <- bind_rows(projectedV3s_toAdd, projectedV3s_toRemove) %>%
    mutate(samples_status = coalesce(contig_status_addTo, contig_status_removeFrom)) %>%
    select(cohort, samples_status, n_est) %>%
    rename(n_toChange = n_est) # Rename for less confusion??
# This shit gets used ALL the way down where cur_cm_contig gets calculated
  # this REALLY needs to get reorganized



print("Participants missing cm status:")
data_wide_potential_contiguous %>% filter(cohort == "UNKNOWN") %>%
  adorn_totals("row") %>% adorn_rounding(digits = 2)
# 
# print("n/% of CURRENT kids by max_contig")
# data_wide_current_contiguous %>% drop_na(V1:V3) %>% group_by(max_contig) %>% summarize(n = n()) %>%
#   mutate(n_total_pct = n / sum(n) * 100) %>%
#   arrange(desc(max_contig))
# 
# print("n/% of POTENTIAL kids by max_contig")
# data_wide_potential_contiguous %>% drop_na(V1:V3) %>% group_by(max_contig) %>% summarize(n = n()) %>%
#   mutate(n_total_pct = n / sum(n) * 100) %>%
#   arrange(desc(max_contig))
# 
# print("n/% of CURRENT kids by cm & max_contig")
# data_wide_current_contiguous %>% drop_na(V1:V3) %>% group_by(group, max_contig) %>% summarize(n = n()) %>%
#   mutate(n_group_pct = n / sum(n) * 100) %>% ungroup() %>%
#   mutate(n_total_pct = n / sum(n) * 100) %>%
#   arrange(group, desc(max_contig))
# 
# print("n/% of POTENTIAL kids by cm & max_contig")
# data_wide_potential_contiguous %>% drop_na(V1:V3) %>% group_by(group, max_contig) %>% summarize(n = n()) %>%
#   mutate(n_group_pct = n / sum(n) * 100) %>% ungroup() %>%
#   mutate(n_total_pct = n / sum(n) * 100) %>%
#   arrange(group, desc(max_contig))
# 
# # Maltreatment group should be roughly ~75% of of participants
# print("n/% of CURRENT kids w V1 - V3 samples, by child maltreatment status")
# data_wide_current_contiguous %>% filter(samples_status == "V1_V2_V3") %>%
#   drop_na(V1:V3) %>% group_by(group) %>%
#   summarize(n = n()) %>% mutate(n_percent = n / sum(n) * 100) %>%
#   adorn_totals("row") %>% adorn_rounding(digits = 2)
# 
# # Maltreatment group should be roughly ~75% of of participants
# print("n/% of POTENTIAL kids w V1 - V3 samples, by child maltreatment status")
# data_wide_potential_contiguous %>% filter(samples_status == "V1_V2_V3") %>%
#   drop_na(V1:V3) %>% group_by(group) %>%
#   summarize(n = n()) %>% mutate(n_percent = n / sum(n) * 100) %>%
#   adorn_totals("row") %>% adorn_rounding(digits = 2)
# 
# print("n/% of CURRENT kids by samples_status")
#  data_wide_current_contiguous %>% drop_na(V1:V3) %>% group_by(samples_status) %>% summarize(n = n()) %>%
#   mutate(n_total_pct = n / sum(n) * 100) %>%
#   arrange(match(samples_status, c("V1_V2_V3", "V1_V2_XX", "V1_XX_V3", "XX_V2_V3", "V1_XX_XX", "XX_V2_XX", "XX_XX_V3", "NONE")))
# 
# print("n/% of POTENTIAL kids by samples_status")
# data_wide_potential_contiguous %>% drop_na(V1:V3) %>% group_by(samples_status) %>% summarize(n = n()) %>%
#   mutate(n_total_pct = n / sum(n) * 100) %>%
#   arrange(match(samples_status, c("V1_V2_V3", "V1_V2_XX", "V1_XX_V3", "XX_V2_V3", "V1_XX_XX", "XX_V2_XX", "XX_XX_V3", "NONE")))

print("n/% of CURRENT kids by cm status AND contig status")
cur_cm_contig <- data_wide_current_contiguous %>% drop_na(V1:V3) %>% group_by(cohort, samples_status) %>% summarize(n = n()) %>%
  mutate(n_group_pct = n / sum(n) * 100) %>% ungroup() %>%
  mutate(n_total_pct = n / sum(n) * 100) %>% ungroup() %>%
  arrange(cohort, 
          match(samples_status, c("V1_V2_V3",
                                 "V1_V2_XX", "V1_XX_V3", "XX_V2_V3",
                                 "V1_XX_XX", "XX_V2_XX", "XX_XX_V3", "XX_XX_XX")
                )
          )

print("n/% of ESTIMATED kids by cm status AND contig status")
est_cm_contig <- cur_cm_contig %>%
  select(-c(n_group_pct, n_total_pct)) %>%
  full_join(projectedV3s_netChange, by = c("cohort", "samples_status")) %>%
  mutate(n_toChange = if_else(is.na(n_toChange), 0, n_toChange),
         n = if_else(is.na(n), 0, n)
         ) %>%
  filter_out(n == 0 & n_toChange == 0) %>%
  mutate(n = n + n_toChange) %>%
  select(-n_toChange)

print("n/% of MAX POTENTIAL kids by cm status AND contig status")
pot_cm_contig <- data_wide_potential_contiguous %>% drop_na(V1:V3) %>% group_by(cohort, samples_status) %>% summarize(n = n()) %>%
  mutate(n_group_pct = n / sum(n) * 100) %>% ungroup() %>%
  mutate(n_total_pct = n / sum(n) * 100) %>%
  arrange(cohort, match(samples_status, c("V1_V2_V3",
                                        "V1_V2_XX", "V1_XX_V3", "XX_V2_V3",
                                        "V1_XX_XX", "XX_V2_XX", "XX_XX_V3", "XX_XX_XX")
                       )
          )

# Diff betwn cur/pot kids
# Used in conjunction w blood_completion_rates to estimate # of completions
# that will actually happen







# Hierarchical visualization


# config
# viz_groups = exprs(cohort, atLeast_1, atLeast_2, atLeast_3, atLeast_4, samples_status) # original version - shows all sample combinations
# viz_groups = exprs(cohort, total_samples, samples_status)
viz_groups = exprs(cohort, contig_through_V1, contig_through_V2, contig_through_V3) # update version focusing on V1 - V3 contig, not all sample combinations


# # viz_arrange = exprs(cohort, atLeast_1, atLeast_2, atLeast_3, atLeast_4,
#                     match(samples_status, c("V1_V2_V3",
#                                            "V1_V2_XX", "V1_XX_V3", "XX_V2_V3",
#                                            "V1_XX_XX", "XX_V2_XX", "XX_XX_V3", "XX_XX_XX"))
#                     )

viz_arrange = exprs(cohort, contig_through_V1, contig_through_V2, contig_through_V3)

# Helper function to prep data for hierarchical visualization
prep_for_hierViz <- function(x) {
  x %>% group_by(!!!viz_groups) %>% summarize(n = n()) %>%
    mutate(n_group_percent = n / sum(n) * 100) %>% ungroup() %>%
    mutate(n_total_percent = n / sum(n) * 100) %>%
    arrange(!!!viz_arrange) %>%
    select(!!!viz_groups, n) %>%
    unite("path", !!!viz_groups, sep = "/", na.rm = TRUE, remove = FALSE) %>%
    mutate(path = paste0("root/", path)) %>%
    select(path, n)
}

intermediate_current_for_contigViz <- prep_for_hierViz(data_wide_current_contiguous)
intermediate_potential_for_contigViz <- prep_for_hierViz(data_wide_potential_contiguous)

# Since we create the estimated numbers from a summarize() call,
# we have to wrangle them differently to prep them for hierarchical viz
# since we don't have actual subject ID info at this level since
# this is just an estimation!
intermediate_estimated_for_contigViz <- est_cm_contig %>%
  mutate(V1 = if_else(str_detect(samples_status, "V1"), 1, 0),
         V2 = if_else(str_detect(samples_status, "V2"), 1, 0),
         V3 = if_else(str_detect(samples_status, "V3"), 1, 0)
  ) %>%
  rowwise() %>% mutate(total_samples = sum(c_across(V1:V3))) %>% 
  mutate(atLeast_1 = if_else(total_samples >= 1, "≥ 1 sample", NA),
         atLeast_2 = if_else(total_samples >= 2, "≥ 2 samples", NA),
         atLeast_3 = if_else(total_samples >= 3, "≥ 3 samples", NA),
         atLeast_4 = if_else(total_samples >= 4, "≥ 4 samples", NA),
         contig_through_V1 = if_else(V1 == 1, "V1", "V1 unavailable"),
         contig_through_V2 = case_when(
           contig_through_V1 == "V1 unavailable" | is.na(contig_through_V1) ~ NA,
           identical(c_across(V1:V2), c(1, 1)) ~ "V1_V2",
           TRUE ~ "V2 unavailable"
         ),
         contig_through_V3  = case_when(
           contig_through_V2 == "V2 unavailable" | is.na(contig_through_V2) ~ NA,
           identical(c_across(V1:V3), c(1, 1, 1)) ~ "V1_V2_V3",
           TRUE ~ "V3 unavailable"
         ),
         contig_status = case_when(
           identical(c_across(V1:V3), c(1, 1, 1)) ~ "V1_V2_V3",
           identical(c_across(V1:V2), c(1, 1)) ~ "V1_V2",
           V1 == 1 ~ "V1",
           TRUE ~ "V1 unabailable"
         )
  ) %>% ungroup() %>%
  unite("path", !!!viz_groups, sep = "/", na.rm = TRUE, remove = FALSE) %>%
  mutate(path = paste0("root/", path)) %>%
  arrange(!!!viz_arrange)

#Save a cleaned version of this table for export
est_cm_contig_trimmed <- intermediate_estimated_for_contigViz %>%
  group_by(cohort, contig_status) %>%
  summarize(n = sum(n)) %>%
  arrange(cohort, match(contig_status, c("V1_V2_V3", "V1_V2", "V1", "V1 unabailable")))

# Finish preparing intermediate table
intermediate_estimated_for_contigViz <- intermediate_estimated_for_contigViz %>%
  select(path, n) %>%
summarize(n = sum(n),
          .by = path
          )

# Helper function to make custom hierarchical visualization
hierViz_custom <- function(x, viz_title = NULL) {
  
  #chatgpt scrunglecode
  all_paths <- x$path |>
    strsplit("/", fixed = TRUE) |>
    map(\(parts) {
      map_chr(
        seq_along(parts),
        \(i) paste(parts[seq_len(i)], collapse = "/")
      )
    }) |>
    unlist() |>
    unique()
  
  hier_data <- tibble(path = all_paths) |>
    left_join(x, by = "path") |>
    mutate(n = replace_na(n, 0L))
  
  sankey_data <- hier_data |>
    mutate(.original_path = path)
  
  # hiervis(hier_data,
  #         vis = "sankey",
  #         nameField = "path",
  #         pathSep = "/",
  #         valueField = "n",
  #         stat = "sum")

  p <- hiervis(
    sankey_data,
    vis = "sankey",
    nameField = "path",
    pathSep = "/",
    valueField = "n",
    stat = "sum",
    width = "100%",
    height = "85vh",
    vis.opts = list(
      showNumbers = TRUE,
      transitionDuration = 400,
      rootName = "CHS cohort",
      # Integer formatting for labels printed on the plot
      circleNumberFormat = ",d",
      # Integer formatting for hover tooltips
      numberFormat = ",d"
    )
  )
  
  p <- htmlwidgets::onRender(
    p,
    "
function(el, x) {
  const svg = d3.select(el).select('svg');

  let redrawFrame = null;
  let fitFrame = null;
  let mutationObserver = null;
  let resizeObserver = null;

  function freshData() {
    return x.data.map(function(row) {
      const copy = Object.assign({}, row);

      copy[x.opts.nameField] =
        row['.original_path'];

      return copy;
    });
  }

  function fitSankeyLabels() {
    const baseFont = 18;
    const minFont  = 7;
    const hPad = 0.92;
    const vPad = 0.82;

    svg.selectAll('g.labels.sankey text')
      .each(function(d) {
        const text = d3.select(this);

        text
          .style('display', null)
          .style('font-size', baseFont + 'px');

        text.selectAll('tspan')
          .style('font-size', null);

        const clipAttr =
          text.attr('clip-path');

        if (!clipAttr) {
          text.style('display', 'none');
          return;
        }

        const match = clipAttr.match(
          /url\\([\"']?#([^)\"']+)[\"']?\\)/
        );

        if (!match) {
          text.style('display', 'none');
          return;
        }

        const clipNode =
          document.getElementById(match[1]);

        if (!clipNode) {
          text.style('display', 'none');
          return;
        }

        const clipRect =
          clipNode.querySelector('rect');

        if (!clipRect) {
          text.style('display', 'none');
          return;
        }

        const rectWidth = parseFloat(
          clipRect.getAttribute('width')
        );

        const rectHeight = parseFloat(
          clipRect.getAttribute('height')
        );

        if (
          !isFinite(rectWidth) ||
          !isFinite(rectHeight) ||
          rectWidth <= 0 ||
          rectHeight <= 0
        ) {
          text.style('display', 'none');
          return;
        }

        const availableWidth =
          rectWidth * hPad;

        const availableHeight =
          rectHeight * vPad;

        let bbox;

        try {
          bbox = this.getBBox();
        } catch (error) {
          text.style('display', 'none');
          return;
        }

        if (
          !bbox ||
          bbox.width <= 0 ||
          bbox.height <= 0
        ) {
          text.style('display', 'none');
          return;
        }

        const widthScale =
          availableWidth / bbox.width;

        const heightScale =
          availableHeight / bbox.height;

        const fittedFont =
          baseFont *
          Math.min(
            widthScale,
            heightScale,
            1
          );

        if (
          !isFinite(fittedFont) ||
          fittedFont < minFont
        ) {
          text.style('display', 'none');
          return;
        }

        text.style(
          'font-size',
          fittedFont + 'px'
        );

        text.selectAll('tspan')
          .style(
            'font-size',
            Math.max(
              minFont,
              fittedFont * 0.85
            ) + 'px'
          );
      });
  }

  function scheduleFit() {
    if (fitFrame !== null) {
      cancelAnimationFrame(fitFrame);
    }

    fitFrame = requestAnimationFrame(function() {
      fitFrame = null;
      fitSankeyLabels();
    });
  }

  function watchSankeyChanges() {
    if (mutationObserver) {
      mutationObserver.disconnect();
    }

    mutationObserver =
      new MutationObserver(function(mutations) {
        const geometryChanged =
          mutations.some(function(mutation) {
            return (
              mutation.type === 'attributes' &&
              (
                mutation.attributeName === 'width' ||
                mutation.attributeName === 'height' ||
                mutation.attributeName === 'x' ||
                mutation.attributeName === 'y' ||
                mutation.attributeName === 'd' ||
                mutation.attributeName === 'transform'
              )
            );
          });

        if (geometryChanged) {
          scheduleFit();
        }
      });

    mutationObserver.observe(
      svg.node(),
      {
        subtree: true,
        attributes: true,
        attributeFilter: [
          'width',
          'height',
          'x',
          'y',
          'd',
          'transform'
        ]
      }
    );
  }

  function redraw() {
    redrawFrame = null;

    const bounds =
      el.getBoundingClientRect();

    if (
      bounds.width < 10 ||
      bounds.height < 10
    ) {
      return;
    }

    if (mutationObserver) {
      mutationObserver.disconnect();
    }

    svg
      .attr('width', bounds.width)
      .attr('height', bounds.height);

    const chart = hiervis(
      svg,
      freshData(),
      x.opts
    );

    chart.draw(x.vis);

    watchSankeyChanges();
    scheduleFit();
  }

  function scheduleRedraw() {
    if (redrawFrame !== null) {
      cancelAnimationFrame(redrawFrame);
    }

    redrawFrame =
      requestAnimationFrame(redraw);
  }

  scheduleRedraw();

  if (window.ResizeObserver) {
    resizeObserver =
      new ResizeObserver(scheduleRedraw);

    resizeObserver.observe(el);

    el.__hiervisResizeObserver =
      resizeObserver;
  } else {
    window.addEventListener(
      'resize',
      scheduleRedraw
    );
  }
}
"
  )
  
  if(is.null(viz_title)) {p <- p %>% prependContent(tags$h2("N of CHS kids by X contiguity", style = "font-family: sans-serif; color: #333;"))} 
  
  else {p <- p %>%prependContent(tags$h2(viz_title, style = "font-family: sans-serif; color: #333;"))}
  
  return(p)
}

results_current_contigViz <- hierViz_custom(intermediate_current_for_contigViz, viz_title = "N current CHS kids by blood contiguity")
results_estimated_contigViz <- hierViz_custom(intermediate_estimated_for_contigViz, viz_title = "N projected CHS kids by blood contiguity")
results_potential_contigViz <- hierViz_custom(intermediate_potential_for_contigViz, viz_title = "N maximum CHS kids by blood contiguity")

results_current_contigViz
results_estimated_contigViz
results_potential_contigViz

# HTML export, this kinda blows tho
# just take a screenshot lmao
# html_plot_temp <- "html_plot_temp.html"
# saveWidget(widget = results_potential_contigViz, file = html_plot_temp, selfcontained = TRUE)
# webshot(url = html_plot_temp, file = "output_plot.png", delay = 0.5, vwidth = 625, vheight = 800)
# file.remove(html_plot_temp)

# # current kids by cm & total_samples & contig
# results_n_cur_kids_by_cm_contig_viz <- data_wide_potential_contiguous %>% drop_na() %>% group_by(group, total_samples, samples_status) %>% summarize(n = n()) %>%
#   mutate(n_group_percent = n / sum(n) * 100) %>% ungroup() %>%
#   mutate(n_total_percent = n / sum(n) * 100) %>%
#   mutate(total_samples = paste(as.character(total_samples), "sample(s)")) %>%
#   arrange(group, desc(total_samples), match(samples_status, c("V1_V2_V3", "V1_V2_XX", "XX_V2_V3", "V1_XX_V3", "SINGLE"))) %>%
#   select(group, total_samples, samples_status, n) %>%
#   mutate(path = paste("Root", group, total_samples, samples_status, sep = "/")) %>%
#   select(path, n)
# 
# # potential kids by cm & total_samples & contig
# results_n_pot_kids_by_cm_contig_viz <- data_wide_potential_contiguous %>% drop_na() %>% group_by(group, total_samples, samples_status) %>% summarize(n = n()) %>%
#   mutate(n_group_percent = n / sum(n) * 100) %>% ungroup() %>%
#   mutate(n_total_percent = n / sum(n) * 100) %>%
#   mutate(total_samples = paste(as.character(total_samples), "sample(s)")) %>%
#   arrange(group, desc(total_samples), match(samples_status, c("V1_V2_V3", "V1_V2_XX", "XX_V2_V3", "V1_XX_V3", "SINGLE"))) %>%
#   select(group, total_samples, samples_status, n) %>%
#   mutate(path = paste("Root", group, total_samples, samples_status, sep = "/")) %>%
#   select(path, n)



## V3 timepoint timeline ------------------------------------------------

# Completion timeline of V3 visits of kids w contig V1 & V2 blood
V1_V2_contig_est_V3_completion_dates <- data_visit_status_postImpute_wide_verboseStatus_contig %>%
  select(subjectID, date_V1, date_V2, date_V3, status_V3, V1_V2_contig_status) %>%
  filter(V1_V2_contig_status == "V1_V2", status_V3 %in% c("FUTURE-SCHEDULED", "FUTURE-UNSCHEDULED")) %>%
  mutate(estV3_onTime = case_when(
    status_V3 == "FUTURE-SCHEDULED" ~ date_V3,
    !is.na(date_V2) ~ date_V2 + years(2),
    !is.na(date_V1) ~ date_V1 + years(2),
    TRUE ~ NA
    ),
    estV3_late = case_when(
      status_V3 == "FUTURE-SCHEDULED" ~ NA,
      !is.na(date_V2) ~ date_V2 %m+% months(9) + years(2),
      !is.na(date_V1) ~ date_V1 %m+% months(9) + years(2),
      TRUE ~ NA
    ),
    inPast = estV3_onTime < as_date("2026-01-01") # needs to be changed to an inputt of last day all the files were updated
  ) %>%
  arrange(estV3_onTime) %>%
  select(subjectID, status_V3, inPast, starts_with("estV3")) %>%
  pivot_longer(
    cols = -c(subjectID, status_V3, inPast),
    names_to = c(".value", "time"),
    names_sep = "_"
  ) %>%
  mutate(time = fct_relevel(time, "onTime", "late")) %>%
  drop_na() %>%
  mutate(estV3_minus_1SD = estV3 - days(55),
         estV3_plus_1SD = estV3 + days(78)) # Current +/- SD of V3 timeliness




# Normal version

# p <- V1_V2_contig_est_V3_completion_dates %>%
#   ggplot(aes(x = estV3, y = "", group = time, fill = time, color = time)) +
#   scale_x_date(date_breaks = "1 year",
#                date_minor_breaks = "2 months",
#                date_labels = "%Y"
#   )
# 
# p <- p +
#   coord_cartesian(xlim = c(as_date("2026-01-01"), as_date("2029-01-01"))) +
#   geom_violin(position = position_dodge(0.9),
#               trim = FALSE, adjust = 0.8) +
#   geom_boxplot(position = position_dodge(0.9), width = 0.25, fill = "white",
#                outlier.shape = NA,
#                color = "black",) +
#   geom_point(position = position_jitterdodge(jitter.width = 0.2,
#                                              dodge.width = 0.9),
#              alpha = 0.65,
#              color = "black") +
#   geom_vline(xintercept = today()) +
#   geom_vline(xintercept = ggplot_build(p)$layout$panel_params[[1]]$x$get_breaks(),
#                linetype = "dashed") +
#   annotate("label", x = today(), y = 1.425, label = paste("Today,", format(today(), "%B %d, %Y")), 
#            color = "black", angle = 0, vjust = -0.5, hjust = 0, 
#            fill = "white", size = 5) +
#   labs(title = "P50 V3 timeline", subtitle = "(Kids with V1 & V2 blood)")
# 
# p
# 




# Blended

p <- V1_V2_contig_est_V3_completion_dates %>%
  filter(inPast == FALSE) %>% # Remove on-time dates that have already passed
  filter(status_V3 == "FUTURE-UNSCHEDULED") %>% # Remove to focus on unscheduled kids
  head(ceiling(16*2)) %>% # Earliest 16 kids needed, (each kid is split into a ontime/late so mult by 2) to show timeline of when contig V1/2 samples V3 will happen for RNAseq
  mutate(
    status_V3 = case_when(
      status_V3 == "FUTURE-SCHEDULED" ~ "V3_scheduled",
      status_V3 == "FUTURE-UNSCHEDULED" ~ "V3_unscheduled",
      TRUE ~ "Unknown"
      ),
    time = case_when(
      time == "onTime" ~ "on_time",
      time == "late" ~ "late",
      TRUE ~ "Unknown"
    ),
    status_V3 = fct_relevel(status_V3, "V3_scheduled", "V3_unscheduled", "Unknown"),
    time = fct_relevel(time, "on_time", "late"),
    estV3 = floor_date(estV3, "month")
  ) %>%
  filter_out(time == "late") %>% # +/- 1SD of visits (68%) complete between 1.8 months early to 2.55 months late. The "late" timeline just isn't realistic. count(status_V3, time, estV3, name = "n") %>%
  
  
  ggplot(aes(x = estV3,
             group = status_V3,
             fill = status_V3,
             color = status_V3,
             partition = status_V3)) +
  coord_cartesian(xlim = c(as_date("2026-01-01"), as_date("2027-01-01"))) +
  scale_x_date(date_breaks = "1 year",
               date_minor_breaks = "1 months",
               date_labels = "%Y"
  )

p <- p +
  geom_bar(position = "identity",
           just = -0) %>% blend("multiply") +
  # geom_ribbon(aes(ymin = value - 2, ymax = value + 2), alpha = 0.2) + # Y uncertainty
  # geom_rect(aes(xmin = estV3_minus_1SD, xmax = estV3_plus_1SD, ymin = -Inf, ymax = Inf), 
            # alpha = 0.05, color = NA) + # X uncertainty shading
  # geom_violin(position = "identity",
  #             trim = FALSE, adjust = 0.8) |> blend("multiply") +
  # geom_boxplot(position = "identity", width = 0.1, fill = "white",
  #              outlier.shape = NA,
  #              coef = 0) +
  # geom_quasirandom(aes(color = stage(start = time, after_scale = colorspace::darken(fill, 0.3))),
  #             width = 0.01,# height = 0.03,
  #             groupOnX = FALSE,
  #             alpha = 1,
  #             shape = 21,
  #             color = "black") |> blend("screen") +
  geom_vline(xintercept = today()) +
  geom_vline(xintercept = ggplot_build(p)$layout$panel_params[[1]]$x$get_breaks(),
             linetype = "dashed",
             color = "gray25") +
  annotate("label", x = today(), y = 4.0, label = format(today(), "%B %d, %Y"),
           color = "black", angle = 0, vjust = -0.5, hjust = 0,
           fill = "white", size = 4) +
  labs(title = "P50 V3 timeline",
       subtitle = "(V3 dates of participants (with V1 & V2 blood) req to fill current RNAseq batch)",
       caption = "Time until V3 samples received",
       x = "Projected V3 date", y = "n participants (monthly)") +
  theme_minimal() + 
  theme(legend.text = element_text(size = 8))

ggsave("blended_violin_plot.png", plot = p, type = "cairo", width = 6, height = 4, dpi = 300)




# `op` must be one of "multiply", "screen", "overlay", "darken", "lighten",
# "color.dodge", "color.burn", "hard.light", "soft.light", "difference",
# "exclusion", "clear", "source", "over", "in", "out", "atop", "dest",
# "dest.over", "dest.in", "dest.out", "dest.atop", "xor", "add", or "saturate",
# not "hard-light".






V1_V2_contig_est_V3_completion_dates %>%
  group_by(time) %>%
  skim()

tapply(V1_V2_contig_est_V3_completion_dates$estV3, V1_V2_contig_est_V3_completion_dates$time, summary)



# Export data -------------------------------------------------------------
# write_csv(data_wide_contiguous, "P50_PAXgene_and_EDTA_inventory_wide_format.csv")
# write_csv(summary_contig_and_total, "P50_PAXgene_and_EDTA_inventory_contiguity_summary.csv")