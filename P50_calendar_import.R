# Set the working directory of this file first!!
# Skip all the auth & download section if you already have the "events_raw.RDS"
# R data object. Just load that!

# Setup -------------------------------------------------------------------

library(dplyr)
library(tidyr)
library(lubridate)
library(jsonlite)
library(httr)
library(httr2)
library(gargle)
library(purrr)
library(here)
library(stringr)
library(httpuv)
library(readr)

# # Some thoughts
# 
# OK, so easiest way to do this would be andrie's gcalendr package,
# but the OAuth token is busted in that and the project seems dead.
#
# Next easiest would be accessing the calendar using the secret iCal link,
# but only the owner can access that. I might ask for that later.

# Following that, best options seems to be using a REST API??
# I have never used this before so I have no idea what I'm doing, but
# I'm going to give it a shot.
# 

# Authenticate ----

scopes <- "https://www.googleapis.com/auth/calendar.readonly"

# Move the OAuth Client ID to somewhere more secure
# Unless it doesn't need to be??
client <- gargle_oauth_client_from_json(
  path = readLines("client_secret_744708885700-m474vag99m6sc777imiofsslmh4ueoqr.apps.googleusercontent.com.json"),
  name = "RStudio"
)

token <- credentials_user_oauth2(
  scopes = scopes,
  client = client,
  package = "RStudio"
)



# Get calendar data -------------------------------------------------------


# Get list of calenders
calendar_list_res <- GET(
  url = "https://www.googleapis.com/calendar/v3/users/me/calendarList",
  config(token = token),
  query = list(
    maxResults = 250,
    showHidden = TRUE
  )
)

stop_for_status(calendar_list_res)

calendar_list_json <- content(calendar_list_res, as = "text", encoding = "UTF-8") |>
  fromJSON(flatten = TRUE)

calendars <- as_tibble(calendar_list_json$items) |>
  select(
    id,
    summary,
    description,
    accessRole,
    primary,
    selected,
    timeZone
  )

calendars


calendars |>
  arrange(summary) |>
  select(summary, id, accessRole, timeZone)



# Pull events from Shalev lab calender
# 8r70j7ln6gp38783a4h1imprrg@group.calendar.google.com


# Get shalev lab calender ID
calendar_id <- calendars |>
  filter(summary == "Shalev Lab ") |>
  pull(id)



# Helper function to pull all calendar events
get_calendar_events_all <- function(
    calendar_id,
    token,
    time_min,
    time_max,
    time_zone = "America/New_York",
    max_results = 2500
) {
  encoded_calendar_id <- URLencode(calendar_id, reserved = TRUE)
  
  url <- paste0(
    "https://www.googleapis.com/calendar/v3/calendars/",
    encoded_calendar_id,
    "/events"
  )
  
  all_items <- list()
  page_token <- NULL
  page <- 1
  
  repeat {
    message("Fetching page ", page)
    
    query <- list(
      timeMin = time_min,
      timeMax = time_max,
      timeZone = time_zone,
      singleEvents = TRUE,
      orderBy = "startTime",
      maxResults = max_results
    )
    
    if (!is.null(page_token)) {
      query$pageToken <- page_token
    }
    
    res <- GET(
      url = url,
      config(token = token),
      query = query
    )
    
    stop_for_status(res)
    
    dat <- content(res, as = "text", encoding = "UTF-8") |>
      fromJSON(flatten = TRUE)
    
    all_items[[page]] <- dat$items
    
    page_token <- dat$nextPageToken
    
    if (is.null(page_token)) {
      break
    }
    
    page <- page + 1
  }
  
  bind_rows(all_items)
}

# Use helper function and pull all calendar events
# from 2018 - 6 months past today
events_raw <- get_calendar_events_all(
  calendar_id = calendar_id,
  token = token,
  time_min = "2018-01-01T00:00:00-05:00",
  time_max = format(now() + months(6), "%Y-%m-%dT%H:%M:%S%z")
)

# Pull events from current date to three months out
# Unused for now
# events_future <- get_calendar_events_all(
#   calendar_id = calendar_id,
#   token = token,
#   time_min = format(now(), "%Y-%m-%dT%H:%M:%S%z"),
#   time_max = format(now() + months(3), "%Y-%m-%dT%H:%M:%S%z")
# )

saveRDS(events_raw, "events_raw.RDS")
# saveRDS(events_future, "events_future.RDS")

# Eventually, should also incorporate a function to find where cached calender ends,
# pull data ONLY past that, and merge it in.
# And maybe just verify the last month or two of cached data was the same?
# Just in case anything was changed or deleted recently.


# Notable dates:
# First V1: 2018-02-15
# First V1 with ID in title: 2021-03-19 (no V1 IDs before this. drop all)
# Last V1: 2024-03-27


# Wrangle calendar data ---------------------------------------------------


## Detect P50 visits and format ------------------------------------------

# Select needed column, filter to P50 participants
P50_calendar_visits_all <- events_raw %>% select(summary, start.dateTime) %>%
  filter(str_detect(summary, "P50")) %>%
  mutate(start.dateTime = as_date(start.dateTime)) %>%
  rename(date = start.dateTime) %>%
  mutate(siblings = str_detect(summary, regex("sib", ignore_case = TRUE)),
         visits = str_match_all(summary, "(?i)\\bv[a-z]{0,6}\\s?#?\\s?(\\d+)\\b") %>% map(~ .x[,2]),
         participants = str_extract_all(summary, "\\b20\\d{4}\\b"),
         n_visits = lengths(visits),
         n_participants = lengths(participants)
         ) %>%
  unnest(c(participants, visits), keep_empty = TRUE) %>%
  rename(subjectID = participants) %>%
  mutate(visits = if_else(is.na(visits) & date <= as_date("2024-03-27"), "1", visits)) %>%
  rename(visit = visits) %>%
  mutate(status = case_when(
    !is.na(date) & date <= today() ~ "COMPLETED",
    !is.na(date) & date > today() ~ "FUTURE-SCHEDULED",
    TRUE ~ "Unknown"
  )) %>%
  mutate(subjectID = as.double(subjectID))


 # Drop invalid visits ---------------------------------------------------

# Drop calender entry for P50 203771 V2 on 2022-03-25
#
# Visit ended early due to child having sore throat, so unknown if samples were
# collected. Going to drop the entry so it doesn't make a duplicate visit,
# as the kid came back on 2022-04-22 for their V2.
P50_calendar_visits_all <- P50_calendar_visits_all %>%
  filter_out(subjectID == 203771 &
               visit == 2 &
               date == as_date("2022-03-25")
             )
  
    

# Drop visits without a valid subject ID
#
# This ends up dropping most V1s, as early V1s were entered on the calendar
# without a subject ID. Ex. "P50 Participant"
#
# Since V1 is complete, for future sample planning, just use a sample inventory
# to determine what kids had a visit or gave blood.
#
# FreezerWorks data of urine samples  can be used as a proxy for
# visit completion, as it is almost always provided.
# My scanned McGill EDTA inventory can be used to determine if a blood sample
# was provided.
#
P50_calendar_visits <- P50_calendar_visits_all %>%
  drop_na(subjectID) %>%
  select(subjectID, visit, date, status) %>%
  arrange(date, subjectID)


# Export data -------------------------------------------------------------

# Save file
write_csv(P50_calendar_visits, "P50_calendar_visits.csv")
saveRDS(P50_calendar_visits, "P50_calendar_visits.RDS")
  
# Now we need regex out VISIT #, PARTICIAPNT(s), and flag if SIBS
# For visit: match case-insensitive VX, Visit X, VisitX, Visit #X, Visit#X,
#            Flag visits that don't match any pattern, then:
#            Assume prior to end of V1 visits [get date!] that no visit # indicated = visit 1
#            Flag visits with no visit # PAST the V1 cutoff separately
# For Participants: Find all 6-digit strings of numbers separated by at least one non-number
#                   This should catch sibs, and store them in a vector/list
#                   Probably unvectorize sibs and split them into separate entries with the same date
# For Sibs: Technically, particiapnts should catch this, just flag if we find more than 1 six-digit numeric string