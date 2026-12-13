# R/page_setup.R
# Shared setup for every page of the website: loads the processed data and
# works out the numbers quoted in the text. Each page runs source() on this.

library(tidyverse)
library(here)

whales <- readRDS(here("data", "processed", "whales.rds"))
effort <- readRDS(here("data", "processed", "effort_by_year.rds"))
story  <- readRDS(here("data", "processed", "story_data.rds"))

# Last complete calendar year in the data. Taken from the data rather than
# today's date, so re-rendering in a new year does not treat a partial year
# (the download ran in November 2026) as complete.
last_date <- max(as.Date(whales$date), na.rm = TRUE)
last_full_year <- as.integer(format(last_date, "%Y")) - (format(last_date, "%m-%d") != "12-31")
fmt <- function(x) format(round(x), big.mark = ",")

# Watchers and humpbacks, growth since 2015
inat <- effort$inat_effort
watchers_x <- with(inat, inat_records[year == last_full_year] / inat_records[year == 2015])
hump <- effort$ratio
humpback_x <- with(hump, `Humpback whale`[year == last_full_year] / `Humpback whale`[year == 2015])

# Humpback sightings per orca sighting (Happywhale and iNaturalist)
ratio_recent <- hump |> filter(year >= 2015, year <= last_full_year) |> pull(humpbacks_per_orca)
ratio_low  <- round(min(ratio_recent))
ratio_high <- round(max(ratio_recent))
ratio_2010 <- hump$humpbacks_per_orca[hump$year == 2010]

# Humpbacks per 1,000 iNaturalist observations
rate <- effort$effort |> filter(common == "Humpback whale")
rate_2015 <- rate$per_1000_observations[rate$year == 2015]
rate_recent <- mean(rate$per_1000_observations[rate$year %in% (last_full_year - 1):last_full_year])

# The same rate without the most active iNaturalist observer
hbo <- effort$humpback_by_observer
recent_years <- (last_full_year - 1):last_full_year
rate_recent_excl <- mean(hbo$per_1000_excl[hbo$year %in% recent_years])
top_share_recent <- with(filter(hbo, year %in% recent_years),
                         sum(humpback_all - humpback_excl) / sum(humpback_all))
top_share_words <- case_when(
  top_share_recent >= 0.6 ~ "about two thirds",
  top_share_recent >= 0.45 ~ "about half",
  TRUE ~ paste0("about ", round(100 * top_share_recent), "%")
)

# Calendar shares
cal <- story$calendar
share <- function(sp, months) round(100 * sum(cal$share[cal$common == sp & cal$month %in% months]))
grey_spring  <- share("Grey whale", 3:5)
hump_summer  <- share("Humpback whale", 6:10)

# Records downloaded before cleaning (quoted on the About the data page)
n_raw <- nrow(readRDS(here("data", "raw", "obis_whales_raw.rds")))
