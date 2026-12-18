# ~~~~~~~~~~~~~~~~~~~~~~~~~~----
# Name:           01_summarize_weather.R
# Description:    summarizes rainfall data from the Coal Oil Point Reserve NOAA weather station

# Author(s):      Francis Joyce

# Inputs: csv in data/NOAA_weather_station        
# Outputs:        figures of cumulative annual rainfall        
# 
# Notes:         This script is intended to summarize all years, not a single year 
# ~~~~~~~~~~~~~~~~~~~~~~~~~~----                 

# 0. Setup ----
library(tidyverse)
library(janitor)
library(cowplot)
library(ggrepel)
library(scales)
library(plotly)

# define function for calculating "day of water year"
# (from here: https://stackoverflow.com/questions/55525965/is-there-a-r-function-to-calculate-day-of-water-year)
dowy = function(x, start.month = 10L){
  start.yr = year(x) - (month(x) < start.month)
  start.date = make_date(start.yr, start.month, 1L)
  as.integer(x - start.date + 1L)
}


# test function
dowy(as.Date("2025-09-30"))

# define function for day of local water year (starting in September; dolwy)
dolwy = function(x, start.month = 9L){
  start.yr = year(x) - (month(x) < start.month)
  start.date = make_date(start.yr, start.month, 1L)
  as.integer(x - start.date + 1L)
}

# test function
dolwy(as.Date("2025-09-30"))

# set path to most recent full download of daily rainfall data
path_daily_rain <- "data/NOAA_weather_station/NOAA_daily_summaries_USW00053152_full_2026-09-05.csv"

# 1. read in NOAA daily summaries ----
daily_rain <- read_csv(file = path_daily_rain)

# add some additional columns
daily_rain_formatted <- daily_rain |> 
  clean_names() |> 
  # add new date columns
  # create additional date columns
  mutate(year = year(date),
         month = month(date),
         day = day(date),
         # create column for "day of water year"
         dowy = dowy(date),
         dolwy = dolwy(date)) |>  
  # create column for water year (standard definition)
  mutate(wy = case_when(
    month >= 10 ~ year + 1,
    .default = year
  ),
  # column for local water year
  lwy = case_when(
    month >= 9 ~ year + 1,
    .default = year
  ) )


# ~~~~~~~~~~~~~~~~~~~~~~~~~~----

# 2. prep data for cumulative rainfall plots ----

# create data frames with cumulative annual rainfall by (local water) year

##  all available years from weather station (pre-dating NCOS) ----
ytd_all_time <- daily_rain_formatted |> 
  group_by(lwy, .drop = FALSE) |> 
  mutate(cumulative_rain = cumsum(prcp)) |>  
  ungroup() %>%
  # create column with "year" label that will be plotted on last day of wy, including the total for the year
  mutate(year_label = case_when(
    month == 8 & day == 31 ~ paste0(year, " (", round(cumulative_rain, 1), ")")
  )) |>  
  # filter out 2008 since that was a partial year, missed rainy season
  filter(wy > 2008)

## all available years after 2018 ----
ytd <- ytd_all_time |> 
  filter(wy >= 2018)

## Monitoring report subsets ----

# filter to years 1-8 (wy 2018-2025) for year 8 monitoring report
ytd_y8_report <- ytd |>  
  # filter to 2025 water year as final year
  filter(lwy < 2026)

# create subset for year 9
ytd_y9_report <- ytd |> 
  # filter to 2026 water year as final year
  filter(lwy < 2027)

# create data frame of dates for first day in each month to use as tick marks & labels. 
# Note that 2016 is a leap year.
tickmarks <- date(
  c(
    "2016-09-01",
    "2015-10-01",
    "2015-11-01",
    "2015-12-01",
    "2016-01-01",
    "2016-02-01",
    "2016-03-01",
    "2016-04-01",
    "2016-05-01",
    "2016-06-01",
    "2016-07-01",
    "2016-08-01"
  )
)

# extract day of year (doy) using yday and also extract month for tick mark labels
dolwy <- tibble(mon = month(tickmarks, label = T),
                dolwy = dolwy(as.Date(tickmarks)))
