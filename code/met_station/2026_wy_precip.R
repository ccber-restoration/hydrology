# =============================================================================
# Name:           2026_wy_precip.R
# Description:    summarizes rainfall data from the COPR weather station for the 2026 water year

# Author(s):      Francis Joyce

# Inputs:         csv in data/NOAA_weather_station        
# Outputs:        daily rainfall figure, summaries for text     
# 
# Notes:         # This script is a modified version of 2025_wy_precip.R
#                 
# =============================================================================

library(tidyverse)
library(janitor)
library(cowplot)
library(ggrepel)
library(scales)


source("code/met_station/function_assign_water_years.R")

# read in NOAA daily summaries from 2008-08-14 through 2025-12-06
daily_summaries <- read_csv(file = "data/NOAA_weather_station/NOAA_daily_summaries_USW00053152_full_2026-09-05.csv") %>% 
  clean_names() %>% 
  #create columns for month and year
  mutate(year = year(date),
         month = month(date),
         day = day(date),
         #create column for "day of water year"
         dolwy = dolwy(date)) %>% 
  #create column for wateryear
  mutate(wy = case_when(
    month >= 9 ~ year + 1,
    .default = year
  ))

# create data frame for 2026 water year
water_year_2026 <- daily_summaries %>% 
  filter(date > "2025-08-31" & date < "2026-09-01") %>% 
  mutate(cumulative_prcp = cumsum(prcp))

# check for missing dates 
start_date <- as.Date("2025-09-01")
end_date <- as.Date("2026-08-31")
all_expected_dates <- seq(from = start_date, to = end_date, by = "day")

missing_date <- setdiff(all_expected_dates, water_year_2026$date)

as.Date(missing_date)

# how many days with more than 0.1 inch of precip
rainy_days <- water_year_2026 %>% 
  filter(prcp >= 0.1)

# [] days with more than 0.1 inch of rain

very_wet_days <- water_year_2026 %>% 
  filter(prcp >= 1)

nrow(very_wet_days)
#  days with more than 1 inch of rain

# check single rainiest day
water_year_2026 |> 
  slice_max(prcp)

# total precip (inches)
sum(water_year_2026$prcp)

# total rainfall for water year = [22.14] inches

# make daily rainfall figure
fig_precip <- ggplot(data = water_year_2026, aes(x = date, y = prcp)) +
  geom_col(color = "darkblue") +
  ylab("Daily rainfall (in)") +
  xlab("Date") +
  scale_x_date(breaks = "1 months", 
               date_labels = "%b", 
               expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0),
                     limits = function(x) range(breaks_extended()(x)), # round axis up limit to the next break
                     breaks = scales::breaks_width(0.5)) +
  theme_cowplot()

fig_precip

ggsave(fig_precip, 
       filename = paste0("figures/rainfall/year_9_report/2025_2026_wy_daily_precip_",
                         format(Sys.time(), "%Y-%m-%d"),
                         ".png"),
       width = 6,
       height = 4.5,
       units = "in",
       bg = "white"
)
