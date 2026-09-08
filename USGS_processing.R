
# =============================================================================
# USGS_uv_read_and_bind.R
#
# Purpose:
#   Read all site-level Parquet files from a folder and combine them by rows
#   into a single sub-daily time-series dataset.
#
# Expected columns:
#   site_no
#   dateTime
#   Flow_Inst
#   DO_Inst
#   Wtemp_Inst
# =============================================================================


# -----------------------------------------------------------------------------
# 1. Load packages
# -----------------------------------------------------------------------------

library(arrow)
library(dplyr)
library(purrr)


# -----------------------------------------------------------------------------
# 2. Specify the folder containing the Parquet files
# -----------------------------------------------------------------------------

# Use the relative path below when uv_data_by_site is inside the current
# R working directory.

UV_DATA_DIR <- "/Users/kellyloria/Documents/DRI/Stream_WQ_predictions/data/uv_data_by_site/"

# Display the full path R will use
normalizePath(
  UV_DATA_DIR,
  mustWork = FALSE
)


# -----------------------------------------------------------------------------
# 3. Find all Parquet files
# -----------------------------------------------------------------------------

parquet_files <- list.files(
  path = UV_DATA_DIR,
  pattern = "\\.parquet$",
  full.names = TRUE
)


if (length(parquet_files) == 0) {
  stop(
    "No Parquet files were found in: ",
    normalizePath(UV_DATA_DIR, mustWork = FALSE)
  )
}


message(
  "Number of Parquet files found: ",
  length(parquet_files)
)


print(
  head(parquet_files)
)


# -----------------------------------------------------------------------------
# 4. Read each Parquet file and bind all rows
# -----------------------------------------------------------------------------

# map_dfr() reads each file and binds the resulting data frames by rows.

uv_all <- parquet_files %>%
  set_names(basename(.)) %>%
  map_dfr(
    function(file_path) {
      
      message(
        "Reading: ",
        basename(file_path)
      )
      
      read_parquet(
        file_path
      )
    },
    .id = "source_file"
  )


# -----------------------------------------------------------------------------
# 5. Standardize and arrange the combined time series
# -----------------------------------------------------------------------------

uv_all <- uv_all %>%
  mutate(
    site_no = as.character(site_no),
    
    dateTime = as.POSIXct(
      dateTime,
      tz = "UTC"
    )
  ) %>%
  arrange(
    site_no,
    dateTime
  )


# -----------------------------------------------------------------------------
# 6. Review the combined dataset
# -----------------------------------------------------------------------------

print(
  uv_all
)


glimpse(
  uv_all
)


message(
  "Total rows: ",
  format(
    nrow(uv_all),
    big.mark = ","
  )
)


message(
  "Total sites: ",
  n_distinct(uv_all$site_no)
)


message(
  "First observation: ",
  min(
    uv_all$dateTime,
    na.rm = TRUE
  )
)


message(
  "Last observation: ",
  max(
    uv_all$dateTime,
    na.rm = TRUE
  )
)


# -----------------------------------------------------------------------------
# 7. Optional: remove the source-file column
# -----------------------------------------------------------------------------

# The source_file column identifies the Parquet file from which each row came.
# Remove it if it is not needed.

# uv_all <- uv_all %>%
#   select(-source_file)


# -----------------------------------------------------------------------------
# 8. Optional: save the combined time-series dataset
# -----------------------------------------------------------------------------

# Saving as Parquet is much more efficient than saving a very large CSV.

# write_rds(
#   uv_all,
#   "USGS_uv_all_sites.rds"
# )


# A CSV can be created, but it may be very large and slow to read and write.

# readr::write_csv(
#   uv_all,
#   "USGS_uv_all_sites.csv"
# )

unique(uv_all$site_no)


# -----------------------------------------------------------------------------
# 9. WQ daily statistics 
# -----------------------------------------------------------------------------

## 1. get mean daily daily DO, Temp, and flow for each site
## 2. get cumulative DO, temperature, and flow from solar noon at each site

## large data-set 69 million rows...


# -----------------------------------------------------------------------------
# 9. WQ daily statistics
# Standardize all sites to 30-minute intervals before calculating daily metrics
# -----------------------------------------------------------------------------

library(data.table)
library(lubridate)

# Convert to data.table without making a full copy
setDT(uv_all)

# Make sure site_no is character
uv_all[, site_no := as.character(site_no)]


# -----------------------------------------------------------------------------
# 9.1 Round observations to nearest 30-minute interval
# -----------------------------------------------------------------------------

# Round each timestamp to the nearest 30 minutes
uv_all[, datetime_30min := round_date(dateTime, unit = "30 minutes")]


# -----------------------------------------------------------------------------
# 9.2 Collapse observations within each 30-minute interval
# -----------------------------------------------------------------------------
#
# This is important for sites originally reporting every 5 or 15 minutes.
# Multiple observations that round into the same 30-minute interval are
# averaged so that every site ultimately has no more than 48 observations/day.
#

safe_mean <- function(x) {
  if (all(is.na(x))) {
    NA_real_
  } else {
    mean(x, na.rm = TRUE)
  }
}

uv_30min <- uv_all[
  ,
  .(
    Flow_Inst  = safe_mean(Flow_Inst),
    DO_Inst    = safe_mean(DO_Inst),
    Wtemp_Inst = safe_mean(Wtemp_Inst)
  ),
  by = .(site_no, datetime_30min)
]


# Add date after rounding
uv_30min[, date := as.Date(datetime_30min)]


# -----------------------------------------------------------------------------
# 9.3 Check standardized sampling
# -----------------------------------------------------------------------------

# Number of 30-minute intervals represented each day
sampling_check <- uv_30min[
  ,
  .(
    n_intervals = uniqueN(datetime_30min)
  ),
  by = .(site_no, date)
]

summary(sampling_check$n_intervals)

# A completely sampled 30-minute day should contain 48 observations.


# -----------------------------------------------------------------------------
# 9.4 Daily mean and variability
# -----------------------------------------------------------------------------

uv_daily <- uv_30min[
  ,
  .(
    # Total 30-minute intervals represented
    n_obs = .N,
    
    # -------------------------------------------------------------------------
    # Dissolved oxygen
    # -------------------------------------------------------------------------
    
    n_DO = sum(!is.na(DO_Inst)),
    
    mean_DO = if (all(is.na(DO_Inst))) {
      NA_real_
    } else {
      mean(DO_Inst, na.rm = TRUE)
    },
    
    sd_DO = if (sum(!is.na(DO_Inst)) < 2) {
      NA_real_
    } else {
      sd(DO_Inst, na.rm = TRUE)
    },
    
    var_DO = if (sum(!is.na(DO_Inst)) < 2) {
      NA_real_
    } else {
      var(DO_Inst, na.rm = TRUE)
    },
    
    
    # -------------------------------------------------------------------------
    # Water temperature
    # -------------------------------------------------------------------------
    
    n_temp = sum(!is.na(Wtemp_Inst)),
    
    mean_temp = if (all(is.na(Wtemp_Inst))) {
      NA_real_
    } else {
      mean(Wtemp_Inst, na.rm = TRUE)
    },
    
    sd_temp = if (sum(!is.na(Wtemp_Inst)) < 2) {
      NA_real_
    } else {
      sd(Wtemp_Inst, na.rm = TRUE)
    },
    
    var_temp = if (sum(!is.na(Wtemp_Inst)) < 2) {
      NA_real_
    } else {
      var(Wtemp_Inst, na.rm = TRUE)
    },
    
    
    # -------------------------------------------------------------------------
    # Streamflow
    # -------------------------------------------------------------------------
    
    n_flow = sum(!is.na(Flow_Inst)),
    
    mean_flow = if (all(is.na(Flow_Inst))) {
      NA_real_
    } else {
      mean(Flow_Inst, na.rm = TRUE)
    },
    
    sd_flow = if (sum(!is.na(Flow_Inst)) < 2) {
      NA_real_
    } else {
      sd(Flow_Inst, na.rm = TRUE)
    },
    
    var_flow = if (sum(!is.na(Flow_Inst)) < 2) {
      NA_real_
    } else {
      var(Flow_Inst, na.rm = TRUE)
    }
  ),
  by = .(site_no, date)
]


# -----------------------------------------------------------------------------
# 9.5 Calculate daily completeness
# -----------------------------------------------------------------------------

# Expected number of observations at 30-minute intervals:
expected_per_day <- 48

uv_daily[
  ,
  `:=`(
    completeness_DO   = n_DO   / expected_per_day,
    completeness_temp = n_temp / expected_per_day,
    completeness_flow = n_flow / expected_per_day
  )
]


# Limit completeness to 1 in case rounding/time-zone effects create >48
uv_daily[
  ,
  `:=`(
    completeness_DO   = pmin(completeness_DO, 1),
    completeness_temp = pmin(completeness_temp, 1),
    completeness_flow = pmin(completeness_flow, 1)
  )
]


# -----------------------------------------------------------------------------
# 9.6 Define a "clean" day
# -----------------------------------------------------------------------------

# At least 90% of a 30-minute day
#
# 48 * 0.90 = 43.2
#
# Therefore, at least 44 non-missing observations are required.

min_obs_day <- ceiling(expected_per_day * 0.90)

min_obs_day
# 44


uv_daily[
  ,
  clean_DO :=
    n_DO >= min_obs_day
]

uv_daily[
  ,
  clean_temp :=
    n_temp >= min_obs_day
]

uv_daily[
  ,
  clean_flow :=
    n_flow >= min_obs_day
]


# Require all three variables
uv_daily[
  ,
  clean_day :=
    clean_DO &
    clean_temp &
    clean_flow
]


# -----------------------------------------------------------------------------
# 9.7 Examine daily completeness
# -----------------------------------------------------------------------------

uv_daily[
  ,
  .(
    total_days = .N,
    
    clean_DO_days   = sum(clean_DO),
    clean_temp_days = sum(clean_temp),
    clean_flow_days = sum(clean_flow),
    
    clean_all_days = sum(clean_day)
  ),
  by = site_no
][order(-clean_all_days)]


# -----------------------------------------------------------------------------
# 9.8 Keep sites with at least 360 clean days
# -----------------------------------------------------------------------------

site_day_counts <- uv_daily[
  clean_day == TRUE,
  .(
    n_clean_days = uniqueN(date),
    
    first_clean_date = min(date),
    last_clean_date  = max(date)
  ),
  by = site_no
]


# Sites with >= 360 clean days
sites_360 <- site_day_counts[
  n_clean_days >= 360
]


# Number of retained sites
nrow(sites_360)


# Inspect retained sites
sites_360[
  order(-n_clean_days)
]


# -----------------------------------------------------------------------------
# 9.9 Create final daily modeling dataset
# -----------------------------------------------------------------------------

uv_daily_360 <- uv_daily[
  site_no %in% sites_360$site_no &
    clean_day == TRUE
]


# Check final dataset
uv_daily_360[
  ,
  .(
    n_days = uniqueN(date),
    first_date = min(date),
    last_date = max(date),
    
    mean_DO_completeness =
      mean(completeness_DO),
    
    mean_temp_completeness =
      mean(completeness_temp),
    
    mean_flow_completeness =
      mean(completeness_flow)
  ),
  by = site_no
][order(-n_days)]


# =============================================================================
# Example plots
# =============================================================================
library(ggplot2)
library(tidyverse)
library(lubridate)

fire_date <- as.Date("2020-08-16")

uv_fire <- uv_daily_360 %>%
  filter(
    site_no == "14181500",
    date >= as.Date("2019-08-17")
  ) %>%
  mutate(
    # Shift date by 4 months + 16 days so that
    # Aug 17 becomes the start of a new "year"
    fire_year = if_else(
      month(date) > 8 | (month(date) == 8 & day(date) >= 17),
      year(date),
      year(date) - 1
    ),
    
    fire_year = factor(fire_year)
  )

uv_fire %>%
  group_by(fire_year) %>%
  summarise(
    start_date = min(date),
    end_date = max(date),
    n_days = n_distinct(date),
    .groups = "drop"
  )

####

p_do <- uv_daily_360 %>%
  filter(site_no==14181500 & date> as.Date("2019-08-16")) %>%
  ggplot(
    aes(
      x = date,
      y = mean_DO)) +
  geom_line(
    color = "forestgreen",
    linewidth = 0.8,
    alpha = 0.9) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8) +
  labs(
    x = "site no = 14181500",
    y = expression("Mean DO (mg L"^{-1}*")")) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none")
p_do

###

p_do_box <- uv_fire %>%
  filter(fire_year != "2024")%>%
  ggplot(
    aes(
      x = fire_year,
      y = mean_DO
    )
  ) +
  geom_boxplot(fill = "forestgreen") +
  labs(
    x =NULL,
    y =NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank()
  )

p_do_box


p_do_var <- uv_daily_360 %>%
  filter(site_no==14181500 & date> as.Date("2019-08-16")) %>%
  ggplot(
    aes(
      x = date,
      y = var_DO)) +
  geom_line(
    color = "forestgreen",
    linewidth = 0.8,
    alpha = 0.9) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8) +
  labs(
    x = "site no = 14181500",
    y = expression("var in DO (mg L"^{-1}*")")) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none")

p_do_var


p_do_box2 <- uv_fire %>%
  filter(fire_year != "2024")%>%
  ggplot(
    aes(
      x = fire_year,
      y = log(var_DO)
    )
  ) +
geom_boxplot(fill = "forestgreen") +
  labs(
    x =NULL,
    y =NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank()
  )

p_do_box2



###
p_temp <- uv_daily_360 %>%
  filter(site_no==14181500 & date> as.Date("2019-08-16")) %>%
  ggplot(
    aes(
      x = date,
      y = mean_temp)) +
  geom_line(
    color = "orange",
    linewidth = 0.8,
    alpha = 0.9) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8) +
  labs(
    x = "site no = 14181500",
    y = expression("Mean temp ("^{degree}*"C)")) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none")
p_temp


p_temp_box <- uv_fire %>%
  filter(fire_year != "2024")%>%
  ggplot(
    aes(
      x = fire_year,
      y = mean_temp
    )
  ) +
  labs(
    x =NULL,
    y =NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank()
  )

p_temp_box



###

p_temp_var <- uv_daily_360 %>%
  filter(site_no==14181500 & date> as.Date("2019-08-16")) %>%
  ggplot(
    aes(
      x = date,
      y = var_temp)) +
  geom_line(
    color = "orange",
    linewidth = 0.8,
    alpha = 0.9) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8) +
  labs(
    x = "site no = 14181500",
    y = expression("var in temp ("^{degree}*"C)")) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none")

p_temp_var


p_temp_box <- uv_fire %>%
  filter(fire_year != "2024")%>%
  ggplot(
    aes(
      x = fire_year,
      y = mean_temp
    )
  ) +
  geom_boxplot(fill = "orange") +
  labs(
    x =NULL,
    y =NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank()
  )

p_temp_box



###

p_temp_var <- uv_daily_360 %>%
  filter(site_no==14181500 & date> as.Date("2019-08-16")) %>%
  ggplot(
    aes(
      x = date,
      y = var_temp)) +
  geom_line(
    color = "orange",
    linewidth = 0.8,
    alpha = 0.9) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8) +
  labs(
    x = "site no = 14181500",
    y = expression("var in temp ("^{degree}*"C)")) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none")

p_temp_var



p_temp_box2 <- uv_fire %>%
  filter(fire_year != "2024")%>%
  ggplot(
    aes(
      x = fire_year,
      y = log(var_temp)
    )
  ) +
  geom_boxplot(fill = "orange") +
  labs(
    x =NULL,
    y =NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank()
  )
p_temp_box2


###

###
p_flow <- uv_daily_360 %>%
  filter(site_no==14181500 & date> as.Date("2019-08-16")) %>%
  ggplot(
    aes(
      x = date,
      y = mean_flow)) +
  geom_line(
    color = "steelblue",
    linewidth = 0.8,
    alpha = 0.9) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8) +
  labs(
    x = "site no = 14181500",
    y = expression("Mean flow (m"^{3}*"s"^{-1}*")")) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none")
p_flow


p_flow_box <- uv_fire %>%
  filter(fire_year != "2024")%>%
  ggplot(
    aes(
      x = fire_year,
      y = mean_flow
    )
  ) +
  geom_boxplot(fill = "steelblue") +
  labs(
    x =NULL,
    y =NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank()
  )

p_flow_box


###

p_flow_var <- uv_daily_360 %>%
  filter(site_no==14181500 & date> as.Date("2019-08-16")) %>%
  ggplot(
    aes(
      x = date,
      y = var_flow)) +
  geom_line(
    color = "steelblue",
    linewidth = 0.8,
    alpha = 0.9) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8) +
  labs(
    x = "site no = 14181500",
    y = expression("var flow (m"^{3}*"s"^{-1}*")")) +
    theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none")

p_flow_var




p_flow_box2 <- uv_fire %>%
  filter(fire_year != "2024")%>%
  ggplot(
    aes(
      x = fire_year,
      y = log(var_flow)
    )
  ) +
  geom_boxplot(fill = "steelblue") +
  
  labs(
    x =NULL,
    y =NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank()
  )

p_flow_box2

###
# DO mean
p_do
p_do_box

# DO variance
p_do_var
p_do_box2

# Temperature mean
p_temp
p_temp_box

# Temperature variance
p_temp_var
p_temp_box2

# Flow mean
p_flow
p_flow_box

# Flow variance
p_flow_var
p_flow_box2



library(patchwork)
library(patchwork)

row1 <- p_do | p_do_box +
  plot_layout(widths = c(6, 1))

row2 <- p_do_var | p_do_box2 +
  plot_layout(widths = c(6, 1))

row3 <- p_temp | p_temp_box +
  plot_layout(widths = c(6, 1))

row4 <- p_temp_var | p_temp_box2 +
  plot_layout(widths = c(6, 1))

row5 <- p_flow | p_flow_box +
  plot_layout(widths = c(6, 1))

row6 <- p_flow_var | p_flow_box2 +
  plot_layout(widths = c(6, 1))

p_all <- row1 / row2 / row3 / row4 / row5 / row6

p_all

p_all
# =============================================================================
# Save code:
# =============================================================================


# ggsave(
#   filename = "USGS_14181500_daily_postfire_param.png",
#   plot = p_all,
#   width = 10,
#   height = 12,
#   dpi = 400,
#   bg = "white"
# )



# readr::write_csv(
#   uv_daily_360,
#   "USGS_agg_daily_param.csv"
# )


library(dataRetrieval)
library(dplyr)
library(purrr)
library(lubridate)
### 
site_sum_ <- read.csv("/Users/kellyloria/Documents/DRI/Stream_WQ_predictions/data/USGS_agg_daily_param.csv")

unique_sites <- site_sum_ %>%
  distinct(site_no) %>%
  mutate(
    # Restore standard 8-digit USGS site number
    site_no = sprintf("%08d", as.integer(site_no))
  ) %>%
  pull(site_no)

length(unique_sites)
head(unique_sites)


site_record_summary <- site_sum_ %>%
  mutate(
    site_no = sprintf("%08d", as.integer(site_no)),
    date = as.Date(date)
  ) %>%
  filter(clean_day == TRUE) %>%
  group_by(site_no) %>%
  summarise(
    clean_start = min(date, na.rm = TRUE),
    clean_end   = max(date, na.rm = TRUE),
    n_clean_days = n(),
    .groups = "drop"
  )

site_record_summary


# -----------------------------------------------------------------------------
# 2. Query USGS metadata
# -----------------------------------------------------------------------------

CHUNK_SIZE <- 50

site_chunks <- split(
  unique_sites,
  ceiling(seq_along(unique_sites) / CHUNK_SIZE)
)

fetch_site_meta <- function(sites) {
  
  message(
    "Fetching metadata for ",
    length(sites),
    " sites..."
  )
  
  tryCatch(
    whatNWISsites(
      siteNumber = sites
    ),
    error = function(e) {
      message("  [WARN] metadata request failed: ", e$message)
      NULL
    }
  )
}

site_meta_raw <- map_dfr(
  site_chunks,
  fetch_site_meta
)

nrow(site_meta_raw)
names(site_meta_raw)

site_meta <- site_meta_raw %>%
  distinct(site_no, .keep_all = TRUE) %>%
  transmute(
    site_no   = site_no,
    site_name = station_nm,
    state_cd  = state_cd,
    lat       = dec_lat_va,
    lon       = dec_long_va
  )


site_meta_summary <- site_record_summary %>%
  left_join(
    site_meta,
    by = "site_no"
  ) %>%
  select(
    site_no,
    site_name,
    state_cd,
    lat,
    lon,
    clean_start,
    clean_end,
    n_clean_days
  )

site_meta_summary










#########################
readr::write_csv(
  site_meta_summary,
  "Final_stream_sites.csv"
)




