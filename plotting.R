
# =============================================================================
# USGS_uv_mean_temp_do_map.R
#
# Purpose:
#   1. Read the aggregated USGS unit-value dataset
#   2. Calculate mean water temperature and dissolved oxygen by site
#   3. Join site coordinates
#   4. Map:
#        - Point color = mean water temperature
#        - Point size  = mean dissolved oxygen
# =============================================================================


# -----------------------------------------------------------------------------
# 1. Load packages
# -----------------------------------------------------------------------------

library(dplyr)
library(ggplot2)
library(maps)
library(readr)
library(viridis)


# -----------------------------------------------------------------------------
# 2. File paths
# -----------------------------------------------------------------------------

UV_RDS_FILE <- paste0(
  "/Users/kellyloria/Documents/DRI/Stream_WQ_predictions/data/USGS_uv_all_sites.rds"
)

# This CSV should contain:
# site_no, site_name, state_cd, lat, and lon
SITE_METADATA_FILE <- paste0(
  "/Users/kellyloria/Documents/DRI/Stream_WQ_predictions/data/site_meta/USGS_sites_eligible_for_download.csv"
)

OUTPUT_FILE <- paste0(
  "/Users/kellyloria/Documents/DRI/Stream_WQ_predictions/",
  "post-fire-stream-water-quality-ml/",
  "USGS_mean_temperature_DO_map.png"
)


# -----------------------------------------------------------------------------
# 3. Confirm that input files exist
# -----------------------------------------------------------------------------

if (!file.exists(UV_RDS_FILE)) {
  stop(
    "Aggregated UV data file was not found:\n",
    UV_RDS_FILE
  )
}

if (!file.exists(SITE_METADATA_FILE)) {
  stop(
    "Site metadata file was not found:\n",
    SITE_METADATA_FILE,
    "\n\nThe metadata file is needed to provide site latitude and longitude."
  )
}


# -----------------------------------------------------------------------------
# 4. Read aggregated unit-value data
# -----------------------------------------------------------------------------

uv_all <- readRDS(UV_RDS_FILE)

message(
  "Rows read from aggregated UV dataset: ",
  format(nrow(uv_all), big.mark = ",")
)

message(
  "Columns in aggregated UV dataset: ",
  paste(names(uv_all), collapse = ", ")
)


# -----------------------------------------------------------------------------
# 5. Check required water-quality columns
# -----------------------------------------------------------------------------

required_uv_columns <- c(
  "site_no",
  "Wtemp_Inst",
  "DO_Inst"
)

missing_uv_columns <- setdiff(
  required_uv_columns,
  names(uv_all)
)

if (length(missing_uv_columns) > 0) {
  stop(
    "The aggregated UV dataset is missing required columns: ",
    paste(missing_uv_columns, collapse = ", ")
  )
}


# -----------------------------------------------------------------------------
# 6. Calculate mean temperature and DO by site
# -----------------------------------------------------------------------------

site_water_quality <- uv_all %>%
  mutate(
    site_no = as.character(site_no),
    Wtemp_Inst = as.numeric(Wtemp_Inst),
    DO_Inst = as.numeric(DO_Inst)
  ) %>%
  group_by(site_no) %>%
  summarise(
    n_records = n(),
    
    n_temp = sum(
      !is.na(Wtemp_Inst)
    ),
    
    n_do = sum(
      !is.na(DO_Inst)
    ),
    
    mean_temp_c = if_else(
      n_temp > 0,
      mean(Wtemp_Inst, na.rm = TRUE),
      NA_real_
    ),
    
    sd_do_mg_l = if_else(
      n_do > 0,
      sd(DO_Inst, na.rm = TRUE),
      NA_real_
    ),
    
    .groups = "drop"
  )

message(
  "Sites summarized: ",
  nrow(site_water_quality)
)


# -----------------------------------------------------------------------------
# 7. Read site metadata
# -----------------------------------------------------------------------------

site_metadata <- read_csv(
  SITE_METADATA_FILE,
  col_types = cols(
    site_no = col_character(),
    .default = col_guess()
  ),
  show_col_types = FALSE
)

required_metadata_columns <- c(
  "site_no",
  "lat",
  "lon"
)

missing_metadata_columns <- setdiff(
  required_metadata_columns,
  names(site_metadata)
)

if (length(missing_metadata_columns) > 0) {
  stop(
    "The site metadata file is missing required columns: ",
    paste(missing_metadata_columns, collapse = ", ")
  )
}


# Keep one metadata row per site
site_metadata <- site_metadata %>%
  mutate(
    site_no = as.character(site_no)
  ) %>%
  distinct(
    site_no,
    .keep_all = TRUE
  )


# -----------------------------------------------------------------------------
# 8. Join site means to coordinates
# -----------------------------------------------------------------------------

map_sites <- site_water_quality %>%
  left_join(
    site_metadata,
    by = "site_no"
  ) %>%
  filter(
    !is.na(lon),
    !is.na(lat),
    !is.na(mean_temp_c),
    !is.na(sd_do_mg_l)
  )

message(
  "Sites available for mapping: ",
  nrow(map_sites)
)

if (nrow(map_sites) == 0) {
  stop(
    "No sites have coordinates plus non-missing mean temperature and DO."
  )
}


# -----------------------------------------------------------------------------
# 9. Create western-state background map
# -----------------------------------------------------------------------------

western_states <- c(
  "california",
  "washington",
  "oregon",
  "utah",
  "colorado",
  "idaho",
  "nevada",
  "arizona",
  "new mexico",
  "montana",
  "wyoming"
)

western_map <- map_data("state") %>%
  filter(
    region %in% western_states
  )


# -----------------------------------------------------------------------------
# 10. Create map
# -----------------------------------------------------------------------------

mean_temp_do_map <- ggplot() +
  
  geom_polygon(
    data = western_map,
    aes(
      x = long,
      y = lat,
      group = group
    ),
    fill = "grey95",
    color = "grey60",
    linewidth = 0.3
  ) +
  
  geom_point(
    data = map_sites,
    aes(
      x = lon,
      y = lat,
      color = mean_temp_c,
      size = sd_do_mg_l
    ),
    alpha = 0.8
  ) +
  
  scale_color_viridis_c(
    option = "plasma",
    direction = 1,
    name = expression(
      "Temp. (" * degree * "C)"
    )
  ) +
  
  scale_size_continuous(
    name = expression(
      "DO var. (mg L"^{-1} * ")"
    ),
    range = c(2, 8)
  ) +
  
  coord_fixed(
    ratio = 1.3,
    xlim = c(-125, -102),
    ylim = c(31, 50),
    expand = FALSE
  ) +
  
  theme_minimal() +
  
  theme(
    panel.grid = element_blank(),
    legend.position = "right"
  ) +
  
  labs(
    title = "Mean water temp. and DO at USGS gages",
    subtitle = paste0(
      "Point color represents mean temp.; ",
      "point size represents DO sd; n = ",
      nrow(map_sites),
      " sites"
    ),
    x = "Longitude",
    y = "Latitude"
  )


print(mean_temp_do_map)


# -----------------------------------------------------------------------------
# 11. Save map
# -----------------------------------------------------------------------------

ggsave(
  filename = "mean_temp_do_var_map.png",
  plot = mean_temp_do_map,
  width = 10,
  height = 7,
  dpi = 300
)

message(
  "Map saved to:\n",
  OUTPUT_FILE
)


# -----------------------------------------------------------------------------
# 12. Optional: save the site-level values used in the map
# -----------------------------------------------------------------------------

MAP_DATA_FILE <- paste0(
  "/Users/kellyloria/Documents/DRI/Stream_WQ_predictions/",
  "post-fire-stream-water-quality-ml/",
  "USGS_site_mean_temperature_DO.csv"
)

write_csv(
  map_sites,
  MAP_DATA_FILE
)

message(
  "Site-level map data saved to:\n",
  MAP_DATA_FILE
)



## ========================================
## ========================================
## ========================================
# site_r_DO <- sites%>%
#   filter(pct_do_present>5) %>%
#   filter(n_temp_present>5) %>%
#   filter(pct_flow_present>60)
# 
# dim(site_r_DO)
# 
# summary(site_r_DO)
# 
# hist(site_r_DO$n_do_present)
# 
# site_r <- sites%>%
#   filter(pct_do_present>0)


## ========================================
## ========================================
## ========================================
### subset for more realistic focal sites:


# do_sites <- unique(site_r_DO$site_no)

uv_all_DO <- uv_all %>%
  filter(site_no %in% do_sites)


site_water_quality <- uv_all_DO %>%
  mutate(
    site_no = as.character(site_no),
    Wtemp_Inst = as.numeric(Wtemp_Inst),
    DO_Inst = as.numeric(DO_Inst)
  ) %>%
  group_by(site_no) %>%
  summarise(
    n_records = n(),
    
    n_temp = sum(
      !is.na(Wtemp_Inst)
    ),
    
    n_do = sum(
      !is.na(DO_Inst)
    ),
    
    mean_temp_c = if_else(
      n_temp > 0,
      mean(Wtemp_Inst, na.rm = TRUE),
      NA_real_
    ),
    
    sd_do_mg_l = if_else(
      n_do > 0,
      sd(DO_Inst, na.rm = TRUE),
      NA_real_
    ),
    
    .groups = "drop"
  )

message(
  "Sites summarized: ",
  nrow(site_water_quality)
)


# -----------------------------------------------------------------------------
# 7. Read site metadata
# -----------------------------------------------------------------------------

site_metadata <- read_csv(
  SITE_METADATA_FILE,
  col_types = cols(
    site_no = col_character(),
    .default = col_guess()
  ),
  show_col_types = FALSE
)

required_metadata_columns <- c(
  "site_no",
  "lat",
  "lon"
)

missing_metadata_columns <- setdiff(
  required_metadata_columns,
  names(site_metadata)
)

if (length(missing_metadata_columns) > 0) {
  stop(
    "The site metadata file is missing required columns: ",
    paste(missing_metadata_columns, collapse = ", ")
  )
}


# Keep one metadata row per site
site_metadata <- site_metadata %>%
  mutate(
    site_no = as.character(site_no)
  ) %>%
  distinct(
    site_no,
    .keep_all = TRUE
  )


# -----------------------------------------------------------------------------
# 8. Join site means to coordinates
# -----------------------------------------------------------------------------

map_sites <- site_water_quality %>%
  left_join(
    site_metadata,
    by = "site_no"
  ) %>%
  filter(
    !is.na(lon),
    !is.na(lat),
    !is.na(mean_temp_c),
    !is.na(sd_do_mg_l)
  )

message(
  "Sites available for mapping: ",
  nrow(map_sites)
)

if (nrow(map_sites) == 0) {
  stop(
    "No sites have coordinates plus non-missing mean temperature and DO."
  )
}


# -----------------------------------------------------------------------------
# 9. Create western-state background map
# -----------------------------------------------------------------------------

western_states <- c(
  "california",
  "washington",
  "oregon",
  "utah",
  "colorado",
  "idaho",
  "nevada",
  "arizona",
  "new mexico",
  "montana",
  "wyoming"
)

western_map <- map_data("state") %>%
  filter(
    region %in% western_states
  )


# -----------------------------------------------------------------------------
# 10. Create map
# -----------------------------------------------------------------------------

mean_temp_do_map <- ggplot() +
  
  geom_polygon(
    data = western_map,
    aes(
      x = long,
      y = lat,
      group = group
    ),
    fill = "grey95",
    color = "grey60",
    linewidth = 0.3
  ) +
  
  geom_point(
    data = map_sites,
    aes(
      x = lon,
      y = lat,
      color = mean_temp_c,
      size = sd_do_mg_l
    ),
    alpha = 0.8
  ) +
  
  scale_color_viridis_c(
    option = "plasma",
    direction = 1,
    name = expression(
      "Temp. (" * degree * "C)"
    )
  ) +
  
  scale_size_continuous(
    name = expression(
      "DO var. (mg L"^{-1} * ")"
    ),
    range = c(2, 8)
  ) +
  
  coord_fixed(
    ratio = 1.3,
    xlim = c(-125, -102),
    ylim = c(31, 50),
    expand = FALSE
  ) +
  
  theme_minimal() +
  
  theme(
    panel.grid = element_blank(),
    legend.position = "right"
  ) +
  
  labs(
    title = "Mean water temp. and DO at USGS gages",
    subtitle = paste0(
      "Point color represents mean temp.; ",
      "point size represents DO sd; n = ",
      nrow(map_sites),
      " sites"
    ),
    x = "Longitude",
    y = "Latitude"
  )


print(mean_temp_do_map)


# -----------------------------------------------------------------------------
# 11. Save map
# -----------------------------------------------------------------------------

# ggsave(
#   filename = "mean_temp_do_var_map.png",
#   plot = mean_temp_do_map,
#   width = 10,
#   height = 7,
#   dpi = 300
# )

message(
  "Map saved to:\n",
  OUTPUT_FILE
)


# -----------------------------------------------------------------------------
# 12. Optional: save the site-level values used in the map
# -----------------------------------------------------------------------------

MAP_DATA_FILE <- paste0(
  "/Users/kellyloria/Documents/DRI/Stream_WQ_predictions/",
  "post-fire-stream-water-quality-ml/",
  "USGS_site_mean_temperature_DO.csv"
)

write_csv(
  map_sites,
  MAP_DATA_FILE
)

message(
  "Site-level map data saved to:\n",
  MAP_DATA_FILE
)

### figures 

library(tidyverse)
library(viridis)

hist_dat <- map_sites %>%
  select(state_cd, n_do, n_temp) %>%
  pivot_longer(
    cols = c(n_do, n_temp),
    names_to = "Variable",
    values_to = "Count"
  ) %>%
  mutate(
    Variable = recode(
      Variable,
      n_do = "Dissolved oxygen observations",
      n_temp = "Water temperature observations"
    )
  )

hist_plot <- ggplot(hist_dat, aes(x = Count, fill = state_cd)) +
  geom_histogram(
    bins = 30,
    color = "white",
    alpha = 0.8,
    position = "identity"
  ) +
  facet_wrap(~Variable, scales = "free_x", ncol = 2) +
  scale_fill_viridis_d(option = "C", name = "State") +
  labs(
    x = "Number of observations",
    y = "Number of sites"
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "bottom",
    strip.background = element_blank(),
    strip.text = element_text(face = "bold")
  )


# ggsave(
#   filename = "WQ_data_hist.png",
#   plot = hist_plot,
#   width = 8,
#   height = 5,
#   dpi = 300
# )


### temp

library(tidyverse)

# =============================================================================
# First week following fire
# =============================================================================

fire_date_st <- as.Date("2020-08-16")
fire_date_end <- as.Date("2020-09-17")

sites_focus <- c(
  #"14182500",
  "14181500"
)

# Subset to the first 7 days following the fire
postfire_week <- uv_all %>%
  mutate(
    site_no = as.character(site_no),
    datetime = as.POSIXct(dateTime),
    date = as.Date(datetime),
    flow_Inst =as.numeric(Flow_Inst),
    Wtemp_Inst = as.numeric(Wtemp_Inst),
    DO_Inst = as.numeric(DO_Inst)
  ) %>%
  filter(
    site_no %in% sites_focus,
    date >= fire_date_st -5,
    date <= fire_date_end + 10
  )

# Check coverage
postfire_week %>%
  group_by(site_no) %>%
  summarise(
    start = min(datetime, na.rm = TRUE),
    end = max(datetime, na.rm = TRUE),
    n_temp = sum(!is.na(Wtemp_Inst)),
    n_DO = sum(!is.na(DO_Inst)),
    .groups = "drop"
  )

p_temp <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = Wtemp_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE, 
    color = "orange2",

  ) +
  geom_vline(
    xintercept = as.POSIXct(fire_date_st),
    linetype = "dashed", color="red"
  ) +
  geom_vline(
    xintercept = as.POSIXct(fire_date_end),
    linetype = "dashed", color="blue"
  ) +
  scale_x_datetime(
    limits = c(
      as.POSIXct(fire_date_st - 5, tz = "UTC"),
      as.POSIXct(fire_date_end + 10, tz = "UTC")
    ),
    date_breaks = "1 week",
    date_labels = "%b %d",
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  labs(
    x = NULL,
    y = "Water temperature (°C)",
    color = "USGS gage"
  ) +
  theme_minimal(base_size = 13)

p_temp



p_flow <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = flow_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE, 
    color = "steelblue",
    
  ) +
  geom_vline(
    xintercept = as.POSIXct(fire_date_st),
    linetype = "dashed", color="red"
  ) +
  geom_vline(
    xintercept = as.POSIXct(fire_date_end),
    linetype = "dashed", color="blue")+
  labs(
    x = NULL,
    y = "Flow (cfs)",
    color = "USGS gage"
  ) +
  scale_x_datetime(
    limits = c(
      as.POSIXct(fire_date_st - 5, tz = "UTC"),
      as.POSIXct(fire_date_end + 10, tz = "UTC")
    ),
    date_breaks = "1 week",
    date_labels = "%b %d",
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  
  theme_minimal(base_size = 13)

p_flow



p_do <- postfire_week %>%
  filter(!is.na(DO_Inst)) %>%
  ggplot(
    aes(
      x = datetime,
      y = DO_Inst,
      group = site_no
    )
  ) +
  geom_line(
    color = "forestgreen",
    linewidth = 0.8,
    alpha = 0.9,
    na.rm = TRUE
  ) +
  geom_vline(
    xintercept = as.POSIXct(fire_date_st, tz = "UTC"),
    linetype = "dashed",
    color = "red"
  ) +
  geom_vline(
    xintercept = as.POSIXct(fire_date_end, tz = "UTC"),
    linetype = "dashed",
    color = "blue"
  ) +
  scale_x_datetime(
    limits = c(
      as.POSIXct(fire_date_st - 5, tz = "UTC"),
      as.POSIXct(fire_date_end + 10, tz = "UTC")
    ),
    date_breaks = "1 week",
    date_labels = "%b %d",
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  labs(
    x = NULL,
    y = expression("DO (mg L"^{-1}*")")
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

p_do


########
library(tidyverse)
library(patchwork)


# =============================================================================
# Combine: 1 column x 3 rows
# =============================================================================

p_postfire <- p_flow /
  p_temp /
  p_do +
  plot_layout(
    ncol = 1,
    heights = c(1, 1, 1)
  )


p_postfire


# =============================================================================
# Save
# =============================================================================
# 
# ggsave(
#   filename = "USGS_14181500_daily_postfire_timeseries.png",
#   plot = p_postfire,
#   width = 10,
#   height = 8,
#   dpi = 400,
#   bg = "white"
# )







## +++++++
## ==========================
library(dataRetrieval)
library(tidyverse)

# =============================================================================
# Download USGS instantaneous data
# Site: 08278500
# =============================================================================

site_no <- "08317400"

# Set these to the fire period you want to examine
start_date  <- as.Date("2012-10-01")
end_date <- as.Date("2024-10-01")
# 

avail_08278500 <- dataRetrieval::whatNWISdata(
  siteNumber = "08278500"
)

avail_08278500 %>%
  select(
    data_type_cd,
    parm_cd,
    begin_date,
    end_date,
    count_nu
  ) %>%
  filter(
    parm_cd %in% c("00060", "00010", "00300")
  )
# # Download a little before/after the fire window
# start_date <- as.character(fire_date_st - 5)
# end_date   <- as.character(fire_date_end + 10)

# USGS parameter codes
# 00060 = discharge, cfs
# 00010 = water temperature, deg C
# 00300 = dissolved oxygen, mg/L

uv_08278500_raw <- dataRetrieval::readNWISuv(
  siteNumbers = site_no,
  parameterCd = c(
    "00060",
    "00010",
    "00300"
  ),
  startDate = start_date,
  endDate = end_date,
  tz = "UTC"
)

# Take a look at what USGS returned
names(uv_08278500_raw)
head(uv_08278500_raw)

## ==========================

###

fire_date_st <- as.Date("2011-06-26")
fire_date_end <- as.Date("2011-08-03")

sites_focus <- c(
  #"14182500",
  "08317400"
)

# Subset to the first 7 days following the fire
postfire_week <- uv_all %>%
  mutate(
    site_no = as.character(site_no),
    datetime = as.POSIXct(dateTime),
    date = as.Date(datetime),
    flow_Inst =as.numeric(Flow_Inst),
    Wtemp_Inst = as.numeric(Wtemp_Inst),
    DO_Inst = as.numeric(DO_Inst)
  ) %>%
  filter(
    site_no %in% sites_focus),
    date >= fire_date_st -50,
    date <= fire_date_end + 50
  )

# Check coverage
postfire_week %>%
  group_by(site_no) %>%
  summarise(
    start = min(datetime, na.rm = TRUE),
    end = max(datetime, na.rm = TRUE),
    n_temp = sum(!is.na(Wtemp_Inst)),
    n_DO = sum(!is.na(DO_Inst)),
    .groups = "drop"
  )

p_temp <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = Wtemp_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE, 
    color = "orange2",

  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed"
  ) +
  labs(
    x = NULL,
    y = "Water temperature (°C)",
    color = "USGS gage"
  ) +
  theme_minimal(base_size = 13)

p_temp



p_flow <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = flow_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE, 
    color = "steelblue",
    
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed"
  ) +
  labs(
    x = NULL,
    y = "Flow (cfs)",
    color = "USGS gage"
  ) +
  theme_minimal(base_size = 13)

p_flow


p_do <- postfire_week %>%
  filter(!is.na(DO_Inst)) %>%
  ggplot(
    aes(
      x = datetime,
      y = DO_Inst,
      group = site_no
    )
  ) +
  geom_line(
    color = "forestgreen",
    linewidth = 0.8,
    alpha = 0.9
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  x_scale +
  labs(
    x = NULL,
    y = expression("DO (mg L"^{-1}*")")
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

p_do


########
library(tidyverse)
library(patchwork)

# =============================================================================
# Common x-axis settings
# =============================================================================

x_scale <- scale_x_datetime(
  date_breaks = "1 day",
  date_labels = "%b %d",
  limits = c(
    as.POSIXct("2020-08-11"),
    as.POSIXct("2020-08-27")
  ),
  expand = expansion(mult = c(0.01, 0.01))
)


# =============================================================================
# Flow
# =============================================================================

p_flow <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = flow_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE,
    color = "steelblue"
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  x_scale +
  labs(
    x = NULL,
    y = "Flow (cfs)"
  ) +
  theme_minimal(base_size = 13)


# =============================================================================
# Temperature
# =============================================================================

p_temp <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = Wtemp_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE,
    color = "orange2"
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  x_scale +
  labs(
    x = NULL,
    y = "Water temperature (°C)"
  ) +
  theme_minimal(base_size = 13)


# =============================================================================
# Dissolved oxygen
# =============================================================================

p_do <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = DO_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE,
    color = "forestgreen"
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  x_scale +
  labs(
    x = NULL,
    y = expression("Dissolved oxygen (mg L"^{-1}*")")
  ) +
  theme_minimal(base_size = 13)


# =============================================================================
# Combine: 1 column x 3 rows
# =============================================================================

p_postfire <- p_flow /
  p_temp /
  p_do +
  plot_layout(
    ncol = 1,
    heights = c(1, 1, 1)
  )


p_postfire


# =============================================================================
# Save
# =============================================================================

ggsave(
  filename = "USGS_14181500_daily_postfire_timeseries.png",
  plot = p_postfire,
  width = 10,
  height = 8,
  dpi = 400,
  bg = "white"
)


####


# Subset to the first 7 days following the fire
postfire_week <- uv_all %>%
  mutate(
    site_no = as.character(site_no),
    datetime = as.POSIXct(dateTime),
    date = as.Date(datetime),
    flow_Inst =as.numeric(Flow_Inst),
    Wtemp_Inst = as.numeric(Wtemp_Inst),
    DO_Inst = as.numeric(DO_Inst)
  ) %>%
  filter(
    site_no %in% sites_focus,
    date >= fire_date -5,
    date <= fire_date + 10
  )

# Check coverage
postfire_week %>%
  group_by(site_no) %>%
  summarise(
    start = min(datetime, na.rm = TRUE),
    end = max(datetime, na.rm = TRUE),
    n_temp = sum(!is.na(Wtemp_Inst)),
    n_DO = sum(!is.na(DO_Inst)),
    .groups = "drop"
  )

p_temp <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = Wtemp_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE, 
    color = "orange2",
    
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed"
  ) +
  labs(
    x = NULL,
    y = "Water temperature (°C)",
    color = "USGS gage"
  ) +
  theme_minimal(base_size = 13)

p_temp



p_flow <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = flow_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE, 
    color = "steelblue",
    
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed"
  ) +
  labs(
    x = NULL,
    y = "Flow (cfs)",
    color = "USGS gage"
  ) +
  theme_minimal(base_size = 13)

p_flow


p_do <- postfire_week %>%
  filter(!is.na(DO_Inst)) %>%
  ggplot(
    aes(
      x = datetime,
      y = DO_Inst,
      group = site_no
    )
  ) +
  geom_line(
    color = "forestgreen",
    linewidth = 0.8,
    alpha = 0.9
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  x_scale +
  labs(
    x = NULL,
    y = expression("DO (mg L"^{-1}*")")
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

p_do


########
library(tidyverse)
library(patchwork)

# =============================================================================
# Common x-axis settings
# =============================================================================

x_scale <- scale_x_datetime(
  date_breaks = "1 day",
  date_labels = "%b %d",
  limits = c(
    as.POSIXct("2020-08-11"),
    as.POSIXct("2020-08-27")
  ),
  expand = expansion(mult = c(0.01, 0.01))
)


# =============================================================================
# Flow
# =============================================================================

p_flow <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = flow_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE,
    color = "steelblue"
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  x_scale +
  labs(
    x = NULL,
    y = "Flow (cfs)"
  ) +
  theme_minimal(base_size = 13)


# =============================================================================
# Temperature
# =============================================================================

p_temp <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = Wtemp_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE,
    color = "orange2"
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  x_scale +
  labs(
    x = NULL,
    y = "Water temperature (°C)"
  ) +
  theme_minimal(base_size = 13)


# =============================================================================
# Dissolved oxygen
# =============================================================================

p_do <- postfire_week %>%
  ggplot(
    aes(
      x = datetime,
      y = DO_Inst
    )
  ) +
  geom_line(
    linewidth = 0.8,
    na.rm = TRUE,
    color = "forestgreen"
  ) +
  geom_vline(
    xintercept = as.POSIXct("2020-08-16"),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  x_scale +
  labs(
    x = NULL,
    y = expression("Dissolved oxygen (mg L"^{-1}*")")
  ) +
  theme_minimal(base_size = 13)


# =============================================================================
# Combine: 1 column x 3 rows
# =============================================================================

p_postfire <- p_flow /
  p_temp /
  p_do +
  plot_layout(
    ncol = 1,
    heights = c(1, 1, 1)
  )


p_postfire


# =============================================================================
# Save
# =============================================================================

ggsave(
  filename = "USGS_14181500_daily_postfire_timeseries.png",
  plot = p_postfire,
  width = 10,
  height = 8,
  dpi = 400,
  bg = "white"
)