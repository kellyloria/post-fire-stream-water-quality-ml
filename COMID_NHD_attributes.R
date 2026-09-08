library(readr)
library(dplyr)
library(purrr)
library(nhdplusTools)


# =============================================================================
# Helper functions
# =============================================================================
# 
# # Read an NHDPlus attribute file while preserving original column names
# read_nhd_attribute <- function(filename) {
#   
#   filepath <- file.path(inputDir, filename)
#   
#   if (!file.exists(filepath)) {
#     stop("File not found: ", filepath)
#   }
#   
#   read.csv(
#     filepath,
#     check.names = FALSE,
#     stringsAsFactors = FALSE
#   )
# }
# 
# 
# # Find the first matching column name from a set of possible names
# find_column <- function(data, possible_names) {
#   
#   matched <- possible_names[possible_names %in% names(data)]
#   
#   if (length(matched) == 0) {
#     return(NA_character_)
#   }
#   
#   matched[[1]]
# }
# 
# 
# # Convert COMID values to a consistent type before joining
# standardize_comid <- function(data) {
#   
#   if (!"COMID" %in% names(data)) {
#     stop("The supplied data frame does not contain a COMID column.")
#   }
#   
#   data %>%
#     mutate(COMID = as.character(COMID))
# }
# 
# 
# # Safely retrieve a COMID from an NWIS site
# get_comid_from_nwis <- function(site_no) {
#   
#   site_no <- as.character(site_no)
#   
#   result <- tryCatch(
#     {
#       nhdplusTools::discover_nhdplus_id(
#         nldi_feature = list(
#           featureSource = "nwissite",
#           featureID = paste0("USGS-", site_no)
#         )
#       )
#     },
#     error = function(e) {
#       message(
#         "Direct NWIS lookup failed for site ",
#         site_no,
#         ": ",
#         conditionMessage(e)
#       )
#       
#       NA
#     }
#   )
#   
#   # discover_nhdplus_id() may return a number, vector, or data frame,
#   # depending on the package version and lookup method.
#   if (length(result) == 0 || all(is.na(result))) {
#     return(NA_character_)
#   }
#   
#   if (is.data.frame(result)) {
#     
#     comid_col <- find_column(
#       result,
#       c("comid", "COMID", "nhdplus_comid", "identifier")
#     )
#     
#     if (is.na(comid_col)) {
#       return(NA_character_)
#     }
#     
#     return(as.character(result[[comid_col]][1]))
#   }
#   
#   as.character(result[[1]])
# }
# 
# 
# # Coordinate-based fallback for sites that fail the NWIS lookup
# get_comid_from_coordinates <- function(lon, lat) {
#   
#   if (is.na(lon) || is.na(lat)) {
#     return(NA_character_)
#   }
#   
#   result <- tryCatch(
#     {
#       point <- sf::st_sfc(
#         sf::st_point(c(as.numeric(lon), as.numeric(lat))),
#         crs = 4326
#       )
#       
#       nhdplusTools::discover_nhdplus_id(point)
#     },
#     error = function(e) {
#       message(
#         "Coordinate lookup failed at ",
#         lon,
#         ", ",
#         lat,
#         ": ",
#         conditionMessage(e)
#       )
#       
#       NA
#     }
#   )
#   
#   if (length(result) == 0 || all(is.na(result))) {
#     return(NA_character_)
#   }
#   
#   if (is.data.frame(result)) {
#     
#     comid_col <- find_column(
#       result,
#       c("comid", "COMID", "nhdplus_comid", "identifier")
#     )
#     
#     if (is.na(comid_col)) {
#       return(NA_character_)
#     }
#     
#     return(as.character(result[[comid_col]][1]))
#   }
#   
#   as.character(result[[1]])
# }

# =============================================================================

get_comid_from_nwis <- function(site_no) {
  
  site_no <- as.character(site_no)
  
  message("Trying USGS site: ", site_no)
  
  result <- tryCatch(
    {
      nhdplusTools::discover_nhdplus_id(
        nldi_feature = list(
          featureSource = "nwissite",
          featureID = paste0("USGS-", site_no)
        )
      )
    },
    
    error = function(e) {
      
      message(
        "  FAILED: ",
        site_no,
        " | ",
        conditionMessage(e)
      )
      
      return(NA_character_)
    }
  )
  
  if (length(result) == 0 || all(is.na(result))) {
    message("  No COMID returned: ", site_no)
    return(NA_character_)
  }
  
  if (is.data.frame(result)) {
    
    comid_col <- find_column(
      result,
      c(
        "comid",
        "COMID",
        "nhdplus_comid",
        "identifier"
      )
    )
    
    if (is.na(comid_col)) {
      message("  Response contained no COMID column: ", site_no)
      return(NA_character_)
    }
    
    result <- as.character(
      result[[comid_col]][1]
    )
    
  } else {
    
    result <- as.character(result[[1]])
  }
  
  message(
    "  Success: ",
    site_no,
    " -> COMID ",
    result
  )
  
  result
}

##---

sites <- read_csv("/Users/kellyloria/Documents/DRI/Stream_WQ_predictions/post-fire-stream-water-quality-ml/Final_stream_sites.csv")

sites_mod <- sites %>%
  mutate(
    site_no = as.character(site_no),
    
    # Convert valid numeric-looking IDs to 8-digit USGS IDs
    site_no_clean = if_else(
      is.na(site_no) | site_no == "NA" | site_no == "",
      NA_character_,
      sprintf("%08d", as.integer(site_no))
    ),
    
    COMID = map_chr(
      site_no_clean,
      \(x) {
        
        # Skip missing site numbers
        if (is.na(x)) {
          return(NA_character_)
        }
        
        get_comid_from_nwis(x)
      }
    )
  )


inputDir <- "/Users/kellyloria/Documents/UNR/Course work/Fall2020Projects/NHD_Tools/NHD_AttributeFiles"


# =============================================================================
# Retrieve COMIDs
# =============================================================================

# First  direct NLDI lookup using the USGS gage ID
dat <- sites_mod %>%
  mutate(
    COMID_nwis = map_chr(
      site_no,
      get_comid_from_nwis
    )
  )




# Examine COMID lookup success
dat %>%
  count(
    comid_found = !is.na(COMID)
  )


# Review sites that did not receive a COMID
sites_without_comid <- sites_mod %>%
  filter(is.na(COMID)) 

print(sites_without_comid)



# Use coordinates when the direct USGS lookup does not return a COMID
## Warming - takes a long time to run*

# dat_WCI <- sites_without_comid %>%
#   mutate(
#     COMID_nwis = pmap_chr(
#       list(lon, lat),
#       get_comid_from_coordinates),
#     COMID_coordinates = pmap_chr(
#       list(lon, lat),
#       get_comid_from_coordinates
#     ))

# 
# all_dat <- rbind(dat, dat_WCI)
# 
# all_dat <- all_dat %>%
#   mutate(
#     COMID = coalesce(COMID_nwis, COMID_coordinates),
#     COMID = as.character(COMID)
#   )


library(tidyverse)

inputDir <- paste0(
  "/Users/kellyloria/Documents/UNR/Course work/",
  "Fall2020Projects/NHD_Tools/NHD_AttributeFiles"
)

dat <- dat %>%
  mutate(
    site_no = as.character(site_no),
    COMID = coalesce(
      as.character(COMID_nwis),
      as.character(COMID_coordinates)
    )
  )


dat <- dat %>%
  mutate(
    COMID_source = case_when(
      !is.na(COMID_nwis) ~ "NWIS site lookup",
      is.na(COMID_nwis) & !is.na(COMID_coordinates) ~ "Coordinate lookup",
      TRUE ~ "No COMID found"
    )
  )

dat %>%
  count(COMID_source)

# =============================================================================
# Olson geology
# =============================================================================

# link: https://www.sciencebase.gov/catalog/item/5703e35be4b0328dcb825562

olson_attributes <- read.csv(
  file.path(inputDir, "OLSON_CAT_CONUS.TXT"),
  check.names = FALSE,
  stringsAsFactors = FALSE
) %>%
  transmute(
    COMID = as.character(COMID),
    
    olson_compressive_strength_MPa =
      as.numeric(CAT_OLSON_UCS),
    
    olson_hydraulic_conductivity_um_s =
      as.numeric(CAT_OLSON_PERM)
  ) %>%
  distinct(COMID, .keep_all = TRUE)


# =============================================================================
# Generalized geology
# =============================================================================

# link: https://www.sciencebase.gov/catalog/item/5703f6b5e4b0328dcb826d06

geology_attributes <- read.csv(
  file.path(inputDir, "BUSHREED_ACC_CONUS.txt"),
  check.names = FALSE,
  stringsAsFactors = FALSE
) %>%
  transmute(
    COMID = as.character(COMID),
    
    GGT_granitic_pct =
      as.numeric(ACC_BUSHREED2),
    
    GGT_sedimentary_pct =
      as.numeric(ACC_BUSHREED5),
    
    GGT_volcanic_pct =
      as.numeric(ACC_BUSHREED6),
    
    GGT_water_pct =
      as.numeric(ACC_BUSHREED8)
  ) %>%
  distinct(COMID, .keep_all = TRUE)


# =============================================================================
# Precipitation
# =============================================================================

# Link: https://www.sciencebase.gov/catalog/item/57bf5c07e4b0f2f0ceb75b1b

precip_attributes <- read.csv(
  file.path(inputDir, "PPT2015_ANN_CONUS.txt"),
  check.names = FALSE,
  stringsAsFactors = FALSE
) %>%
  transmute(
    COMID = as.character(COMID),
    
    local_mean_annual_precip_mm =
      as.numeric(CAT_PPT2015_ANN),
    
    upstream_mean_annual_precip_mm =
      as.numeric(ACC_PPT2015_ANN),
    
    total_upstream_annual_precip_mm =
      as.numeric(TOT_PPT2015_ANN)
  ) %>%
  distinct(COMID, .keep_all = TRUE)


# =============================================================================
# Basin characteristics
# =============================================================================

# Link : https://www.sciencebase.gov/catalog/item/57976a0ce4b021cadec97890

basin_attributes <- read.csv(
  file.path(inputDir, "BASIN_CHAR_CAT_CONUS.TXT"),
  check.names = FALSE,
  stringsAsFactors = FALSE
) %>%
  transmute(
    COMID = as.character(COMID),
    
    local_catchment_area_km2 =
      as.numeric(CAT_BASIN_AREA),
    
    local_catchment_slope_pct =
      as.numeric(CAT_BASIN_SLOPE),
    
    local_mean_elevation_m =
      as.numeric(CAT_ELEV_MEAN),
    
    local_min_elevation_m =
      as.numeric(CAT_ELEV_MIN),
    
    local_max_elevation_m =
      as.numeric(CAT_ELEV_MAX),
    
    stream_slope_pct =
      as.numeric(CAT_STREAM_SLOPE),
    
    stream_length_km =
      as.numeric(CAT_STREAM_LENGTH)
  ) %>%
  distinct(COMID, .keep_all = TRUE)


# =============================================================================
# Bedrock permeability
# =============================================================================

#  https://www.sciencebase.gov/catalog/item/57867c33e4b0e02680c14fff

bedperm_attributes <- read.csv(
  file.path(inputDir, "BEDPERM_ACC_CONUS.TXT"),
  check.names = FALSE,
  stringsAsFactors = FALSE
) %>%
  transmute(
    COMID = as.character(COMID),
    
    upstream_not_principal_aquifer_pct =
      as.numeric(ACC_BEDPERM_1),
    
    upstream_sand_gravel_aquifer_pct =
      as.numeric(ACC_BEDPERM_6)
  ) %>%
  distinct(COMID, .keep_all = TRUE)


# =============================================================================
# Baseflow index
# =============================================================================

# link : https://www.sciencebase.gov/catalog/item/5669a8e3e4b08895842a1d4f

bfi_raw <- read.csv(
  file.path(inputDir, "BFI_CONUS.txt"),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# Inspect the fields if needed
names(bfi_raw)

bfi_attributes <- bfi_raw %>%
  mutate(
    COMID = as.character(COMID)
  ) %>%
  select(
    COMID,
    matches("BFI", ignore.case = TRUE)
  ) %>%
  rename_with(
    ~ paste0("bfi_", .x),
    -COMID
  ) %>%
  distinct(COMID, .keep_all = TRUE)


# =============================================================================
# Impervious surface in canopy cover within 100-m stream buffer
# =============================================================================

# https://www.sciencebase.gov/catalog/item/57057499e4b0d4e2b7571a8d

canopy_raw <- read.csv(
  file.path(inputDir, "CNPY11_BUFF100_CONUS.txt"),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# Inspect the fields if needed
names(canopy_raw)

canopy_attributes <- canopy_raw %>%
  mutate(
    COMID = as.character(COMID)
  ) %>%
  select(
    COMID,
    matches(
      "CNPY|CANOPY|BUFF",
      ignore.case = TRUE
    )
  ) %>%
  rename_with(
    ~ paste0("canopy_", .x),
    -COMID
  ) %>%
  distinct(COMID, .keep_all = TRUE)


# =============================================================================
# NLCD 2016 accumulated upstream land cover
# =============================================================================

# link https://www.sciencebase.gov/catalog/item/5d66b3b6e4b0c4f70cefb11d

nlcd_raw <- read.csv(
  file.path(inputDir, "NLCD16_ACC_CONUS.TXT"),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# Inspect the fields if needed
names(nlcd_raw)

nlcd_attributes <- nlcd_raw %>%
  mutate(
    COMID = as.character(COMID)
  ) %>%
  select(
    COMID,
    starts_with("ACC_")
  ) %>%
  rename_with(
    ~ paste0("nlcd16_", .x),
    -COMID
  ) %>%
  distinct(COMID, .keep_all = TRUE)


# =============================================================================
# Road density
# =============================================================================

# link https://www.sciencebase.gov/catalog/item/5728f746e4b0b13d3918aa1e 
# name changed to 

road_raw <- read.csv(
  file.path(inputDir, "ROAD_DENS_CAT_CONUS.txt"),
  check.names = FALSE,
  stringsAsFactors = FALSE
) %>%
  select(-1)

names(road_attributes)
dim(road_attributes)
head(road_attributes)

road_attributes <- road_raw %>%
  mutate(COMID = as.character(COMID)) %>%
  select(
    COMID,
    starts_with("CAT_S"),
    CAT_TOTAL_ROAD_DENS
  ) %>%
  rename_with(
    ~ paste0("road_", .x),
    -COMID
  ) %>%
  distinct(COMID, .keep_all = TRUE)

# =============================================================================
# Merge all attributes
# =============================================================================

all_dat_attributes <- dat %>%
  left_join(
    olson_attributes,
    by = "COMID",
    relationship = "many-to-one"
  ) %>%
  left_join(
    geology_attributes,
    by = "COMID",
    relationship = "many-to-one"
  ) %>%
  left_join(
    precip_attributes,
    by = "COMID",
    relationship = "many-to-one"
  ) %>%
  left_join(
    basin_attributes,
    by = "COMID",
    relationship = "many-to-one"
  ) %>%
  left_join(
    bedperm_attributes,
    by = "COMID",
    relationship = "many-to-one"
  ) %>%
  left_join(
    bfi_attributes,
    by = "COMID",
    relationship = "many-to-one"
  ) %>%
  left_join(
    canopy_attributes,
    by = "COMID",
    relationship = "many-to-one"
  ) %>%
  left_join(
    nlcd_attributes,
    by = "COMID",
    relationship = "many-to-one"
  ) %>%
  left_join(
    road_attributes,
    by = "COMID",
    relationship = "many-to-one"
  )


# =============================================================================
# Inspect result
# =============================================================================

glimpse(all_dat_attributes)

print(
  all_dat_attributes,
  n = Inf,
  width = Inf
)


# =============================================================================
# Identify representative fields for match diagnostics
# =============================================================================

bfi_check_col <- names(all_dat_attributes)[
  str_detect(names(all_dat_attributes), "^bfi_")
][1]

canopy_check_col <- names(all_dat_attributes)[
  str_detect(names(all_dat_attributes), "^canopy_")
][1]

nlcd_check_col <- names(all_dat_attributes)[
  str_detect(names(all_dat_attributes), "^nlcd16_")
][1]

road_check_col <- names(all_dat_attributes)[
  str_detect(names(all_dat_attributes), "^road_")
][1]


# =============================================================================
# Match summary
# =============================================================================

attribute_match_summary <- all_dat_attributes %>%
  summarise(
    total_sites = n(),
    
    sites_with_COMID =
      sum(!is.na(COMID)),
    
    sites_without_COMID =
      sum(is.na(COMID)),
    
    olson_matches =
      sum(!is.na(olson_compressive_strength_MPa)),
    
    geology_matches =
      sum(!is.na(GGT_granitic_pct)),
    
    precipitation_matches =
      sum(!is.na(local_mean_annual_precip_mm)),
    
    basin_matches =
      sum(!is.na(local_catchment_area_km2)),
    
    bedrock_matches =
      sum(!is.na(upstream_not_principal_aquifer_pct)),
    
    BFI_matches =
      sum(!is.na(.data[[bfi_check_col]])),
    
    canopy_matches =
      sum(!is.na(.data[[canopy_check_col]])),
    
    NLCD_matches =
      sum(!is.na(.data[[nlcd_check_col]])),
    
    road_density_matches =
      sum(!is.na(.data[[road_check_col]]))
  )

attribute_match_summary


# =============================================================================
# Rename NHDPlus attributes and create summary variables
# =============================================================================

all_dat_attributes <- all_dat_attributes %>%
  rename(
    
    # ---------- Baseflow Index ----------
    local_BFI = bfi_CAT_BFI,
    upstream_BFI = bfi_ACC_BFI,
    upstream_BFI_total = bfi_TOT_BFI,
    
    # ---------- Riparian Canopy (% within 100 m stream buffer) ----------
    local_canopy_pct = canopy_CAT_CNPY11_BUFF100,
    upstream_canopy_pct = canopy_ACC_CNPY11_BUFF100,
    upstream_canopy_total_pct = canopy_TOT_CNPY11_BUFF100,
    
    # ---------- NLCD 2016 Land Cover ----------
    upstream_open_water_pct          = nlcd16_ACC_NLCD16_11,
    upstream_ice_snow_pct            = nlcd16_ACC_NLCD16_12,
    upstream_developed_open_pct      = nlcd16_ACC_NLCD16_21,
    upstream_developed_low_pct       = nlcd16_ACC_NLCD16_22,
    upstream_developed_medium_pct    = nlcd16_ACC_NLCD16_23,
    upstream_developed_high_pct      = nlcd16_ACC_NLCD16_24,
    upstream_barren_pct              = nlcd16_ACC_NLCD16_31,
    upstream_deciduous_forest_pct    = nlcd16_ACC_NLCD16_41,
    upstream_evergreen_forest_pct    = nlcd16_ACC_NLCD16_42,
    upstream_mixed_forest_pct        = nlcd16_ACC_NLCD16_43,
    upstream_shrub_pct               = nlcd16_ACC_NLCD16_52,
    upstream_grassland_pct           = nlcd16_ACC_NLCD16_71,
    upstream_pasture_pct             = nlcd16_ACC_NLCD16_81,
    upstream_crops_pct               = nlcd16_ACC_NLCD16_82,
    upstream_woody_wetland_pct       = nlcd16_ACC_NLCD16_90,
    upstream_emergent_wetland_pct    = nlcd16_ACC_NLCD16_95,
    upstream_nodata_pct              = nlcd16_ACC_NODATA) %>%
  mutate(
    
    # ---------- Developed land ----------
    upstream_developed_pct =
      upstream_developed_open_pct +
      upstream_developed_low_pct +
      upstream_developed_medium_pct +
      upstream_developed_high_pct,
    
    # ---------- Forest ----------
    upstream_forest_pct =
      upstream_deciduous_forest_pct +
      upstream_evergreen_forest_pct +
      upstream_mixed_forest_pct,
    
    # ---------- Agriculture ----------
    upstream_agriculture_pct =
      upstream_pasture_pct +
      upstream_crops_pct,
    
    # ---------- Wetlands ----------
    upstream_wetland_pct =
      upstream_woody_wetland_pct +
      upstream_emergent_wetland_pct,
    
    # ---------- Open natural landscapes ----------
    upstream_open_natural_pct =
      upstream_barren_pct +
      upstream_shrub_pct +
      upstream_grassland_pct,
    
    # ---------- Anthropogenic land ----------
    upstream_human_land_pct =
      upstream_developed_pct +
      upstream_agriculture_pct,
    
    # ---------- Vegetated land ----------
    upstream_vegetated_pct =
      upstream_forest_pct +
      upstream_shrub_pct +
      upstream_grassland_pct +
      upstream_pasture_pct,
    
    # ---------- Aquatic area ----------
    upstream_water_wetland_pct =
      upstream_open_water_pct +
      upstream_wetland_pct,
    
    # ---------- Check NLCD percentages ----------
    upstream_landcover_sum =
      upstream_open_water_pct +
      upstream_ice_snow_pct +
      upstream_developed_pct +
      upstream_barren_pct +
      upstream_forest_pct +
      upstream_shrub_pct +
      upstream_grassland_pct +
      upstream_agriculture_pct +
      upstream_wetland_pct +
      upstream_nodata_pct
  )


library(tidyverse)
library(ggrepel)

# =============================================================================
# Variables used in the land-cover PCA
# =============================================================================

landcover_vars <- c(
  "upstream_open_water_pct",
  "upstream_developed_pct",
  "upstream_barren_pct",
  "upstream_forest_pct",
  "upstream_shrub_pct",
  "upstream_grassland_pct",
  "upstream_agriculture_pct",
  "upstream_wetland_pct"
)

# =============================================================================
# Prepare PCA data
# =============================================================================

landcover_pca_data <- all_dat_attributes %>%
  select(
    site_no,
    site_name,
    state_cd,
    lat,
    all_of(landcover_vars)
  ) %>%
  mutate(
    site_no = as.character(site_no),
    state_cd = as.factor(state_cd),
    lat = as.numeric(lat)
  ) %>%
  # Remove rows only when PCA inputs are missing.
  # Latitude or state metadata do not determine whether a site enters the PCA.
  filter(
    if_all(
      all_of(landcover_vars),
      ~ !is.na(.x)
    )
  )

# Confirm that all PCA variables are numeric
non_numeric_vars <- landcover_pca_data %>%
  select(all_of(landcover_vars)) %>%
  select(where(~ !is.numeric(.x))) %>%
  names()

if (length(non_numeric_vars) > 0) {
  stop(
    "These PCA variables are not numeric: ",
    paste(non_numeric_vars, collapse = ", ")
  )
}

# Check for variables with no variation.
# prcomp() cannot scale variables with a standard deviation of zero.
zero_variance_vars <- landcover_pca_data %>%
  summarise(
    across(
      all_of(landcover_vars),
      ~ sd(.x, na.rm = TRUE)
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "sd"
  ) %>%
  filter(is.na(sd) | sd == 0) %>%
  pull(variable)

if (length(zero_variance_vars) > 0) {
  stop(
    "These PCA variables have zero variance and must be removed: ",
    paste(zero_variance_vars, collapse = ", ")
  )
}

# =============================================================================
# Run centered and scaled PCA
# =============================================================================

landcover_pca <- prcomp(
  landcover_pca_data %>%
    select(all_of(landcover_vars)),
  center = TRUE,
  scale. = TRUE
)

summary(landcover_pca)

# Verify that centering and scaling were applied
landcover_pca$center
landcover_pca$scale

# Optional numerical confirmation:
# standardized variables should have means near 0 and SDs near 1
scaled_pca_inputs <- scale(
  landcover_pca_data %>%
    select(all_of(landcover_vars)),
  center = landcover_pca$center,
  scale = landcover_pca$scale
)

scaled_input_check <- tibble(
  variable = colnames(scaled_pca_inputs),
  scaled_mean = colMeans(scaled_pca_inputs),
  scaled_sd = apply(scaled_pca_inputs, 2, sd)
)

scaled_input_check

# =============================================================================
# Variance explained
# =============================================================================

variance_explained <- tibble(
  PC = paste0("PC", seq_along(landcover_pca$sdev)),
  variance_proportion =
    landcover_pca$sdev^2 / sum(landcover_pca$sdev^2),
  variance_percent =
    100 * variance_proportion,
  cumulative_percent =
    100 * cumsum(variance_proportion)
)

variance_explained

pc1_percent <- variance_explained$variance_percent[1]
pc2_percent <- variance_explained$variance_percent[2]

# =============================================================================
# PCA loadings
# =============================================================================

loadings <- landcover_pca$rotation %>%
  as.data.frame() %>%
  rownames_to_column("variable")

loadings

# =============================================================================
# Site scores with latitude and state metadata
# =============================================================================

site_scores <- landcover_pca$x %>%
  as.data.frame() %>%
  bind_cols(
    landcover_pca_data %>%
      select(site_no, site_name, state_cd, lat)
  )

# Create one label position for each state
state_labels <- site_scores %>%
  filter(
    !is.na(state_cd),
    !is.na(PC1),
    !is.na(PC2)
  ) %>%
  group_by(state_cd) %>%
  summarise(
    PC1 = median(PC1, na.rm = TRUE),
    PC2 = median(PC2, na.rm = TRUE),
    n_sites = n(),
    .groups = "drop"
  )

# States need at least three sites for a meaningful ellipse
states_for_ellipses <- state_labels %>%
  filter(n_sites >= 3) %>%
  pull(state_cd)

# =============================================================================
# PCA plot
# =============================================================================

landcover_pca_plot <- ggplot(
  site_scores,
  aes(
    x = PC1,
    y = PC2
  )
) +
  # State grouping ellipses
  stat_ellipse(
    data = site_scores %>%
      filter(
        !is.na(state_cd),
        state_cd %in% states_for_ellipses
      ),
    aes(
      group = state_cd,
      linetype = state_cd
    ),
    type = "norm",
    level = 0.80,
    linewidth = 0.7,
    show.legend = FALSE
  ) +
  # Sites colored by latitude
  geom_point(
    aes(color = lat),
    size = 3,
    alpha = 0.8
  ) +
  # One grouped label for each state
  geom_label_repel(
    data = state_labels,
    aes(
      x = PC1,
      y = PC2,
      label = state_cd
    ),
    inherit.aes = FALSE,
    fontface = "bold",
    size = 4,
    box.padding = 0.6,
    point.padding = 0.4,
    min.segment.length = 0,
    seed = 123
  ) +
  scale_color_viridis_c(
    option = "viridis",
    name = "Latitude (°N)",
    na.value = "grey70"
  ) +
  labs(
    x = paste0("PC1: developed to forest (", round(pc1_percent, 1), "%)"),
    y = paste0("PC2: shrub to ag. (", round(pc2_percent, 1), "%)"),
    title = "PCA of land-cover"
  ) +
  coord_equal() +
  theme_classic() +
  theme(
    legend.position = "right",
    plot.title.position = "plot"
  )

landcover_pca_plot


# ggsave(
#   filename = "PCA_landcover.png",
#   plot = landcover_pca_plot,
#   width = 10,
#   height = 7,
#   dpi = 300
# )


## =================================
library(tidyverse)
library(ggrepel)



# =============================================================================
# Basin and precipitation variables used in the PCA
# =============================================================================

basin_pca_vars <- c(
  "local_catchment_area_km2",
  "local_catchment_slope_pct",
  "local_mean_elevation_m",
  "local_min_elevation_m",
  "local_max_elevation_m",
  "stream_slope_pct",
  "stream_length_km",
  "total_upstream_annual_precip_mm"
)

# Check that all requested columns exist
missing_vars <- setdiff(
  basin_pca_vars,
  names(all_dat_attributes)
)

if (length(missing_vars) > 0) {
  stop(
    "These PCA variables are missing from all_dat_attributes: ",
    paste(missing_vars, collapse = ", ")
  )
}

# =============================================================================
# Prepare PCA data
# =============================================================================

basin_pca_data <- all_dat_attributes %>%
  select(
    site_no,
    site_name,
    state_cd,
    lat,
    all_of(basin_pca_vars)
  ) %>%
  mutate(
    site_no = as.character(site_no),
    state_cd = as.factor(state_cd),
    lat = as.numeric(lat)
  )

# Confirm that all PCA inputs are numeric
non_numeric_vars <- basin_pca_data %>%
  select(all_of(basin_pca_vars)) %>%
  select(where(~ !is.numeric(.x))) %>%
  names()

if (length(non_numeric_vars) > 0) {
  stop(
    "These PCA variables are not numeric: ",
    paste(non_numeric_vars, collapse = ", ")
  )
}

# Remove rows missing any PCA input
basin_pca_data <- basin_pca_data %>%
  filter(
    if_all(
      all_of(basin_pca_vars),
      ~ is.finite(.x)
    )
  )

# Report how many sites remain
message(
  nrow(basin_pca_data),
  " sites have complete basin and precipitation data."
)

# =============================================================================
# Check for zero-variance variables
# =============================================================================

variable_checks <- basin_pca_data %>%
  summarise(
    across(
      all_of(basin_pca_vars),
      list(
        mean = ~ mean(.x, na.rm = TRUE),
        sd = ~ sd(.x, na.rm = TRUE),
        min = ~ min(.x, na.rm = TRUE),
        max = ~ max(.x, na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("variable", ".value"),
    names_pattern = "^(.*)_(mean|sd|min|max)$"
  )

variable_checks

zero_variance_vars <- variable_checks %>%
  filter(is.na(sd) | sd == 0) %>%
  pull(variable)

if (length(zero_variance_vars) > 0) {
  warning(
    "Removing zero-variance variables: ",
    paste(zero_variance_vars, collapse = ", ")
  )
}

basin_pca_vars_used <- setdiff(
  basin_pca_vars,
  zero_variance_vars
)

# =============================================================================
# Run centered and scaled PCA
# =============================================================================

basin_pca <- prcomp(
  basin_pca_data %>%
    select(all_of(basin_pca_vars_used)),
  center = TRUE,
  scale. = TRUE
)

summary(basin_pca)


# Variance explained by each component
basin_variance_explained <- tibble(
  PC = paste0("PC", seq_along(basin_pca$sdev)),
  variance_proportion =
    basin_pca$sdev^2 / sum(basin_pca$sdev^2),
  variance_percent =
    100 * variance_proportion,
  cumulative_percent =
    100 * cumsum(variance_proportion)
)

basin_variance_explained

# Variable loadings
basin_loadings <- basin_pca$rotation %>%
  as.data.frame() %>%
  rownames_to_column("variable")

basin_loadings %>%
  select(variable, PC1, PC2) %>%
  arrange(desc(abs(PC1)))

# Site-level PCA scores
basin_site_scores <- basin_pca$x %>%
  as.data.frame() %>%
  bind_cols(
    basin_pca_data %>%
      select(site_no, site_name, state_cd, lat)
  )


pc1_percent <- basin_variance_explained$variance_percent[1]
pc2_percent <- basin_variance_explained$variance_percent[2]

state_labels <- basin_site_scores %>%
  filter(
    !is.na(state_cd),
    is.finite(PC1),
    is.finite(PC2)
  ) %>%
  group_by(state_cd) %>%
  summarise(
    PC1 = median(PC1),
    PC2 = median(PC2),
    n_sites = n(),
    .groups = "drop"
  )

states_for_ellipses <- state_labels %>%
  filter(n_sites >= 3) %>%
  pull(state_cd)

basin_pca_plot <- ggplot(
  basin_site_scores,
  aes(x = PC1, y = PC2)
) +
  stat_ellipse(
    data = basin_site_scores %>%
      filter(
        !is.na(state_cd),
        state_cd %in% states_for_ellipses
      ),
    aes(
      group = state_cd,
      linetype = state_cd
    ),
    type = "norm",
    level = 0.80,
    linewidth = 0.7,
    show.legend = FALSE
  ) +
  geom_point(
    aes(color = lat),
    size = 3,
    alpha = 0.8
  ) +
  geom_label_repel(
    data = state_labels,
    aes(
      x = PC1,
      y = PC2,
      label = state_cd
    ),
    inherit.aes = FALSE,
    fontface = "bold",
    size = 4,
    min.segment.length = 0,
    seed = 123
  ) +
  scale_color_viridis_c(
    option = "viridis",
    name = "Latitude (°N)",
    na.value = "grey70"
  ) +
  labs(
    x = paste0("PC1:low and dry to high and wet basins (", round(pc1_percent, 1), "%)"),
    y = paste0("PC2: small to large basins (", round(pc2_percent, 1), "%)"),
    title = "Basin and precipitation attributes"
  ) +
  coord_equal() +
  theme_classic()

basin_pca_plot

# ggsave(
#   filename = "PCA_basin.png",
#   plot = basin_pca_plot,
#   width = 10,
#   height = 7,
#   dpi = 300
# )

###
library(dplyr)
library(readr)

all_dat_attributes_clean <- all_dat_attributes %>%
  select(
    -matches("^road_CAT_S")
  )

# Confirm the total road density column is still present
"road_CAT_TOTAL_ROAD_DENS" %in% names(all_dat_attributes_clean)

# Save to CSV
write_csv(
  all_dat_attributes_clean,
  "all_dat_attributes_clean.csv"
)