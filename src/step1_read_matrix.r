###############################################################################
# STEP 1 - READ AND PREPARE THE ENVIRONMENTAL MATRIX
###############################################################################

# ============================================================
# 0) INTRODUCTION
# ============================================================

# Project species:
#   - Iolana iolas
#   - Colutea arborescens

# Since Iolana iolas is highly dependent on Colutea arborescens for its larval development,  
# the presence of this host plant is essential to its survival.
# However, since the plant is found in several regions of Switzerland while the butterfly appears to be 
# restricted to the Valais, other ecological factors could explain this limited distribution. 
# This study aims to determine, whether other areas in Switzerland have similar conditions to those 
# in the Valais and could represent potentially favorable habitats for the conservation of the species.


# ============================================================
# 0.1) ECOLOGICAL QUESTION
# ============================================================

# Are there other areas in Switzerland with ecological conditions similar to
# the Valais sites where Iolana iolas occurs, and could these areas represent
# potentially suitable habitats for the conservation of the species?


# ============================================================
# 0.2) HYPOTHESIS
# ============================================================

# The occurrence of Iolana iolas in Switzerland is not explained only by the
# presence of its host plant, Colutea arborescens. Instead, the butterfly is
# expected to occur where the host plant co-occurs with a particular combination
# of ecological conditions, such as warm and dry climate, suitable elevation,
# exposed slopes, and relatively open vegetation.


# ============================================================
# 0.3) PREDICTION
# ============================================================

# Some occurrence sites of Colutea arborescens outside the currently known
# Iolana iolas sites might show similar environmental conditions to the Valais.
# These sites could  be visually identified as
# potential conservation areas, although this does not prove that the butterfly
# is able to colonize them.


# ============================================================
# 0.4) OBJECTIVES OF THIS SCRIPT
# ============================================================

# In this script we will:
#   1. Loads the final matrix
#   2. Cleans and formats the variables
#   3. Defines the environmental variables used in the following analyses
#   4. Creates useful subsets and objects for the next scripts


# ============================================================
# 1) LOAD PACKAGES
# ============================================================

# tidyverse includes ggplot2, dplyr, tidyr, readr, etc.
library(tidyverse)

# Spatial data and maps
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

# Random Forest analysis
library(randomForest)

# Interactive figures
library(leaflet)
library(htmlwidgets)
library(plotly)
library(patchwork)

# Avoid possible geometry issues in simple spatial operations.
sf::sf_use_s2(FALSE)


# ============================================================
# 2) LOAD THE FINAL MATRIX
# ============================================================

data_file <- "./data/matrix_full_eco_elev_clim_sat.csv"
matrix_full <- read.csv(data_file, stringsAsFactors = FALSE)


# ============================================================
# 3) CLEAN AND FORMAT VARIABLES
# ============================================================

# Here, we make sure that numerical variables are numeric and categorical
# variables are factors.

# We already cleaned the matrix in previous steps, but this is a final check to make sure 
# that all variables are in the correct format and that there are no empty values 
# in the coordinates or species name, which are essential for the analyses and maps.

colnames(matrix_full)

numeric_vars <- c(
  "eco_values",
  "latitude",
  "longitude",
  "Red",
  "Green",
  "Blue",
  "elevation",
  "slope",
  "aspect",
  "tas_mean_c",
  "prec_mean_annual",
  "tas_current_may_c",
  "tas_current_june_c",
  "tas_current_july_c",
  "tas_current_august_c",
  "tas_future_may_2050_c",
  "tas_future_june_2050_c",
  "tas_future_july_2050_c",
  "tas_future_august_2050_c",
  "delta_tas_may_c",
  "delta_tas_june_c",
  "delta_tas_july_c",
  "delta_tas_august_c",
  "NDVI"
)

categorical_vars <- c(
  "species",
  "source",
  "Temperatur",
  "Moisture",
  "Landcover",
  "Landforms",
  "Climate_Re",
  "W_Ecosystm",
  "color",
  "aspect_class",
  "point_id"
)

# Keep only variables that are actually present in the matrix.
numeric_vars_present <- intersect(numeric_vars, names(matrix_full))
categorical_vars_present <- intersect(categorical_vars, names(matrix_full))

df <- matrix_full %>%
  mutate(
    across(all_of(numeric_vars_present), as.numeric),
    across(all_of(categorical_vars_present), as.factor)
  )


# Remove rows without valid coordinates.
# Coordinates are essential for all maps and spatial visualizations.
df <- df %>%
  filter(
    is.finite(latitude),
    is.finite(longitude)
  )

# Remove rows without species name.
df <- df %>%
  filter(!is.na(species))

# Verify that there are no missing values in the coordinates or species name after cleaning.

# Original dataset

# Number of rows
nrow(matrix_full)

# Number of species
length(unique(matrix_full$species))

# Observations per species after cleaning
print(table(matrix_full$species))


# Cleaned dataset 

# Number of rows
 nrow(df)

# Number of species
length(unique(df$species))

# Observations per species after cleaning
print(table(df$species))

# there is no missing value in the coordinates or species name between the original and cleaned dataset, 
# which is good. The number of rows and species is the same, confirming that no essential data was lost 
# during cleaning.


# ============================================================
# 5) DEFINE SPECIES GROUPS
# ============================================================

# These two species names must match the names written in the matrix.
# This step is not strictly necessary, but it allows us to create a more visually appealing group variable
# for the figures, instead of using the raw species names.

butterfly_species <- "Iolana iolas"
hostplant_species <- "Colutea arborescens"

# Create a simple group variable that will be used in the figures.
df <- df %>%
  mutate(
    study_group = case_when(
      species == butterfly_species ~ "Butterfly: Iolana iolas",
      species == hostplant_species ~ "Host plant: Colutea arborescens",
      TRUE ~ as.character(species)
    ),
    study_group = factor(
      study_group,
      levels = c(
        "Butterfly: Iolana iolas",
        "Host plant: Colutea arborescens"
      )
    )
  )


# ============================================================
# 6) DEFINE ENVIRONMENTAL VARIABLES FOR THE ANALYSES
# ============================================================

# These variables will be used for PCA, environmental comparisons,
# random forest and ecological similarity analyses.
# They represent topography, climate and vegetation/productivity.

env_vars <- c(
  "elevation",
  "slope",
  "tas_mean_c",
  "prec_mean_annual",
  "tas_current_may_c",
  "tas_current_june_c",
  "tas_current_july_c",
  "tas_current_august_c",
  "NDVI"
)

# Keep only the variables that exist in the matrix.
env_vars <- intersect(env_vars, names(df))

# Quick check of the selected environmental variables.
print(env_vars)


# Variables related to future climate.
future_climate_vars <- c(
  "tas_future_may_2050_c",
  "tas_future_june_2050_c",
  "tas_future_july_2050_c",
  "tas_future_august_2050_c",
  "delta_tas_may_c",
  "delta_tas_june_c",
  "delta_tas_july_c",
  "delta_tas_august_c"
)

future_climate_vars <- intersect(future_climate_vars, names(df))

# Quick check of the selected future climate variables.
print(future_climate_vars)


# Categorical ecological variables.
eco_cat_vars <- c(
  "Temperatur",
  "Moisture",
  "Landcover",
  "Landforms",
  "Climate_Re",
  "W_Ecosystm",
  "aspect_class"
)

eco_cat_vars <- intersect(eco_cat_vars, names(df))

# Quick check of the selected ecological category variables.
print(eco_cat_vars)


# ============================================================
# 7) CREATE ANALYSIS DATASETS
# ============================================================

# Dataset for numerical analyses such as PCA and similarity analysis.
# Rows with missing values in the selected environmental variables are removed.
df_env <- df %>%
dplyr::select(
species,
study_group,
latitude,
longitude,
dplyr::all_of(env_vars)
) %>%
tidyr::drop_na(dplyr::all_of(env_vars))

# Number of rows
nrow(df_env)

# Number of variables
length(env_vars)

# Observations per group in df_env
print(table(df_env$study_group))

# Separate datasets for readability in later scripts.
df_iolana <- df_env %>%
dplyr::filter(species == butterfly_species)

df_colutea <- df_env %>%
dplyr::filter(species == hostplant_species)

# Number of Iolana iolas observations
nrow(df_iolana)

# Number of Colutea arborescens observations
nrow(df_colutea)

# Still the same number of Iolana iolas and Colutea arborescens observations,
# confirming that no data was lost during the filtering process for the numerical analyses.


# ============================================================
# 8) CREATE SPATIAL OBJECTS FOR MAPS
# ============================================================

# Convert occurrence points to an sf object.
# EPSG:4326 is the standard coordinate reference system for longitude/latitude.

df_sf <- st_as_sf(
  df,
  coords = c("longitude", "latitude"),
  crs = 4326,
  remove = FALSE
)

df_env_sf <- st_as_sf(
  df_env,
  coords = c("longitude", "latitude"),
  crs = 4326,
  remove = FALSE
)

# Get the Switzerland border for maps.
switzerland <- rnaturalearth::ne_countries(
  country = "Switzerland",
  scale = "medium",
  returnclass = "sf"
)

# Bounding box used for Swiss maps.
swiss_bbox <- st_bbox(switzerland)


# ============================================================
# 9) DEFINE A COMMON COLOUR PALETTE
# ============================================================

# A fixed palette is useful to keep the same colours across all figures.
species_cols <- c(
  "Butterfly: Iolana iolas" = "#e77111",
  "Host plant: Colutea arborescens" = "#009e4f"
)

# ============================================================
# 10) QUICK CHECK PLOT
# ============================================================

# This simple map is only a check to make sure that the coordinates and species
# groups are correctly loaded. More polished maps will be produced in later scripts.
windows()

p_check_map <- ggplot() +
  geom_sf(data = switzerland, fill = "grey95", color = "grey50") +
  geom_point(
    data = df,
    aes(x = longitude, y = latitude, color = study_group),
    size = 2,
    alpha = 0.75
  ) +
  scale_color_manual(values = species_cols, na.value = "grey60") +
  coord_sf(
    xlim = c(swiss_bbox["xmin"], swiss_bbox["xmax"]),
    ylim = c(swiss_bbox["ymin"], swiss_bbox["ymax"]),
    expand = FALSE
  ) +
  labs(
    title = "Map of occurrence points",
    x = "Longitude",
    y = "Latitude",
    color = "Study group"
  ) +
  theme_minimal(base_size = 12)

print(p_check_map)


# ============================================================
# 11) SHORT INTERPRETATION FOR THE SCRIPT
# ============================================================

# This first step confirms that the final environmental matrix can be loaded
# and that both study species are present in the dataset. The cleaned dataset
# contains geographic coordinates, topographic variables, climatic variables,
# future climate variables, NDVI and ecological categories. These variables
# will be used in the following scripts to compare the environmental conditions
# of known Iolana iolas sites with the broader set of Colutea arborescens sites.