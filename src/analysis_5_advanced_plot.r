###############################################################################
# ANALYSIS 5 - INTERACTIVE EXPLORATION OF CANDIDATE HOST PLANT SITES
###############################################################################

# This script must be run after:
# - step1_read_matrix.r
# - analysis_4_ecological_similarity.r

# It creates:
# 1. an interactive map of the top 50 candidates Colutea arborescens sites
# 2. an interactive hotspot map across Switzerland


# ============================================================
# 0) QUICK CHECK
# ============================================================

# Before running the full script, we check that all required objects are present.
required_objects <- c(
  "df",
  "df_colutea_similarity",
  "df_iolana_similarity",
  "switzerland",
  "swiss_bbox",
  "species_cols"
)

missing_objects <- required_objects[!sapply(required_objects, exists)]

if (length(missing_objects) > 0) {
  stop(
    "Analysis 5 cannot run. Missing objects: ",
    paste(missing_objects, collapse = ", ")
  )
}


# ============================================================
# 1) SELECT THE TOP 50 MOST SIMILAR HOST PLANT SITES
# ============================================================

# These are the 50 Colutea arborescens sites with the shortest distance to
# the mean Iolana iolas environmental profile.
df_top_colutea_similarity <- df_colutea_similarity %>%
  arrange(distance_to_iolana) %>%
  mutate(
    site_rank = row_number(),
    site_label = paste0("C", site_rank)
  ) %>%
  slice_head(n = 50)

print(
  df_top_colutea_similarity %>%
    select(
      site_rank,
      site_label,
      point_id,
      longitude,
      latitude,
      relative_similarity,
      similarity_score,
      distance_to_iolana
    )
)


# ============================================================
# 2) PREPARE RAW ENVIRONMENTAL VALUES
# ============================================================

# We add original environmental values from df.
# This makes the tooltip easier to read.
df_raw_environment <- df %>%
  mutate(point_id = as.character(point_id)) %>%
  select(
    point_id,
    elevation,
    slope,
    tas_mean_c,
    prec_mean_annual,
    NDVI,
    Landcover,
    aspect_class
  ) %>%
  distinct(point_id, .keep_all = TRUE) %>%
  rename(
    elevation_raw = elevation,
    slope_raw = slope,
    tas_mean_c_raw = tas_mean_c,
    prec_mean_annual_raw = prec_mean_annual,
    NDVI_raw = NDVI,
    Landcover_raw = Landcover,
    aspect_class_raw = aspect_class
  )


# ============================================================
# 3) PREPARE DATA FOR INTERACTIVE PLOTS
# ============================================================

# Prepare Colutea arborescens sites for the interactive map.
df_colutea_plotly <- df_colutea_similarity %>%
dplyr::mutate(point_id = as.character(point_id)) %>%
dplyr::left_join(
df_raw_environment,
by = "point_id"
) %>%
dplyr::mutate(
candidate_class = dplyr::if_else(
point_id %in% as.character(df_top_colutea_similarity$point_id),
"Top 50 candidate Colutea sites",
"Other Colutea sites"
),
tooltip = paste0(
"Species: Colutea arborescens",
"<br>Point ID: ", point_id,
"<br>Class: ", candidate_class,
"<br>Relative similarity: ", round(relative_similarity, 3),
"<br>Similarity score: ", round(similarity_score, 3),
"<br>Distance to Iolana profile: ", round(distance_to_iolana, 3),
"<br>Elevation: ", round(elevation_raw, 1), " m",
"<br>Slope: ", round(slope_raw, 1),
"<br>Mean annual temperature: ", round(tas_mean_c_raw, 2), " °C",
"<br>Annual precipitation: ", round(prec_mean_annual_raw, 1),
"<br>NDVI: ", round(NDVI_raw, 3),
"<br>Land cover: ", Landcover_raw,
"<br>Aspect: ", aspect_class_raw
)
)

# Keep only the top 50 candidate Colutea sites.
df_top_colutea_plotly <- df_colutea_plotly %>%
dplyr::filter(candidate_class == "Top 50 candidate Colutea sites")

# Prepare known Iolana iolas sites for the interactive map.
df_iolana_plotly <- df_iolana_similarity %>%
dplyr::mutate(point_id = as.character(point_id)) %>%
dplyr::left_join(
df_raw_environment,
by = "point_id"
) %>%
dplyr::mutate(
tooltip = paste0(
"Species: Iolana iolas",
"<br>Known butterfly occurrence",
"<br>Point ID: ", point_id,
"<br>Similarity score: ", round(similarity_score, 3),
"<br>Distance to Iolana profile: ", round(distance_to_iolana, 3),
"<br>Elevation: ", round(elevation_raw, 1), " m",
"<br>Slope: ", round(slope_raw, 1),
"<br>Mean annual temperature: ", round(tas_mean_c_raw, 2), " °C",
"<br>Annual precipitation: ", round(prec_mean_annual_raw, 1),
"<br>NDVI: ", round(NDVI_raw, 3),
"<br>Land cover: ", Landcover_raw,
"<br>Aspect: ", aspect_class_raw
)
)

# Quick checks
print(nrow(df_colutea_plotly))
print(nrow(df_top_colutea_plotly))
print(nrow(df_iolana_plotly))


# ============================================================
# 4) PREPARE LAKES
# ============================================================


# Natural Earth has different lake layers.
# The "lakes_europe" layer contains many European lakes, but some large border
# lakes can be missing or incomplete.
# The general "lakes" layer contains larger lakes, such as Lake Geneva and Lake
# Constance.

# Therefore, both layers are combined.
lakes_europe <- rnaturalearth::ne_download(
scale = 10,
type = "lakes_europe",
category = "physical",
returnclass = "sf"
)

lakes_world <- rnaturalearth::ne_download(
scale = 10,
type = "lakes",
category = "physical",
returnclass = "sf"
)

# Keep only the geometry column.
# This avoids problems because the two layers do not always have the same
# attribute columns.
lakes_europe_simple <- lakes_europe %>%
sf::st_transform(4326) %>%
sf::st_make_valid() %>%
select(geometry)

lakes_world_simple <- lakes_world %>%
sf::st_transform(4326) %>%
sf::st_make_valid() %>%
select(geometry)

# Combine both lake datasets.
lakes_all <- bind_rows(
lakes_europe_simple,
lakes_world_simple
)

# Create a slightly larger bounding box around Switzerland.
# This keeps border lakes such as Lake Geneva and Lake Constance.
swiss_bbox_extended <- swiss_bbox

swiss_bbox_extended["xmin"] <- swiss_bbox_extended["xmin"] - 0.15
swiss_bbox_extended["xmax"] <- swiss_bbox_extended["xmax"] + 0.15
swiss_bbox_extended["ymin"] <- swiss_bbox_extended["ymin"] - 0.15
swiss_bbox_extended["ymax"] <- swiss_bbox_extended["ymax"] + 0.15

# Crop lakes to the extended Swiss map extent.
# We do not intersect with the Switzerland polygon, because border lakes can be
# partly outside the country polygon and would otherwise disappear.
lakes_switzerland <- suppressWarnings(
lakes_all %>%
sf::st_crop(swiss_bbox_extended) %>%
sf::st_make_valid()
)

# Remove empty geometries if present.
lakes_switzerland <- lakes_switzerland[!sf::st_is_empty(lakes_switzerland), ]

# Add an ID for each lake object.
lakes_switzerland <- lakes_switzerland %>%
mutate(lake_id = row_number())

# Convert each lake polygon separately to coordinates.
# This avoids grouping problems when drawing the lakes with geom_polygon() and
# then converting the map with ggplotly().
lake_coords_list <- lapply(seq_len(nrow(lakes_switzerland)), function(i) {

coords_i <- as.data.frame(
sf::st_coordinates(lakes_switzerland[i, ])
)

coords_i$lake_id <- lakes_switzerland$lake_id[i]

coords_i
})

lake_coords <- dplyr::bind_rows(lake_coords_list)

# Create a unique group for each polygon part of each lake.
group_cols <- intersect(
c("lake_id", "L1", "L2", "L3"),
names(lake_coords)
)

lake_coords <- lake_coords %>%
mutate(
lake_group = do.call(
interaction,
c(across(all_of(group_cols)), drop = TRUE)
)
)

print(nrow(lakes_switzerland))

# ============================================================
# 5) INTERACTIVE MAP OF THE TOP CANDIDATE SITES
# ============================================================

# This map shows:
# - all Colutea sites in grey
# - the top 50 candidate Colutea sites in orange
# - known Iolana iolas sites as purple triangles

p_map_plotly <- ggplot() +
  
  # Lakes
  geom_sf(
    data = lakes_switzerland,
    fill = "#BFDDF5",
    color = "#8CB9E0",
    linewidth = 0.25,
    alpha = 0.95,
    inherit.aes = FALSE
  ) +
  
  # All host plant sites
  geom_point(
    data = df_colutea_plotly,
    aes(
      x = longitude,
      y = latitude,
      text = tooltip
    ),
    color = "grey78",
    size = 1.8,
    alpha = 0.55
  ) +
  
  # Top 50 candidate sites
  geom_point(
    data = df_top_colutea_plotly,
    aes(
      x = longitude,
      y = latitude,
      color = relative_similarity,
      text = tooltip
    ),
    size = 3,
    alpha = 0.95
  ) +
  
  # Known Iolana sites
  geom_point(
    data = df_iolana_plotly,
    aes(
      x = longitude,
      y = latitude,
      text = tooltip,
      shape = "Known Iolana iolas sites"
    ),
    size = 2.8,
    stroke = 0.35,
    color = "black",
    fill = "#2C7FB8",
    alpha = 0.95
  ) +
  
  # Switzerland border
  geom_sf(
    data = switzerland,
    fill = NA,
    color = "grey55",
    linewidth = 1
  ) +
  
  scale_color_gradient(
    low = "#F3C79B",
    high = species_cols["Butterfly: Iolana iolas"],
    limits = c(0, 1),
    name = "Relative similarity"
  ) +
  
  scale_shape_manual(
    name = NULL,
    values = c("Known Iolana iolas sites" = 24)
  ) +
  
  coord_sf(
    xlim = c(swiss_bbox["xmin"], swiss_bbox["xmax"]),
    ylim = c(swiss_bbox["ymin"], swiss_bbox["ymax"]),
    expand = FALSE
  ) +
  
  labs(
    title = "Map of candidate host plant sites",
    x = "Longitude",
    y = "Latitude"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey30"),
    legend.position = "right"
  )

interactive_map <- plotly::ggplotly(
  p_map_plotly,
  tooltip = "text"
)
print(interactive_map)


# ============================================================
# 6) INTERACTIVE HOTSPOT MAP
# ============================================================

# This interactive map shows where the strongest candidate Colutea sites are
# spatially concentrated.

# ------------------------------------------------------------
# 6.1) Select the 100 strongest candidate host plant sites
# ------------------------------------------------------------

n_hotspot_sites <- 100

df_hotspot_colutea <- df_colutea_plotly %>%
  arrange(distance_to_iolana) %>%
  mutate(
    hotspot_rank = row_number(),
    hotspot_label = paste0("H", hotspot_rank),
    tooltip = paste0(
      tooltip,
      "<br>Hotspot rank: ", hotspot_rank
    )
  ) %>%
  slice_head(n = n_hotspot_sites)


# ------------------------------------------------------------
# 6.2) Create a smooth hotspot surface
# ------------------------------------------------------------

hotspot_density <- MASS::kde2d(
  x = df_hotspot_colutea$longitude,
  y = df_hotspot_colutea$latitude,
  n = 250,
  lims = c(
    swiss_bbox["xmin"],
    swiss_bbox["xmax"],
    swiss_bbox["ymin"],
    swiss_bbox["ymax"]
  )
)

df_hotspot_surface <- expand.grid(
  longitude = hotspot_density$x,
  latitude = hotspot_density$y
)

df_hotspot_surface$density <- as.vector(hotspot_density$z)

df_hotspot_surface <- df_hotspot_surface %>%
  mutate(
    density_scaled = scales::rescale(density, to = c(0, 1))
  )

# ------------------------------------------------------------
# 6.3) Keep only the part inside Switzerland
# ------------------------------------------------------------

# Prepare Switzerland polygon in longitude / latitude coordinates.
# This is used to keep only hotspot pixels inside Switzerland.

switzerland_4326 <- sf::st_transform(switzerland, 4326) %>%
  sf::st_make_valid()

df_hotspot_surface_sf <- df_hotspot_surface %>%
  sf::st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326,
    remove = FALSE
  )

inside_switzerland <- lengths(
  sf::st_intersects(
    df_hotspot_surface_sf,
    switzerland_4326
  )
) > 0

df_hotspot_surface <- df_hotspot_surface[inside_switzerland, ]

# ------------------------------------------------------------
# 6.4) Create the hotspot map
# ------------------------------------------------------------

p_hotspot_map <- ggplot() +
  
  # Hotspot layer
  geom_raster(
    data = df_hotspot_surface,
    aes(
      x = longitude,
      y = latitude,
      fill = density_scaled
    ),
    alpha = 0.72,
    interpolate = TRUE
  ) +
  
  # Lakes
  geom_sf(
    data = lakes_switzerland,
    fill = "#BFDDF5",
    color = "#8CB9E0",
    linewidth = 0.25,
    alpha = 0.95,
    inherit.aes = FALSE
  ) +
  
  # All host plant sites
  geom_point(
    data = df_colutea_plotly,
    aes(
      x = longitude,
      y = latitude,
      text = tooltip
    ),
    color = "grey72",
    size = 1.5,
    alpha = 0.28
  ) +
  
  # 100 best candidate sites
  geom_point(
    data = df_hotspot_colutea,
    aes(
      x = longitude,
      y = latitude,
      color = relative_similarity,
      text = tooltip
    ),
    size = 2.5,
    alpha = 0.95
  ) +
  
  # Known Iolana sites
  geom_point(
    data = df_iolana_plotly,
    aes(
      x = longitude,
      y = latitude,
      text = tooltip,
      shape = "Known Iolana iolas sites"
    ),
    size = 2.8,
    stroke = 0.35,
    color = "black",
    fill = "#2C7FB8",
    alpha = 0.95
  ) +
  
  # Switzerland border on top
  geom_sf(
    data = switzerland,
    fill = NA,
    color = "grey55",
    linewidth = 1
  ) +
  
  scale_fill_gradientn(
    colours = c(
      "#FDE725",
      "#B8DE29",
      "#73D055",
      "#2A788E",
      "#414487",
      "#440154"
    ),
    limits = c(0, 1),
    name = "Candidate hotspot"
  ) +
  
  scale_color_gradient(
    low = "#F3C79B",
    high = species_cols["Butterfly: Iolana iolas"],
    limits = c(0, 1),
    name = "Relative similarity"
  ) +
  
  scale_shape_manual(
    name = NULL,
    values = c("Known Iolana iolas sites" = 24)
  ) +
  
  coord_sf(
    xlim = c(swiss_bbox["xmin"], swiss_bbox["xmax"]),
    ylim = c(swiss_bbox["ymin"], swiss_bbox["ymax"]),
    expand = FALSE
  ) +
  
  labs(
    title = "Interactive hotspot map of candidate host plant sites",
    subtitle = "Hotspot surface across Switzerland based on the 100 Colutea arborescens sites most similar to known Iolana iolas sites",
    x = "Longitude",
    y = "Latitude"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey30"),
    legend.position = "right",
    panel.grid = element_line(color = "grey90", linewidth = 0.25)
  )


interactive_hotspot_map <- plotly::ggplotly(
  p_hotspot_map,
  tooltip = "text"
)
print(interactive_hotspot_map)

# ============================================================
# 7) INTERPRETATION
# ============================================================

# The first interactive map shows the location of the host plant sites that are
# environmentally most similar to Iolana iolas sites. Most of the strongest
# candidate sites are located in Valais, close to the known distribution
# of the butterfly. This supports the idea that the environmental conditions
# found in Valais are particularly important for Iolana iolas.

# Some candidate sites also occur outside Valais. These
# sites are interesting because they share environmental characteristics with
#  butterfly sites, even if Iolana iolas has not been recorded there.

# The hotspot map gives a broader view of the spatial pattern. It shows where
# the most similar host plant sites are concentrated across Switzerland. The
# strongest hotspot appears in Valais, which is consistent with what we discussed
# in the first map.
# Other regions show weaker or more scattered candidate areas.

# This suggests that potential conservation-interest areas are not evenly
# distributed across Switzerland. They are mainly concentrated in regions where
# host plant sites share environmental conditions with known butterfly sites.
