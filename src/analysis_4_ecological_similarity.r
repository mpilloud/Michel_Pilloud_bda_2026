###############################################################################
# ANALYSIS 4 - ECOLOGICAL SIMILARITY TO IOLANA IOLAS SITES
###############################################################################

# ============================================================
# 0) OBJECTIVE
# ============================================================

# This script identifies Colutea arborescens sites that are environmentally
# similar to known Iolana iolas sites.

# The aim is to answer the conservationm question of the project:
# are there host plant sites in Switzerland with ecological conditions similar
# to the sites where Iolana iolas is known to occur?

# This script must be run after step1_read_matrix.R.
# All required packages and common objects are loaded or created in step 1.

# Objects used from step 1:
# - df
# - env_vars
# - species_cols
# - switzerland
# - swiss_bbox

# ============================================================
# 1) PREPARE DATA FOR ECOLOGICAL SIMILARITY
# ============================================================

# This analysis uses the same numerical environmental variables as
# the PCA and environmental comparison.
similarity_vars <- env_vars

# We use df instead of df_env here because point_id is useful to identify the
# most similar host plant sites.
df_similarity_base <- df %>%
select(
species,
study_group,
point_id,
latitude,
longitude,
all_of(similarity_vars)
) %>%
drop_na(all_of(similarity_vars))

# Quick check of the number of observations used.
print(table(df_similarity_base$study_group))

# Quick check of the variables used in the similarity analysis.
print(similarity_vars)

# ============================================================
# 2) STANDARDIZE ENVIRONMENTAL VARIABLES
# ============================================================

# The environmental variables have different units, for example meters,
# degrees Celsius, precipitation and NDVI.
# All variables are standardized before calculating distances.
# This gives each variable comparable weight in the similarity analysis.
scaled_environment <- scale(
df_similarity_base[, similarity_vars]
)

df_scaled <- bind_cols(
df_similarity_base %>%
select(
species,
study_group,
point_id,
latitude,
longitude
),
as_tibble(scaled_environment)
)

# Keep the original variable names after scaling.
names(df_scaled)[6:ncol(df_scaled)] <- similarity_vars


# ============================================================
# 3) CALCULATE THE MEAN ENVIRONMENTAL PROFILE OF IOLANA IOLAS
# ============================================================

# The mean profile represents the average standardized environmental conditions
# of known Iolana iolas occurrence sites.
iolana_profile <- df_scaled %>%
filter(study_group == "Butterfly: Iolana iolas") %>%
summarise(
across(
all_of(similarity_vars),
~ mean(.x, na.rm = TRUE)
)
)

print(iolana_profile)

# Convert the profile to a numeric vector for distance calculations.
iolana_profile_vector <- as.numeric(
iolana_profile[1, similarity_vars]
)

# ============================================================
# 4) CALCULATE DISTANCE AND SIMILARITY TO IOLANA PROFILE
# ============================================================

# For each site, we calculate the Euclidean distance to the mean Iolana iolas
# environmental profile.

# A smaller distance means that the site is more similar to the average
# environmental conditions of known butterfly sites.

# We calculate the similarity score using the formula:
# similarity_score = 1/(1+distance)

# This transforms distance into a more intuitive score, where higher values
# mean stronger ecological similarity.
df_similarity_scores <- df_scaled %>%
rowwise() %>%
mutate(
distance_to_iolana = sqrt(
sum(
(c_across(all_of(similarity_vars)) - iolana_profile_vector)^2
)
),
similarity_score = 1 / (1 + distance_to_iolana)
) %>%
ungroup()

# Separate host plant and butterfly sites.
df_colutea_similarity <- df_similarity_scores %>%
filter(study_group == "Host plant: Colutea arborescens")

df_iolana_similarity <- df_similarity_scores %>%
filter(study_group == "Butterfly: Iolana iolas")

# For ranking host plant sites, the similarity score of Colutea arborescens
# sites is rescaled between 0 and 1.

# This relative similarity is calculated only among host plant sites.
df_colutea_similarity <- df_colutea_similarity %>%
mutate(
relative_similarity = scales::rescale(
similarity_score,
to = c(0, 1)
)
)

# Quick checks.
summary(df_colutea_similarity$relative_similarity)
summary(df_colutea_similarity$distance_to_iolana)

# ============================================================
# 5) DEFINE HIGH-SIMILARITY HOST PLANT SITES
# ============================================================

# To make the map more restrictive, we define a threshold based on known
# Iolana iolas sites.

# A Colutea arborescens site is considered highly similar if its distance to
# the mean Iolana profile is within the central range of known butterfly sites.

# Here, we use the 75th percentile of distances observed among Iolana iolas
# sites. This means that a host plant site is highlighted only if it is at least
# as close to the Iolana profile as 75% of the known butterfly sites.

iolana_distance_threshold <- quantile(
df_iolana_similarity$distance_to_iolana,
0.75,
na.rm = TRUE
)

df_colutea_similarity <- df_colutea_similarity %>%
mutate(
similarity_class = if_else(
distance_to_iolana <= iolana_distance_threshold,
"High-similarity host plant site",
"Other host plant site"
)
)

# Quick check of the threshold and number of highlighted host plant sites.
print(iolana_distance_threshold)
print(table(df_colutea_similarity$similarity_class))

# ============================================================
# 6) RESTRICTIVE MAP OF ECOLOGICAL SIMILARITY
# ============================================================

# This map shows all Colutea arborescens sites in grey, but highlights only
# the sites that are environmentally close to the mean Iolana iolas profile.

# Known Iolana iolas sites are shown as triangles for reference.
windows()
p_similarity_map <- ggplot() +
geom_sf(
data = switzerland,
fill = "grey97",
color = "grey65",
linewidth = 0.35
) +

# Other host plant sites in grey
geom_point(
data = df_colutea_similarity %>%
filter(similarity_class == "Other host plant site"),
aes(
x = longitude,
y = latitude
),
color = "grey78",
size = 2,
alpha = 0.75
) +

# High-similarity host plant sites
geom_point(
data = df_colutea_similarity %>%
filter(similarity_class == "High-similarity host plant site"),
aes(
x = longitude,
y = latitude,
color = similarity_score
),
size = 2.5,
alpha = 0.95
) +

# Known Iolana sites
geom_point(
data = df_iolana_similarity,
aes(
x = longitude,
y = latitude,
shape = "Known Iolana iolas sites"
),
size = 2.8,
stroke = 0.35,
color = "black",
fill = "#2C7FB8",
alpha = 0.95
) +

scale_color_gradient(
low = "#F3C79B",
high = species_cols["Butterfly: Iolana iolas"],
name = "Similarity\nscore"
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
title = "Host plant sites environmentally close to Iolana iolas",
x = "Longitude",
y = "Latitude"
) +

guides(
color = guide_colorbar(order = 1),
shape = guide_legend(
order = 2,
override.aes = list(
fill = "#2C7FB8",
color = "black",
size = 3
)
)
) +

theme_minimal(base_size = 12) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30"),
legend.position = "right",
panel.grid = element_line(color = "grey90", linewidth = 0.25)
)

print(p_similarity_map)

# ============================================================
# 7) DISTRIBUTION OF DISTANCE TO IOLANA PROFILE
# ============================================================

# This plot shows how close each group is to the mean Iolana iolas
# environmental profile.

# Lower values mean stronger similarity to the average butterfly site.
windows()
p_distance_density <- ggplot(
df_similarity_scores,
aes(
x = distance_to_iolana,
fill = study_group,
color = study_group
)
) +
geom_density(
alpha = 0.25,
linewidth = 0.8
) +
scale_fill_manual(values = species_cols, drop = FALSE) +
scale_color_manual(values = species_cols, drop = FALSE) +
labs(
title = "Distance to the mean Iolana iolas environmental profile",
subtitle = "Lower distance indicates stronger ecological similarity",
x = "Distance to Iolana iolas profile",
y = "Density",
fill = "Study group",
color = "Study group"
) +
theme_bw(base_size = 12) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30"),
legend.position = "bottom"
)

print(p_distance_density)

# ============================================================
# 8) MOST SIMILAR HOST PLANT SITES
# ============================================================

# This table identifies the Colutea arborescens sites with the highest
# ecological similarity to the mean Iolana iolas profile.

# These are not predicted presences. They are host plant sites with
# environmental conditions most similar to known butterfly sites.
top_colutea_similarity_sites <- df_colutea_similarity %>%
arrange(distance_to_iolana) %>%
mutate(
site_rank = row_number(),
site_label = paste0("C", site_rank)
) %>%
select(
site_rank,
site_label,
point_id,
longitude,
latitude,
relative_similarity,
similarity_score,
distance_to_iolana
) %>%
slice_head(n = 50)

print(top_colutea_similarity_sites)

# ============================================================
# 9) MAP OF THE MOST SIMILAR HOST PLANT SITES
# ============================================================

# This map highlights the 50 Colutea arborescens sites with the highest
# ecological similarity to the mean Iolana iolas profile.

# It helps identify where the most representative host plant sites are located.
df_top_colutea_similarity <- df_colutea_similarity %>%
arrange(distance_to_iolana) %>%
mutate(
site_rank = row_number(),
site_label = paste0("C", site_rank)
) %>%
slice_head(n = 50)

windows()
p_top_similarity_map <- ggplot() +
geom_sf(
data = switzerland,
fill = "grey97",
color = "grey65",
linewidth = 0.35
) +

# All host plant sites in the background
geom_point(
data = df_colutea_similarity,
aes(
x = longitude,
y = latitude
),
color = "grey78",
size = 2,
alpha = 0.65
) +

# Top 50 most similar host plant sites
geom_point(
data = df_top_colutea_similarity,
aes(
x = longitude,
y = latitude,
color = relative_similarity
),
size = 3,
alpha = 0.95
) +

# Known Iolana sites
geom_point(
data = df_iolana_similarity,
aes(
x = longitude,
y = latitude,
shape = "Known Iolana iolas sites"
),
size = 2.8,
stroke = 0.35,
color = "black",
fill = "#2C7FB8",
alpha = 0.95
) +

scale_color_gradient(
low = "#F3C79B",
high = species_cols["Butterfly: Iolana iolas"],
limits = c(0, 1),
name = "Relative\nsimilarity"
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
title = "Most similar host plant sites to Iolana iolas",
subtitle = "Orange points highlight the 50 Colutea arborescens sites most similar to the mean butterfly environmental profile",
x = "Longitude",
y = "Latitude"
) +

guides(
color = guide_colorbar(order = 1),
shape = guide_legend(
order = 2,
override.aes = list(
fill = "#2C7FB8",
color = "black",
size = 3
)
)
) +

theme_minimal(base_size = 12) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30"),
legend.position = "right",
panel.grid = element_line(color = "grey90", linewidth = 0.25)
)

print(p_top_similarity_map)

# ============================================================
# 10) INTERPRETATION
# ============================================================

# This ecological similarity analysis identifies Colutea arborescens sites that
# are closest to the mean environmental profile of known Iolana iolas sites.

# The restrictive similarity map shows only host plant sites that fall within
# the central environmental range of known butterfly sites. This avoids
# interpreting all moderately similar Colutea arborescens sites as potentially
# favorable.

# Many of the most similar host plant sites are located in Valais, close
# to the known distribution of Iolana iolas. This supports the idea that the
# butterfly is associated with a specific environmental context within the
# broader distribution of its host plant.
# Some Colutea arborescens sites outside the main area also show
# high similarity to the Iolana iolas profile. These sites could
# represent conservation-interest areas.

# The map of the 50 most similar host plant sites makes it easier to identify
# where the strongest candidate sites are located. These sites are not predicted
# presences, but they are the host plant sites whose environmental conditions
# are closest to the known butterfly profile.

# The density plot shows the degree of overlap between the two species in terms
# of distance to the Iolana iolas environmental profile..

# The similarity score is not a probability of Iolana iolas presence, 
# and it does not account for dispersal,
# population history, habitat management, detection probability or biotic
# interactions other than the presence of the host plant.
