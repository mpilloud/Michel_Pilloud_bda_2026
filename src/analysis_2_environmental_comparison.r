################################################################################
# ANALYSIS 2 - ENVIRONMENTAL COMPARISON BETWEEN SPECIES
###############################################################################

# ============================================================
# 0) OBJECTIVE
# ============================================================

# Goal of this script:
# Compare the environmental conditions of Iolana iolas occurrence sites with
# those of Colutea arborescens occurrence sites.

# Ecological meaning:
# The PCA showed the general multivariate environmental space of both species.
# Here, we compare each environmental variable separately to understand which
# ecological conditions may characterize the known sites of Iolana iolas.

# Main question addressed here:
# Are Iolana iolas sites associated with particular environmental conditions
# compared with the broader set of Colutea arborescens sites?

# This script must be run after step1_read_matrix.R.
# All required packages and common objects are loaded or created in step 1.

# Objects used from step 1:
# - df
# - df_env
# - env_vars
# - eco_cat_vars
# - species_cols

# ============================================================
# 1) PREPARE ENVIRONMENTAL DATA IN LONG FORMAT
# ============================================================

# df_env was already created in step1_read_matrix.R.
# It contains the selected numerical environmental variables and no missing
# values for these variables.

# For plotting several variables together, the data are converted to long format.
df_env_long <- df_env %>%
pivot_longer(
cols = all_of(env_vars),
names_to = "variable",
values_to = "value"
)

# Clean labels for figures.
# The variable labels are used in the figures to make them more readable
# and informative.
variable_labels <- c(
"elevation" = "Elevation",
"slope" = "Slope",
"tas_mean_c" = "Mean annual temp.",
"prec_mean_annual" = "Annual precipitation",
"tas_current_may_c" = "May temp.",
"tas_current_june_c" = "June temp.",
"tas_current_july_c" = "July temp.",
"tas_current_august_c" = "August temp.",
"NDVI" = "NDVI"
)

df_env_long <- df_env_long %>%
  mutate(
    variable_label = dplyr::recode(variable, !!!variable_labels),
    variable_label = factor(variable_label, levels = variable_labels[env_vars])
  )

# Quick checks. 
print(table(df_env$study_group))
print(table(df_env_long$study_group))

# Note:
# The number of rows in df_env_long is larger than in df_env because each
# observation is repeated once for each environmental variable.

# ============================================================
# 2) BOXPLOTS AND VIOLIN PLOTS
# ============================================================

# This plot compares the distribution of each numerical environmental variable
# between Iolana iolas and Colutea arborescens.

windows()
p_env_box <- ggplot(
df_env_long,
aes(
x = study_group,
y = value,
fill = study_group
)
) +
geom_violin(
trim = FALSE,
alpha = 0.35,
color = NA
) +
geom_boxplot(
width = 0.18,
outlier.shape = NA,
alpha = 0.85
) +
geom_jitter(
aes(color = study_group),
width = 0.12,
size = 0.45,
alpha = 0.20,
show.legend = FALSE
) +
facet_wrap(
~ variable_label,
scales = "free_y",
ncol = 3
) +
scale_fill_manual(values = species_cols, drop = FALSE) +
scale_color_manual(values = species_cols, drop = FALSE) +
labs(
title = "Environmental conditions at butterfly and host plant sites",
subtitle = "Comparison of numerical topographic, climatic and vegetation variables",
x = NULL,
y = "Environmental value",
fill = "Study group"
) +
theme_bw(base_size = 12) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30"),
axis.text.x = element_blank(),
axis.ticks.x = element_blank(),
legend.position = "bottom"
)

print(p_env_box)

# ============================================================
# 3) DENSITY PLOTS FOR KEY VARIABLES
# ============================================================

# This plot focuses on a subset of key environmental variables that are likely
# to be ecologically relevant for Iolana iolas. It compares the density
# distribution of these variables between the butterfly and the host plant.
key_env_vars <- c(
"elevation",
"slope",
"tas_mean_c",
"prec_mean_annual",
"NDVI"
)

# Security check to avoid errors if some variables are missing
key_env_vars <- intersect(key_env_vars, env_vars)

# The density plots can help visualize differences in the distribution of
# environmental conditions between the two species, which may not be fully
# captured by the PCA. They can also help identify specific variables that show
# more distinct patterns between butterfly and host plant sites, which could be
# important for understanding the ecological requirements of Iolana iolas and
# for conservation planning.
windows()
p_env_density <- ggplot(
  df_env_long %>%
    filter(variable %in% key_env_vars),
  aes(
    x = value,
    fill = study_group,
    color = study_group
  )
) +
  geom_density(
    alpha = 0.25,
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ variable_label,
    scales = "free",
    ncol = 2
  ) +
  scale_fill_manual(values = species_cols, drop = FALSE) +
  scale_color_manual(values = species_cols, drop = FALSE) +
  labs(
    title = "Distribution of key environmental variables",
    x = "Environmental value",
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

print(p_env_density)


# ============================================================
# 4) CLIMATE SPACE
# ============================================================

# This plot shows the climatic position of each occurrence point using mean
# annual temperature and annual precipitation.

# It helps visualize whether Iolana iolas occurs in a specific part of the
# climatic space occupied by Colutea arborescens.

windows()
if (all(c("tas_mean_c", "prec_mean_annual") %in% names(df_env))) {

p_climate_space <- ggplot(
df_env,
aes(
x = tas_mean_c,
y = prec_mean_annual,
color = study_group
)
) +
geom_point(
size = 2.2,
alpha = 0.7
) +
scale_color_manual(values = species_cols, drop = FALSE) +
labs(
title = "Climate space of Iolana iolas and Colutea arborescens",
subtitle = "Mean annual temperature versus annual precipitation",
x = "Mean annual temperature",
y = "Annual precipitation",
color = "Study group"
) +
theme_bw(base_size = 12) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30"),
legend.position = "bottom"
)

print(p_climate_space)
}

# ============================================================
# 5) SEASONAL TEMPERATURE PROFILE
# ============================================================

# Iolana iolas is active during the warm season, so seasonal temperatures may
# be ecologically more relevant than annual temperature alone.
# This plot compares May-August temperatures between the butterfly and the host
# plant occurrence sites.

seasonal_temp_vars <- c(
"tas_current_may_c",
"tas_current_june_c",
"tas_current_july_c",
"tas_current_august_c"
)

seasonal_temp_vars <- intersect(seasonal_temp_vars, names(df_env))

if (length(seasonal_temp_vars) > 0) {

df_seasonal_temp <- df_env %>%
dplyr::select(
study_group,
dplyr::all_of(seasonal_temp_vars)
) %>%
tidyr::pivot_longer(
cols = dplyr::all_of(seasonal_temp_vars),
names_to = "month_variable",
values_to = "temperature"
) %>%
dplyr::mutate(
month = dplyr::case_when(
month_variable == "tas_current_may_c" ~ "May",
month_variable == "tas_current_june_c" ~ "June",
month_variable == "tas_current_july_c" ~ "July",
month_variable == "tas_current_august_c" ~ "August",
TRUE ~ month_variable
),
month_number = dplyr::case_when(
month == "May" ~ 1,
month == "June" ~ 2,
month == "July" ~ 3,
month == "August" ~ 4,
TRUE ~ NA_real_
)
)

seasonal_temp_summary <- df_seasonal_temp %>%
dplyr::group_by(study_group, month, month_number) %>%
dplyr::summarise(
mean_temp = mean(temperature, na.rm = TRUE),
q25 = quantile(temperature, 0.25, na.rm = TRUE),
q75 = quantile(temperature, 0.75, na.rm = TRUE),
.groups = "drop"
)

windows()

p_seasonal_temp <- ggplot(
seasonal_temp_summary,
aes(
x = month_number,
y = mean_temp,
color = study_group,
fill = study_group,
group = study_group
)
) +
geom_ribbon(
aes(
ymin = q25,
ymax = q75
),
alpha = 0.18,
color = NA
) +
geom_line(linewidth = 1) +
geom_point(size = 2.5) +
scale_x_continuous(
breaks = 1:4,
labels = c("May", "June", "July", "August")
) +
scale_color_manual(values = species_cols, drop = FALSE) +
scale_fill_manual(values = species_cols, drop = FALSE) +
labs(
title = "Warm-season temperature profile",
subtitle = "Mean monthly temperature from May to August",
x = "Month",
y = "Temperature",
color = "Study group",
fill = "Study group"
) +
theme_bw(base_size = 12) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30"),
legend.position = "bottom"
)

print(p_seasonal_temp)
}

# ============================================================
# 6) CATEGORICAL ECOLOGICAL COMPARISON
# ============================================================

# Here, we compare the proportion of observations in each category between
# Iolana iolas and Colutea arborescens.

# Moisture is not included here because it was not very informative in the
# previous visual exploration.
cat_vars_comparison <- c(
"Landcover",
"Climate_Re",
"aspect_class"
)

cat_vars_comparison <- intersect(cat_vars_comparison, eco_cat_vars)

if (length(cat_vars_comparison) > 0) {

cat_variable_labels <- c(
"Landcover" = "Land cover",
"Climate_Re" = "Climate regime",
"aspect_class" = "Aspect"
)

df_cat_long <- df %>%
dplyr::select(
study_group,
dplyr::all_of(cat_vars_comparison)
) %>%
tidyr::pivot_longer(
cols = dplyr::all_of(cat_vars_comparison),
names_to = "variable",
values_to = "category"
) %>%
dplyr::filter(
!is.na(study_group),
!is.na(category)
) %>%
dplyr::mutate(
variable_label = dplyr::recode(variable, !!!cat_variable_labels),
category = as.factor(category)
)

df_cat_percent <- df_cat_long %>%
dplyr::count(study_group, variable_label, category) %>%
dplyr::group_by(study_group, variable_label) %>%
dplyr::mutate(
proportion = n / sum(n),
percent = proportion * 100
) %>%
dplyr::ungroup()

windows()

p_cat_env <- ggplot(
df_cat_percent,
aes(
x = category,
y = percent,
fill = study_group
)
) +
geom_col(
position = position_dodge(width = 0.8),
width = 0.7
) +
coord_flip() +
facet_wrap(
~ variable_label,
scales = "free_y",
ncol = 1
) +
scale_fill_manual(values = species_cols, drop = FALSE) +
labs(
title = "Categorical ecological conditions",
subtitle = "Proportion of observations in each ecological category",
x = NULL,
y = "Observations (%)",
fill = "Study group"
) +
theme_bw(base_size = 12) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30"),
legend.position = "bottom"
)

print(p_cat_env)
}

# ============================================================
# 7) INTERPRETATION
# ============================================================

# The environmental comparison shows that Iolana iolas is not separated from
# Colutea arborescens by a single environmental variable. The butterfly
# seems to occur within a particular subset of the environmental conditions
# occupied by its host plant.

# Elevation, slope, precipitation, NDVI and temperature all show
# similar distributions between the two species.
# like in the environmental comparison, the butterfly sites seem
# to be a subset of the host plant sites. This suggests that no single
# variable is sufficient to explain the restricted distribution of Iolana iolas.

# Slope and aspect remain ecologically relevant because Iolana iolas seems
# more associated with exposed and relatively warm topographic conditions.
# This is consistent with the butterfly's preference for open habitats
# and its thermophilous nature.

# When it comes to land cover and aspect, Iolana iolas
# appears more associated to southern exposures, cool temperate climates
# and open land cover types, while Colutea arborescens is a bit more
# broadly distributed.
# This suggests that Iolana iolas may have more specific habitat requirements
# related to microclimate and vegetation structure
# This could explain why Iolana iolas has a more restricted distribution, 
# as it may require specific combinations

# These results support the hypothesis that Colutea arborescens is
# necessary but not sufficient for Iolana iolas. Potentially favorable sites are
# likely defined by a combination of host plant presence, topography, climate,
# vegetation structure and land cover.
