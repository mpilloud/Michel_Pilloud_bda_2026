###############################################################################
# ANALYSIS 3 - RANDOM FOREST VARIABLE IMPORTANCE
###############################################################################

# ============================================================
# 0) OBJECTIVE
# ============================================================

# This script uses a Random Forest classification to identify which
# environmental variables best distinguish Iolana iolas sites from
# Colutea arborescens sites.

# The Random Forest is used to:
# 1. Identify important environmental variables
# 2. Compare the environmental profile of butterfly sites and host plant sites
# 3. Calculate an "Iolana-like" classification score for host plant sites

# This script must be run after step1_read_matrix.R.
# All required packages and common objects are loaded or created in step 1.

# Objects used from step 1:
# - df
# - env_vars
# - eco_cat_vars
# - species_cols
# - switzerland
# - swiss_bbox

# ============================================================
# 1) PREPARE DATA FOR RANDOM FOREST
# ============================================================

# Select the numerical and categorical predictors used by the Random Forest.
rf_vars <- unique(c(env_vars, eco_cat_vars))

# Prepare the Random Forest dataset.
# The model needs a response variable without spaces, the selected predictors,
# coordinates for mapping, and no missing values in the predictors.
rf_df <- df %>%
  select(
    species,
    study_group,
    latitude,
    longitude,
    point_id,
    all_of(rf_vars)
  ) %>%
  drop_na(all_of(rf_vars)) %>%
  mutate(
    rf_response = case_when(
      study_group == "Butterfly: Iolana iolas" ~ "Iolana_iolas",
      study_group == "Host plant: Colutea arborescens" ~ "Colutea_arborescens"
    ),
    rf_response = factor(
      rf_response,
      levels = c("Colutea_arborescens", "Iolana_iolas")
    )
  )

# Quick check of the number of observations used in the Random Forest.
print(table(rf_df$rf_response))


# ============================================================
# 2) REMOVE NON-INFORMATIVE PREDICTORS
# ============================================================

# Variables with only one unique value cannot help the Random Forest.
# They are removed before running the model.
predictor_data <- rf_df %>%
select(all_of(rf_vars))

n_unique_values <- sapply(
predictor_data,
function(x) length(unique(x[!is.na(x)]))
)

rf_predictors_used <- names(n_unique_values[n_unique_values > 1])

# Quick check of the predictors used.
print(rf_predictors_used)


# ============================================================
# 3) RUN RANDOM FOREST MODEL
# ============================================================

# The dataset contains more Colutea arborescens observations than Iolana iolas
# observations. To avoid giving too much weight to the most common class, the
# Random Forest is run with balanced sampling.
rf_train <- rf_df %>%
select(
rf_response,
all_of(rf_predictors_used)
)

class_counts <- table(rf_train$rf_response)

balanced_sample_size <- rep(
min(class_counts),
length(class_counts)
)

names(balanced_sample_size) <- names(class_counts)

set.seed(123)

rf_model <- randomForest(
rf_response ~ .,
data = rf_train,
ntree = 500,
importance = TRUE,
sampsize = balanced_sample_size
)

# Print model summary.
print(rf_model)

# Confusion matrix.
rf_confusion <- rf_model$confusion
print(rf_confusion)

# The Random Forest classified most Iolana iolas sites correctly. This suggests
# that butterfly sites have a recognizable environmental profile.
# However, a number of Colutea arborescens sites were classified as
# Iolana-like, this indicates that some host plant sites share environmental
# conditions with known butterfly sites.

# The  OOB error rate was about 24%. This confirms that the two groups are
# not completely separated in environmental space. This supports the idea that
# Colutea arborescens is necessary but not sufficient for Iolana iolas.


# ============================================================
# 4) VARIABLE IMPORTANCE
# ============================================================

# Variable importance indicates which predictors are most useful for separating
# Iolana iolas sites from Colutea arborescens sites in the Random Forest model.
rf_importance_raw <- randomForest::importance(rf_model)

rf_importance <- as.data.frame(rf_importance_raw) %>%
rownames_to_column("variable")

# Use MeanDecreaseAccuracy as the variable importance metric.
# Higher values indicate variables that improve the classification of the two groups.
importance_column <- "MeanDecreaseAccuracy"

rf_importance <- rf_importance %>%
mutate(
importance = .data[[importance_column]],
variable_label = dplyr::recode(
variable,
"elevation" = "Elevation",
"slope" = "Slope",
"tas_mean_c" = "Mean annual temp.",
"prec_mean_annual" = "Annual precipitation",
"tas_current_may_c" = "May temp.",
"tas_current_june_c" = "June temp.",
"tas_current_july_c" = "July temp.",
"tas_current_august_c" = "August temp.",
"NDVI" = "NDVI",
"Temperatur" = "Temperature class",
"Moisture" = "Moisture",
"Landcover" = "Land cover",
"Landforms" = "Landforms",
"Climate_Re" = "Climate regime",
"W_Ecosystm" = "World ecosystem",
"aspect_class" = "Aspect",
.default = variable
)
) %>%
arrange(desc(importance))

print(rf_importance)

# ============================================================
# 5) PLOT VARIABLE IMPORTANCE
# ============================================================

# This plot shows which environmental variables contribute most to the
# distinction between butterfly sites and host plant sites.
windows()
p_rf_importance <- ggplot(
rf_importance,
aes(
x = reorder(variable_label, importance),
y = importance
)
) +
geom_col(fill = "grey45") +
coord_flip() +
labs(
title = "Random Forest variable importance",
subtitle = "Variables distinguishing Iolana iolas sites from host plant sites",
x = "Environmental variable",
y = importance_column
) +
theme_classic(base_size = 13) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30")
)

print(p_rf_importance)

# ============================================================
# 6) CALCULATE IOLANA-LIKE CLASSIFICATION SCORE
# ============================================================

# The Random Forest can also return, for each occurrence point, the proportion
# of trees that classified the point as Iolana iolas.

# Here, this value is interpreted as an "Iolana-like classification score".
rf_probabilities <- predict(
rf_model,
newdata = rf_train,
type = "prob"
)

rf_predictions <- rf_df %>%
mutate(
iolana_like_score = rf_probabilities[, "Iolana_iolas"]
)

# Quick check of the score distribution.
summary(rf_predictions$iolana_like_score)

# The Iolana-like score ranges from 0 to 1. In this model, many sites receive
# either very low or very high scores, showing that the Random Forest often
# classifies sites clearly as either Colutea-like or Iolana-like.


# ============================================================
# 7) MAP OF IOLANA-LIKE HOST PLANT SITES
# ============================================================

# This map shows Colutea arborescens sites coloured according to their
# Iolana-like classification score.
# Known Iolana iolas sites are added as a reference with a distinct symbol.

df_colutea_rf <- rf_predictions %>%
  filter(study_group == "Host plant: Colutea arborescens")

df_iolana_rf <- rf_predictions %>%
  filter(study_group == "Butterfly: Iolana iolas")

windows()

p_rf_map <- ggplot() +
  geom_sf(
    data = switzerland,
    fill = "grey97",
    color = "grey65",
    linewidth = 0.35
  ) +
  
  # Host plant sites coloured by Random Forest score
  geom_point(
    data = df_colutea_rf,
    aes(
      x = longitude,
      y = latitude,
      color = iolana_like_score
    ),
    size = 2.2,
    alpha = 0.95
  ) +
  
  # Known Iolana sites shown with a distinct symbol
  geom_point(
    data = df_iolana_rf,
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
    low = "grey82",
    high = species_cols["Butterfly: Iolana iolas"],
    limits = c(0, 1),
    name = "Iolana-like\nscore"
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
    title = "Iolana-like classification score of host plant sites",
    subtitle = "Host plant sites are coloured by Random Forest score and known butterfly sites are shown with a distinct symbol",
    x = "Longitude",
    y = "Latitude"
  ) +
  
  guides(
    color = guide_colorbar(order = 1),
    shape = guide_legend(order = 2)
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey30"),
    legend.position = "right",
    panel.grid = element_line(color = "grey90", linewidth = 0.25)
  )

print(p_rf_map)


# ============================================================
# 9) TOP HOST PLANT SITES ACCORDING TO RANDOM FOREST SCORE
# ============================================================

# This table identifies the Colutea arborescens sites with the highest
# Iolana-like classification score.

top_colutea_rf_sites <- df_colutea_rf %>%
arrange(desc(iolana_like_score)) %>%
select(
point_id,
longitude,
latitude,
iolana_like_score,
all_of(rf_predictors_used)
) %>%
slice_head(n = 30)

print(top_colutea_rf_sites)

# ============================================================
# 10) INTERPRETATION
# ============================================================


# The Random Forest analysis shows that Iolana iolas sites have a
# recognizable profile compared with Colutea arborescens sites.
# The OOB error rate is about 24%, which indicates
# that the model can distinguish the two groups relatively well, but not
# perfectly.
# This imperfect separation is meaningful. It suggests that Iolana
# iolas does not occupy a completely unique environmental space. It is a
# subset of the environmental conditions available within the distribution of
# its host plant.

# The most important variables are related to warm-season temperature,
# elevation, slope, NDVI and annual precipitation. This
# suggests that the environmental profile associated with Iolana iolas sites is
# shaped by a combination of seasonal climate, topography and vegetation
# structure as we have already seen in the previous analyses.

# The map of Iolana-like classification scores shows that the highest-scoring
# Colutea arborescens sites are mostly located close to the known Iolana iolas
# distribution in Valais.

# Some Colutea arborescens sites outside the main area also receive
# intermediate or high Iolana-like scores. These sites might share
# characteristics with butterfly sites. This could represent
# conservation-interest areas for further exploration.

# However, the Iolana-like score must be interpreted cautiously. It is not a
# true probability of Iolana iolas presence.
# High-scoring host plant sites should be interpreted as
# environmentally similar to butterfly sites, not as confirmed 
# habitats or predicted presences.