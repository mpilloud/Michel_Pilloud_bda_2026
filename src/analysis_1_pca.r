###############################################################################
# ANALYSIS 1 - PCA OF ENVIRONMENTAL CONDITIONS
###############################################################################

# ============================================================
# 0) OBJECTIVE
# ============================================================

# This script uses a Principal Component Analysis (PCA) to visualize the
# environmental space occupied by Iolana iolas and Colutea arborescens.
# The aim is to determine whether Iolana iolas occurs in a restricted part of
# the broader environmental space occupied by its host plant, Colutea arborescens.

# This script must be run after step1_read_matrix.R.
# All required packages and common objects are loaded or created in step 1.

# Objects used from step 1:
# - df_env
# - env_vars
# - species_cols

# ============================================================
# 1) PREPARE DATA FOR PCA
# ============================================================

# PCA requires numerical variables and no missing values.
# df_env was already created in step1_read_matrix.R and contains the selected
# environmental variables without missing values.
df_pca <- df_env

# Variables used in the PCA.
pca_vars_used <- env_vars

# Quick checks.
print(table(df_pca$study_group))
print(pca_vars_used)

# ============================================================
# 2) RUN PCA
# ============================================================

# The variables are centered and scaled because they have different units:
# elevation is in meters, temperature is in °C, precipitation has its own unit,
# and NDVI is unitless.
pca_res <- prcomp(
df_pca[, pca_vars_used, drop = FALSE],
center = TRUE,
scale. = TRUE
)

# PCA summary.
summary(pca_res)

# Percentage of variance explained by each PCA axis.
var_explained <- (pca_res$sdev^2 / sum(pca_res$sdev^2)) * 100
print(var_explained)

# Create axis labels with the percentage of variance explained.
pc1_lab <- paste0("PC1 (", round(var_explained[1], 1), "%)")
print(pc1_lab)

pc2_lab <- paste0("PC2 (", round(var_explained[2], 1), "%)")
print(pc2_lab)

# The first two PCA axes explain a large portion of the variance.
# We will focus on them for visualization and interpretation.

# ============================================================
# 3) EXTRACT PCA SCORES AND LOADINGS
# ============================================================

# Scores = coordinates of each observation in the PCA space.
pca_scores <- as.data.frame(pca_res$x) %>%
dplyr::bind_cols(
df_pca %>%
dplyr::select(species, study_group, latitude, longitude)
)

# Loadings = direction and weight of each environmental variable in the PCA.
pca_loadings <- as.data.frame(pca_res$rotation) %>%
tibble::rownames_to_column("variable")

# Clean labels for figures.
variable_labels <- c(
"elevation" = "Elevation",
"slope" = "Slope",
"tas_mean_c" = "Mean temp.",
"prec_mean_annual" = "Annual precip.",
"tas_current_may_c" = "May temp.",
"tas_current_june_c" = "June temp.",
"tas_current_july_c" = "July temp.",
"tas_current_august_c" = "August temp.",
"NDVI" = "NDVI"
)

# Add variable labels to loadings for plotting.
pca_loadings <- pca_loadings %>%
dplyr::mutate(
variable_label = dplyr::recode(variable, !!!variable_labels)
)

# Scale the arrows so they fit nicely on the PCA biplot.
arrow_scale <- min(
diff(range(pca_scores$PC1)) / diff(range(pca_loadings$PC1)),
diff(range(pca_scores$PC2)) / diff(range(pca_loadings$PC2))
) * 0.35

if (!is.finite(arrow_scale)) {
arrow_scale <- 1
}

pca_loadings <- pca_loadings %>%
dplyr::mutate(
PC1_arrow = PC1 * arrow_scale,
PC2_arrow = PC2 * arrow_scale
)

# ============================================================
# 4) PCA PLOT - ENVIRONMENTAL SPACE OF BOTH SPECIES
# ============================================================

# Ellipses represent the dispersion of each group in the PCA space.
# They do not represent the number of observations.
# Here, level = 0.68 is used to show a compact central ellipse and reduce the
# influence of extreme points.
ellipse_data <- pca_scores %>%
dplyr::group_by(study_group) %>%
dplyr::filter(dplyr::n() >= 3) %>%
dplyr::ungroup()

windows()

p_pca_points <- ggplot() +
geom_hline(yintercept = 0, color = "grey85", linewidth = 0.4) +
geom_vline(xintercept = 0, color = "grey85", linewidth = 0.4) +

stat_ellipse(
data = ellipse_data,
aes(x = PC1, y = PC2, fill = study_group),
geom = "polygon",
alpha = 0.14,
color = NA,
level = 0.68
) +

geom_point(
data = pca_scores,
aes(x = PC1, y = PC2, color = study_group),
size = 2.4,
alpha = 0.75
) +

scale_color_manual(values = species_cols, drop = FALSE) +
scale_fill_manual(values = species_cols, drop = FALSE) +

labs(
title = "Environmental space of Iolana iolas and Colutea arborescens",
subtitle = "PCA based on topographic, climatic and vegetation variables",
x = pc1_lab,
y = pc2_lab,
color = "Study group",
fill = "Study group"
) +

theme_bw(base_size = 13) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30"),
legend.position = "bottom"
)

print(p_pca_points)

# ============================================================
# 5) PCA BIPLOT - ENVIRONMENTAL VARIABLE DIRECTIONS
# ============================================================

# This plot adds arrows showing which environmental variables structure the
# PCA space. It helps interpret what PC1 and PC2 represent ecologically.
windows()
p_pca_biplot <- ggplot() +
geom_hline(yintercept = 0, color = "grey85", linewidth = 0.4) +
geom_vline(xintercept = 0, color = "grey85", linewidth = 0.4) +

geom_point(
data = pca_scores,
aes(x = PC1, y = PC2, color = study_group),
size = 2.2,
alpha = 0.65
) +

geom_segment(
data = pca_loadings,
aes(x = 0, y = 0, xend = PC1_arrow, yend = PC2_arrow),
arrow = grid::arrow(length = grid::unit(0.18, "cm")),
color = "grey20",
linewidth = 0.7
) +

geom_text(
data = pca_loadings,
aes(x = PC1_arrow, y = PC2_arrow, label = variable_label),
color = "grey10",
size = 3.4,
vjust = -0.6
) +

scale_color_manual(values = species_cols, drop = FALSE) +

labs(
title = "PCA biplot of environmental variables",
x = pc1_lab,
y = pc2_lab,
color = "Study group"
) +

theme_bw(base_size = 13) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30"),
legend.position = "bottom"
)

print(p_pca_biplot)

# ============================================================
# 6) VARIABLE CONTRIBUTION TO PCA AXES 1 AND 2
# ============================================================

# This plot shows which variables contribute most strongly to the PCA space
# represented by PC1 and PC2.
pca_contrib <- pca_loadings %>%
dplyr::mutate(
contribution_PC1_PC2 = PC1^2 + PC2^2
) %>%
dplyr::arrange(dplyr::desc(contribution_PC1_PC2))

windows()
p_pca_contrib <- ggplot(
pca_contrib,
aes(
x = reorder(variable_label, contribution_PC1_PC2),
y = contribution_PC1_PC2
)
) +
geom_col(fill = "grey45") +
coord_flip() +
labs(
title = "Contribution of environmental variables to PCA axes 1 and 2",
x = "Environmental variable",
y = "Contribution to PC1 and PC2"
) +
theme_classic(base_size = 13) +
theme(
plot.title = element_text(face = "bold"),
plot.subtitle = element_text(color = "grey30")
)

print(p_pca_contrib)

# ============================================================
# 7) INTERPRETATION
# ============================================================

# The first two PCA axes explain 87.2% of the environmental variation among
# occurrence sites. The PCA provides a useful visual summary of the
# ecological space occupied by the butterfly and its host plant.
# Butterfly occurrences are mostly embedded within the broader environmental
# space of the host plant. This supports the hypothesis that the host plant is
# necessary but not sufficient to explain the butterfly distribution.
# Some Colutea arborescens sites overlap with Iolana iolas sites. These host
# plant sites might present ecological conditions similar to the butterfly
# sites. This could be interesting for conservation, as they might represent
# potential habitats for the butterfly.
# The contribution plot helps identify which variables structure the PCA space.
# In these results, NDVI and slope are the strongest contributors to the first
# two PCA axes, followed by temperature variables, elevation and precipitation.
# This suggests that vegetation structure, topography and warm-season climate
# might be important conditions associated with Iolana iolas sites.
