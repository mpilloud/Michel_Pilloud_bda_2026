###############################################################################
# ANALYSIS 6 - FINAL SUMMARY PANEL
###############################################################################

# ============================================================
# 0) OBJECTIVE
# ============================================================

# This script creates the final summary panel of the project.
# It combines the main results from the previous analyses.

# ============================================================
# 1) PREPARE SIMPLIFIED VERSIONS OF THE MAIN PLOTS
# ============================================================

# The plots below are simplified versions of figures created in the previous
# scripts. They are adapted to be readable in a single summary panel.

# ------------------------------------------------------------
# 1.1 PCA summary plot
# ------------------------------------------------------------

p_summary_pca <- p_pca_points +
labs(
title = "A. Environmental PCA",
subtitle = "PCA based on topographic, climatic and vegetation variables",

) +
theme(
legend.position = "bottom",
plot.title = element_text(face = "bold", size = 11),
plot.subtitle = element_text(size = 9),
)

# ------------------------------------------------------------
# 1.2 Key environmental comparison
# ------------------------------------------------------------

# This plot uses a small subset of important environmental variables to keep the
# summary panel readable.
summary_env_vars <- c(
"elevation",
"slope",
"tas_mean_c",
"prec_mean_annual",
"NDVI"
)

# Security check
summary_env_vars <- intersect(summary_env_vars, env_vars)

# Create new labels for readability
summary_variable_labels <- c(
"elevation" = "Elevation",
"slope" = "Slope",
"tas_mean_c" = "Mean temp.",
"prec_mean_annual" = "Annual precip.",
"NDVI" = "NDVI"
)

df_summary_env <- df_env %>%
pivot_longer(
cols = all_of(summary_env_vars),
names_to = "variable",
values_to = "value"
) %>%
mutate(
variable_label = dplyr::recode(
variable,
!!!summary_variable_labels
),
variable_label = factor(
variable_label,
levels = summary_variable_labels[summary_env_vars]
)
)

p_summary_env <- ggplot(
df_summary_env,
aes(
x = study_group,
y = value,
fill = study_group
)
) +
geom_boxplot(
alpha = 0.75,
outlier.alpha = 0.15,
width = 0.65
) +
facet_wrap(
~ variable_label,
scales = "free_y",
ncol = 3
) +
scale_fill_manual(
values = species_cols,
drop = FALSE
) +
labs(
title = "B. Key environmental variables",
subtitle = "Boxplots of selected topographic, climatic and vegetation variables",
x = NULL,
y = NULL
) +
theme_bw(base_size = 9) +
theme(
legend.position = "right",
axis.text.x = element_blank(),
axis.ticks.x = element_blank(),
strip.background = element_rect(fill = "grey92", color = "grey70"),
strip.text = element_text(size = 8),
plot.title = element_text(face = "bold", size = 11),
plot.subtitle = element_text(size = 9),
)

# ------------------------------------------------------------
# 1.3 Random Forest variable importance
# ------------------------------------------------------------

p_summary_rf <- p_rf_importance +
labs(
title = "C. Discriminating variables",
subtitle = "Variables distinguishing Iolana iolas sites from host plant sites",
) +
theme(
plot.title = element_text(face = "bold", size = 11),
plot.subtitle = element_text(size = 9),
axis.text.y = element_text(size = 8),
legend.position = "none"
)

# ------------------------------------------------------------
# 1.4 Candidate hotspot map
# ------------------------------------------------------------

# The static version of the hotspot map from analysis_5 is used here.
# It summarizes where environmentally similar host plant sites are concentrated.
p_summary_hotspot <- p_hotspot_map +
labs(
title = "D. Candidate hotspot map",
subtitle = "Dots represent Colutea arborescens sites, while triangles represent known Iolana iolas sites",
x = "Longitude",
y = "Latitude"
) +
guides(
fill = guide_colorbar(
barheight = grid::unit(1.9, "cm"),
barwidth = grid::unit(0.35, "cm")
),
color = guide_colorbar(
barheight = grid::unit(1.9, "cm"),
barwidth = grid::unit(0.35, "cm")
),
shape = guide_legend(
override.aes = list(size = 2.2)
)
) +
theme(
plot.title = element_text(face = "bold", size = 11),
plot.subtitle = element_text(size = 9),
legend.position = "right",
legend.title = element_text(size = 9),
legend.text = element_text(size = 7),
legend.key.size = grid::unit(0.35, "cm"),
legend.spacing.y = grid::unit(0.05, "cm"),
)

# ============================================================
# 2) COMBINE THE PLOTS INTO A SUMMARY PANEL
# ============================================================

# The final panel contains four complementary views:
# environmental space, environmental variables, model interpretation, and map.
final_summary_panel <- (
p_summary_pca | p_summary_env
) /
(
p_summary_rf | p_summary_hotspot
) +
plot_annotation(
title = "Summary of potential conservation-interest areas for Iolana iolas",
theme = theme(
plot.title = element_text(face = "bold", size = 15),
plot.subtitle = element_text(size = 11, color = "#6f6c6c"),
plot.caption = element_text(size = 9, color = "grey35")
)
)

# ============================================================
# 3) DISPLAY THE FINAL SUMMARY PANEL
# ============================================================

windows()
print(final_summary_panel)

# ============================================================
# 4) FINAL DISCUSSION
# ============================================================

# ------------------------------------------------------------
# 4.1) REMINDER (ECOLOGICAL QUESTION)
# ------------------------------------------------------------

# Are there other areas in Switzerland with ecological conditions similar to
# the Valais sites where Iolana iolas occurs, and could these areas represent
# potentially suitable habitats for the conservation of the species?

# ------------------------------------------------------------
# 4.2) REMINDER (HYPOTHESIS)
# ------------------------------------------------------------

# The occurrence of Iolana iolas in Switzerland is not explained only by the
# presence of its host plant, Colutea arborescens. Instead, the butterfly is
# expected to occur where the host plant co-occurs with a particular combination
# of ecological conditions, such as warm and dry climate, suitable elevation,
# exposed slopes, and relatively open vegetation.

# ------------------------------------------------------------
# 4.3) DISCUSSION
# ------------------------------------------------------------

# Our results generally support our hypothesis.
# First, the PCA showed that Iolana iolas sites are not completely separated
# from Colutea arborescens sites. The butterfly sites are located within
# part of the environmental space occupied by the host plant. This suggests that
# Iolana iolas does not use all environmental conditions where Colutea
# arborescens is present. It seems that the butterfly site are associated with a more
# specific environmental subset of the host plant niche.

# The environmental comparison supported the same idea. No single variable
# clearly separated Iolana iolas sites from Colutea arborescens sites. For
# example, elevation, slope, temperature, precipitation and NDVI showed some
# differences, but also a lot of overlap between the two groups. This suggests
# that the distribution of Iolana iolas is not explained by one environmental
# variable only. There is more chance that it is a combination of climate,
# topography and vegetation conditions.

# The Random Forest analysis gave a more synthetic perspective. The
# model could distinguish the two groups relatively well, with an out-of-bag
# error of about 24%. This means that Iolana iolas sites have a
# recognizable environmental profile compared with Colutea
# arborescens sites. This 24% are important,
# because it means that some host plant sites are environmentally similar to
# butterfly sites, even if the butterfly has not been recorded there.
# The most important variables in the Random Forest were mainly linked to
# seasonal temperature, elevation, slope, NDVI and annual precipitation. This
# supports our hypothesis that Iolana iolas is associated with a combination of
# conditions. Moreover, the results confirmed the prediction that host plant
# presence alone is not enough to describe potential habitat for the butterfly.

# The ecological similarity analysis identified Colutea arborescens sites
# that are closest to the mean environmental profile of known Iolana iolas sites.
# Most of the more similar host plant sites were located in Valais.
# This is close to the current known distribution of the butterfly.
# This result was expected.

# The analysis also identified some similar Colutea arborescens sites
# outside the main Valais area. These sites are interesting because they share
# environmental characteristics with known Iolana iolas sites. They could
# be useful for future field surveys or conservation exploration.

# The hotspot map also has an important conservation implication. Because the
# strongest candidate areas are mainly concentrated in Valais, this region should
# remain the main priority for the conservation of Iolana iolas in Switzerland.
# Protecting and improving habitats in Valais is more realistic than
# focusing first on distant isolated sites.

# Some areas identified outside Valais (e.g. around Bienne, Neuchâtel or Zürich)
# are interesting because they share common environmental conditions 
# with known Iolana iolas sites.
# However, they should be interpreted with caution because we did not 
# conduct any statistical analysis.

# Moreover, these areas are separated from the main distribution of the butterfly.
# With low connectivity across the Swiss Plateau,
# natural colonization of these distant host plant sites would be difficult. Even
# if some of these sites are environmentally similar, the butterfly is not 
# able to reach them without suitable habitat corridors.

# Our results suggest two different conservation perspectives. In the
# short term, conservation have to focus on Valais, where known Iolana
# iolas populations and the strongest candidate host plant sites are 
# concentrated. In the longer term, some areas outside Valais could be checked in
# the field, but their conservation relevance would depend on habitat quality,
# host plant condition and especially landscape connectivity.

# To conclude, the final answer to the research question is that some Colutea
# arborescens sites in Switzerland have environmental conditions similar to
# Iolana iolas sites. These sites are mainly concentrated in Valais,
# some potential candidate sites also occur outside this region. However, these
# areas should be considered as conservation-interest candidate sites only, not
# as confirmed suitable habitats.
