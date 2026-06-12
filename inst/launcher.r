###############################################################################
# MAIN SCRIPT: RUN ALL PROJECT SCRIPTS
###############################################################################

#------------------------------------------------------------------------------
# 1) DOWNLOAD AND CLEAN OCCURRENCE DATA
#------------------------------------------------------------------------------
source("./src/Colutea_arborescens.r")

source("./src/Iolana_iolas.r")

#------------------------------------------------------------------------------
# 2) ADD ECOSYSTEM INFORMATION
#------------------------------------------------------------------------------
# WorldEcosystem.tif was removed for GIThub. It needs to be upload in data file
source("./src/ecosystem.r")

#------------------------------------------------------------------------------
# 3) ADD ELEVATION INFORMATION
#------------------------------------------------------------------------------
source("./src/elevation.r")

#------------------------------------------------------------------------------
# 4) ADD CLIMATE INFORMATION
#------------------------------------------------------------------------------
# This script may take some time to run,  please be patient
source("./src/climate.r")

#------------------------------------------------------------------------------
# 5) ADD SATELLITE NDVI INFORMATION
#------------------------------------------------------------------------------
source("./src/sat_manual.r")

# Intermediate version

#------------------------------------------------------------------------------
# 6) READ AND CLEAN THE FULL MATRIX
#------------------------------------------------------------------------------
# From step1_read_matrix onward, each script includes
# comments explaining the aim of the analysis, the figures produced, and a short
# interpretation of the results at the end of the script.

# Each following script depends on step1_read_matrix.
# If an error occurs, rerun this script first.
source("./src/step1_read_matrix.r")

#------------------------------------------------------------------------------
# 7) PCA OF ENVIRONMENTAL CONDITIONS
#------------------------------------------------------------------------------
source("./src/analysis_1_pca.r")

#------------------------------------------------------------------------------
# 8) COMPARISON OF ENVIRONMENTAL CONDITIONS
#------------------------------------------------------------------------------
source("./src/analysis_2_environmental_comparison.r")

#------------------------------------------------------------------------------
# 9) RANDOM FOREST ANALYSIS
#------------------------------------------------------------------------------
source("./src/analysis_3_random_forest.r")

#------------------------------------------------------------------------------
# 10) ECOLOGICAL SIMILARITY ANALYSIS
#------------------------------------------------------------------------------
source("./src/analysis_4_ecological_similarity.r")

#------------------------------------------------------------------------------
# 11) ADVANCED INTERACTIVE PLOT
#------------------------------------------------------------------------------
# This script may take some time to run,  please be patient
source("./src/analysis_5_advanced_plot.r")

#------------------------------------------------------------------------------
# 12) FINAL SUMMARY PANEL
#------------------------------------------------------------------------------
# For a correct display of the final summary panel, open the plot window in a
# large size. The panel contains several plots, so small windows compress
# the figures and legends.
source("./src/analysis_6_summary_panel.r")
