# Paths used by all R scripts. Run the scripts from the main folder of this
# repository (opening thank-you.Rproj in RStudio does this).
#
# The data are not part of the repository. Create a file config_local.R in this
# folder (it is ignored by git) with one line pointing to the folder that holds
# data/ and output/, e.g.
#   path_project <- "C:/projects/thankyou/"

if (file.exists("config_local.R")) source("config_local.R")
if (!exists("path_project")) {
  stop("Create config_local.R with: path_project <- \"<folder that holds data/ and output/>\"")
}

path_data  <- file.path(path_project, "data/")
path_plots <- file.path(path_project, "output/")
