
# Load packages required to define the pipeline:
library(targets)
library(tarchetypes)

# Set target options:
tar_option_set(
  packages = c("tibble", "sf", "medfate", "medfateland", "terra", "dplyr", "cli"), 
  controller = crew::crew_controller_local(workers = 5) # Workers to be changed in server
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source("R/SpParamsES/1_Process_provinces.R")
tar_source("R/SpParamsES/2_Soil_correction_provinces.R")
tar_source("R/SpParamsES/3_Test_provinces_medfateland.R")
tar_source("R/SpParamsES/4_Aggregation.R")

# Data source path to be changed in server
dataset_path <- "~/OneDrive/EMF_datasets/"

# Replace the target list below with your own:
values <- tidyr::expand_grid(
  ifn = c("IFN2", "IFN3", "IFN4"),
  province = c("01","02","03","04", "05","06", "07", "08", "09", as.character(10:50))
)
is_ifn  <- rep(TRUE, nrow(values))
for(i in 1:nrow(values)) {
  is_ifn[i] <-  file.exists(paste0(dataset_path, 
                                   "ForestInventories/IFN_forestables/data/", values$ifn[i], 
                                   "/", values$ifn[i],"_", values$province[i], ".rds"))
}
values <- values[is_ifn, ]
mapped <- tar_map(
  unlist = FALSE, # Return a nested list from tar_map()
  values = values,
  tar_target(sf_created, 
             process_province(dataset_path, ifn, province),
             format = "file"),
  tar_target(soil_corrected,
             soil_correction_province(dataset_path, sf_created, ifn, province),
             format = "file"),
  tar_target(test,
             test_province(soil_corrected, ifn, province))
)
combined <- tar_combine(
  agg,
  mapped[["test"]],
  command = aggregate(!!!.x)
)
list(mapped, combined)
