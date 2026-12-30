
# Load packages required to define the pipeline:
library(targets)
library(tarchetypes)

# Set target options:
tar_option_set(
  packages = c("tibble", "sf", "medfate", "medfateland", "terra", "dplyr", "cli"),
  format = "qs",
  controller = crew::crew_controller_local(workers = 20) # Workers to be changed in server
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source("R/SpParamsES/1_Process_provinces.R")
tar_source("R/SpParamsES/2_Soil_correction_provinces.R")
tar_source("R/SpParamsES/3_Test_provinces_medfateland.R")
tar_source("R/SpParamsES/4_Test_provinces_IFNallometry.R")

# Data sources path to be changed in server
emf_dataset_path <- "~/emf_datasets/"
spain_climate_path <- "~/emf_datasets/Climate/Products/InterpolationData/Spain/"
  
# Replace the target list below with your own:
values <- tidyr::expand_grid(
  ifn = c("IFN2", "IFN3", "IFN4"),
  province = c("01","02","03","04", "05","06", "07", "08", "09", as.character(10:34), "36", "37", as.character(39:50))
)
is_ifn  <- rep(TRUE, nrow(values))
for(i in 1:nrow(values)) {
  is_ifn[i] <-  file.exists(paste0(emf_dataset_path, 
                                   "ForestInventories/IFN_forestables/",
                                    tolower(values$ifn[i]),"_", values$province[i], ".rds"))
}
values <- values[is_ifn, ]
mapped <- tar_map(
  values = values,
  tar_target(sf_created, 
             process_province(emf_dataset_path, ifn, province)),
  tar_target(soil_corrected,
             soil_correction_province(sf_created, emf_dataset_path, ifn, province)),
  tar_target(test_allometry,
             test_province_allometries(soil_corrected, ifn, province)),
  tar_target(test,
             test_province(soil_corrected, ifn, province, spain_climate_path),
             deployment = "main")
)
list(mapped)