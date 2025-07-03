
# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) # Load other packages as needed.

# Set target options:
tar_option_set(
  packages = c("tibble", "sf", "medfate", "medfateland", "terra", "dplyr", "cli"), # Packages that your targets need for their tasks.
  # format = "qs", # Optionally set the default storage format. qs is fast.
  #
  # Pipelines that take a long time to run may benefit from
  # optional distributed computing. To use this capability
  # in tar_make(), supply a {crew} controller
  # as discussed at https://books.ropensci.org/targets/crew.html.
  # Choose a controller that suits your needs. For example, the following
  # sets a controller that scales up to a maximum of two workers
  # which run as local R processes. Each worker launches when there is work
  # to do and exits if 60 seconds pass with no tasks to run.

  controller = crew::crew_controller_local(workers = 5)

  # Alternatively, if you want workers to run on a high-performance computing
  # cluster, select a controller from the {crew.cluster} package.
  # For the cloud, see plugin packages like {crew.aws.batch}.
  # The following example is a controller for Sun Grid Engine (SGE).
  # 
  #   controller = crew.cluster::crew_controller_sge(
  #     # Number of workers that the pipeline can scale up to:
  #     workers = 10,
  #     # It is recommended to set an idle time so workers can shut themselves
  #     # down if they are not running tasks.
  #     seconds_idle = 120,
  #     # Many clusters install R as an environment module, and you can load it
  #     # with the script_lines argument. To select a specific verison of R,
  #     # you may need to include a version string, e.g. "module load R/4.3.2".
  #     # Check with your system administrator if you are unsure.
  #     script_lines = "module load R"
  #   )
  #
  # Set other options as needed.
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source("R/SpParamsES/1_Process_provinces.R")
tar_source("R/SpParamsES/2_Soil_correction_provinces.R")
tar_source("R/SpParamsES/3_Test_provinces_medfateland.R")
tar_source("R/SpParamsES/4_Aggregation.R")

# Replace the target list below with your own:
values <- tidyr::expand_grid(
  ifn = c("IFN2", "IFN3", "IFN4"),
  province = c("01","02","03","04", "05","06", "07", "08", "09", as.character(10:50))
)
is_ifn  <- rep(TRUE, nrow(values))
for(i in 1:nrow(values)) {
  is_ifn[i] <-  file.exists(paste0("~/OneDrive/EMF_datasets/", 
                                   "ForestInventories/IFN_forestables/Products/", values$ifn[i], 
                                   "/", values$province[i], ".rds"))
}
values <- values[is_ifn, ]

mapped <- tar_map(
  unlist = FALSE, # Return a nested list from tar_map()
  values = values,
  tar_target(sf_created, 
             process_province(ifn, province),
             format = "file"),
  tar_target(soil_corrected,
             soil_correction_province(sf_created, ifn, province),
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
