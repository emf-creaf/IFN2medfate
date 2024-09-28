# Tests whether created inputs allow simulations
data(examplemeteo, package = "medfate")
data(SpParamsES, package="traits4models")

test_province <- function(ifn, province, control = medfate::defaultControl()) {
  file_test <- paste0("Products/SpParamsES/", ifn,"/soilmod/",ifn,"_", province, "_soilmod_WGS84.rds")
  if(file.exists(file_test)) {
    cli::cli_h1(paste0("Testing ", ifn, " province ", province))
    cli::cli_progress_step("Loading")
    sf_province <- readRDS(file_test)
    cli::cli_progress_step("Checking")
    sf_province <- sf_province |> 
      medfateland::check_topography(missing_action = "default") |>
      medfateland::check_soils(missing_action = "default") |>
      medfateland::check_forests(SpParams = SpParamsES, missing_action = "filter")
    cli::cli_progress_step("Testing")
    res_day <- medfateland::spwb_spatial_day(sf_province, SpParams = SpParamsES, meteo=examplemeteo, date = as.Date("2001-02-01"),
                                             local_control = control, progress = FALSE)
    cli::cli_progress_done()
  }
}

provinces <- c("01","02","03","04", "05","06", "07", "08", "09",
               as.character(10:50))
for(ifn in c("IFN2", "IFN3", "IFN4")) {
  for(province in provinces) {
    test_province(ifn, province)
  }  
}
