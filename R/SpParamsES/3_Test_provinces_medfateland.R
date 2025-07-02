test_province <- function(file_test, 
                          ifn, province, control = medfate::defaultControl()) {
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
