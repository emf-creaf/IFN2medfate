test_province <- function(sf_province, 
                          ifn, province, spain_climate_path) {
  control_granier <- medfate::defaultControl(transpirationMode = "Granier", soilDomains = "buckets", rhizosphereOverlap = "total")
  control_granier$leafResults <- FALSE
  control_granier$plantResults <- FALSE
  control_granier$soilResults <- FALSE
  control_granier$snowResults <- FALSE
  control_sureau <- medfate::defaultControl(transpirationMode = "Sureau", soilDomains = "buckets", rhizosphereOverlap = "total")
  control_sureau$leafResults <- FALSE
  control_sureau$plantResults <- FALSE
  control_sureau$soilResults <- FALSE
  control_sureau$snowResults <- FALSE
  
  cli::cli_h1(paste0("Testing ", ifn, " province ", province))
  cli::cli_progress_step("Checking")
  sf_province <- sf_province |> 
    medfateland::check_topography(missing_action = "default", verbose = FALSE) |>
    medfateland::check_soils(missing_action = "default", verbose = FALSE) |>
    medfateland::check_forests(SpParams = traits4models::SpParamsES, missing_action = "filter", zero_action = "filter", verbose = FALSE)

  f_verification_spwb<-function(object, ...) {
    stats <- list(NA_WB = sum(is.na(object$WaterBalance)),
                  NA_STAND = sum(is.na(object$Stand)))
    if(stats$NA_WB == 0 && stats$NA_STAND == 0) return("OK")
    return(stats)
  }
  f_verification_growth<-function(object, ...) {
    ini_lai_stand <- object$Stand$LAI[1]
    fin_lai_stand <- object$Stand$LAI[length(object$Stand$LAI)]
    stats <- list(NA_WB = sum(is.na(object$WaterBalance)),
                  NA_STAND = sum(is.na(object$Stand)),
                  LAI_COLLAPSE = (ini_lai_stand>0) && (fin_lai_stand == 0))
    if(stats$NA_WB == 0 && stats$NA_STAND == 0 && !stats$LAI_COLLAPSE) return("OK")
    return(stats)
  }
  f_verification_fordyn<-function(object, ...) {
    stats <- list(NA_WB = sum(is.na(object$WaterBalance)),
                  NA_STAND = sum(is.na(object$Stand)))
    if(stats$NA_WB == 0 && stats$NA_STAND == 0) return("OK")
    return(stats)
  }
  f_problematic_plot_list <- function(sf_ver) {
    non_ok <- unlist(lapply(sf_ver$summary, function(x) x!="OK"))
    id_problems <- sf_ver$id[non_ok]
    if(length(id_problems)>0) cli::cli_inform(paste0("Plot IDs with problems: ", paste0(id_problems, collapse = ",")))
  }
  cli::cli_progress_step("Interpolator loading")
  year <- 2000
  interp <- meteoland::read_interpolator(paste0(spain_climate_path, "Historic/calibrated/AEMET_", province, "_daily_interpolator_", year, ".nc"))


  # sel <- 1:nrow(sf_province)
  # if(length(sel)>1000) sel <- sample(sel, 1000)
  
  parallelize <- TRUE
  keep_results <- FALSE
  
  sf_out <- sf_province |>
    dplyr::select(id)
  
  cli::cli_progress_step("Initializing spwb with Granier")
  init_spwb_granier <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                         model = "spwb", local_control = control_granier, 
                                                         parallelize = parallelize, num_cores = parallel::detectCores()-1,
                                                         progress = FALSE)
  
  cli::cli_progress_step("Testing spwb with Granier")
  sf_ver_spwb_granier <- medfateland::spwb_spatial(init_spwb_granier, SpParams = traits4models::SpParamsES, 
                                                   meteo = interp, summary_function = f_verification_spwb, keep_results = keep_results,
                                                   local_control = control_granier, parallelize = parallelize, 
                                                   num_cores = parallel::detectCores()-1, progress = FALSE)
  sf_out[["spwb_granier"]] <- sf_ver_spwb_granier$summary
  f_problematic_plot_list(sf_ver_spwb_granier)

  
  cli::cli_progress_step("Initializing growth with Granier")
  init_growth_granier <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                           model = "growth", local_control = control_granier, 
                                                           parallelize = parallelize, num_cores = parallel::detectCores()-1,
                                                           progress = FALSE)
  cli::cli_progress_step("Testing growth with Granier")
  sf_ver_growth_granier <- medfateland::growth_spatial(init_growth_granier, SpParams = traits4models::SpParamsES, 
                                                       meteo = interp, summary_function = f_verification_growth, keep_results = keep_results,
                                                       local_control = control_granier, parallelize = parallelize, 
                                                       num_cores = parallel::detectCores()-1, progress = FALSE)
  sf_out[["growth_granier"]] <- sf_ver_growth_granier$summary
  f_problematic_plot_list(sf_ver_growth_granier)
  
  cli::cli_progress_step("Initializing spwb with Sureau")
  init_spwb_sureau <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                        model = "spwb", local_control = control_sureau, 
                                                        parallelize = parallelize, num_cores = parallel::detectCores()-1,
                                                        progress = FALSE)
  cli::cli_progress_step("Testing spwb with Sureau")
  sf_ver_spwb_sureau <- medfateland::spwb_spatial(init_spwb_sureau, SpParams = traits4models::SpParamsES, 
                                                  meteo = interp, summary_function = f_verification_spwb, keep_results = keep_results,
                                                  local_control = control_sureau, parallelize = parallelize, 
                                                  num_cores = parallel::detectCores()-1, progress = FALSE)
  sf_out[["spwb_sureau"]] <- sf_ver_spwb_sureau$summary
  f_problematic_plot_list(sf_ver_spwb_sureau)

  cli::cli_progress_step("Initializing growth with Sureau")
  init_growth_sureau <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                          model = "growth", local_control = control_sureau, 
                                                          parallelize = parallelize, num_cores = parallel::detectCores()-1,
                                                          progress = FALSE)
  cli::cli_progress_step("Testing growth with Sureau")
  sf_ver_growth_sureau <- medfateland::growth_spatial(init_growth_sureau, SpParams = traits4models::SpParamsES, 
                                                      meteo = interp, summary_function = f_verification_growth, keep_results = keep_results,
                                                      local_control = control_sureau, parallelize = TRUE, 
                                                      num_cores = parallel::detectCores()-1, progress = FALSE)
  sf_out[["growth_sureau"]] <- sf_ver_growth_sureau$summary
  f_problematic_plot_list(sf_ver_growth_sureau)
  
  file_out <- paste0("data/SpParamsES/",ifn,"/test/test_", ifn, "_",province,"_WGS84.rds")
  saveRDS(object = sf_out, 
          file = file_out) 
  cli::cli_progress_done()
  return(sf_out)
}
