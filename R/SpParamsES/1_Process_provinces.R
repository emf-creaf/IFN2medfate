# Creates sf objects to be used in package medfateland for IFN data
process_province<-function(emf_dataset_path,
                           ifn,
                           province,
                           progress  = FALSE) {
  # Control parameters
  soilgrids_peninsula_path <- paste0(emf_dataset_path,"Soils/Global/SoilGrids/Spain/")
  soilgrids_canarias_path <- paste0(emf_dataset_path,"Soils/Global/SoilGrids/Canarias/")
  
  
  # Data loading ----------------------------------------------------------
  cli::cli_progress_step("Best coordinate loading")
  best_sf <- sf::read_sf(paste0(emf_dataset_path, "ForestInventories/IFN_coordinates/", ifn,"_spain_best_ETRS89H30.gpkg")) 
  
  ifn_file <- paste0(emf_dataset_path, "ForestInventories/IFN_forestables/", tolower(ifn), "_", province, ".rds")
  file_out <- paste0("data/SpParamsES/",ifn,"/nosoilmod/", ifn, "_",province,"_nosoilmod_WGS84.rds")
  if(file.exists(ifn_file)) {
    cli::cli_h1(paste0("CREATING sf for ", ifn, " PROVINCE: ", province))
    # IFN loading -------------------------------------------------------------
    ifn_forestables <- readRDS(ifn_file) 
    cli::cli_progress_step(paste0("IFN loaded. ", nrow(ifn_forestables), " plots"))
    
    # Digital elevation model
    cli::cli_progress_step("DEM loading")
    if(province %in% c("35","38")) {
      soilgrids_path <- soilgrids_canarias_path
      dem <- terra::rast(paste0(emf_dataset_path,"Topography/Spain/PNOA_MDT25_PROVINCES_ETRS89/PNOA_MDT25_P", province,"_ETRS89_H28.tif"))
    } else {
      soilgrids_path <- soilgrids_peninsula_path
      dem <- terra::rast(paste0(emf_dataset_path,"Topography/Spain/PNOA_MDT25_PROVINCES_ETRS89/PNOA_MDT25_P", province,"_ETRS89_H30.tif"))
    }
    # Plots with precise coordinates -----------------------------------------------------
    #Remove unnecessary fields
    if(ifn %in% c("IFN3", "IFN4")) {
      best_sf_join <- best_sf |>
        dplyr::select(-IDPARCELA, -IDCLASE)
    } else {
      best_sf_join <- best_sf |>
        dplyr::select(-IDCLASE_IFN3, -ID_IFN3)
    }
    
    ## Subset of plots that have best coordinates
    if(ifn %in% c("IFN3", "IFN4")) {
      ifn_prov_best <- ifn_forestables |> 
        dplyr::mutate(province_code = substr(id_unique_code, 1,2)) |>
        dplyr::select(-coordx, -coordy, -coord_sys, -crs) |>
        dplyr::left_join(best_sf_join, 
                         by=c(province_code = "Provincia", plot = "Estadillo", class = "Clase", subclass = "Subclase"))|>
        dplyr::rename(geometry = geom) |>
        dplyr::filter(!is.na(ID)) |>
        dplyr::select(-ID) |>
        sf::st_as_sf() |>
        sf::st_transform(crs = 4326)
    } else {
      ifn_prov_best <- ifn_forestables |> 
        dplyr::mutate(province_code = substr(id_unique_code, 1,2)) |>
        dplyr::select(-coordx, -coordy, -coord_sys, -crs) |>
        dplyr::left_join(best_sf_join, 
                         by=c(province_code = "Provincia", plot = "Estadillo"))|>
        dplyr::rename(geometry = geom) |>
        dplyr::filter(!is.na(ID_IFN2)) |>
        dplyr::select(-ID_IFN2) |>
        sf::st_as_sf() |>
        sf::st_transform(crs = 4326)
    }
    if(nrow(ifn_prov_best)>0) {
      cli::cli_progress_step(paste0("Processing ", nrow(ifn_prov_best), " plots with 'best' coordinates"))
      y_best <- ifn_prov_best |> 
        dplyr::mutate(version = tolower(ifn)) |>
        medfateland::parse_forestable(keepUnfilteredCopy = TRUE, 
                                      progress = progress)
    } else {
      y_best <- NULL
    }
    # Remaining plots ---------------------------------------------------------
    ifn_prov_other <- ifn_forestables |>
      dplyr::filter(!(id_unique_code %in% ifn_prov_best$id_unique_code))
    if(nrow(ifn_prov_other)>0) {
      cli::cli_progress_step(paste0("Processing ", nrow(ifn_prov_other), " remaining plots"))
      y_other <- ifn_prov_other |>
        dplyr::mutate(version = tolower(ifn)) |>
        medfateland::parse_forestable(keepUnfilteredCopy = TRUE, 
                                      progress = progress)
      cli::cli_progress_step("Merging")
      if(!is.null(y_best)) {
        y_all <- dplyr::bind_rows(y_best, y_other) |>
          dplyr::arrange(id)
      } else {
        y_all <- y_other
      }
    } else {
      if(!is.null(y_best)) y_all <- y_best
      else cli::cli_alert_warning(paste0("No forest plots processed for province: ", province))
    }
    if(!is.null(y_all)) {
      cli::cli_progress_step("Checking forests")
      medfateland::check_forests(y_all)
      
      # Topography --------------------------------------------------------------
      cli::cli_progress_step("Add topography")
      y_2 <- y_all |>
        dplyr::select(-slope, -aspect) |>
        medfateland::add_topography(dem = dem, progress = progress)
      cli::cli_progress_step("Check topography")
      medfateland::check_topography(y_2)
      
      # Soils -------------------------------------------------------------------
      cli::cli_progress_step("SoilGrids")
      y_3 <- medfateland::add_soilgrids(y_2, soilgrids_path = soilgrids_path, progress = progress)
      
      cli::cli_progress_step("Check soils")
      medfateland::check_soils(y_3)
      
      # Storing -----------------------------------------------------------------
      cli::cli_progress_step("Storing result")
      saveRDS(object = y_3, 
              file = file_out) 
      cli::cli_progress_done()
      return(y_3)
    }
  }
  return(NULL)
} 



