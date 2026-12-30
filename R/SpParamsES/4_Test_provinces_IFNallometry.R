test_province_allometries <- function(sf_province, ifn, province) {
  cli::cli_h1(paste0("Testing allometric models on ", ifn, " province ", province))
  cli::cli_progress_step("Checking")
  sf_province <- sf_province |> 
    medfateland::check_topography(missing_action = "default", verbose = FALSE) |>
    medfateland::check_soils(missing_action = "default", verbose = FALSE) |>
    medfateland::check_forests(SpParams = traits4models::SpParamsES, missing_action = "filter", zero_action = "filter",verbose = FALSE)
  
  sf_out <- sf_province |>
    dplyr::select(id) |>
    dplyr::mutate(biomass = NA, volume = NA)
  for(i in 1:nrow(sf_province)) {
    if(!is.null(sf_province$forest[[i]])) {
      if(nrow(sf_province$forest[[i]]$treeData)>0) {
        sf_out$biomass[[i]] <- IFNallometry::IFNbiomass_medfate(sf_province$forest[[i]], traits4models::SpParamsES, level = "stand")
        sf_out$volume[[i]] <- IFNallometry::IFNvolume_medfate(sf_province$forest[[i]], traits4models::SpParamsES, province = as.character(as.numeric(province)), 
                                                              level = "stand")
      }
    }
  }
  return(sf_out)
}