# Creates sf objects to be used in package medfateland for IFN data

# Control parameters
provinces <- c("01","02","03","04", "05","06", "07", "08", "09",
               as.character(10:50))
ifn <- "IFN3"
progress <- FALSE
overwrite <- TRUE
dataset_path <- "~/OneDrive/EMF_datasets/"

# Data loading ----------------------------------------------------------
for(province in provinces) {
  orig_file <- paste0("Products/SpParamsES/",ifn,"/nosoilmod/", ifn, "_",province,"_nosoilmod_WGS84.rds")
  file_out <- paste0("Products/SpParamsES/",ifn,"/soilmod/", ifn, "_",province,"_soilmod_WGS84.rds")
  
  if((!file.exists(file_out) || overwrite) && file.exists(orig_file)) {
    cli::cli_h1(paste0(ifn, " PROVINCE: ", province))
    # IFN loading -------------------------------------------------------------
    y_3 <- readRDS(orig_file)
    # Censored soil depth (cm)
    bdricm <- terra::rast(paste0(dataset_path, "Soils/Sources/Global/SoilDepth_Shangguan2017/BDRICM_M_250m_ll.tif"))
    # Probability of bedrock within first 2m [0-100]
    bdrlog <- terra::rast(paste0(dataset_path, "Soils/Sources/Global/SoilDepth_Shangguan2017/BDRLOG_M_250m_ll.tif"))
    # Absolute depth to bedrock (cm)
    bdticm <- terra::rast(paste0(dataset_path, "Soils/Sources/Global/SoilDepth_Shangguan2017/BDTICM_M_250m_ll.tif"))
    
    x_vect <- terra::vect(sf::st_transform(sf::st_geometry(y_3), terra::crs(bdricm)))
    x_ext <- terra::ext(x_vect)
    bdricm <- terra::crop(bdricm, x_ext, snap = "out")
    bdrlog <- terra::crop(bdrlog, x_ext, snap = "out")
    bdticm <- terra::crop(bdticm, x_ext, snap = "out")
    medfateland::check_soils(y_3)
    y_4 <- medfateland::modify_soils(y_3, 
                                     soil_depth_map =  (bdricm$BDRICM_M_250m_ll*10)*(1 - (bdrlog$BDRLOG_M_250m_ll/100)), 
                                     depth_to_bedrock_map = bdticm*10,
                                     progress = progress)
    medfateland::check_soils(y_4)
    
    saveRDS(object = y_4, 
            file = file_out) 
    rm(bdricm)
    rm(bdrlog)
    rm(bdticm)
    rm(x_vect)
    rm(x_ext)
    gc()
  }
}
