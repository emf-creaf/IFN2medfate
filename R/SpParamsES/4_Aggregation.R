# Aggregates results
aggregate <- function(...) {
  provinces <- c("01","02","03","04", "05","06", "07", "08", "09",
                 as.character(10:50))
  cat <- c("08", "17", "25", "43")
  for(version in c("soilmod", "nosoilmod")) {
    for(ifn in c("IFN2", "IFN3", "IFN4")) {
      #Spain
      file_out <- paste0("data/SpParamsES/",ifn,"/", version, "/", ifn, "_spain_", version, "_WGS84.rds")
      files <- paste0("data/SpParamsES/", ifn,"/", version, "/", ifn, "_", provinces,"_",version,"_WGS84.rds")
      files <- files[file.exists(files)]
      sf_list <- vector("list", length(files))
      for(i in 1:length(files)) {
        sf_list[[i]] <- readRDS(files[i])
      }
      saveRDS(dplyr::bind_rows(sf_list), file = file_out)
      #Catalonia
      file_out <- paste0("data/SpParamsES/",ifn,"/", version, "/", ifn, "_cat_", version,"_WGS84.rds")
      files <- paste0("data/SpParamsES/", ifn,"/", version, "/", ifn, "_", cat, "_", version,"_WGS84.rds")
      files <- files[file.exists(files)]
      sf_list <- vector("list", length(files))
      for(i in 1:length(files)) {
        sf_list[[i]] <- readRDS(files[i])
      }
      saveRDS(dplyr::bind_rows(sf_list), file = file_out)
    }
  }
}

