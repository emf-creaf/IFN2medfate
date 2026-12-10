library(medfateland)

# TO BE RUN WHEN UPDATES HAVE BEEN MADE TO CORRECT PROBLEMS
provinces = c("01","02","03","04", "05","06", "07", "08", "09", as.character(10:34), "36", "37", as.character(39:50))
# fl<- list.files("data/SpParamsES/IFN3/test/", full.names = TRUE)
for(ifn in c("IFN2", "IFN3", "IFN4")) {
  for(i in 1:length(provinces)) {
    prov <- provinces[i]
    file_test <- paste0("data/SpParamsES/", ifn, "/test/test_", ifn,"_", prov, "_WGS84.rds")
    if(file.exists(file_test)) {
      res <- readRDS(file_test)
      not_ok_spwb_granier <- unlist(lapply(res$spwb_granier, function(x) x[[1]]!="OK"))
      not_ok_growth_granier <- unlist(lapply(res$growth_granier, function(x) x[[1]]!="OK"))
      not_ok_spwb_sureau <- unlist(lapply(res$spwb_sureau, function(x) x[[1]]!="OK"))
      not_ok_growth_sureau <- unlist(lapply(res$growth_sureau, function(x) x[[1]]!="OK"))
      not_ok <- (not_ok_spwb_granier | not_ok_growth_granier | not_ok_spwb_sureau | not_ok_growth_sureau)
      if(sum(not_ok)>0) { 
        try({targets::tar_invalidate(paste0("test_", ifn,"_", prov))})
      }
    }
  }
}
