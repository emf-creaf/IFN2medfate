library(medfateland)


# Find plots with problems ------------------------------------------------
fl<- list.files("data/SpParamsES/IFN3/test/", full.names = TRUE)
res <-dplyr::bind_rows(lapply(as.list(fl), readRDS))

not_ok_spwb_granier <- unlist(lapply(res$spwb_granier, function(x) x[[1]]!="OK"))
which(not_ok_spwb_granier)

not_ok_growth_granier <- unlist(lapply(res$growth_granier, function(x) x[[1]]!="OK"))
which(not_ok_growth_granier)
print(res[which(not_ok_growth_granier),], n=23)

not_ok_spwb_sureau <- unlist(lapply(res$spwb_sureau, function(x) x[[1]]!="OK"))
which(not_ok_spwb_sureau)
print(res[which(not_ok_spwb_sureau),], n=23)

not_ok_growth_sureau <- unlist(lapply(res$growth_sureau, function(x) x[[1]]!="OK"))
which(not_ok_growth_sureau)

# res[which(not_ok_spwb_sureau)[1],]


# Debug particular plots ---------------------------------------------------
province <- "17"
test_IFN3_17_WGS84 <- readRDS("~/mcaceres_work/model_initialisation/medfate_initialisation/IFN2medfate/data/SpParamsES/IFN3/test/test_IFN3_17_WGS84.rds")
sf_province <- readRDS(paste0("~/mcaceres_work/model_initialisation/medfate_initialisation/IFN2medfate/data/SpParamsES/IFN3/soilmod/IFN3_", province, "_soilmod_WGS84.rds"))
year <- 2000
interp <- meteoland::read_interpolator(paste0("~/emf_datasets/Climate/Spain/Historic/calibrated/AEMET_", province, "_daily_interpolator_", year, ".nc"))

sf_province <- sf_province |> 
  medfateland::check_topography(missing_action = "default") |>
  medfateland::check_soils(missing_action = "default") |>
  medfateland::check_forests(SpParams = traits4models::SpParamsES, missing_action = "filter")

control_sureau <- medfate::defaultControl(transpirationMode = "Sureau", soilDomains = "buckets", rhizosphereOverlap = "total")
control_sureau$subdailyResults <- TRUE
not_ok = test_IFN3_17_WGS84$spwb_sureau!="OK"
sf_not_ok <- sf_province[which(not_ok),]
x <- spwbInput(sf_not_ok$forest[[1]], soil = sf_not_ok$soil[[1]], SpParams = traits4models::SpParamsES, control = control_sureau)
sf_ver_spwb_sureau <- medfateland::spwb_spatial(sf_province[which(not_ok),], SpParams = traits4models::SpParamsES,
                                                meteo = interp,  keep_results = TRUE,
                                                local_control = control_sureau, parallelize = FALSE,
                                                num_cores = parallel::detectCores()-1, progress = TRUE)

# control_granier <- medfate::defaultControl(transpirationMode = "Granier", soilDomains = "buckets", rhizosphereOverlap = "total")
# sf_not_ok <- sf_province[which(not_ok),]
# x <- growthInput(sf_not_ok$forest[[1]], soil = sf_not_ok$soil[[1]], SpParams = traits4models::SpParamsES, control = control_granier)
# sf_ver_growth_granier <- medfateland::growth_spatial(sf_not_ok, SpParams = traits4models::SpParamsES, 
#                                                 meteo = interp,  keep_results = TRUE,
#                                                 local_control = control_granier, parallelize = FALSE, 
#                                                 num_cores = parallel::detectCores()-1, progress = TRUE)

f_verification_spwb<-function(object, ...) {
  stats <- list(NA_WB = sum(is.na(object$WaterBalance)),
                NA_STAND = sum(is.na(object$Stand)))
  if(stats$NA_WB == 0) return("OK")
  return(stats)
}
lapply(sf_ver_spwb_sureau$result, f_verification_spwb)
