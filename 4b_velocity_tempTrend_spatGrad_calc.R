# Calculating velocity spatial gradient (spatGrad, °C/km) and rate of warming (tempTrend, °C/yr)
  # For each 21-year rolling window, 2021-2090, per ESM and SSP (as with voccMag calculations in script #4)
    # Written by Alice Pidd (Dec 2026)

  # For thesis reviewer E1, comment 9
  


# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  source_disk <- "/Volumes/AliceShield/acceleration_data"
  source("Background_data.R")

  
    
# Folders ----------------------------------------------------------------------
  
  sst_fol <- make_folder(source_disk, "1_CMIP_regridded_OISST_DBC_sst_annual_Aus", "")
  fn_fol <- make_folder(source_disk, "_terra_vocc", "")
  trend_fol <- make_folder(source_disk, "11_velocity_trend_rolling", "")
  grad_fol <- make_folder(source_disk, "11_velocity_grad_rolling", "")
  
  
  
# Get VoCC functions -----------------------------------------------------------
  
  dir(fn_fol, full.names = TRUE) %>% 
    map(source)
  
  
  
# A sliding window and get the years for one period (from script 4) ------------
  
  make_rolling_seq <- function(yr) {
    seq(yr-10, yr+10, by = 1)
  }
  
  all_range <- 2021:2090 # Projection timeseries
  all_years <- map(all_range, make_rolling_seq)
  all_years
  
  
  
# Get ESM files as script 4 ----------------------------------------------------
  
  files <- dir(sst_fol, full.names = TRUE) %>%
    str_subset("ssp119|ssp534-over|CESM2-WACCM|GFDL-ESM4", negate = TRUE) # Except for these
  files # 44, 4 SSPs x 11 ESMs
  
  
  
# Get trend and grad -----------------------------------------------------------

  get_trend_grad <- function(f) {
    esm <- basename(f) %>% str_split_i("_", 3)
    ssp <- basename(f) %>% str_split_i("_", 4)
    message("Processing: ", ssp, " ", esm)
  
    r <- rast(f) %>% crop(e1) %>% mask(mask_land)
    names(r) <- year(time(r))
    
    # tic()
    out <- map(all_years, function(yy) {
      r  <- terra::subset(r, as.character(yy))
      tr <- tempTrend(r, 3)[[1]] # warming rate, °C/yr
      gr <- spatGrad(r)[["Grad"]] # gradient magnitude, °C/km
      nm <- paste0(yy[11], "_", ssp, "_", esm)
      names(tr) <- nm; names(gr) <- nm
      list(tr = tr, gr = gr)
    })
    # toc() # 20 sec per file
  
    saveRDS(rast(map(out, "tr")), paste0(trend_fol, "/velocity_trend_", ssp, "_", esm, "_2021-2090.RDS"))
    saveRDS(rast(map(out, "gr")), paste0(grad_fol,  "/velocity_grad_",  ssp, "_", esm, "_2021-2090.RDS"))
  }
  
  tic()
  walk(files, get_trend_grad)
  toc() # 14.5 mins on Alice's machine
  beep(2)
  
  
  tr_f <- dir(trend_fol, full.names = TRUE)
  gr_f <- dir(grad_fol, full.names = TRUE)
  
 file.rename(tr_f, 
             file.path(trend_fol, paste0("velocity_", basename(tr_f))))
  
