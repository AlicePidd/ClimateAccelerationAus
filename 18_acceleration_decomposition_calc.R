# Calculating the individual components of acceleration
  # Per ESM-SSP, per period
    # Written by Alice Pidd (Dec 2026)
  
  # For thesis reviewer E1, comment 9
  # Main Q: when velocity speeds up or slows down, is it because the warming rate is changing (numerator), or because the gradient is changing (denominator)?



# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  source_disk <- "/Volumes/AliceShield/acceleration_data"
  source("Background_data.R")


  
# Folders ----------------------------------------------------------------------

  fn_fol <- make_folder(source_disk, "_terra_vocc", "")
  dir(fn_fol, full.names = TRUE, pattern = "tempTrend") %>% map(source)
  
  trend_fol <- make_folder(source_disk, "11_velocity_trend_rolling", "")
  grad_fol  <- make_folder(source_disk, "11_velocity_grad_rolling", "")
  out_fol   <- make_folder(source_disk, "12_accel_decomposition", "esm")
  med_fol   <- make_folder(source_disk, "12_accel_decomposition", "median")
  
  
  
# Ranges per period ------------------------------------------------------------
  
  ranges <- list(near = 2021:2040, mid = 2041:2060,
                 intermediate = 2061:2080, long = 2081:2090)
  
  pick_years <- function(r, yrs) {
    layer_years <- names(r) %>% 
      str_split_i("_", 1) %>% # Get just the year string
      as.numeric()
    terra::subset(r, layer_years %in% yrs) # Subset the raster by that year
  }
  
  
  
# Decompose per ESM-SSP, for each period ---------------------------------------
  
  decompose <- function(f_tr) {
    f_gr <- str_replace_all(f_tr, "trend", "grad")   # matching gradient file
    ssp  <- basename(f_tr) %>% str_split_i("_", 3)
    esm  <- basename(f_tr) %>% str_split_i("_", 4)
    message("Processing: ", ssp, " ", esm)
  
    tr <- readRDS(f_tr)
    gr <- readRDS(f_gr)
    crs(tr) <- "EPSG:4326"
    crs(gr) <- "EPSG:4326"
  
    iwalk(ranges, function(yrs, term) { # For every range of years per period
      # Ingredients for each period
        w <- pick_years(tr, yrs) %>% # numerator - get those years for the warming rate, make it decadal (°C/decade)
          mask(reez) * 10
        g <- pick_years(gr, yrs) %>% # denominator - and the gradient (°C/km)
          mask(reez) 
        n <- nlyr(w)
  
      # Velocity, its accel, and its variability
        v <- w / g # velocity (warming rate/spatial gradient, km/decade)
        tt_v <- tempTrend(v, 3) # annual slope of velocity (acceleration)
        acc_total <- tt_v[[1]] * 10 # decadal acceleration (as in script 6, km/decade^2)
        v_sd <- tt_v[[2]] * sqrt(n * (n^2 - 1) / 12) # residual SD of velocity (tt_v[[2]] is the SE of the slope)
      
      # Warming-only "what if" (gradient held at the period mean)
        warming_rate_acc <- tempTrend(w, 3)[[1]] * 10 
        v_warming_only <- w / app(g, mean, na.rm = TRUE) # slope velocity with spatial gradient fixed (i.e., if the gradient never changed, what would the v be?)
        acc_from_warming <- tempTrend(v_warming_only, 3)[[1]] * 10 # get the slope of velocity (velocity accel) when gradient is held at its mean (i.e., acceleration of just the warming part)
      
      # Whatever is left is due to the gradient changing
        acc_from_gradient <- acc_total - acc_from_warming # whatever is left over is explained by the gradient-driven part changing

        out <- c(acc_total, acc_from_warming, acc_from_gradient,
                 warming_rate_acc, v_sd)
        names(out) <- c("acc_total", "acc_from_warming", "acc_from_gradient",
                        "warming_rate_acc", "v_sd")
        saveRDS(out, paste0(out_fol, "/decomp_", ssp, "_", esm, "_", term, ".RDS"))
    })
  }
  
  files <- dir(trend_fol, full.names = TRUE)
  files
  tic()
  walk(files, decompose)
  toc()
  beep(2)
  
  ### Check the acceleration calc match
    new <- readRDS("/Volumes/AliceShield/acceleration_data/12_accel_decomposition/esm/decomp_ssp245_ACCESS-CM2_mid.RDS")
    old <- readRDS("/Volumes/AliceShield/acceleration_data/4_acceleration_aus_terms/decadal/acceleration_decadal-velocity_ssp245_mid-term_aus.RDS")
    terra::extract(new[["acc_total"]], cbind(155, -30))                    # expect -4.677751
    terra::extract(old[[grep("ACCESS-CM2", names(old))]], cbind(155, -30))
  
  
  
# Calc ensemble medians per SSP-period -----------------------------------------
  
  metrics <- c("acc_total", "acc_from_warming", "acc_from_gradient", "warming_rate_acc", "v_sd")
  combos  <- expand_grid(ssp = ssp_list, term = names(ranges))
  all_fs  <- dir(out_fol, full.names = TRUE)

  get_median <- function(ssp, term) {
    fs <- all_fs[str_split_i(basename(all_fs), "_", 2) == ssp &
                 str_remove(str_split_i(basename(all_fs), "_", 4), ".RDS") == term]
    message(ssp, " ", term, ": ", length(fs), " ESMs")    # should say 11

    st <- map(fs, readRDS)
    med <- map(metrics, \(m) app(rast(map(st, \(x) x[[m]])), median, na.rm = TRUE)) %>% rast()
    names(med) <- metrics
    saveRDS(med, paste0(med_fol, "/decomp_median_", ssp, "_", term, ".RDS"))
  }

  pwalk(combos, get_median)


  
# Summary numbers for the text -------------------------------------------------

  stats <- map_dfr(dir(med_fol, full.names = TRUE), function(f) {
    d <- as.data.frame(readRDS(f), na.rm = TRUE)
    tibble(file = basename(f),
           rho_total_vs_from_warming = cor(d$acc_total, d$acc_from_warming, method = "spearman"), 
           rho_total_vs_warming_rate = cor(d$acc_total, d$warming_rate_acc, method = "spearman"),
           pct_warming_dominant = mean(abs(d$acc_from_warming) > abs(d$acc_from_gradient)) * 100) # how much of it is from rate of warming vs gradient
  })
  stats %>% print(n = Inf)
  
  
  
  
  