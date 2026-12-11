# Plotting the ensemble median decomposition of acceleration
  # Per SSP-period
    # Written by Alice Pidd (Dec 2026)
  
  # For thesis reviewer E1, comment 9
  # Main Q: when velocity speeds up or slows down, is it because the warming rate is changing (numerator), or because the gradient is changing (denominator)?



# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  source_disk <- "/Volumes/AliceShield/acceleration_data"
  source("Background_data.R")


  
# Folders ----------------------------------------------------------------------

  med_fol  <- make_folder(source_disk, "12_accel_decomposition", "median")
  plot_fol <- make_folder(source_disk, "13_accel_decomposition_plot", "")
  multiplot_fol <- make_folder(source_disk, "13_accel_decomposition_plot", "multiplots")
  
  
  

# Palettes (diverging as in script 11; sequential for variability) -------------

  pal_div_heat <- c("#001219", "#005F73", "#0a9396", "#94d2bd", "#F7FBFF",
                    "#ee9b00", "#ca6702", "#ae2012", "#9b2226")
  pal_seq <- c("#F7FBFF", "#FFEDCB", "#ee9b00", "#ca6702", "#ae2012", "#9b2226")


  
  
# 'Global' colour limits across all SSP-periods (5th-95th percentiles) ----------
  # Panels b and c share limits so their magnitudes can be compared directly

  all_med <- map(dir(med_fol, full.names = TRUE), readRDS)
  get_vals <- function(m) {
    vals <- map(all_med, function(r) { # for each of the 16 median rasters (per SSP-period)
      values(r[[m]], na.rm = TRUE) # get the cell values
    })
    unlist(vals) # put them into one long vector
  }

  lim_warm <- max(abs(quantile(get_vals("warming_rate_acc"), c(0.05, 0.95))))
  lim_acc <- max(abs(quantile(c(get_vals("acc_from_warming"),
                                 get_vals("acc_from_gradient")), c(0.05, 0.95))))
  lim_sd <- quantile(get_vals("v_sd"), 0.95)

  # checking these look sensible
    lim_warm # 0.1256834 °C decade-2
    lim_acc # 33.48971 km decade-2
    lim_sd # 93.22203 km decade-1 (at 95%)

    quantile(get_vals("v_sd"), 0.5) # 18.8324 (at 50%) i.e., a typical cell has year-to-year velocity scatter of about 19 km decade⁻¹

  
  
# One map panel ------------------------------------------------------------------

  make_panel <- function(r, m, lims, pal, title, legend_title, diverging = TRUE) {
    df <- as.data.frame(r[[m]], xy = TRUE, na.rm = TRUE) %>%
      rename(value = 3)

    ggplot() +
      geom_raster(data = df, aes(x = x, y = y, fill = value)) +
      scale_fill_gradientn(colours = pal,
                           limits = if (diverging) c(-lims, lims) else c(0, lims),
                           oob = squish,
                           na.value = "transparent",
                           name = legend_title,
                           guide = guide_colorbar(barwidth = 10, barheight = 0.4,
                                                  title.position = "top", title.hjust = 0.5,
                                                  direction = "horizontal")) +
      geom_sf(data = eez_shp, fill = NA, colour = "black", linewidth = 0.3) +
      geom_sf(data = oceania_stanford_shp, fill = "grey80", colour = NA) +
      coord_sf(expand = FALSE, xlim = c(105, 180), ylim = c(-50, -5)) +
      labs(title = title) +
      theme_classic(base_size = 9) +
      theme(legend.position = "bottom",
            legend.title = element_text(size = 8),
            legend.text  = element_text(size = 7),
            axis.title   = element_blank())
  }


# Four-panel figure per SSP-period ------------------------------------------------

  plot_decomp <- function(ssp, term) {
    r <- readRDS(paste0(med_fol, "/decomp_median_", ssp, "_", term, ".RDS"))

    pa <- make_panel(r, "warming_rate_acc", lim_warm, pal_div_heat,
                     "Change in warming rate",
                     expression(paste("°C decade"^{-2})))
    pb <- make_panel(r, "acc_from_warming", lim_acc, pal_div_heat,
                     "Acceleration from warming",
                     expression(paste("km decade"^{-2})))
    pc <- make_panel(r, "acc_from_gradient", lim_acc, pal_div_heat,
                     "Acceleration from gradient change",
                     expression(paste("km decade"^{-2})))
    pd <- make_panel(r, "v_sd", lim_sd, pal_seq,
                     "Velocity variability (residual SD)",
                     expression(paste("km decade"^{-1})), diverging = FALSE)

    fig <- (pa + pb) / (pc + pd) +
      plot_annotation(tag_levels = "a",
                      title = paste0(toupper(ssp), ", ", term, "-term"))

    o_nm <- paste0(plot_fol, "/accel_decomposition_", ssp, "_", term)
    ggsave(paste0(o_nm, ".png"), fig, width = 10, height = 8, dpi = 300)
    ggsave(paste0(o_nm, ".pdf"), fig, width = 10, height = 8)
    message("Saved: ", basename(o_nm))
  }


# Make them --------------------------------------------------------------------

  plot_decomp("ssp245", "mid")                                              # supplementary figure
  pwalk(expand_grid(ssp = ssp_list, 
                    term = names(ranges <- list(near = 1, mid = 1, intermediate = 1, long = 1))),
        plot_decomp)
  
  
  
# Plotting as a multipanel plot ------------------------------------------------
  
  plot_metric_grid <- function(m, lims, pal, legend_title, diverging = TRUE) {
  
    df <- expand_grid(ssp = ssp_list, term = c("near", "mid", "intermediate", "long")) %>%
      pmap_dfr(function(ssp, term) {
        r <- readRDS(paste0(med_fol, "/decomp_median_", ssp, "_", term, ".RDS"))
        as.data.frame(r[[m]], xy = TRUE, na.rm = TRUE) %>%
          rename(value = 3) %>%
          mutate(ssp = ssp, term = term)
      }) %>%
      mutate(term = factor(term, levels = c("near", "mid", "intermediate", "long"),
                           labels = c("Near-term", "Mid-term", "Intermediate-term", "Long-term")),
             ssp  = factor(ssp, levels = ssp_list,
                           labels = c("SSP1-2.6", "SSP2-4.5", "SSP3-7.0", "SSP5-8.5")))
  
    p <- ggplot() +
      geom_raster(data = df, aes(x = x, y = y, fill = value)) +
      scale_fill_gradientn(colours = pal,
                           limits = if (diverging) c(-lims, lims) else c(0, lims),
                           oob = squish, na.value = "transparent", name = legend_title,
                           guide = guide_colorbar(barwidth = 12, barheight = 0.4,
                                                  title.position = "top", title.hjust = 0.5,
                                                  direction = "horizontal")) +
      geom_sf(data = eez_shp, fill = NA, colour = "black", linewidth = 0.2) +
      geom_sf(data = oceania_stanford_shp, fill = "grey80", colour = NA) +
      coord_sf(expand = FALSE, xlim = c(105, 180), ylim = c(-50, -5)) +
      facet_grid(ssp ~ term) +
      theme_void(base_size = 9) +
      theme(legend.position = "bottom",
            strip.text = element_text(face = "bold", margin = margin(2, 2, 2, 2)))
  
    o_nm <- paste0(multiplot_fol, "/accel_decomposition_grid_", m)
    ggsave(paste0(o_nm, ".png"), p, width = 12, height = 10, dpi = 300)
    ggsave(paste0(o_nm, ".pdf"), p, width = 12, height = 10)
    message("Saved: ", basename(o_nm))
  }
  
  plot_metric_grid("warming_rate_acc", lim_warm, pal_div_heat, expression(paste("Change in warming rate (°C decade"^{-2}, ")")))
  plot_metric_grid("acc_from_warming", lim_acc, pal_div_heat, expression(paste("Acceleration from warming (km decade"^{-2}, ")")))
  plot_metric_grid("acc_from_gradient", lim_acc, pal_div_heat, expression(paste("Acceleration from gradient change (km decade"^{-2}, ")")))
  plot_metric_grid("v_sd",lim_sd, pal_seq, expression(paste("Velocity variability (km decade"^{-1}, ")")), diverging = FALSE)
  