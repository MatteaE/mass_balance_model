###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the plotting routine for annual mass balance distribution    #
#                 versus elevation, both in elevation bands and as a scatterplot for all cells.   #
################################################################################################### 

# The function returns a 2-element list:
# the plotting df and the resulting plots.
# The plotting df is used later to save some
# overview values.
func_plot_massbal_vs_elevation <- function(year_data,
                                           run_params,
                                           data_dems) {
  
  if (year_data$nstakes_annual > 0) {
    mb_meas_period_corr_values <- values(year_data$massbal_annual_maps$meas_period_corr)[,1]
  }
  
  plots_mb_vs_ele <- list()
  
  #### Plot #1: line plot of all mass balance profiles. Also bar chart of hypsometry --------------
  ele_bands_plot_values <- values(data_dems$elevation_bands_plot[[year_data$dem_grid_id]])[,1]
  ele_bands_plot_min    <- min(ele_bands_plot_values, na.rm = T)
  ele_bands_plot_max    <- max(ele_bands_plot_values, na.rm = T)
  ele_bands_plot_df     <- data.frame(ele                 = seq(ele_bands_plot_min, ele_bands_plot_max, run_params$ele_bands_plot_size),
                                      ncells              = NA_integer_,
                                      area_km2            = NA_real_,
                                      mb_annual_meas_corr = NA_real_,
                                      mb_annual_meas      = NA_real_,
                                      mb_annual_hydro     = NA_real_,
                                      mb_winter_fixed     = NA_real_,
                                      mb_winter_meas      = NA_real_)
  for (band_id in 1:nrow(ele_bands_plot_df)) {
    band_cell_ids                                  <- which(ele_bands_plot_values == ele_bands_plot_df$ele[band_id])
    ele_bands_plot_df$ncells[band_id]              <- length(band_cell_ids)
    ele_bands_plot_df$area_km2[band_id]            <- ele_bands_plot_df$ncells[band_id] * (run_params$grid_cell_size * run_params$grid_cell_size) / 1e6
    if (year_data$nstakes_annual > 0) {
      ele_bands_plot_df$mb_annual_meas_corr[band_id] <- mean(mb_meas_period_corr_values[band_cell_ids]) * run_params$output_mult / 1000
      ele_bands_plot_df$mb_annual_meas[band_id]      <- mean(values(year_data$massbal_annual_maps$meas_period)[band_cell_ids]) * run_params$output_mult / 1000
    }
    ele_bands_plot_df$mb_annual_hydro[band_id]     <- mean(values(year_data$massbal_annual_maps$hydro)[band_cell_ids]) * run_params$output_mult / 1000
    ele_bands_plot_df$mb_winter_fixed[band_id]     <- mean(values(year_data$massbal_winter_maps$fixed)[band_cell_ids]) * run_params$output_mult / 1000
    if (year_data$process_winter) {
      ele_bands_plot_df$mb_winter_meas[band_id]    <- mean(values(year_data$massbal_winter_maps$meas_period)[band_cell_ids]) * run_params$output_mult / 1000
    }
  }
  
  
  
  # Do we plot at all?
  if (run_params$plots_annual_skip_logi == FALSE) {
    
    
    # Convert the data frame into a shape suitable for multi-color plot.
    # The na.omit() also removes the empty mb_winter_meas values if we don't have winter measurements.
    ele_bands_plot_df_melt <- na.omit(melt(ele_bands_plot_df,
                                           id.vars = c("ele", "ncells"),
                                           measure.vars = intersect(names(ele_bands_plot_df), # intersect() because we want to drop the area_km2 column.
                                                                    c("mb_annual_meas", "mb_annual_hydro",
                                                                      "mb_winter_fixed", "mb_winter_meas",
                                                                      "mb_annual_meas_corr"))))
    # Re-order the data frame so that the final (meas_corr) mass balance profile is plotted on top of the others.
    ele_bands_plot_df_melt$variable <- factor(ele_bands_plot_df_melt$variable, levels = c("mb_annual_meas", "mb_annual_hydro",
                                                                                          "mb_winter_fixed", "mb_winter_meas",
                                                                                          "mb_annual_meas_corr"))
    
    base_size <- 16 # For the plot
    theme_elebands_plot <- theme_bw(base_size = base_size) +
      theme(plot.title = element_text(hjust = 0.5),
            text = element_text(face = "bold"),
            panel.grid = element_blank(),
            legend.position = "inside",
            legend.position.inside = c(0.5,0.85),
            legend.justification = 0.5,
            legend.background = element_blank(),
            legend.box.background = element_blank(),
            legend.title = element_blank())
    
    # Data on the number of cells within each elevation band.
    # We plot it as a histogram.
    dat_ncells <- data.frame(ele    = c(ele_bands_plot_df$ele[1] - rep(25,2), rep(ele_bands_plot_df$ele, each = 2) + 25),
                             ncells = c(0, rep(ele_bands_plot_df$ncells, each = 2), 0))
    
    # Below: you can use geom_rect() instead of geom_polygon_pattern()
    # if there is a problem with package ggpattern.
    plots_mb_vs_ele[[1]] <-  ggplot(ele_bands_plot_df_melt) +
      # geom_rect(data = ele_bands_plot_df, aes(xmin = ele - run_params$ele_bands_plot_size/2, xmax = ele + run_params$ele_bands_plot_size/2, ymin = min(ele_bands_plot_df_melt$value), ymax = ncells * (max(ele_bands_plot_df_melt$value) - min(ele_bands_plot_df_melt$value)) / (4 * max(ncells)) + min(ele_bands_plot_df_melt$value))) +
      geom_polygon_pattern(data = dat_ncells,
                           aes(x = ele, y = ncells * (max(ele_bands_plot_df_melt$value) - min(ele_bands_plot_df_melt$value)) / (4 * max(ncells)) + min(ele_bands_plot_df_melt$value)),
                           fill = "#FFFFFF", color = "#000000",
                           pattern_fill = "#000000", pattern_colour = "#000000",
                           pattern_angle = 35, pattern_size = 0.1, pattern_spacing = 0.02, pattern_density = 0.05) +
      geom_hline(yintercept = 0, linewidth = 0.4) +
      geom_line(aes(x = ele, y = value, color = variable), linewidth = 1) +
      scale_color_manual(breaks = c("mb_annual_meas", "mb_annual_hydro", "mb_winter_fixed", "mb_winter_meas", "mb_annual_meas_corr"),
                         values = c("#FF0000", "#FF9000", "#0000FF", "#8080FF", "#000000"),
                         labels = c("Annual, measurement period", "Annual, hydrological year",
                                    "Winter, fixed dates", "Winter, measurement period", "Annual, measurement period + contour-line")) +
      scale_y_continuous(breaks = pretty(ele_bands_plot_df_melt$value), expand = expansion(mult = c(0,0.05),0)) +
      # Optional: secondary horizontal axis with the number of cells for each elevation band (not strictly necessary).
      #sec.axis = sec_axis(~ (. - min(ele_bands_plot_df_melt$value)) * 4 * max(ele_bands_plot_df$ncells) / ((max(ele_bands_plot_df_melt$value) - min(ele_bands_plot_df_melt$value)))  )) +
      scale_x_continuous(expand = expansion(0,0)) +
      coord_flip() +
      xlab("Elevation [m a.s.l.]") +
      ylab(paste0("Mass balance [", run_params$output_unit, " w.e.]")) +
      theme_elebands_plot
    
    
    
    #### Plot #2: scatterplot of annual mass balance ------------------------------------------------
    # We plot the not-band-corrected model result over the measurement period, and the stakes standardized over the same period.
    # Do this only if we have stake measurements, else it's useless.
    # We plot the model results with different color depending on avalanche effect (ablation/none/deposition).
    if (year_data$nstakes_annual > 0) {
      # We plot the stake measurements, in black, **standardized over the measurement period**.
      # The reported RMS and BIAS refer to the not-standardized stakes: simply each stake
      # compared over the respective period).
      # Like this, there is consistency between the map and profile plots, and also,
      # the stake is compared to the proper cells (stakes at the edges use
      # nearest-neighbor instead of bilinear).
      # NOTE: the two numbers below are weighted, but if the
      # run is unweighted then the weights are uniform 1.0 i.e. correct.
      stakes_bias <- year_data$mod_output_annual_cur$weighted_bias / 1e3
      stakes_rms  <- year_data$mod_output_annual_cur$weighted_rms / 1e3
      
      
      # This data.frame contains only the mass balance values on glacierized cells.
      df_scatterplot <- data.frame(ele = values(data_dems$elevation[[year_data$dem_grid_id]], mat = FALSE),
                                   mb  = values(year_data$massbal_annual_maps$meas_period, mat = FALSE) * run_params$output_mult,
                                   avalanche_effect = "2") # avalanche effect is "2" for no effect, "1" for deposition, "0" for ablation.
      df_scatterplot$avalanche_effect[which(year_data$mod_output_annual_cur$avalanche_net >= run_params$avalanche_effect_threshold)] <- "1"
      df_scatterplot$avalanche_effect[which(year_data$mod_output_annual_cur$avalanche_net <= -run_params$avalanche_effect_threshold)] <- "0"
      df_scatterplot <- df_scatterplot[data_dems$glacier_cell_ids[[year_data$dem_grid_id]],]
      
      
      df_stakes <- data.frame(z    = year_data$massbal_annual_meas_cur$z_dem,
                              meas = year_data$massbal_annual_meas_cur$massbal_meas_standardized * run_params$output_mult,
                              mod  = year_data$massbal_annual_meas_cur$massbal_mod_standardized * run_params$output_mult)
      
      theme_scatterplot_ele <- theme_bw(base_size = base_size) +
        theme(text = element_text(face = "bold"),
              panel.grid = element_blank(),
              legend.position = "inside",
              legend.position.inside = c(0.99,0.01),
              legend.justification.inside = c(1,0),
              legend.background = element_blank(),
              legend.box.background = element_blank())
      
      
      # . If we have ablation gradients, annotate them and draw them as segments --------------------
      # A segment is drawn on the plot for the measured and for the modeled gradient.
      # It goes from (x1,y1) to (x2,y2) (remember this plot has coord_flip()).
      # For the gradient computed from measured values:
      
      # If the gradient is positive (common case),
      # x1 = min(glacier elevation)
      # y1 = y(x1), along the linear fit for the respective (measured or modeled) gradient
      # y2 = 0
      # x2 = x(y2), along the linear fit: ele = (mb - intercept) / gradient
      
      # If the gradient is zero or negative (inverted) (both very rare), then:
      # x1 = altitude of the lowest ablation stake
      # x2 = altitude of the highest ablation stake
      # y1 = y(x1), along the linear fit
      # y2 = y(x2), along the linear fit
      # If the gradient is zero then this reduces to the computed intercept, in mm w.e. (converted when put in the df).
      abl_grad_meas_txt <- ""
      if (!is.na(year_data$abl_grad_meas)) {
        abl_grad_meas_txt <- paste0("Measured gradient (ablation stakes): ", sprintf("%.4f", year_data$abl_grad_meas))
        
        # Compute segment for plotting measured mass balance gradient in the ablation area:
        # Case 1 (standard) - positive gradient of measured mass balance with altitude in the ablation area.
        if (year_data$abl_grad_meas > 0) {
          
          x1 <- min(df_scatterplot$ele)
          y1 <- x1*year_data$abl_grad_meas*1e3 + year_data$abl_grad_meas_i
          y2 <- 0.0
          x2 <- ((y2 - year_data$abl_grad_meas_i)/1e3) / year_data$abl_grad_meas
          
          
          # Case 2 (very rare) - zero or negative (inverted) gradient of measured mass balance with altitude in the ablation area.
        } else {
          
          x1 <- min(df_stakes$z[year_data$abl_stakes_ids])
          x2 <- max(df_stakes$z[year_data$abl_stakes_ids])
          y1 <- x1*year_data$abl_grad_meas*1e3 + year_data$abl_grad_meas_i
          y2 <- x2*year_data$abl_grad_meas*1e3 + year_data$abl_grad_meas_i
          
        }
        abl_grad_meas_df <- data.frame(x1 = x1, y1 = y1*run_params$output_mult/1e3, x2 = x2, y2 = y2*run_params$output_mult/1e3)
        
      }
      
      
      
      # Now do the same for the modeled gradient.
      # The x1/x2/y1/y2 are picked in the same way (but on the modeled values
      # of mass balance at the stakes rather than the measured ones).
      abl_grad_mod_txt <- ""
      if (!is.na(year_data$abl_grad_mod)) {
        abl_grad_mod_txt <- paste0("Modeled gradient (ablation stakes): ", sprintf("%.4f", year_data$abl_grad_mod))
        
        
        # Compute segment for plotting modeled mass balance gradient in the ablation area:
        # Case 1 (standard) - positive gradient of modeled mass balance with altitude in the ablation area.
        if (year_data$abl_grad_mod > 0) {
          
          x1 <- min(df_scatterplot$ele)
          y1 <- x1*year_data$abl_grad_mod*1e3 + year_data$abl_grad_mod_i
          y2 <- 0.0
          x2 <- ((y2 - year_data$abl_grad_mod_i)/1e3) / year_data$abl_grad_mod
          
          
          # Case 2 (very rare) - zero or negative (inverted) gradient of modeled mass balance with altitude in the ablation area.
        } else {
          
          x1 <- min(df_stakes$z[year_data$abl_stakes_ids])
          x2 <- max(df_stakes$z[year_data$abl_stakes_ids])
          y1 <- x1*year_data$abl_grad_mod*1e3 + year_data$abl_grad_mod_i
          y2 <- x2*year_data$abl_grad_mod*1e3 + year_data$abl_grad_mod_i
          
        }
        abl_grad_mod_df <- data.frame(x1 = x1, y1 = y1*run_params$output_mult/1e3, x2 = x2, y2 = y2*run_params$output_mult/1e3)
        
      }
      
      # RMS label (main RMS, either weighted or unweighted, and LOO if available).
      rms_txt <- paste0("RMS: ", sprintf(run_params$output_fmt1, stakes_rms*run_params$output_mult), " ", run_params$output_unit, " w.e.")
      if (!is.null(year_data$global_loo_rms)) {
        rms_txt <- paste0(rms_txt, " (LOO: ", sprintf(run_params$output_fmt1, year_data$weighted_loo_rms*run_params$output_mult/1e3), " ", run_params$output_unit, " w.e.)")
      }
      
      plots_mb_vs_ele[[2]] <- ggplot(df_scatterplot) +
        geom_point(aes(x = ele, y = mb/1e3, color = avalanche_effect), size = 0.5, stroke = 0) +
        geom_point(data = df_stakes, aes(x = z, y = meas/1e3), shape = 3, stroke = 1.5, size = 0) +
        geom_segment(data = df_stakes, aes(x = z, xend = z, y = meas/1e3, yend = mod/1e3)) +
        {if (!is.na(year_data$abl_grad_meas)) geom_segment(data = abl_grad_meas_df, aes(x = x1, xend = x2, y = y1, yend = y2),
                                                           linetype = "solid",
                                                           color = "#ff0000")} +
        {if (!is.na(year_data$abl_grad_mod)) geom_segment(data = abl_grad_mod_df, aes(x = x1, xend = x2, y = y1, yend = y2),
                                                          linetype = "longdash",
                                                          color = "#ff0000")} +
        annotation_custom(grobTree(textGrob(paste0("Bias: ", sprintf(run_params$output_fmt3, stakes_bias*run_params$output_mult), " ", run_params$output_unit, " w.e."),
                                            x=0.02, y = 0.93, hjust = 0, vjust = 0, gp=gpar(fontsize = base_size, fontface="bold")))) +
        annotation_custom(grobTree(textGrob(rms_txt, x=0.02, y = 0.85, hjust = 0, vjust = 0,
                                            gp=gpar(fontsize = base_size, fontface="bold")))) +
        {if (!is.na(year_data$abl_grad_meas)) annotation_custom(grobTree(linesGrob(x=c(0.02,0.546), y = 0.761,
                                                                                   gp=gpar(col = "#ff0000", lty = "solid", lwd=2.0))))} +
        annotation_custom(grobTree(textGrob(abl_grad_meas_txt, x=0.02, y = 0.77, hjust = 0, vjust = 0,
                                            gp=gpar(fontsize = base_size, fontface="bold")))) +
        {if (!is.na(year_data$abl_grad_mod)) annotation_custom(grobTree(linesGrob(x=c(0.02,0.535), y = 0.681,
                                                                                  gp=gpar(col = "#ff0000", lty = "longdash", lwd=2.0))))} +
        annotation_custom(grobTree(textGrob(abl_grad_mod_txt, x=0.02, y = 0.69, hjust = 0, vjust = 0,
                                            gp=gpar(fontsize = base_size, fontface="bold")))) +
        coord_flip() +
        scale_x_continuous(limits = range(df_scatterplot$ele),
                           oob = scales::oob_keep,
                           breaks = pretty(df_scatterplot$ele),
                           expand = expansion(mult = 0.05)) +
        scale_y_continuous(limits = c(min(c(df_scatterplot$mb, df_stakes$meas)),
                                      max(c(df_scatterplot$mb, df_stakes$meas)))/1e3,
                           oob = scales::oob_keep,
                           expand = expansion(mult = 0.05)) +
        scale_color_manual(name = "Net effect of\navalanches",
                           values = c("0" = "#FFA000",
                                      "1"  = "#FF00A0",
                                      "2"  = "#707070"),
                           labels = c("0" = "Ablation",
                                      "1"  = "Deposition",
                                      "2"  = "Unaffected"),
                           guide = guide_legend(override.aes = list(size = 3))) +
        xlab("Elevation [m a.s.l.]") +
        ylab(paste0("Annual mass balance (measurement period) [", run_params$output_unit, " w.e.]")) +
        theme_scatterplot_ele
    }
    
    
    
    #### Plot #3: scatterplot of winter mass balance ------------------------------------------------
    # We plot the not-band-corrected model over the winter measurement period, and the stakes standardized over the same period.
    # Do this only if we have stake measurements, else it's useless.
    # We do not have the avalanche net effect over the winter period only, so we do not color points by avalanche effect here.
    if (year_data$process_winter > 0) {
      # We plot the stake measurements, in black, **standardized over the winter measurement period**.
      # The reported RMS and BIAS (computed within func_massbal_postprocess())
      # are from the annual modeling (thus referred to the not-standardized
      # stakes, rather, each stake compared over the respective period).
      # Like this, there is consistency between the map and profile plots.
      # And also, the stake is compared to the proper cells (stakes at the edges use
      # nearest-neighbor instead of bilinear).
      stakes_bias <- year_data$mod_output_annual_cur$weighted_bias_winter / 1e3
      stakes_rms  <- year_data$mod_output_annual_cur$weighted_rms_winter / 1e3
      
      # Computed within func_massbal_postprocess().
      stakes_mod_massbal_meas_period <- year_data$mod_output_annual_cur$stakes_winter_measperiod_mb
      
      # This data.frame contains only the mass balance values on glacierized cells.
      df_scatterplot <- data.frame(ele = data_dems$elevation[[year_data$dem_grid_id]][data_dems$glacier_cell_ids[[year_data$dem_grid_id]]][,1],
                                   mb  = values(year_data$massbal_winter_maps$meas_period)[data_dems$glacier_cell_ids[[year_data$dem_grid_id]]] * run_params$output_mult)
      
      df_stakes <- data.frame(z    = year_data$massbal_winter_meas_cur$z_dem,
                              meas = year_data$massbal_winter_meas_cur$massbal_meas_standardized * run_params$output_mult,
                              mod  = stakes_mod_massbal_meas_period * run_params$output_mult)
      
      theme_scatterplot_ele <- theme_bw(base_size = base_size) +
        theme(text = element_text(face = "bold"),
              panel.grid = element_blank())
      
      plots_mb_vs_ele[[3]] <- ggplot(df_scatterplot) +
        annotation_custom(grobTree(textGrob(paste0("Bias: ", sprintf(run_params$output_fmt3, stakes_bias*run_params$output_mult), " ", run_params$output_unit, " w.e."), x=0.02, y = 0.95, hjust = 0,
                                            gp=gpar(fontsize = base_size, fontface="bold")))) +
        annotation_custom(grobTree(textGrob(paste0("RMS: ", sprintf(run_params$output_fmt1, stakes_rms*run_params$output_mult), " ", run_params$output_unit, " w.e."), x=0.02, y = 0.87, hjust = 0,
                                            gp=gpar(fontsize = base_size, fontface="bold")))) +
        geom_point(aes(x = ele, y = mb/1e3), color = "#0000FF", size = 0.5, stroke = 0) +
        geom_point(data = df_stakes, aes(x = z, y = meas/1e3), shape = 3, stroke = 1.5, size = 0) +
        geom_segment(data = df_stakes, aes(x = z, xend = z, y = meas/1e3, yend = mod/1e3)) +
        coord_flip() +
        scale_x_continuous(breaks = pretty(df_scatterplot$ele), expand = expansion(mult = 0.05)) +
        scale_y_continuous(limits = c(min(0.0, df_scatterplot$mb, df_stakes$meas)/1e3, NA_real_),
                           expand = expansion(mult = 0.05)) +
        xlab("Elevation [m a.s.l.]") +
        ylab(paste0("Winter mass balance (measurement period) [", run_params$output_unit, " w.e.]")) +
        theme_scatterplot_ele
    }
    
    
    
    # Arrange plots into pages according
    # to plot number (we can have 1, 2 or 3 plots,
    # we want max 2 plots per page, with fixed height
    # in all cases).
    if (length(plots_mb_vs_ele) < 3) {
      plots_mb_vs_ele_out <- list(plot_grid(plotlist = plots_mb_vs_ele, align = "hv", ncol = 1, nrow = 2))
    } else {
      plots_mb_vs_ele_out <- list(plot_grid(plotlist = plots_mb_vs_ele[1:2], align = "hv", ncol = 1, nrow = 2),
                                  plot_grid(plotlist = plots_mb_vs_ele[3], align = "hv", ncol = 1, nrow = 2))
    }
    
  } else { # End if skip annual plots is false
    
    # If we skip annual plots, we still produce a dummy plots_mb_vs_ele_out.
    # ele_bands_plot_df was compiled anyway.
    plots_mb_vs_ele_out <- list()
    
  }
  
  return(list(ele_bands_plot_df   = ele_bands_plot_df,
              plots_mb_vs_ele_out = plots_mb_vs_ele_out))
  
}
