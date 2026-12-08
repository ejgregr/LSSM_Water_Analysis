#============================================================================
# Script:  data_validation.R
# Purpose: Assorted routines to evaluate the various Broughton data sets.
#          This is useful for correctly parameterising the growth model, as
#          well as informing any box model down the road. 
# Includes:
#   1) Coherence across temperature sensors
#   2) Coherence across salinity sensors
#   3) Temperature agreement between sensors and discrete samples
#   4) Effect of depth on temperatures
#   5) Tidal effects on mooring temps and characterization of Canoe Pass flow
# 11/18: Replaced Alert Bay tidal data with Cedar Island.
# 11/23: Reorganizing, grouping, and adding. sigh. 
#============================================================================

# *** Ensure all data trimmed to deployment period and maintenance windows ***

#--- Deviation function - only for n>=3 sensors in a pre-defined series list
calc_deviations <- function( series_list ) {
  
  longest    <- series_list[[which.max(sapply(series_list, function(s) nrow(s$df)))]]
  t_grid     <- longest$df$DateTime
  
  interp_mat <- do.call(cbind, lapply(series_list, function(s) {
    approx(s$df$DateTime, s$df[[s$var]], xout = t_grid, method = "linear")$y
  }))
  
  # Only compute ensemble mean where >= 2 series have data
  n_valid    <- rowSums(!is.na(interp_mat))
  ens_mean   <- ifelse(n_valid >= 2, rowMeans(interp_mat, na.rm = TRUE), NA)
  deviations <- sweep(interp_mat, 1, ens_mean, "-")
  colnames(deviations) <- sapply(series_list, function(s) s$label)
  
  list(t_grid     = t_grid,
       deviations = deviations)
}

#--- Deviation plot function
plot_deviations <- function(dev_obj, metric = "Value",
                            colours = c("steelblue", "darkred", "darkgreen",
                                        "purple", "darkorange")) {
  t_grid     <- dev_obj$t_grid
  deviations <- dev_obj$deviations
  n          <- ncol(deviations)
  ylim       <- range(deviations, na.rm = TRUE)
  
  par(mfrow = c(n, 1), mar = c(2, 4, 1, 1))
  
  for (i in 1:n) {
    plot(t_grid, deviations[, i],
         type = "l", col = colours[i], lwd = 0.8,
         xlim = range(t_grid, na.rm = TRUE),
         ylim = ylim,
         xlab = "", ylab = paste("Deviation (", metric, ")", sep = ""),
         main = colnames(deviations)[i])
    abline(h = 0, lty = 2)
  }
  
  mtext("Date", side = 1, line = 3)
  par(mfrow = c(1, 1))
  
  data.frame(
    Sensor  = colnames(deviations),
    Bias    = round(colMeans(deviations, na.rm = TRUE), 4),
    SD      = round(apply(deviations, 2, sd, na.rm = TRUE), 4),
    RMSE    = round(apply(deviations, 2, function(x) sqrt(mean(x^2, na.rm = TRUE))), 4),
    N_flags = colSums(abs(deviations) > 2 * apply(deviations, 2, sd, na.rm = TRUE),
                      na.rm = TRUE)
  )
}

# Plot temperature variance vs. tidal range 
plot_tvar_vs_tides <- function( rolldevs, tides ) {
  #--- dampen sd and prep df ...
  daily_tdev_sd <- tapply(rolldevs, as.Date(tides$DateTime), mean, na.rm = TRUE)
  
  plot_tdev <- data.frame(Date = as.POSIXct(names(daily_tdev_sd)), sd = as.numeric(daily_tdev_sd))
  
  #--- dampen tidal data  and prep df ...
  daily_tide_range <- tapply(tides$Metres, as.Date(tides$DateTime), function(x)
    diff(range(x, na.rm = TRUE)))
  
  plot_tides <- data.frame(Date    = as.POSIXct(names(daily_tide_range)),
                           t_range = as.numeric(daily_tide_range))
  # drop last elements as tides have a 0 at the end
  plot_tdev  <- plot_tdev [-nrow(plot_tdev), ]
  plot_tides <- plot_tides[-nrow(plot_tides), ]
  tail(plot_tides)
  
  #--- Plot it up
  ylim_sd    <- range(plot_tdev$sd, na.rm = TRUE)
  ylim_range <- range(plot_tides$t_range, na.rm = TRUE)
  
  par(mar = c(5, 4, 4, 4) + 0.1)
  
  plot(
    plot_tides$Date,
    plot_tides$t_range,
    type = "l",
    col = "darkorange",
    lwd = 2,
    xlab = "Date",
    ylab = "Daily Tidal Range (m)",
    ylim = ylim_range,
    main = "MiniDOT Focal site temperature variance vs. tidal range"
  )
  
  par(new = TRUE)
  plot(
    plot_tdev$Date,
    plot_tdev$sd,
    type = "l",
    col = "steelblue",
    lwd = 2,
    axes = FALSE,
    xlab = "",
    ylab = "",
    ylim = ylim_sd
  )
  
  axis(side = 4)
  mtext("Daily Mean Rolling °C Standard Deviation", side = 4, line = 3)
  
  legend(
    "topleft",
    legend = c("Daily Tidal Range (m)", "Daily Mean SD"),
    col    = c("darkorange", "steelblue"),
    lty    = 1,
    lwd = 2,
    bty = "n"
  )#, text.font = 2)
  
  return( c( plot_tdev, plot_tides ) )
}

# A function for pair-wise comparisons 
# Pair-wise sensor comparison: df1[[var]] vs df2[[var]] interpolated onto df1 times
compare_sensors <- function(df1, df2, var,
                            lab1 = "Sensor 1", lab2 = "Sensor 2", pcolor = "blue") {
  y2    <- approx(df2$DateTime, df2[[var]], xout = df1$DateTime)$y
  resid <- df1[[var]] - y2
  stats <- c(Bias = mean(resid, na.rm = TRUE), SD = sd(resid, na.rm = TRUE),
             Min  = min(resid,  na.rm = TRUE), Max = max(resid, na.rm = TRUE))
  cat(sprintf("Bias: %.3f  SD: %.3f  Range: %.3f to %.3f\n",
              stats["Bias"], stats["SD"], stats["Min"], stats["Max"]))
  
  units  <- c(Temp = "\u00B0C", Salinity = "psu", Depth = "m",
              pCO2 = "\u00B5atm", DO = "mg/L")
  titles <- c(Temp = "Temperature", Salinity = "Salinity", Depth = "Depth",
              pCO2 = "pCO2", DO = "Dissolved oxygen")
  u  <- if (var %in% names(units))  paste0(" (", units[var], ")") else ""
  tt <- if (var %in% names(titles)) titles[var] else var
  
  op <- par(mar = c(3, 3, 2, 0.5), mgp = c(1.8, 0.5, 0), tcl = -0.3)  # tight margins
  on.exit(par(op))
  plot(y2, df1[[var]], col = pcolor, pch = 16, cex = 0.3,
       xlab = paste0(lab2, u), ylab = paste0(lab1, u),
       main = tt, cex.main = 1)
  abline(0, 1, lty = 2)
  invisible(stats)
}

# Helper function to calc bias and make a plot
# var is one of: Temp, Salt, pCO2
# interpolates var time onto discrete time
compare_discrete <- function(discrete_df, sensor_df, var,
                             lab_discrete = "Discrete", lab_sensor = "Sensor") {
  
  # Interpolate sensor onto discrete sample timestamps
  sensor_interp <- approx(x      = sensor_df$DateTime,
                          y      = sensor_df[[var]],
                          xout   = discrete_df$DateTime,
                          method = "linear")$y
  
  resid <- discrete_df[[var]] - sensor_interp
  
  cat(sprintf("Variable: %s\n", var))
  cat(sprintf("Bias: %.3f  SD: %.3f  Range: %.3f to %.3f\n",
              mean(resid, na.rm = TRUE),
              sd(resid,   na.rm = TRUE),
              min(resid,  na.rm = TRUE),
              max(resid,  na.rm = TRUE)))
  
  plot(sensor_interp, discrete_df[[var]],
       pch  = 16, cex = 1.0,
       xlab = paste(lab_sensor, var),
       ylab = paste(lab_discrete, var),
       main = paste(lab_discrete, "vs", lab_sensor, "-", var))
  abline(0, 1, lty = 2)
}

# Robust daily range of a variable; NA if a day has < min_frac of expected samples.
# probs = c(0, 1) gives the plain max - min.
daily_range <- function(df, var = "Temp", min_frac = 0.5, probs = c(0.05, 0.95)) {
  dt_sec <- median(diff(as.numeric(df$DateTime)), na.rm = TRUE)
  n_full <- 86400 / dt_sec
  d      <- format(df$DateTime, "%Y-%m-%d")   # all DateTime columns must share a tz
  r      <- tapply(df[[var]], d, function(v)
    if (sum(!is.na(v)) < min_frac * n_full) NA
    else diff(quantile(v, probs, na.rm = TRUE, names = FALSE)))
  data.frame(Date = as.Date(names(r)), range = as.numeric(r))
}

# Centred rolling mean; k should be odd and << 14.8 d spring-neap period
smooth_k <- function(x, k) {
  s <- rollapply(x, width = k, FUN = mean, na.rm = TRUE, fill = NA, align = "center")
  s[is.nan(s)] <- NA
  s
}

#--- CCF between predicted tide and a sensor variable ------------------------
# tides : df with DateTime (POSIXct) and Metres, at 5-min resolution
# sensor: df with DateTime and the variable named in `var`. Resolution = 5 min or less
# var   : "Temp", "Salinity", etc.
# label : site name for the plot title.
# start, end : optional window, as "YYYY-MM-DD" strings (e.g. pre/post stratification).
# max_lag_h  : lag window in hours (6.25 h ~ half an M2 cycle).
# span  : loess span for detrending (0.1 ~ 2 weeks over a ~4.5 month record).
#
# The sensor is averaged into 5-min bins centred on the tide timestamps.
# Gaps are kept as NA so lags stay correct (na.pass).
# Sign convention: ccf(tide, var) at lag k = cor(tide[t + k], var[t]).
#   A peak at negative k means `var` responds k hours AFTER the tide.
tide_ccf <- function(tides, sensor, var, label = "",
                     start = NULL, end = NULL,
                     max_lag_h = 6.25, span = 0.1, plot = TRUE) {
  
  tz   <- attr(tides$DateTime, "tzone")
  step <- 300  # seconds (5 min)
  
  # 5-min centred means of the sensor variable
  s5 <- data.frame(
    DateTime = as.POSIXct(round(as.numeric(sensor$DateTime) / step) * step,
                          origin = "1970-01-01", tz = tz),
    x = sensor[[var]])
  s5 <- aggregate(x ~ DateTime, data = s5, FUN = mean)
  
  # Merge onto the full tide grid, keeping gaps as NA
  d <- merge(tides[, c("DateTime", "Metres")], s5, by = "DateTime", all.x = TRUE)
  
  # Optional time window
  if (!is.null(start)) d <- d[d$DateTime >= as.POSIXct(start, tz = tz), ]
  if (!is.null(end))   d <- d[d$DateTime <  as.POSIXct(end,   tz = tz), ]
  
  # Trim leading/trailing NAs so loess isn't extrapolating
  ok <- which(!is.na(d$x))
  d  <- d[min(ok):max(ok), ]
  
  # Detrend (removes the seasonal signal)
  tnum      <- as.numeric(d$DateTime)
  d$x_dt    <- residuals(loess(d$x ~ tnum, span = span, na.action = na.exclude))
  d$tide_dt <- residuals(loess(d$Metres ~ tnum, span = span, na.action = na.exclude))
  
  # Cross-correlation
  cc    <- ccf(d$tide_dt, d$x_dt, lag.max = round(max_lag_h * 60 / 5),
               na.action = na.pass, plot = FALSE)
  lag_h <- cc$lag * 5 / 60
  r     <- as.numeric(cc$acf)
  
  out <- data.frame(
    peak  = c("max", "min"),
    r     = round(c(max(r), min(r)), 3),
    lag_h = round(c(lag_h[which.max(r)], lag_h[which.min(r)]), 2))
  
  if (plot) {
    # Common y-scale across panels: +/-0.5, widened if any |r| is larger
    ylim <- c(-1, 1) * max(0.5, ceiling(max(abs(r)) * 10) / 10)
    
    plot(lag_h, r, type = "h", ylim = ylim, xaxt = "n", yaxt = "n",
         xlab = "", ylab = "", main = paste(label, "\u2014", var))
    
    # Position in the panel layout: c(row, col, nrows, ncols)
    mfg    <- par("mfg")
    bottom <- mfg[1] == mfg[3]
    left   <- mfg[2] == 1
    
    axis(1, labels = bottom)   # ticks on every panel, numbers on bottom row only
    axis(2, labels = left)     # numbers on left column only
    if (bottom) title(xlab = "Lag (hours)")
    if (left)   title(ylab = "CCF")
    
    abline(h = 0)
    abline(v = 0, lty = 3)
  }
  
  print(out)
  invisible(list(lag_h = lag_h, r = r, peaks = out, n = sum(!is.na(d$x))))
}

#------------------------------ Analysis bits ----------------------------------

#---- Examine pairs of sensors at specified times to investigate anomalies ----
# Select sensors 
x <- DST_foc1[, c("DateTime", "Salinity")]
y <- DST_foc2[, c("DateTime", "Salinity")]

# Build structure 
x$Dataset <- "DST Foc1"
y$Dataset <- "DST Foc2"
plot_dat <- rbind(x, y )

# Temporal window and plot 
tstart <- "2025-08-04 09:00:00"
tend   <- "2025-09-01 15:00:00"
two_series_plot( plot_dat, "Salinity", "Salinity", "", sdate = tstart, edate = tend)

#------- Part 1 Temperature coherence across sensors --------------------
# Initial concern was that Mooring temps were unreasonably high. 
# Led to sorting out problems with the data loading.
# Repaired data loading and trimming to maintenance windows solved main temp anomalies.
max(mdot_foc$Temp ); max(DST_foc1$Temp ); max(DST_foc2$Temp )
max(mdot_ref$Temp ); max(DST_ref1$Temp ); max(DST_ref2$Temp )

#--- Examine deviations across temperature sensors, choose a site
my_series <- list(
  list(df = mdot_foc,  var = "Temp", label = "MiniDOT Focal"),
  list(df = DST_foc1,  var = "Temp", label = "DST Focal 1"),
  list(df = DST_foc2,  var = "Temp", label = "DST Focal 2")
)
#my_series <- list(
#  list(df = mdot_ref,  var = "Temp", label = "MiniDOT Reference"),
#  list(df = DST_ref1,  var = "Temp", label = "DST Reference 1"),
#  list(df = DST_ref2,  var = "Temp", label = "DST Reference 2")
#)

deviations  <- calc_deviations( my_series )
dev_results <- plot_deviations(deviations, metric = "°C")
# Deviation is synchronous among sensors so further validation with mdot only. 

str(deviations)


#--------Part 2 Spectral analysis of detrended temp, FOC vs REF ----------------
# 5-min centered means, gaps filled by linear interpolation. Same basis as the CCFs in Part 5.
# Seasonal warming removed w loess detrend of 0.2. This retains the weather and neap periods

#--- Prepare the parameters ... 
tz    <- attr(mdot_foc$DateTime, "tzone")
step  <- 300   # 5 minutes as seconds
sites <- list(Focal = mdot_foc, Reference = mdot_ref)
spec_list <- list()

#--- Build spectrum for both sites
for (nm in names(sites)) {
  s <- sites[[nm]]
  
  # 5-min centred means
  s5 <- aggregate(Temp ~ DateTime, FUN = mean,
                  data = data.frame(
                    DateTime = as.POSIXct(round(as.numeric(s$DateTime) / step) * step,
                                          origin = "1970-01-01", tz = tz),
                    Temp = s$Temp))
  
  # Regular 5-min grid; interpolate across the short gaps
  grid <- seq(min(s5$DateTime), max(s5$DateTime), by = step)
  temp <- approx(s5$DateTime, s5$Temp, xout = grid)$y
  
  # Remove seasonal signal
  tnum    <- as.numeric(grid)
  temp_dt <- residuals( loess(temp ~ tnum, span = 0.2) )
  
  # Spectrum: frequency = 12 samples per hour, so freq is in cycles per hour
  spec_list[[nm]] <- spec.pgram(ts(temp_dt, frequency = 12),
                                spans = c(11, 11), plot = FALSE)
}

#--- Log-log plot of both sites: period axis set at 3 weeks to 45 min
cols <- c(Focal = "steelblue", Reference = "orange")
xl   <- 1 / c(16 * 24, 0.75)                        # 16 days to 45 min, in cph
yl   <- range(unlist(lapply(spec_list, function(s)
  s$spec[s$freq >= xl[1] & s$freq <= xl[2]])))

per_h   <- c(14.8*24, 7*24, 3*24, 24, 12.4, 6.2, 3, 1)   # hours
per_lab <- c("14.8 d", "7 d", "3 d", "24 h", "12.4 h", "6.2 h", "3 h", "1 h")

op <- par(mar = c(5, 4.5, 5, 1))
plot(spec_list$Focal$freq, spec_list$Focal$spec, type = "l", log = "xy",
     col = cols["Focal"], xaxt = "n", xlim = xl, ylim = yl, cex.axis = 0.8,
     xlab = "Period", ylab = "Temperature variance (\u00B0C\u00B2 per cph)")
title(main = "Temperature variability by period", line = 2)
axis(1, at = 1 / per_h, labels = per_lab, cex.axis = 0.8)
lines(spec_list$Reference$freq, spec_list$Reference$spec, col = cols["Reference"])

# Reference periods: spring-neap, daily, tidal, first tidal harmonic
v <- 1 / c(14.77 * 24, 23.9345, 12.4206, 6.2103)
abline(v = v, lty = 2, col = "grey40")
mtext(c("Spring\u2013neap", "Daily", "Tidal", "6.2 h"), side = 3, line = 0.2,
      at = v, cex = 0.75)
mtext("Weather", side = 3, line = 0.2, at = 1 / sqrt(2 * 24 * 10 * 24),
      cex = 0.75, col = "grey30")

legend("topright", legend = c("Focal", "Reference"), col = cols,
       lwd = 1, bty = "n")
par(op)



#------- Part 3 Temperature and tides over time --------------------------------

# Compare daily temperature range at Ref and Focal sites against tidal range.
# Uses a robust daily range (95th - 5th percentile) because Ref has only one
# miniDOT, so an ensemble-deviation SD (as above) isn't possible here.
# Uses miniDOTs at both sites (same sensor type and sampling interval).

#--- Daily ranges
# Tide prediction at 5-min resolution for the deployment period.
# Named tide_daily so the 1-min tides_1min used in Part 5 is not overwritten.
tgrid      <- data.frame(DateTime = seq(as.POSIXct(sdate), as.POSIXct(edate), by = "5 min"))
tide_daily <- daily_range(predict_tides(tides, tgrid), var = "Metres", probs = c(0, 1))

ref_rng <- daily_range(mdot_ref)
foc_rng <- daily_range(mdot_foc)

names(tide_daily)[2] <- "tide"
names(ref_rng)[2]    <- "ref"
names(foc_rng)[2]    <- "foc"

daily <- merge(tide_daily, ref_rng, by = "Date", all = TRUE)
daily <- merge(daily,      foc_rng, by = "Date", all = TRUE)

# Continuous daily sequence so the rolling window spans real days
all_days <- data.frame(Date = seq(min(daily$Date), max(daily$Date), by = "day"))
daily    <- merge(all_days, daily, by = "Date", all.x = TRUE)

k <- 3
daily$ref_s <- smooth_k(daily$ref, k)
daily$foc_s <- smooth_k(daily$foc, k)

# Stratification day, based on plot 1, below
brk <- as.Date(c("2025-07-01", "2025-07-01"))
daily$period <- ifelse(daily$Date <= brk[1], "pre",
                       ifelse(daily$Date >= brk[2], "post", NA))

#---- Plot 1: stacked time series, shared x-axis ----
op <- par(mfrow = c(2, 1), mar = c(1, 4.5, 1, 1), oma = c(3, 0, 2, 0))

plot(daily$Date, daily$tide, type = "l", lwd = 2, col = "grey40",
     xaxt = "n", xlab = "", ylab = "Tidal range (m)")
abline(v = brk, lty = 3)

plot(daily$Date, daily$ref_s, type = "l", lwd = 2, col = "orange",
     ylim = range(c(daily$ref_s, daily$foc_s), na.rm = TRUE),
     xlab = "", ylab = "Daily temp range (\u00B0C)")
lines(daily$Date, daily$foc_s, lwd = 2, col = "steelblue")
abline(v = brk, lty = 3)
legend("topleft", c("Focal", "Reference"), col = c("steelblue", "orange"),
       lwd = 2, bty = "n")

mtext(paste0("Tidal range vs daily temperature range (5-95%, ", k, "-day mean)"),
      outer = TRUE, font = 2, cex = 1.2)
par(op)

#---- Plot 2: temp range vs tidal range by period (unsmoothed daily values) ----
pc <- c(pre = "blue", post = "limegreen")
op <- par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))

for (s in c("ref", "foc")) {
  ok <- !is.na(daily$period)
  plot(daily$tide[ok], daily[[s]][ok], pch = 16, col = pc[daily$period[ok]],
       ylim = range(c(daily$ref, daily$foc), na.rm = TRUE),
       xlab = "Tidal range (m)", ylab = "Daily temp range (\u00B0C)",
       main = ifelse(s == "ref", "Reference", "Focal"))
  for (p in names(pc)) {
    i <- which(daily$period == p & !is.na(daily[[s]]) & !is.na(daily$tide))
    if (length(i) >= 3) abline(lm(daily[[s]][i] ~ daily$tide[i]), col = pc[p], lwd = 2)
  }
}
legend("topright", c("Pre Jul 1st", "Post Jul 1st"), col = pc, pch = 16, bty = "n")
par(op)


#--- Correlations before and after stratification day
for (s in c("ref", "foc")) for (p in names(pc)) {
  i <- daily$period == p & !is.na(daily$period)
  cat(sprintf("%-4s %-5s r = %6.3f\n", s, p,
              cor(daily$tide[i], daily[[s]][i], use = "complete.obs")))
}

#------ Part 4 Cross-correlation analysis of tidal propagation lag -------------

# Create a 5 min tides prediction with appropriate tz. Sets lag resolution.
tz     <- attr(mdot_foc$DateTime, "tzone")
tgrid  <- data.frame(DateTime = seq(as.POSIXct(sdate, tz = tz),
                                    as.POSIXct(edate, tz = tz), by = "5 min"))
tides_5min <- predict_tides(tides, tgrid)

# Settled on 4x4 figure of mooring x (temp, salinity) for post-stratification day.
# tide_ccf() does alot of work.

op <- par(mfrow = c(2, 2),
          mar = c(0.75, 1.5, 2, 0.5),    # gaps: vertical 0.75 + 2 = 2.75, horizontal 1.5 + 0.5 = 2
          oma = c(2.75, 2, 2.5, 0))      # room for bottom/left axis labels and overall title

tide_ccf(tides_5min, mdot_foc, "Temp",     "Focal", start = "2025-07-01")
tide_ccf(tides_5min, DST_foc1, "Salinity", "Focal", start = "2025-07-01")
tide_ccf(tides_5min, mdot_ref, "Temp",     "Reference", start = "2025-07-01")
tide_ccf(tides_5min, DST_ref1, "Salinity", "Reference", start = "2025-07-01")
par(mfrow = c(1, 1))

mtext("Lag (hours)", side = 1, outer = TRUE, line = 1.75)
mtext("CCF",         side = 2, outer = TRUE, line = 1)
mtext("CCFs of detrended tide vs temperature and salinity (after July 1)",
      side = 3, outer = TRUE, line = 0.75, font = 2, cex = 1.2)
par(op)

#------ Part 5 Comparison of Salt and Temp for 2 FOC sensors  ----------------------
# Earlier plots of temperature strongly suggest REF site is well mixed. 
# Here we glean some insight into the REF site water mass, in part answering 
# the question why its warmer on average than the REF site.
# NB: Restriction is necessary as DST_FOC2 failed before end of deployment

#--- Restrict DST_foc2 to its functional period (salinity drift from ~18 Aug)
foc2_end <- as.POSIXct("2025-08-18", tz = attr(DST_foc2$DateTime, "tzone"))
DST_foc2 <- DST_foc2[DST_foc2$DateTime < foc2_end, ]
range(DST_foc2$DateTime)

# Compare temp and salinity at focal site to assess stratification
par(mfrow = c(1, 2))
compare_sensors(DST_foc1, DST_foc2, "Salinity", "Focal 1", "Focal 2", "darkgreen")
compare_sensors(DST_foc1, DST_foc2, "Temp", "Focal 1", "Focal 2")



# FIN. 






# --- Plot a series of bias plots and print the biases to the console 
# Use StarODDI so can check salinity as well. 

par(mfrow = c(1, 2),mar = c(5, 4, 4, 2))

# Discrete temp vs. MDOT 
compare_discrete(foc_discrete, DST_foc1, "Temp", "Focal", "Mooring")
compare_discrete(ref_discrete, DST_ref1, "Temp", "Reference", "Mooring")
# Shows a BIAS at both sites, with surface temps warmer. 
# 0.77 at the focal site and 0.56 at the reference site. 

compare_discrete(foc_discrete, DST_foc1, "Salinity", "Focal", "Mooring")
compare_discrete(ref_discrete, DST_ref1, "Salinity", "Reference", "Mooring")

# Discrete pH vs. CO2Pro
# Here need to remove REF discrete prior to July 11 ... 
compare_discrete(foc_discrete, CO2_foc, "pCO2", "Focal", "Mooring")
compare_discrete(ref_discrete, CO2_ref, "pCO2", "Reference", "Mooring")
par(mfrow = c(1, 1))



#------ Appendices
#---- 1. Relative temperature range, Ref vs. Focal ----------------------

#--- Compare daily temperature range between sites (paired days). Uses MDOT sensors.
# Uses daily$ref and daily$foc from Part 3: 5-95% range, days with >= 50% coverage.

ok  <- !is.na(daily$ref) & !is.na(daily$foc)
rr  <- daily$ref[ok]
rf  <- daily$foc[ok]
dd  <- daily$Date[ok]
lr  <- log2(rf / rr)

par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
plot(rr, rf, pch = 16, col = adjustcolor("black", 0.5),
     xlab = "Reference daily range (\u00B0C)", ylab = "Focal daily range (\u00B0C)",
     main = "Paired days")
abline(0, 1, lty = 2)

plot(dd, lr, type = "h", col = "grey40",
     xlab = "", ylab = "log2(focal / reference range)", main = "Relative variability")
abline(h = 0, lty = 2)
abline(h = mean(lr), col = "red")
abline(v = brk[1], lty = 3)
par(mfrow = c(1, 1))

# Mean ratio, as a multiplier
round(2^mean(lr), 2)

#---- 2. Daily mean temperatures, and the difference.  Ref vs. Focal -----------

dmean <- function(df, tz) {
  d <- tapply(df$Temp, as.Date(df$DateTime, tz = tz), mean, na.rm = TRUE)
  data.frame(Date = as.Date(names(d)), Temp = as.numeric(d))
}

tz <- attr(mdot_foc$DateTime, "tzone")
td <- merge(dmean(mdot_ref, tz), dmean(mdot_foc, tz),
            by = "Date", suffixes = c(".ref", ".foc"))
td$diff <- td$Temp.ref - td$Temp.foc

op <- par(mfrow = c(2, 1), mar = c(1, 4.5, 1, 1), oma = c(3, 0, 1, 0))

plot(td$Date, td$Temp.ref, type = "l", lwd = 2, col = "orange", xaxt = "n",
     ylim = range(c(td$Temp.ref, td$Temp.foc), na.rm = TRUE),
     xlab = "", ylab = "Daily mean temp (\u00B0C)")
lines(td$Date, td$Temp.foc, lwd = 2, col = "steelblue")
legend("topleft", c("Reference (W)", "Focal (E)"), col = c("orange", "steelblue"),
       lwd = 2, bty = "n")

plot(td$Date, td$diff, type = "h", lwd = 2,
     col = ifelse(td$diff > 0, "orange", "steelblue"),
     xlab = "", ylab = "REF \u2212 FOC (\u00B0C)")

par(op)

# Mean difference by period
td$period <- ifelse(td$Date <= brk[1], "pre", ifelse(td$Date >= brk[2], "post", "transition"))
round(tapply(td$diff, td$period, mean, na.rm = TRUE), 2)


#---- 3. Boxplot of sensor depths - relevant to stratification ----
# Combine DST depth data with sensor labels
depth_df <- rbind(
  data.frame(Sensor = "DST_foc1", Depth = DST_foc1$Depth),
  data.frame(Sensor = "DST_foc2", Depth = DST_foc2$Depth),
  data.frame(Sensor = "DST_ref1", Depth = DST_ref1$Depth),
  data.frame(Sensor = "DST_ref2", Depth = DST_ref2$Depth)
)

boxplot(Depth ~ Sensor, data = depth_df,
        xlab = "Sensor", ylab = "Depth (m)",
        main = "DST Sensor Depths",
        col  = c("steelblue", "dodgerblue", "darkgreen", "green3"))
abline(h = 0, lty = 2)

mean( depth_df$Depth[ depth_df$Sensor == "DST_foc2"] )




#----
# fin.

