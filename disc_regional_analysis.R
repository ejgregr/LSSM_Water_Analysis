# #============================================================================
# Script:  disc_regional_analysis.R
# Created: 2026 Dec 1
# Purpose: Assorted analyses to see if we can say anything about regional conditions.
# Includes:
#   0) Which metrics suit regional/seasonal description (short-term variability)
#   1) Regional grouping of R stations (clustering), robustness, seasonal patterns
#      incl. the DIC-salinity mixing line and dDIC
#   2) How the kelp-site Out stations fit the R-station clusters
#   3) Retention (or lack thereof) at edge stations: R9, RK, GU (plus CP, R1)
#   Tide-stage / upwelling tests are in tidal_upwelling_analysis.R. Results not
#   that interesting so that step was dropped here.
# Requires: disc_data (cleaned), precision (from replicate step), source_dir
#===============================================================================


#------------------- FUNCTIONS for this script ---------------------------------

#--- Calculate departure of DIC from a linear DIC-salinity mixing line
# df      : data frame with DIC and salinity columns
# exclude : stations to leave out of the fit (their dDIC is still calculated)
# Returns df with a dDIC column; intercept and slope kept as attr(df, "mixing").
# Fit statistics printed to console.
calc_dDIC <- function(df, dic = "TCO2_lab", sal = "S_lab", exclude = NULL) {
  use <- !(df$Station %in% exclude)
  sm  <- summary(lm(df[[dic]][use] ~ df[[sal]][use]))
  cf  <- unname(sm$coefficients[, 1])
  df$dDIC <- as.numeric(df[[dic]] - (cf[1] + cf[2] * df[[sal]]))

  cat(sprintf("Mixing line: DIC = %.0f + %.1f x S%s\n", cf[1], cf[2],
              if (length(exclude)) paste0("  (excluded from fit: ", paste(exclude, collapse = ", "), ")") else ""))
  cat(sprintf("R2 = %.2f;  p %s;  n = %d\n", sm$r.squared,
              format.pval(sm$coefficients[2, 4], digits = 2, eps = 0.001),
              length(sm$residuals)))
  attr(df, "mixing") <- c(intercept = cf[1], slope = cf[2])
  df
}

#--- Pooled SD of repeats within groups
pooled_sd <- function(x, g) {
  n <- tapply(x, g, function(v) sum(!is.na(v)))
  s <- tapply(x, g, var, na.rm = TRUE)
  ok <- n > 1 & !is.na(s)
  sqrt(sum((n[ok] - 1) * s[ok]) / sum(n[ok] - 1))
}


#---- Set up data for analysis -------------------------------------------------
#--- Requires: cleaned discrete data
ds <- disc_data   # working copy

S_ref <- 30       # reference salinity for normalizing DIC (Step 0 only)
ds$nDIC <- ds$TCO2_lab * S_ref / ds$S_lab

# Group R stations into 'rounds'.
# A sampling round groups samples collected within days (e.g., 2) of each other
# into a single regional survey so stations can be compared under the same seasonal
# conditions, even if they weren't sampled on exactly the same day.

ref <- ds[grepl("^R[0-9]+$", ds$Station), ]
ref$Date <- as.Date(format(ref$DateTime, "%Y-%m-%d"))

# Sampling rounds: dates within round_days of each other form one round
round_days <- 2
ud  <- sort(unique(ref$Date))
rid <- cumsum(c(1, diff(as.numeric(ud)) > round_days))
ref$Round <- rid[match(ref$Date, ud)]

table(ref$Station, ref$Round) # check coverage


#----  Step 0: Metrics most suited to describing regional/seasonal differences? ----
#--- Short-term variability vs sampling precision
vars <- c("S_lab", "T_lab", "nDIC")

# Station-rounds with more than one sample
key  <- paste(ref$Station, ref$Round)
reps <- ref[key %in% key[duplicated(key)], ]
rkey <- paste(reps$Station, reps$Round)

prec <- c(S_lab = precision$Pooled_SD[precision$Variable == "S_lab"],
          T_lab = precision$Pooled_SD[precision$Variable == "T_lab"],
          nDIC  = precision$Pooled_SD[precision$Variable == "TCO2_lab"] * S_ref / mean(ref$S_lab, na.rm = TRUE))

var_tab <- data.frame(
  Variable       = c("Salinity", "Temperature (°C)", "nDIC (µmol/kg)"),
  Repeat_SD      = signif(sapply(vars, function(v) pooled_sd(reps[[v]], rkey)), 3),
  Triplicate_SD  = signif(prec[vars], 3))
var_tab$Ratio <- round(var_tab$Repeat_SD / var_tab$Triplicate_SD, 1)

cat(sprintf("Repeat samples: %d station-rounds\n", length(unique(rkey))))
print(var_tab, row.names = FALSE)

# Uses all rounds, including round 1 (early-season training repeats on consecutive days).
# RESULT (from round 2 only; RERUN and update now that round 1 repeats are included):
# variability in salinity and temperature was only slightly more (x 1.4 and 1.2) than in
# the triplicates, but nDIC was about 3x more (SD 35 µmol/kg against 12). This suggests the
# water mass at each station was stable over 1-2 days, while carbon content changed
# substantially. This effect could be amplified as biological production increases over
# the season. Based on this, we define water masses using T and S only.


#----  Step 1a: Do the R values group regionally? ------------------------------

# Round 1 is kept in ref (seasonal plots, mixing line, baselines) but excluded from the
# clustering and robustness checks, because R9, R10 and R11 were not sampled in it and
# its round mean would be based on a different set of stations.
clus_rounds <- 2:max(ref$Round)

#--- Cluster the R stations on seasonally adjusted salinity and temperature
vars <- c("S_lab", "T_lab")

r <- ref[, c("Station", "Round", vars)]

# One value per station per round
r <- aggregate(r[vars], by = list(Station = r$Station, Round = r$Round), FUN = mean, na.rm = TRUE)

# Anomaly = station value minus the mean of all R stations in that round
anom <- paste0(vars, "_anom")
for (i in seq_along(vars))
  r[[anom[i]]] <- r[[vars[i]]] - ave(r[[vars[i]]], r$Round, FUN = function(x) mean(x, na.rm = TRUE))

# Mean anomaly per station (clustering rounds only)
rc <- r[r$Round %in% clus_rounds, ]
st <- aggregate(rc[anom], by = list(Station = rc$Station), FUN = mean, na.rm = TRUE)
st$n <- as.numeric(table(rc$Station)[st$Station])
print(st[order(st$S_lab_anom), ], row.names = FALSE, digits = 3)

# Cluster similarity measured as distance between the stations' standardized mean
# salinity and temperature anomalies, joining groups with the smallest mean distance btwn all pairs of stns.
m <- scale(st[, anom]); rownames(m) <- st$Station
hc <- hclust(dist(m), method = "average")
plot(hc, main = "R stations clustered by seasonally adjusted salinity and temperature",
     xlab = "", sub = "", ylab = "Distance (standardized units)")


#----  Step 1b: Test clusters for robustness across the season -----------------
# If the pattern (Knight Inlet fresher than Village Sea fresher than Straits), persists across rounds,
# the groups are robust. Uses the station-round table r and the tree hc from the clustering code

#--- Three regions from the tree, ordered east to west by salinity (freshest = Knight Inlet)
cl     <- cutree(hc, k = 3)
s_mean <- tapply(st$S_lab_anom, cl[st$Station], mean)
ord    <- as.numeric(names(sort(s_mean)))                       # freshest cluster first
reg_of <- setNames(c("Knight Inlet", "Village Sea", "Straits")[match(cl, ord)], names(cl))   # station -> region
reg_lv <- c("Knight Inlet", "Village Sea", "Straits")
cols   <- c("Knight Inlet" = "firebrick", "Village Sea" = "darkorange", "Straits" = "steelblue")

r$Region   <- factor(reg_of[r$Station],   levels = reg_lv)
ref$Region <- factor(reg_of[ref$Station], levels = reg_lv)
print(split(names(reg_of), reg_of))                             # check membership

#--- Round-by-round region means and how often the expected order holds (clustering rounds)
rc <- r[r$Round %in% clus_rounds, ]
for (v in c("S_lab", "T_lab")) {
  tab <- tapply(rc[[v]], list(Round = rc$Round, Region = rc$Region), mean, na.rm = TRUE)
  cat("\n", v, "by round and region\n"); print(round(tab, 2))
  if (v == "S_lab") {
    cat(sprintf("Knight Inlet fresher than Village Sea: %d of %d rounds\n", sum(tab[, 1] < tab[, 2]), nrow(tab)))
    cat(sprintf("Village Sea fresher than Straits: %d of %d rounds\n", sum(tab[, 2] < tab[, 3]), nrow(tab)))
  } else {
    cat(sprintf("Knight Inlet warmer than Village Sea:  %d of %d rounds\n", sum(tab[, 1] > tab[, 2]), nrow(tab)))
    cat(sprintf("Village Sea warmer than Straits:  %d of %d rounds\n", sum(tab[, 2] > tab[, 3]), nrow(tab)))
  }
}

# Produce a list of the centre of each round (all rounds, including round 1)
mid_day <- function(d) { u <- sort(unique(d)); u[ceiling(length(u) / 2)] }

rd  <- as.Date(tapply(ref$Date, ref$Round, mid_day), origin = "1970-01-01")
wks <- data.frame(Round     = names(rd),
                  `Mid-Day` = format(rd, "%d %b"),
                  Span      = as.numeric(tapply(ref$Date, ref$Round, function(d) diff(range(d)))) + 1,
                  N         = as.numeric(tapply(ref$Date, ref$Round, function(d) length(unique(d)))),
                  check.names = FALSE)
print(wks, row.names = FALSE)

# Strong support for grouping. Salinity order holds in all rounds; temperature order
# in 18 of 20 comparisons. The two exceptions (Knight Inlet cooler than Village Sea) are late in
# the season, when the Knight Inlet group got cooler AND saltier - consistent with mixing or
# advection of strait water, not freshwater flushing.


#----  Step 1c: DIC-salinity mixing line --------------------------------------
# DIC in this region is controlled largely by mixing between low-carbon fresh water
# and high-carbon seawater. Fit a straight mixing line across all R-station samples
# (all rounds, including round 1; coefficients may differ slightly from 155 + 58.2 x S).
# The intercept estimates the DIC carried by the fresh water (salinity 0).
# Each sample's departure from the line (dDIC) is the carbon added (+) or removed (-)
# beyond simple mixing. Preferred over nDIC, which assumes fresh water has no DIC.

ref <- calc_dDIC(ref)
mix <- attr(ref, "mixing")      # keep now: attributes are lost when ref is subset or merged
ci  <- confint(lm(TCO2_lab ~ S_lab, data = ref))
cat(sprintf("Freshwater DIC (intercept) 95%% CI: %.0f to %.0f umol/kg\n", ci[1, 1], ci[1, 2]))

op <- par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1), cex.axis = 1.1, cex.lab = 1.2)

# Panel 1: DIC vs salinity with the mixing line
plot(ref$S_lab, ref$TCO2_lab, pch = 16, col = adjustcolor(cols[ref$Region], 0.7),
     xlim = c(0, max(ref$S_lab, na.rm = TRUE)),
     xlab = "Salinity", ylab = "DIC (µmol/kg)", main = "Mixing line")
abline(mix["intercept"], mix["slope"], lty = 2)
legend("topleft", names(cols), col = cols, pch = 16, bty = "n")

# Panel 2: departure from the mixing line by region and round
tab <- tapply(ref$dDIC, list(Round = ref$Round, Region = ref$Region), mean, na.rm = TRUE)
x   <- as.Date(tapply(ref$Date, ref$Round, mean)[rownames(tab)], origin = "1970-01-01")
matplot(x, tab, type = "b", pch = 16, lty = 1, col = cols, xaxt = "n",
        xlab = "", ylab = "ΔDIC (µmol/kg)", main = "Departure from mixing line")
axis.Date(1, x)
abline(h = 0, lty = 3)
par(op)

# R11 is an outlier above the line (high DIC for its salinity), suggesting high-DIC
# water entering from Beware Passage. Partially corroborated by R3 and the REF mooring.


#----  Step 1d: Do the R groupings persist seasonally? ---------------------------
#--- Seasonal patterns by region (round means, plotted at the round's mean date)
#--- Variables: salinity, temperature and dDIC (from the mixing line above)
#--- All rounds. Round 1 (late April, pre-freshet) lacks R9, R10 and R11, so its
#--- Village Sea and Straits means are based on fewer stations.

d3 <- aggregate(ref["dDIC"], by = list(Station = ref$Station, Round = ref$Round), FUN = mean, na.rm = TRUE)
r$dDIC <- NULL
r  <- merge(r, d3, by = c("Station", "Round"), all.x = TRUE)

rdate <- tapply(ref$Date, ref$Round, function(d) mean(d))
vlab  <- c(S_lab = "Salinity", T_lab = "Temperature (°C)", dDIC = "ΔDIC (µmol/kg)")

op <- par(mfrow = c(3, 1), mar = c(0.5, 5, 0.5, 1), oma = c(3, 0, 2.5, 0),
          mgp = c(3, 0.7, 0), tcl = -0.3, cex.axis = 1.2, cex.lab = 1.3)
for (v in names(vlab)) {
  tab <- tapply(r[[v]], list(Round = r$Round, Region = r$Region), mean, na.rm = TRUE)
  x   <- as.Date(rdate[rownames(tab)], origin = "1970-01-01")
  matplot(x, tab, type = "b", pch = 16, lty = 1, col = cols, xaxt = "n",
          xlab = "", ylab = vlab[v])
  axis.Date(1, x, labels = (v == "dDIC"))
  if (v == "dDIC") abline(h = 0, lty = 3)
  if (v == "S_lab") legend("bottomleft", names(cols), col = cols, pch = 16, lty = 1,
                           bty = "n", cex = 1.2)
}
mtext("Region means by sampling round (R stations)", outer = TRUE, font = 2, cex = 1.3)
par(op)

# S and T describe a coherent regional and seasonal picture: E->W gradient driven
# by Knight Inlet freshwater, strongest in July and August. dDIC: Straits slightly above
# the mixing line all season, Knight Inlet mostly below through July; early-Sept drop (mostly
# Village Sea) after calm dry weather; region-wide mid-Sept rise (too large for local
# respiration). The Village Sea early-August spike is largely R11.


#----  Step 2: See how OUT samples fit into the clusters ---------
#--- Place the kelp-site Out stations in the R-station clusters
# --> Yields a Temp x Salt plot with points and cluster centres.
out_stn <- c("BB_Out", "CP_Out", "GU_Out", "LP_Out", "RK_Out", "SI_Out")
vars    <- c("S_lab", "T_lab")
anom    <- paste0(vars, "_anom")

# Out + R samples, grouped into rounds, one value per station per round
a <- ds[ds$Station %in% c(out_stn, names(cl)), c("Station", "DateTime", vars)]
a$Date <- as.Date(format(a$DateTime, "%Y-%m-%d"))
ud <- sort(unique(a$Date)); rid <- cumsum(c(1, diff(as.numeric(ud)) > round_days))
a$Rnd <- rid[match(a$Date, ud)]
a <- aggregate(a[vars], by = list(Station = a$Station, Rnd = a$Rnd), FUN = mean, na.rm = TRUE)

# Keep rounds where (nearly) all R stations were sampled; anomaly = value - R-station round mean
isR  <- a$Station %in% names(cl)
nR   <- tapply(isR, a$Rnd, sum)
good <- as.numeric(names(nR)[nR >= 10])                  # excludes the incomplete first round
rmean <- aggregate(a[isR, vars], by = list(Rnd = a$Rnd[isR]), FUN = mean)
a <- a[a$Rnd %in% good, ]
for (i in seq_along(vars)) a[[anom[i]]] <- a[[vars[i]]] - rmean[[vars[i]]][match(a$Rnd, rmean$Rnd)]

# Station means; R stations define the cluster centres
sm <- aggregate(a[anom], by = list(Station = a$Station), FUN = mean)
sm$n_rounds <- as.numeric(table(a$Station)[sm$Station])
sm$Region <- reg_of[sm$Station]                          # NA for Out stations
cent  <- aggregate(sm[!is.na(sm$Region), anom], by = list(Region = sm$Region[!is.na(sm$Region)]), FUN = mean)
scl   <- apply(sm[!is.na(sm$Region), anom], 2, sd)       # same standardization as the clustering

# Distance of each Out station to each cluster centre (standardized units)
oo <- sm[sm$Station %in% out_stn, ]
d  <- sapply(cent$Region, function(g)
  sqrt(rowSums(sweep(sweep(oo[, anom], 2, unlist(cent[cent$Region == g, anom])), 2, scl, "/")^2)))
d  <- matrix(d, nrow = nrow(oo), dimnames = list(oo$Station, cent$Region))
oo$Nearest <- colnames(d)[apply(d, 1, which.min)]
print(cbind(oo[, c("Station", "n_rounds", anom)], round(d, 2), Nearest = oo$Nearest),
      row.names = FALSE, digits = 3)

# Plot: R stations by cluster, Out stations labelled
r_st <- sm[!is.na(sm$Region), ]
plot(r_st$S_lab_anom, r_st$T_lab_anom, pch = 16, cex = 1.4, col = cols[r_st$Region],
     xlim = range(sm$S_lab_anom), ylim = range(sm$T_lab_anom),
     xlab = "Salinity anomaly", ylab = "Temperature anomaly (°C)",
     main = "Kelp-site Out stations vs R-station clusters (shared rounds)")
text(r_st$S_lab_anom, r_st$T_lab_anom, r_st$Station, pos = 3, cex = 0.7, col = "grey40")
points(oo$S_lab_anom, oo$T_lab_anom, pch = 17, cex = 1.4)
text(oo$S_lab_anom, oo$T_lab_anom, sub("_Out", "", oo$Station), pos = 1, cex = 0.8, font = 2)
points(cent$S_lab_anom, cent$T_lab_anom, pch = 4, cex = 2, lwd = 2, col = cols[cent$Region])
legend("topright", c(names(cols), "Kelp site (Out)", "Cluster centre"),
       col = c(cols, "black", "grey40"), pch = c(16, 16, 16, 17, 4), bty = "n", cex = 0.8)

# CP -> Knight Inlet; GU, LP, SI -> Straits; RK Straits (borderline, near R9); BB doesn't fit (salty but warm).


#----  Step 3: Test to understand retention - or lack thereof -----------------
#--- Each site vs its regional seasonal baseline (retention indicators):
# is the site consistently warmer, fresher or different in dDIC from its region?

site_region <- c(CP = "Knight Inlet", GU = "Straits", LP = "Straits", RK = "Straits", SI = "Straits",
                 BB = "Straits", R8 = "Straits")              # baseline region for each site
vars <- c("S_lab", "T_lab", "dDIC")

#---- Regional seasonal baselines: R-station round means by region (all rounds) -----
# Including round 1 gives the late-April kelp samples a baseline from their own survey.
base <- aggregate(ref[vars], by = list(Region = as.character(ref$Region), Round = ref$Round),
                  FUN = mean, na.rm = TRUE)
base$Date <- as.Date(tapply(ref$Date, ref$Round, mean)[as.character(base$Round)], origin = "1970-01-01")

baseline <- function(region, date, v) {
  b <- base[base$Region == region, ]; b <- b[order(b$Date), ]
  approx(as.numeric(b$Date), b[[v]], xout = as.numeric(date), rule = 2)$y   # constant beyond range
}

#---- Kelp-site samples (In and Out) plus R8, one value per site visit -------------
pat <- "^(BB|CP|GU|LP|RK|SI)_(In|Out)$|^R8$"
k <- ds[grepl(pat, ds$Station), c("Station", "DateTime", "S_lab", "T_lab", "TCO2_lab")]
k$Site <- sub("_.*", "", k$Station)
k$Date <- as.Date(format(k$DateTime, "%Y-%m-%d"))
k <- aggregate(cbind(S_lab, T_lab, TCO2_lab) ~ Site + Date, data = k, FUN = mean)  # In and Out averaged
k$dDIC <- k$TCO2_lab - (mix["intercept"] + mix["slope"] * k$S_lab)                # same mixing line

# Anomalies from the site's regional seasonal baseline
for (v in vars)
  k[[paste0(v, "_anom")]] <- k[[v]] - mapply(function(s, d) baseline(site_region[s], d, v), k$Site, k$Date)

#--- Mean anomaly per site vs its regional baseline
anom <- c(S = "S_lab_anom", T = "T_lab_anom", dDIC = "dDIC_anom")
site_tab <- do.call(rbind, lapply(split(k, k$Site), function(d) {
  out <- data.frame(Site = d$Site[1], n = nrow(d))
  for (nm in names(anom)) {
    v <- d[[anom[nm]]]; v <- v[!is.na(v)]
    out[[paste0(nm, "_mean")]] <- mean(v)
    out[[paste0(nm, "_se")]]   <- sd(v) / sqrt(length(v))
    out[[paste0(nm, "_p")]]    <- if (length(v) > 2) t.test(v)$p.value else NA
  }
  out
}))
print(site_tab[order(site_tab$Site), ], row.names = FALSE, digits = 2)

# LP, SI: saltier, +26-30 dDIC (strait water, not retention). BB: warmer, dDIC -41
# (retention over shallows?). GU, RK, CP: no different from their regions.

#--- GU, RK, R9, CP and R1 against the Knight Inlet and Straits baselines
# Note: R9 is part of the Straits baseline and R1 half of the Knight Inlet baseline, so their
# own-region anomalies are pulled toward zero.
pool  <- rbind(k[, c("Site", "Date", vars)],
               data.frame(Site = ref$Station, Date = ref$Date, ref[vars])[ref$Station %in% c("R9", "R1"), ])
sites <- c("GU", "RK", "R9", "CP", "R1")

cmp <- do.call(rbind, lapply(sites, function(s) {
  d <- pool[pool$Site == s, ]
  do.call(rbind, lapply(c("Straits", "Knight Inlet"), function(reg) {
    out <- data.frame(Site = s, Baseline = reg, n = nrow(d))
    for (v in vars) {
      a <- d[[v]] - mapply(function(dt) baseline(reg, dt, v), d$Date)
      a <- a[!is.na(a)]
      out[[paste0(v, "_mean")]] <- mean(a)
      out[[paste0(v, "_p")]]    <- t.test(a)$p.value
    }
    out
  }))
}))
print(cmp, row.names = FALSE, digits = 2)

# GU, RK, R9 carry Straits water despite sitting along Knight Inlet;
# CP and R1 (open basins) carry Knight Inlet group water. R9 and R1 are warmer than their own
# regions with no dDIC difference: same source water held longer and warmed.

#--- For the above section, how far apart are the kelp bed samples being interpolated ... 
#---- Time span of the baseline interpolation for kelp-site visits
sd_ <- sort(unique(base$Date))                       # survey mid-dates
i   <- findInterval(k$Date, sd_)                     # survey before each visit
k$Gap     <- as.numeric(sd_[pmin(i + 1, length(sd_))] - sd_[pmax(i, 1)])   # days between bracketing surveys
k$Nearest <- sapply(k$Date, function(d) min(abs(as.numeric(d - sd_))))     # days to nearest survey
k$Gap[i == 0 | i == length(sd_)] <- NA               # outside survey range: no interpolation (rule = 2)

summary(k$Gap); summary(k$Nearest)
table(Outside = is.na(k$Gap))



#----  Appendix A1: Port Hardy weather for comparison with the regional means ----
# Summary of the comparison:
#   Both big salinity dips fall on rainy days.
#   The 8 July round (Knight Inlet group salinity about 14) coincides with the wettest day of early July
#   The 6 August round (Knight Inlet group about 10) follows rain on 5–6 August. Glacier and
#   snow melt may contribute freshwater, but rain and runoff likely sharpen these dips.
#   Mid-August: rain on 14–18 August corresponds with the strongest winds of the month
#   supporting storm mixing behind the late-August (21 August) round.
#   Early Sept, drop in DIC follows a long stretch (Aug 19 to Sept 3) of calm dry weather.
#   Ideal for primary production.
#   Mid-Sept, preceding days were very wet (rain in 19 and 12 hours) but calm.
#   The strongest late-season winds came later (Sep 20, 26, 30). So minor winds
#   before round 11, and the rain didn't freshen the water. Alternate explanation for
#   the round-11 signal (cooler, saltier, higher carbon) is cooling under several cloudy
#   days or water advected in from the straits.
# Note: hourly file has no rainfall amounts or gusts; rain = hours with rain reported.

#---- Port Hardy hourly data -> daily rain hours and peak wind ----
wx <- read.csv(file.path(source_dir, "port_hardy_hourly_climate_2025.csv"))
wx$Date  <- as.Date(sprintf("%d-%02d-%02d", wx$LOCAL_YEAR, wx$LOCAL_MONTH, wx$LOCAL_DAY))
wx$Obs   <- wx$WEATHER_ENG_DESC != "NA"                              # hour has a weather report
wx$Rainy <- grepl("Rain|Drizzle|Showers|Thunder", wx$WEATHER_ENG_DESC)

wxd <- data.frame(
  Date       = sort(unique(wx$Date)),
  Rain_hours = as.numeric(tapply(wx$Rainy, wx$Date, sum)),
  Obs_hours  = as.numeric(tapply(wx$Obs,   wx$Date, sum)),
  Max_wind   = as.numeric(tapply(wx$WIND_SPEED, wx$Date, max,  na.rm = TRUE)),   # km/h, hourly mean
  Mean_wind  = as.numeric(tapply(wx$WIND_SPEED, wx$Date, mean, na.rm = TRUE)))

#--- x-axis from the sampling surveys: a few days before the first to a few after the last
#--- Plot: rain hours, peak wind, then regional salinity, temperature and dDIC
rd <- as.Date(tapply(ref$Date, ref$Round, mean), origin = "1970-01-01")
xl <- c(min(rd) - 5, max(rd) + 3)
wxd <- wxd[wxd$Date >= xl[1] & wxd$Date <= xl[2], ]
vlab <- c(S_lab = "Salinity", T_lab = "Temperature (\u00B0C)", dDIC = "\u0394DIC (\u00B5mol/kg)")

op <- par(mfrow = c(5, 1), mar = c(0.5, 5, 0.5, 1), oma = c(3, 0, 2, 0),
          mgp = c(3, 0.7, 0), tcl = -0.3, cex.axis = 1.2, cex.lab = 1.3, xaxs = "i")

plot(wxd$Date, wxd$Rain_hours, type = "h", lwd = 3, col = "grey40", xlim = xl, xaxt = "n",
     xlab = "", ylab = "Rain (hours/day)")
abline(v = rd, lty = 3, col = "grey70")

plot(wxd$Date, wxd$Max_wind, type = "h", lwd = 3, col = "grey40", xlim = xl, xaxt = "n",
     xlab = "", ylab = "Peak wind (km/h)")
abline(v = rd, lty = 3, col = "grey70")

for (v in names(vlab)) {
  tab <- tapply(r[[v]], list(r$Round, r$Region), mean, na.rm = TRUE)
  matplot(rd[rownames(tab)], tab, type = "b", pch = 16, lty = 1, col = cols, xlim = xl,
          xaxt = "n", xlab = "", ylab = vlab[v])
  abline(v = rd, lty = 3, col = "grey70")
  if (v == "S_lab") legend("bottomleft", names(cols), col = cols, pch = 16, lty = 1,
                           bty = "n", cex = 1.1)
  if (v == "dDIC") {
    abline(h = 0, lty = 3)
    axis.Date(1, at = seq(as.Date("2025-05-01"), xl[2], by = "month"), format = "%b")
  }
}
mtext("Port Hardy weather and regional means", outer = TRUE, font = 2, cex = 1.2)
par(op)


#--- Tried the above with O2 added, but drop in saturation in Sept likely tied to 
# biofouling. Keeping the code to translate DO (mg/l) to % saturation. 

#--- Requires O2 solubility (mg/L) at 1 atm, Weiss (1970); Temp in °C, Sal in psu
o2_sol <- function(Temp, Sal = 0) {
  Tk <- (Temp + 273.15) / 100
  lnC <- -173.4292 + 249.6339 / Tk + 143.3483 * log(Tk) - 21.8492 * Tk +
    Sal * (-0.033096 + 0.014259 * Tk - 0.0017 * Tk^2)
  exp(lnC) * 1.42905                                   # mL/L -> mg/L
}
mdot_ref$DO_sat <- 100 * mdot_ref$DO / o2_sol(mdot_ref$Temp)        # Sal = 0

#----FIN. ----
