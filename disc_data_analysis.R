# #============================================================================
# Script:  disc_data_analysis.R
# Purpose: Assorted analyses seeking findings of significance in the discrete data
# Includes:
#   1) Examine the discrete data and for any significant effect of drawdown.
#============================================================================data_analysis

# Uses saved precision created by discrete_sample_loading. 
# disc_data now has clean, sample names, one per station per sampling day.
# Needs predict_tides()

#--- Use a working copy just in case. 
ds <- disc_data
precision   # Min_det_diff = smallest in/out difference distinguishable from sampling noise


#===============================================================================
# Part 1: In/out pairs vs sampling precision from the triplicates
# Requires: ds (cleaned, replicates averaged), precision (from replicate step),
#           tides and predict_tides() (Cedar Island predictions)
#===============================================================================

#---- Build the in/out pairs (run once) ----------------------------------------
thr   <- precision$Min_det_diff[precision$Variable == "TCO2_lab"]   # DIC threshold
thr_T <- precision$Min_det_diff[precision$Variable == "T_lab"]      # temperature threshold
S_ref <- 30     # reference salinity for normalization (approx. oceanic end-member here)

io <- ds[grepl("_(In|Out)$", ds$Station), c("Station", "DateTime", "TCO2_lab", "S_lab", "T_lab")]
io$Site <- sub("_(In|Out)$", "", io$Station)
io$Side <- sub(".*_", "", io$Station)
io$Date <- format(io$DateTime, "%Y-%m-%d")
io$nDIC <- io$TCO2_lab * S_ref / io$S_lab

keep  <- c("Site", "Date", "TCO2_lab", "S_lab", "T_lab", "nDIC")
pairs <- merge(io[io$Side == "In", keep], io[io$Side == "Out", keep],
               by = c("Site", "Date"), suffixes = c(".in", ".out"))

pairs$Diff   <- pairs$TCO2_lab.out - pairs$TCO2_lab.in   # + = lower DIC inside bed
pairs$nDiff  <- pairs$nDIC.out     - pairs$nDIC.in       # salinity-normalized
pairs$S_diff <- pairs$S_lab.out    - pairs$S_lab.in      # + = fresher inside
pairs$T_diff <- pairs$T_lab.out    - pairs$T_lab.in      # + = cooler inside
pairs$Pass   <- abs(pairs$Diff)   > thr
pairs$nPass  <- abs(pairs$nDiff)  > thr
pairs$T_pass <- abs(pairs$T_diff) > thr_T

# Tide stage at sampling, from the inside sample's time (Cedar Island predictions)
# Assumes predict_tides() returns rows in the same order as the times given
h_before <- predict_tides(tides, data.frame(DateTime = io$DateTime - 600))$Metres
h_after  <- predict_tides(tides, data.frame(DateTime = io$DateTime + 600))$Metres
io$Stage <- ifelse(h_after > h_before, "Flood", "Ebb")

grid <- data.frame(DateTime = seq(min(io$DateTime) - 86400, max(io$DateTime), by = "5 min"))
tg   <- predict_tides(tides, grid)
hw_t <- tg$DateTime[which(diff(sign(diff(tg$Metres))) == -2) + 1]
k    <- findInterval(as.numeric(io$DateTime), as.numeric(hw_t))
io$Hrs_HW <- round(as.numeric(difftime(io$DateTime, hw_t[k], units = "hours")), 1)

pairs <- merge(pairs, io[io$Side == "In", c("Site", "Date", "Stage", "Hrs_HW")],
               by = c("Site", "Date"), all.x = TRUE)

pairs$Month <- factor(format(as.Date(pairs$Date), "%b"),
                      levels = c("May", "Jun", "Jul", "Aug", "Sep"))
pairs <- pairs[order(pairs$Site, pairs$Date), ]
rownames(pairs) <- NULL

cat(sprintf("%d in/out pairs; DIC threshold %.1f umol/kg; temperature threshold %.2f C\n",
            nrow(pairs), thr, thr_T))
print(pairs[, c("Site", "Date", "Stage", "Hrs_HW", "Diff", "nDiff", "S_diff", "T_diff",
                "Pass", "T_pass")], row.names = FALSE, digits = 3)


#---- Analysis A: How many pairs exceed sampling precision? By site ------------
cat(sprintf("\nThreshold %.1f: %d of %d pairs pass (%d with lower DIC inside)\n",
            thr, sum(pairs$Pass, na.rm = TRUE), nrow(pairs),
            sum(pairs$Pass & pairs$Diff > 0, na.rm = TRUE)))

site_summary <- function(p, site) data.frame(
  Site          = site,
  Pairs         = nrow(p),
  Mean_diff     = round(mean(p$Diff, na.rm = TRUE), 1),
  Min_diff      = round(min(p$Diff,  na.rm = TRUE), 1),
  Max_diff      = round(max(p$Diff,  na.rm = TRUE), 1),
  Pass          = sum(p$Pass, na.rm = TRUE),
  Lower_inside  = sum(p$Pass & p$Diff > 0, na.rm = TRUE),   # drawdown in bed
  Higher_inside = sum(p$Pass & p$Diff < 0, na.rm = TRUE),
  Mean_T_diff   = round(mean(p$T_diff, na.rm = TRUE), 2))

summ <- do.call(rbind, lapply(split(pairs, pairs$Site), function(p) site_summary(p, p$Site[1])))
summ <- rbind(summ, site_summary(pairs, "All"))
rownames(summ) <- NULL
cat("Out - In TCO2 (umol/kg) and temperature (C), by site\n")
print(summ, row.names = FALSE)


#---- Analysis B: Do salinity or temperature differences explain the DIC differences? ----
# nDiff removes dilution by fresh water; S_diff and T_diff show whether the two
# samples were the same water mass (e.g. upwelled water would be salty and cold)
cat("\nPairs passing on raw DIC vs salinity-normalized DIC\n")
print(table(Raw = pairs$Pass, Normalized = pairs$nPass))
cat("\nMean differences: DIC, nDIC, salinity, temperature\n")
print(round(colMeans(pairs[, c("Diff", "nDiff", "S_diff", "T_diff")], na.rm = TRUE), 2))


#---- Analysis C: Are the in/out differences influenced by tide stage? ----------
# Note: freshening occurs on both ebb and flood, just from different directions.
cat("\nMean differences by tide stage\n")
print(aggregate(cbind(Diff, nDiff, S_diff, T_diff) ~ Stage, data = pairs,
                FUN = function(v) round(mean(v), 2)))
print(table(Stage = pairs$Stage, Pass = pairs$Pass))


#---- Analysis D: Direction of the passing pairs by stage, site and month -------
p <- pairs[pairs$Pass %in% TRUE, ]
p$Direction <- ifelse(p$Diff > 0, "Lower inside", "Higher inside")   # Diff = Out - In

cat("\nPairs exceeding the DIC threshold\n")
print(p[order(p$Date), c("Site", "Date", "Stage", "Hrs_HW", "Diff", "nDiff", "S_diff",
                         "T_diff", "Direction")], row.names = FALSE, digits = 3)

print(table(Direction = p$Direction, Stage = p$Stage))
print(table(Direction = p$Direction, Site  = p$Site))
print(table(Direction = p$Direction, Month = p$Month))


#---- Checking sampling order and timing ... 

#--- Sampling order and gap between inside and outside samples
tm <- merge(io[io$Side == "In",  c("Site", "Date", "DateTime")],
            io[io$Side == "Out", c("Site", "Date", "DateTime")],
            by = c("Site", "Date"), suffixes = c(".in", ".out"))
tm$Gap_min <- as.numeric(difftime(tm$DateTime.in, tm$DateTime.out, units = "mins"))  # + = out sampled first

pairs <- merge(pairs, tm[, c("Site", "Date", "Gap_min")], by = c("Site", "Date"), all.x = TRUE)
pairs$Order <- ifelse(pairs$Gap_min > 0, "Out first",
                      ifelse(pairs$Gap_min < 0, "In first", "Same time"))

table(pairs$Order)
summary(pairs$Gap_min)                                   # minutes between samples
aggregate(S_diff ~ Order, data = pairs, FUN = function(v) round(mean(v), 2))


str(pairs)
