#===============================================================================
# Script:  discrete_sample_loading.R
# Purpose: Load and visualise DST (Star-Oddi) data provided by Wiley
# Created: Sept 2025
# NOTES: 
# Significant bits of this code, esp. string processing) provided by ChatGPT. 
# 2026/11/27: Moving forward, ANY CHANGES TO THE SOURCE XLS FILE will require 
# a review of the data clean up below. 
#===============================================================================
# Updates:
# 2026/10/05: Visited again
# 2025/10/28: Updated for consistency 
# 2026/10: Integrated with the LSSM_Water_Analysis project
# 2026/11/05: Corrected time stamp; added adjusted TCO2 and TA to discrete 
#   sample output to confirm seacarb() parameters in Chemistry submodel.
# 2026/11/27: One small change in source data file. Added some stn_id standardization code
#===============================================================================

#---- Part 1: Load and format the excel data.  ---------------------------------

# Load early version of discrete sample data. 
# Allow read_excel() to guess types. Does a good job so far. 
# Load processed version of discrete sample data.
raw_data <- read_excel( paste0( source_dir, '/Discrete_sample_data/discrete_data_for_model_development.xls' ))

# see raw data column names 
names( raw_data )

# Pull and simplify names of a relevant subset of data.
# Code all lab results explicitly to avoid confusion with downstream calculations
clean_data <- raw_data[, c("Station_ID", "Collection_Date", "Collection_Time_PST",
                           "NIST_Temp", "YSI_S", "Adj. TCO2", "TA (umol/kg)", "pCO2@insituT (uatm)", "pH (total)", "Omega_Arag")]
colnames(clean_data) <- c("Station", "Date", "Time", "T_lab", "S_lab", "TCO2_lab", "TA_lab", "pCO2_lab", "pH_lab", "OArag_lab")

# Drop 9 samples where collection time or temperature not recorded on log sheets
# NOTE these could be recovered with some assumptions 
clean_data <- clean_data[ !clean_data$Time =="NA", ]

# Create POSIX column from date and add time. 
clean_data$DateTime <- as.POSIXct(format(clean_data$Date, "%Y-%m-%d", tz = "UTC"),
                                  tz = "America/Vancouver") +
                       round(as.numeric(clean_data$Time) * 86400)

# Now drop the individual Date and Time columns ... 
clean_data <- clean_data[, !names(clean_data) %in% c("Date", "Time")]

# Ensure Temp is a number, and then the whole thing as a dataframe  
clean_data$T_lab <- as.numeric( clean_data$T_lab )
disc_data <- as.data.frame(clean_data)
rm( clean_data )
# Check dataframe
head(disc_data)

#---- PART 2: Clean up station_IDs ---------------------------------------------

# As the name implies, function to tabulate counts of each station id.
make_count_table <- function ( dat ){
  nstns   <- as.data.frame( table(dat$Station), stringsAsFactors = FALSE)
  names( nstns ) <- c("Station", "n")
  nstns <- nstns[order(-nstns$n, nstns$Station), ]
  nstns
}

# Make a working copy of the loaded sample data 
ds <- disc_data

#---Start with the count of stations in the imported discrete data
stn_counts <- make_count_table( ds )
nrow( stn_counts )
sum( stn_counts$n )

#--- Standardize the "in", "out" suffixes: 
# "[ _]*" matches any spaces or underscores before "in"/"out",
# so "CP in", "CP_in" and "CP In A" all become "CP_In..." (and likewise for "_Out").
# ignore.case = TRUE matches in/In/IN; only the matched text is replaced, so suffixes (A, 1) are kept.
ds$Station <- gsub("[ _]*in",  "_In",  ds$Station, ignore.case = TRUE)
ds$Station <- gsub("[ _]*out", "_Out", ds$Station, ignore.case = TRUE)
# check
stn_counts <- make_count_table( ds )
nrow( stn_counts )
sum( stn_counts$n )

#--- Rename the sample "Focal" as "CP_In"
ds$Station[ds$Station == "Focal"] <- "CP_In"

#--- Remove the spaces in some of the reference site names
is_ref <- grepl("^R\\s*[0-9]", ds$Station)
ds$Station[is_ref] <- gsub("\\s+", "", ds$Station[is_ref])
# check
stn_counts <- make_count_table( ds )
nrow( stn_counts )
sum( stn_counts$n )

#--- Rename the mislabled Rocky Point samples
ds$Station <- sub("^RP", "RK", ds$Station)
#check
stn_counts <- make_count_table( ds )
nrow( stn_counts )
sum( stn_counts$n )

#--- Merge 2 samples collected on the same CP visit. Happened twice, in May, 
# there are 2 'in' samples, in June there are two 'Out' samples. 
# Both 11 min apart, but very similar numbers. 
#--- Average the two repeated CP samples (one row per station-day)
lab_vars <- c("T_lab", "S_lab", "TCO2_lab", "TA_lab", "pCO2_lab", "pH_lab", "OArag_lab")
fix <- list(c("CP_In", "2025-05-13"), c("CP_Out", "2025-06-05"))

for (f in fix) {
  i <- which(ds$Station == f[1] & format(ds$DateTime, "%Y-%m-%d") == f[2])
  print(ds[i, c("Station", "DateTime", "TCO2_lab", "S_lab")])    # check before
  ds[i[1], lab_vars]  <- colMeans(ds[i, lab_vars], na.rm = TRUE)
  ds$DateTime[i[1]]   <- mean(ds$DateTime[i])
  ds <- ds[-i[-1], ]                                             # drop the extra row
}
rownames(ds) <- NULL 

#--- Save cleaned data to final df
unique(ds$Station)
disc_data <- ds

#---- PART 3: Extract replicates and estimate sampling precision -------------
#--- This section modifies ds, so ensure we always start with the final df made above
ds <- disc_data

# Variables of interest
vars <- c("TCO2_lab", "pCO2_lab", "S_lab", "T_lab")

# Replicate name patterns (after In/Out standardisation)
pat_io <- "^(.*_(In|Out)) ?([A-Ca-c0-9])$"     # CP_Out A, CP_Out1, RK_Out A
pat_r1 <- "^(R[0-9]+)-([0-9])$"                # R1-1, R1-2, R1-3
pat_r2 <- "^(R[0-9]+)([a-c])$"                 # R7a, R7b, R7c
is_rep <- grepl(pat_io, ds$Station) | grepl(pat_r1, ds$Station) | grepl(pat_r2, ds$Station)
is_rep[is.na(is_rep)] <- FALSE

# Move replicates to their own data frame
reps <- ds[is_rep, ]
ds   <- ds[!is_rep, ]

# Base station and set ID (one set = same base station on the same day)
reps$Base <- sub(pat_r2, "\\1", sub(pat_r1, "\\1", sub(pat_io, "\\1", reps$Station)))
reps$Set  <- paste(reps$Base, format(reps$DateTime, "%Y-%m-%d"))
print(table(reps$Set))

# Check: regular samples taken at a replicated station on the same day
same_day <- paste(ds$Station, format(ds$DateTime, "%Y-%m-%d")) %in% reps$Set
if (any(same_day)) { cat("Regular samples taken at a replicated station on the same day:\n")
                     print(ds[same_day, c("Station", "DateTime")], row.names = FALSE) }

# Calc n and SD for each set
set_n     <- aggregate(list(n = reps$Station), by = list(Set = reps$Set), FUN = length)
set_sd    <- aggregate(reps[vars], by = list(Set = reps$Set), FUN = sd, na.rm = TRUE)
set_stats <- merge(set_n, set_sd, by = "Set")

#--- Print the stats for the triplicates in date order
print(set_stats[order(  sub(".* ", "", set_stats$Set)  ), ], row.names = FALSE)

# Pooled SD across sets (weighted by degrees of freedom)
pooled <- sapply(vars, function(v) {
  ok <- !is.na(set_stats[[v]]) & set_stats$n > 1
  c(Pooled_SD = sqrt(sum((set_stats$n[ok] - 1) * set_stats[[v]][ok]^2) / sum(set_stats$n[ok] - 1)),
    Sets      = sum(ok))
})
precision <- data.frame(Variable    = vars,
                        Pooled_SD   = signif(pooled["Pooled_SD", ], 3),
                        Sets        = pooled["Sets", ],
                        Min_det_diff = signif(2 * sqrt(2) * pooled["Pooled_SD", ], 3))
rownames(precision) <- NULL
precision   # Min_det_diff = smallest in/out difference distinguishable from sampling noise


#---- PART 4: Average each replicate set and add it back to ds -----------------
num <- names(reps)[sapply(reps, is.numeric)]

# Means of all numeric columns per set
avg <- aggregate(reps[num], by = list(Set = reps$Set), FUN = mean, na.rm = TRUE)
avg[num] <- lapply(avg[num], function(v) replace(v, is.nan(v), NA))

# One row per set: take non-numeric fields from the first replicate, then
# replace numeric fields with set means and DateTime with the mean time
set_rows <- reps[!duplicated(reps$Set), ]
set_rows <- set_rows[match(avg$Set, set_rows$Set), ]
set_rows[num]      <- avg[num]
set_rows$DateTime  <- as.POSIXct(tapply(as.numeric(reps$DateTime), reps$Set, mean)[avg$Set],
                                 origin = "1970-01-01", tz = attr(reps$DateTime, "tzone"))
set_rows$Station   <- set_rows$Base
set_rows$n_rep     <- as.numeric(table(reps$Set)[avg$Set])

# regular samples get n_rep = 1
ds$n_rep <- 1

#--- Add mean values back to ds, unless there is a regular sample exists. 
# Keep the separately collected regular sample; don't add that set's mean back
dup_set  <- paste(ds$Station[ same_day ], format(ds$DateTime[ same_day ], "%Y-%m-%d"))
set_rows <- set_rows[!set_rows$Set %in% dup_set, ]
ds <- rbind(ds, set_rows[names( ds )])
ds <- ds[order( ds$DateTime ), ]

#--- Clean up the df before saving 
rownames(ds) <- NULL
table(ds$n_rep)   # check: number of averaged sets
ds$n_rep <- NULL  # drop  the n_rep column

#--- LAST: Put the df updated with mean triplicate values back in the final df
disc_data <- ds

#---- Fin. ----