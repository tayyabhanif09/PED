# Launch the airGRteaching interface on CAMELS Fish River (01013500)
# Run once:  install.packages(c("airGR", "airGRteaching"))
# Put this file in the same folder as the two CAMELS txt files and set the working
# directory to that folder (RStudio: Session > Set Working Directory > To Source File Location)

library(airGR)
library(airGRteaching)
Sys.setenv(TZ = "UTC")

gauge_id <- "01013500"
area_m2  <- 2.2527e9      # GAGES-II area (camels_topo.txt)
lat      <- 46.84         # latitude from the forcing file header

# ---- Forcing (3 header lines, then a column-name line) ----
f_forc <- paste0(gauge_id, "_lump_cida_forcing_leap.txt")
hdr  <- strsplit(trimws(readLines(f_forc, 4)[4]), "\\s+")[[1]]
forc <- read.table(f_forc, skip = 4, header = FALSE, col.names = hdr, check.names = FALSE)
date <- as.Date(sprintf("%04d-%02d-%02d", forc[[1]], forc[[2]], forc[[3]]))
P    <- forc[[grep("^prcp", names(forc))]]
Tmax <- forc[[grep("^tmax", names(forc))]]
Tmin <- forc[[grep("^tmin", names(forc))]]
Temp <- (Tmax + Tmin) / 2

# ---- Streamflow: id, year, month, day, Q (cfs), flag; -999 = missing ----
fl <- read.table(paste0(gauge_id, "_streamflow_qc.txt"), header = FALSE, fill = TRUE)
stopifnot(all(date == as.Date(sprintf("%04d-%02d-%02d", fl[[2]], fl[[3]], fl[[4]]))))
q <- fl[[5]]; q[q == -999] <- NA
Qmm <- q * 0.0283168 * 86400 / area_m2 * 1000

# ---- Potential evapotranspiration (Oudin) ----
E <- PE_Oudin(JD = as.integer(format(date, "%j")), Temp = Temp, Lat = lat, LatUnit = "deg")

# ---- Data frame in the format airGRteaching expects ----
FishObs <- data.frame(DatesR = as.POSIXct(date, tz = "UTC"),
                      P = P, E = E, Qmm = Qmm, T = Temp)
head(FishObs)

# ---- Trim so the series starts and ends on a day with observed flow ----
ok <- which(!is.na(FishObs$Qmm))
FishObs <- FishObs[min(ok):max(ok), ]
rownames(FishObs) <- NULL
print(head(FishObs))
print(tail(FishObs))
print(colSums(is.na(FishObs)))

# ---- Launch the app ----
last_day <- format(max(FishObs$DatesR), "%Y-%m-%d")
sim_per  <- c("1998-01-01", last_day)

FishP_m20 <- FishObs; FishP_m20$P <- FishObs$P * 0.8
FishP_p20 <- FishObs; FishP_p20$P <- FishObs$P * 1.2

ShinyGR(ObsDF = list(FishObs, FishP_m20, FishP_p20),
        SimPer = list(sim_per, sim_per, sim_per),
        NamesObsBV = c("Fish River 01013500 [original]",
                       "Fish River 01013500 [- 20 % Precip.]",
                       "Fish River 01013500 [+ 20 % Precip.]"))

