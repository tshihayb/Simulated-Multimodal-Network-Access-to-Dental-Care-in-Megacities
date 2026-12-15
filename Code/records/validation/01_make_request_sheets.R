# Supplementary Appendix Table 1: the request sheets for Google Maps.
#
# Writes the requests in the form the script 02_ask_google_maps.gs reads: one row per request, with its number (req), the kind of trip
# (part), "driving" or "walking" (mode) and the two points in degrees (origin_lat, origin_lon, dest_lat, dest_lon). The points are the
# model's own: where the home and the facility join the road (drives) or the pavement (walks), the stop's drop-off point (drives) or kerb
# place (walks), and the metro entrance. The facilities' drives are numbered d2_05001 on, in file order, as the comparison script reads them.
# Inputs: repo/Data/validation/google_check_requests.csv and google_check_clinic_drives.csv
# Output (output folder, validation/): google_sheet_homes_walks_transfers.csv (8,168 requests) and google_sheet_clinic_drives.csv (3,064)
# Run from the repository's top folder:  Rscript Code/records/validation/01_make_request_sheets.R   (a few seconds)
source("Code/paths.R")
suppressPackageStartupMessages(library(data.table))
cc <- c(req = "character", place = "character", home = "character", clinic = "character", group = "character", sector = "character", sample = "character")
M <- fread(need(dat("validation", "google_check_requests.csv"), "bfcc4b6a"), colClasses = cc)
CD <- fread(need(dat("validation", "google_check_clinic_drives.csv"), "d5625abc"), colClasses = cc[names(cc) != "req"])
CD[, req := sprintf("d2_%05d", 5000L + seq_len(.N))]
sheet <- function(D) D[, .(req, part, mode, origin_lat = olat, origin_lon = olon, dest_lat = dlat, dest_lon = dlon)]
f1 <- outp("validation", "google_sheet_homes_walks_transfers.csv"); fwrite(sheet(M), f1)
f2 <- outp("validation", "google_sheet_clinic_drives.csv"); fwrite(sheet(CD), f2)
cat(sprintf("written %s (%d requests) and %s (%d requests)\n", f1, nrow(M), f2, nrow(CD)))
