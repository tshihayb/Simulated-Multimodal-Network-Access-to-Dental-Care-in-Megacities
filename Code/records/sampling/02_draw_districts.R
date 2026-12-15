# The district of each home of the uniform sample, drawn on the official district map.
# 10,000 homes are drawn with replacement among the populated districts, each district with probability in proportion to its land area
# (the same as a uniform point over the populated area), with set.seed(1234). Each home is then placed in a building of its district by
# 03_homes_in_buildings.py.
# Populated districts: those whose population in the GASTAT district table (2022 census) is above zero, joined by English name, as the
# model's code does. That table is restricted and is not deposited. It is read inside local() only: nothing of it is printed, kept or
# written except the counts of districts matched and populated, and the list of populated district names.
# Inputs: official_district_areas.csv (output folder, sampling/; from 01_district_areas.py); the GASTAT district table, which the reader
#   supplies as Data/2025_06_22_List_of_Riyadh_dsitricts.xlsx (sheet Sheet2, with the columns District name in English and Population).
# Outputs (output folder, sampling/): populated_districts_official.txt (the populated districts, one name a line) and
#   drawn_uniform_official.csv (id, district; pt1 to pt10000).
# Run from the repository's top folder:  Rscript Code/records/sampling/02_draw_districts.R   (a few seconds)
source("Code/paths.R")
suppressPackageStartupMessages(library(readxl))
D <- read.csv(need(outp("sampling", "official_district_areas.csv")), stringsAsFactors = FALSE, encoding = "UTF-8")
stopifnot(nrow(D) == 190, !anyDuplicated(D$district), identical(D$district, sort(D$district, method = "radix")))
R <- local({
  pop <- readxl::read_excel(need(dat("2025_06_22_List_of_Riyadh_dsitricts.xlsx")), sheet = "Sheet2")
  nm <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(names(pop)))); names(pop) <- nm
  if (!all(c("district_name_in_english", "population") %in% nm)) stop("the expected columns are not in Sheet2")
  key <- as.character(pop$district_name_in_english)
  val <- suppressWarnings(as.numeric(gsub("[^0-9]", "", as.character(pop$population))))   # digits only, as the model's code reads the population column
  dup <- sum(duplicated(key[!is.na(key)]))
  m <- match(D$district, key)
  p <- val[m]
  ok <- !is.na(p) & p > 0
  list(matched = sum(!is.na(m)), dup = dup, populated = ok)
})
idx <- which(R$populated)
cat(sprintf("official districts %d; matched to the GASTAT table by name %d; duplicated names in the table %d; populated (population above zero) %d\n",
            nrow(D), R$matched, R$dup, length(idx)))
set.seed(1234); du <- sample(idx, 10000, replace = TRUE, prob = D$area_m2[idx])
rm(R); invisible(gc())
writeLines(D$district[idx], outp("sampling", "populated_districts_official.txt"), useBytes = TRUE)
ids <- paste0("pt", seq_len(10000))
write.csv(data.frame(id = ids, district = D$district[du]), outp("sampling", "drawn_uniform_official.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("written: populated_districts_official.txt (%d names), drawn_uniform_official.csv (10000 homes)\n", length(idx)))
