# check_together_bisect.R: does 04_together_bisect.R, run on the main routes for the main re-pick with every curve (--routes main
#   --all-curves t10on), give the main row run's break-evens (sensitivity/rows/breakeven_speeds_main_s<n>.csv) exactly?
# Inputs (outputs/ first, then the data record's checkpoints): sensitivity/together/breakeven_speeds_main_s<n>.csv and
#   sensitivity/rows/breakeven_speeds_main_s<n>.csv.
# Usage, from the repository's top folder: Rscript Code/sensitivity/check_together_bisect.R 1   (seconds)
source("Code/paths.R"); source(file.path(ROOT, "Code", "lib", "sensitivity_checkpoints.R"))
suppressMessages(library(data.table))
SAMPLE <- as.integer(commandArgs(TRUE)[1]); stopifnot(!is.na(SAMPLE))
a <- fread(ckpt(sprintf("sensitivity/together/breakeven_speeds_main_s%d.csv", SAMPLE)))
b <- fread(ckpt(sprintf("sensitivity/rows/breakeven_speeds_main_s%d.csv", SAMPLE)))[!is.na(be)]
m <- merge(a[, .(anchor, Mode, Init, be18 = be)], b[, .(anchor, Mode, Init, be15 = be)], by = c("anchor", "Mode", "Init"), all = TRUE)
same <- nrow(a) == nrow(b) && !anyNA(m$be18) && !anyNA(m$be15) && identical(m$be18, m$be15)
cat(sprintf("sample %d: 04_together_bisect.R bisected %d curves, the main row run has %d break-evens; all identical: %s\n", SAMPLE, nrow(a), nrow(b), if (same) "yes" else "NO"))
if (!same) quit(status = 1)
