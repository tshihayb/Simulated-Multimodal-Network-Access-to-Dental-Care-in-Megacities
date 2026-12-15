# check_together_grids.R: does 02_together_grids.R, run on the main routes (--routes main), give for its re-picks 10% on, 5% on, 30% on
#   and 10% off exactly the measures of the row runs main, tol05, tol30 and rankoff (01_row_travel_times.R)? Every target, mode, way,
#   speed and column, tolerance 0.
# Inputs: outputs/sensitivity/together/travel_time_curves_main_<re-pick>_s<n>.rds (run 02_together_grids.R 1 --routes main first); the row
#   runs' sensitivity/rows/travel_time_curves_<row>_s<n>.rds (outputs/ first, then the data record's checkpoints).
# Usage, from the repository's top folder: Rscript Code/sensitivity/check_together_grids.R 1   (seconds)
source("Code/paths.R"); source(file.path(ROOT, "Code", "lib", "sensitivity_checkpoints.R"))
suppressMessages(library(data.table))
SAMPLE <- as.integer(commandArgs(TRUE)[1]); stopifnot(!is.na(SAMPLE))
k <- c("anchor", "Mode", "Init", "speed"); ok <- TRUE
for (p in list(c("t10on", "main"), c("t05on", "tol05"), c("t30on", "tol30"), c("t10off", "rankoff"))) {
  f16 <- file.path(OUTR, "sensitivity", "together", sprintf("travel_time_curves_main_%s_s%d.rds", p[1], SAMPLE))
  f15 <- chk(sprintf("sensitivity/rows/travel_time_curves_%s_s%d.rds", p[2], SAMPLE))
  if (!file.exists(f16) || !file.exists(f15)) { cat(sprintf("  %s against the row %s: a file is missing\n", p[1], p[2])); ok <- FALSE; next }
  f15 <- ckpt(sprintf("sensitivity/rows/travel_time_curves_%s_s%d.rds", p[2], SAMPLE))
  a <- readRDS(f16); b <- readRDS(f15); setDT(a); setDT(b); setorderv(a, k); setorderv(b, k)
  same <- nrow(a) == nrow(b) && isTRUE(all.equal(as.data.frame(a), as.data.frame(b), tolerance = 0, check.attributes = FALSE))
  cat(sprintf("  sample %d, re-pick %s on the main routes against the row %s: rows %s and %s; identical: %s\n", SAMPLE, p[1], p[2],
              format(nrow(a), big.mark = ","), format(nrow(b), big.mark = ","), if (same) "yes" else "NO"))
  ok <- ok && same }
cat(if (ok) "ALL THE SAME.\n" else "DIFFERENCES FOUND (or files missing).\n"); if (!ok) quit(status = 1)
