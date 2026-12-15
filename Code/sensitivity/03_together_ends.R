# 03_together_ends.R: the "all together" row of the break-even sensitivity analysis (Supplementary Appendix Figure 21), the lowest and
#   the highest break-even over the 96 combinations (16 route searches x the pick's margin 5, 10 or 30% x the priority ranking on or off),
#   for each curve (target, transit kind, way), with the combinations behind each; a value below 5 km/h is shown as no break-even within
#   the speeds modelled.
# Step 'pick' (after 02_together_grids.R for the 16 route searches): a combination's break-even lies inside its bracket, the 2.5 km/h step
#   where its share first falls below 50% (the bisection stays inside that step). So for each curve:
#     low end:  any combination below 50% already at 5 km/h -> no break-even within the speeds modelled (those combinations behind it);
#               otherwise the combinations whose bracket is the lowest (only they can hold the lowest break-even);
#     high end: any combination still at 50% or more at every grid speed -> no break-even up to 80 km/h (those combinations behind it);
#               otherwise the combinations whose bracket is the highest.
#   Writes outputs/sensitivity/together/candidates_s<n>.csv and prints the 04_together_bisect.R runs needed (one a route search with
#   candidates; its curves and re-picks from the candidates file, each bracket from that route search's grid).
# Step 'ends' (after those runs): reads each candidate's break-even; for each curve the lowest and highest, with every combination that
#   gives it (ties kept). Writes outputs/sensitivity/together/row_ends_s<n>.csv.
# Usage, from the repository's top folder: Rscript Code/sensitivity/03_together_ends.R 1 pick     Rscript Code/sensitivity/03_together_ends.R 1 ends
source("Code/paths.R")
suppressMessages(library(data.table)); options(width = 250)
A <- commandArgs(TRUE); SAMPLE <- as.integer(A[1]); STEP <- A[2]; stopifnot(!is.na(SAMPLE), STEP %in% c("pick", "ends"))
ENDS <- c(T = "--walk-kmh 6 --park-clinic-car 15 --park-clinic-walk 15", C = "--walk-kmh 2 --park-station 15")   # each end's walking speed and parking
TAGS <- paste0(rep(c("T", "C"), each = 8), c("6-2", "6-10", "18-2", "18-10", "6-2n", "6-10n", "18-2n", "18-10n"))   # the 16 route searches
tog <- function(name) chk(file.path("sensitivity", "together", name))   # outputs/ first, then the data record's checkpoints
BR <- rbindlist(lapply(TAGS, function(g) { f <- tog(sprintf("brackets_%s_s%d.csv", g, SAMPLE)); x <- fread(need(f)); x[, tag := g]; x }))
stopifnot(nrow(BR) == 16L * 6L * 48L, uniqueN(BR[, .(tag, repick)]) == 96L)
BR[, curve := paste(anchor, Mode, Init, sep = "|")]
if (STEP == "pick") {
  C <- rbindlist(lapply(split(BR, by = "curve"), function(x) {
    lo <- if (any(x$status == "below 50% at 5 km/h")) x[status == "below 50% at 5 km/h", .(tag, repick, end = "low", kind = "below 5 km/h")] else
          if (any(x$status == "bracket")) x[status == "bracket" & lo == min(x[status == "bracket", lo]), .(tag, repick, end = "low", kind = "bisect")] else x[, .(tag, repick, end = "low", kind = "at least 50% at 80 km/h")]
    hi <- if (any(x$status == "at least 50% at every grid speed")) x[status == "at least 50% at every grid speed", .(tag, repick, end = "high", kind = "at least 50% at 80 km/h")] else
          if (any(x$status == "bracket")) x[status == "bracket" & hi == max(x[status == "bracket", hi]), .(tag, repick, end = "high", kind = "bisect")] else x[, .(tag, repick, end = "high", kind = "below 5 km/h")]
    cbind(x[1, .(anchor, Mode, Init, curve)], rbind(lo, hi)) }))
  FC <- outp("sensitivity", "together", sprintf("candidates_s%d.csv", SAMPLE)); fwrite(C, FC)
  B <- unique(C[kind == "bisect", .(tag, repick, anchor, Mode, Init)])
  J <- vapply(unique(B$tag), function(g) sprintf("Rscript Code/sensitivity/04_together_bisect.R %d --routes %s %s", SAMPLE, g, ENDS[[substr(g, 1, 1)]]), "")
  cat(sprintf("sample %d: %d curves; candidates: low end %d combinations-curves (to bisect %d), high end %d (to bisect %d); curves to bisect %d in %d route searches (one 04_together_bisect.R run each).\n",
              SAMPLE, uniqueN(C$curve), sum(C$end == "low"), sum(C$end == "low" & C$kind == "bisect"), sum(C$end == "high"), sum(C$end == "high" & C$kind == "bisect"),
              nrow(B), length(J)))
  cat("the runs:\n"); cat(J, sep = "\n"); cat("\n")
  cat(sprintf("written: %s %s\n", basename(FC), md5_8(FC)))
} else {
  C <- fread(need(tog(sprintf("candidates_s%d.csv", SAMPLE))))
  bev <- function(g) fread(need(tog(sprintf("breakeven_speeds_%s_s%d.csv", g, SAMPLE))))
  BE <- rbindlist(lapply(unique(C[kind == "bisect", tag]), bev))
  C <- merge(C, BE[, .(tag, repick, anchor, Mode, Init, be)], by = c("tag", "repick", "anchor", "Mode", "Init"), all.x = TRUE, sort = FALSE)
  stopifnot(C[kind == "bisect", !anyNA(be)])
  E <- rbindlist(lapply(split(C, by = c("curve", "end")), function(x) {
    if (x$kind[1] != "bisect") return(x[1, .(anchor, Mode, Init, end, value = NA_real_, kind, combinations = paste(sprintf("%s %s", tag, repick), collapse = "; "), n_comb = .N)])
    v <- if (x$end[1] == "low") min(x$be) else max(x$be); w <- x[be == v]
    w[1, .(anchor, Mode, Init, end, value = v, kind = "break-even", combinations = paste(sprintf("%s %s", w$tag, w$repick), collapse = "; "), n_comb = nrow(w))] }))
  FE <- outp("sensitivity", "together", sprintf("row_ends_s%d.csv", SAMPLE)); fwrite(E, FE)
  cat(sprintf("sample %d: the row's ends for %d curves written (%s %s): break-evens %d, no break-even within the speeds modelled %d.\n",
              SAMPLE, uniqueN(E[, .(anchor, Mode, Init)]), basename(FE), md5_8(FE), sum(E$kind == "break-even"), sum(E$kind != "break-even")))
}
