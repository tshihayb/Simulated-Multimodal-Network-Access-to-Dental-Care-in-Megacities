# check_tornado_values.R: an independent check of the tornado's value table (06_tornado_figure.R, Supplementary Appendix Figure 21) in
#   base R (no data.table, its own code). Recomputes every value of the table from the source break-even files, from the row definitions
#   written out again here, and compares: the main analysis's break-even, each row's first and second value, each change from the main (no
#   break-even counted at 5 km/h) and the open-circle flags.
# Inputs (outputs/ first, then the data record's checkpoints): breakeven_speeds_s<n>.csv (the main analysis),
#   sensitivity/rows/breakeven_speeds_<row>_s<n>.csv, sensitivity/together/row_ends_s<n>.csv, sensitivity/tornado_values_s<n>.csv.
# Usage, from the repository's top folder: Rscript Code/sensitivity/check_tornado_values.R 1   (seconds)
source("Code/paths.R"); source(file.path(ROOT, "Code", "lib", "sensitivity_checkpoints.R"))
SAMPLE <- as.integer(commandArgs(TRUE)[1]); stopifnot(!is.na(SAMPLE))
rb <- function(f) {
  x <- read.csv(f, stringsAsFactors = FALSE)
  stopifnot(nrow(x) == 48L, !anyDuplicated(paste(x$anchor, x$Mode, x$Init)))
  setNames(as.numeric(x$be), paste(x$anchor, x$Mode, x$Init)) }
DEF <- list(
  c("All together", "low", "high"),
  c("Walking speed (2 or 6 km/h)", "kmh2", "kmh6"),
  c("Waits (best or worst hour)", "wbest", "wworst"),
  c("Crowding (3 missed, metro and BRT)", NA, "missed3"),
  c("Stop time (0.25 or 1 min)", "stop0.25", "stop1"),
  c("Cars in the BRT red lanes", NA, "redv"),
  c("Parking search, 15 min (station or facility)", "parkst", "parkcl"),
  c("Walking weight (half or 1.5 times)", "walk6", "walk18"),
  c("Change penalty (2 or 10 min)", "chg2", "chg10"),
  c("Preference weights off", NA, "nowt"),
  c("Selection tolerance (5% or 30%)", "tol05", "tol30"),
  c("Priority ranking off", NA, "rankoff"))
LAB <- vapply(DEF, `[`, "", 1); T1 <- vapply(DEF, `[`, "", 2); T2 <- vapply(DEF, `[`, "", 3)
TAGS <- unique(na.omit(c(T1[-1], T2[-1])))
main <- rb(ckpt(sprintf("breakeven_speeds_s%d.csv", SAMPLE)))
RV <- lapply(setNames(TAGS, TAGS), function(t) rb(ckpt(sprintf("sensitivity/rows/breakeven_speeds_%s_s%d.csv", t, SAMPLE))))
en <- read.csv(ckpt(sprintf("sensitivity/together/row_ends_s%d.csv", SAMPLE)), stringsAsFactors = FALSE)
stopifnot(nrow(en) == 96L)
EV <- setNames(ifelse(en$kind == "break-even", as.numeric(en$value), NA_real_), paste(en$anchor, en$Mode, en$Init, en$end))
VF <- ckpt(sprintf("sensitivity/tornado_values_s%d.csv", SAMPLE))
got <- read.csv(VF, stringsAsFactors = FALSE)
an <- paste0(tolower(got$target), "_", ifelse(got$sector == "Private", "priv", "pub"))
k <- paste(an, got$mode, got$start)
d <- match(got$row, LAB)
stopifnot(nrow(got) == 384L, !anyNA(d), all(k %in% names(main)), !anyDuplicated(paste(k, got$row)),
          setequal(unique(got$mode), c("Metro-only", "Multimodal")), all(table(got$row) == 32L))
has1 <- !is.na(T1[d]) & !(LAB[d] == "Parking search, 15 min (station or facility)" & got$start == "walk")
v1 <- v2 <- rep(NA_real_, nrow(got))
for (i in seq_len(nrow(got))) {
  if (d[i] == 1L) {
    v1[i] <- EV[[paste(k[i], "low")]]; v2[i] <- EV[[paste(k[i], "high")]]
  } else {
    if (has1[i]) v1[i] <- RV[[T1[d[i]]]][[k[i]]]
    v2[i] <- RV[[T2[d[i]]]][[k[i]]]
  }
}
mb <- unname(main[k]); m <- ifelse(is.na(mb), 5, mb)
c1 <- ifelse(has1, ifelse(is.na(v1), 5, v1) - m, NA_real_); c2 <- ifelse(is.na(v2), 5, v2) - m
eqn <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) < 1e-9)
ok <- eqn(mb, got$main) & eqn(ifelse(has1, v1, NA_real_), got$first) & eqn(v2, got$second) & eqn(c1, got$change_first) &
  eqn(c2, got$change_second) & (has1 & is.na(v1)) == as.logical(got$none_first) & is.na(v2) == as.logical(got$none_second)
cat(sprintf("tornado values (sample %d, %s): %d rows recomputed from the source files in base R; differing rows %d -> %s\n", SAMPLE, md5_8(VF),
            nrow(got), sum(!ok), if (all(ok)) "ALL EQUAL" else "CHECK FAILS"))
quit(status = if (all(ok)) 0L else 1L)
