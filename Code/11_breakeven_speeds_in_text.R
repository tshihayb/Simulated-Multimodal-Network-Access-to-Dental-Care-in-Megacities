# 11_breakeven_speeds_in_text.R: the break-even speeds the article quotes, one row per target, mode and way to the first stop.
#
# What it does: reads the break-even speeds of step 10 and writes them in the layout the numbers in the text were taken from
#   (sample, anchor, Mode, Init, be), sorted by target, mode and way, and prints them. be: the traffic speed (km/h) at which the share
#   of trips faster than the car first falls below 50% (the 2.5 km/h bracket, then bisection to 1e-6 km/h); empty when the share never
#   falls below 50% from 5 to 80 km/h, or is below 50% already at 5 km/h.
# Serves: the break-even speeds quoted in the Abstract, Results and Discussion.
# Input: breakeven_speeds_s<n>.csv (step 10, from outputs/ or the data record's checkpoints/).
# Output (outputs/): breakeven_speeds_in_text_s<n>.csv.
# Run: Rscript Code/11_breakeven_speeds_in_text.R 1     (a few seconds)

source("Code/paths.R")
suppressMessages(library(data.table)); options(width = 220)
SAMPLE <- as.integer(commandArgs(TRUE)[1]); stopifnot(SAMPLE %in% c(1L, 3L))
F_BE <- ckpt(sprintf("breakeven_speeds_s%d.csv", SAMPLE), if (SAMPLE == 1L) "be565c6f")
cat(sprintf("Break-even speeds in the text, sample %d. Input: %s %s\n", SAMPLE, basename(F_BE), md5_8(F_BE)))
e <- fread(F_BE); stopifnot(!anyDuplicated(e[, .(anchor, Mode, Init)]))
setkeyv(e, c("anchor", "Mode", "Init"))   # one row per target, mode and way, sorted
cat("   break-even speeds (km/h; blank: none between 5 and 80):\n")
print(e[, .(anchor, Mode, Init, be = round(be, 2))], row.names = FALSE)
BE <- cbind(sample = SAMPLE, e[, .(anchor, Mode, Init, be)])
FO <- outp(sprintf("breakeven_speeds_in_text_s%d.csv", SAMPLE)); fwrite(BE, FO)
cat(sprintf("\nWritten %s %s\n", FO, md5_8(FO)))
