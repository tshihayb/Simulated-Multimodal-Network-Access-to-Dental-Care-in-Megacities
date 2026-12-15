#!/usr/bin/env bash
# run_sensitivity.sh: the break-even sensitivity analysis of sample 1 (the uniform sample), from the route searches of its rows to
#   Supplementary Appendix Figure 21 and the sensitivity numbers in the text, then the checks.
# Run from the repository's top folder: bash Code/sensitivity/run_sensitivity.sh
#   Set RSCRIPT to the Rscript program if it is not on the PATH (for example RSCRIPT="C:/Program Files/R/R-4.5.2/bin/Rscript.exe").
#   Every step reads the earlier steps' outputs from outputs/, or else the copies in the data record's checkpoints/, so each step
#   can also be run alone (the commands below, one at a time).
# About how long (one computer, 6 R workers for the route searches): the 28 route searches 10 to 25 minutes each (about 8 hours);
#   the 20 rows' travel times about 12 minutes each (about 4 hours); the 17 grids about 8 minutes each (about 2.5 hours); the
#   bisections 15 to 70 minutes each (about 7 hours; the check run on the main routes about 5 minutes); the restrictions about
#   40 minutes; the rest a few minutes. About 20 hours in all.
set -euo pipefail
RS="${RSCRIPT:-Rscript}"
S=1
[ -f Code/paths.R ] || { echo "Run this from the repository's top folder." >&2; exit 1; }
mkdir -p outputs/sensitivity
LOG=outputs/sensitivity/run_sensitivity_log.txt
run() { echo ">> $*" | tee -a "$LOG"; "$RS" "$@" 2>&1 | tee -a "$LOG"; }

# ---- the label table: the route searches of the rows (each a label of Code/08_route_search.R --rule; see Code/lib/sensitivity_rows.R)
OWN="nowt wbest wworst missed3 stop0.25 stop1 redv walk6 walk18 chg2 chg10"   # the single changes with their own route search
TBEST="T6-2 T6-10 T18-2 T18-10 T6-2n T6-10n T18-2n T18-10n"                    # all together, transit's best case
CBEST="C6-2 C6-10 C18-2 C18-10 C6-2n C6-10n C18-2n C18-10n"                    # all together, the car's best case
T_END="--walk-kmh 6 --park-clinic-car 15 --park-clinic-walk 15"                 # transit's best case: walking 6 km/h, 15 min to park at the clinic
C_END="--walk-kmh 2 --park-station 15"                                         # the car's best case: walking 2 km/h, 15 min to park at the station

# ---- 1. the route searches (the main analysis's own routes come from Code/08_route_search.R 1)
for L in $OWN $TBEST $CBEST; do run Code/08_route_search.R $S --rule "$L"; done
run Code/01_car_distances.R $S --shortest                                       # the shortest drives: every road weight 1 (about 25 minutes)
run Code/03_same_building.R $S --shortest                                       # the same-building drives set to 0, as in the main analysis
run Code/08_route_search.R $S --car shortest                                    # the shortest drives (label carshort)

# ---- 2. each row's travel times and break-evens
run Code/sensitivity/01_row_travel_times.R $S                                   # the main routes and settings (the check's run)
for L in $OWN; do run Code/sensitivity/01_row_travel_times.R $S --routes "$L"; done
run Code/sensitivity/01_row_travel_times.R $S --tag tol05 --tol 0.05             # the pick's margin 5%
run Code/sensitivity/01_row_travel_times.R $S --tag tol30 --tol 0.30             # the pick's margin 30%
run Code/sensitivity/01_row_travel_times.R $S --tag rankoff --rank off           # no priority ranking
run Code/sensitivity/01_row_travel_times.R $S --tag kmh2 --walk-kmh 2            # walking 2 km/h
run Code/sensitivity/01_row_travel_times.R $S --tag kmh6 --walk-kmh 6            # walking 6 km/h
run Code/sensitivity/01_row_travel_times.R $S --tag parkst --park-station 15     # 15 min to park at the station
run Code/sensitivity/01_row_travel_times.R $S --tag parkcl --park-clinic-car 15 --park-clinic-walk 15   # 15 min to park at the clinic
run Code/sensitivity/01_row_travel_times.R $S --routes carshort --car-distances sensitivity/car_distances_shortest_s1.rds   # the shortest drives

# ---- 3. the all-together row: each route search's grid, the pick, the bisections at the ends, the ends
run Code/sensitivity/02_together_grids.R $S --routes main
for L in $TBEST; do run Code/sensitivity/02_together_grids.R $S --routes "$L" $T_END; done
for L in $CBEST; do run Code/sensitivity/02_together_grids.R $S --routes "$L" $C_END; done
run Code/sensitivity/03_together_ends.R $S pick | tee outputs/sensitivity/together_pick_printout.txt
grep '^Rscript Code/sensitivity/04_together_bisect.R' outputs/sensitivity/together_pick_printout.txt | sed 's/^Rscript //' > outputs/sensitivity/together_bisect_runs.txt
while read -r CMD; do run $CMD; done < outputs/sensitivity/together_bisect_runs.txt   # the runs the pick lists
run Code/sensitivity/04_together_bisect.R $S --routes main --all-curves t10on      # the check's run
run Code/sensitivity/03_together_ends.R $S ends

# ---- 4. the walking-time restrictions, the figure and the numbers in the text
run Code/sensitivity/05_restrictions.R $S
run Code/sensitivity/06_tornado_figure.R $S
run Code/sensitivity/07_text_numbers.R $S

# ---- 5. the checks
run Code/sensitivity/check_rows_main.R $S
run Code/sensitivity/check_together_grids.R $S
run Code/sensitivity/check_together_bisect.R $S
run Code/sensitivity/check_tornado_values.R $S
echo "Done. Outputs in outputs/sensitivity/ and outputs/figures/; the printout in $LOG."
