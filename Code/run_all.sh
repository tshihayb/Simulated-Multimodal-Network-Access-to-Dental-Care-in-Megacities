#!/usr/bin/env bash
# run_all.sh: every step of the main analysis for the uniform sample (sample 1), in order. From the repository's top folder:
#   bash Code/run_all.sh
# Each step writes to outputs/ (or the folder named by CDOE_OUT) and reads what earlier steps wrote there; a step whose input is
# not in outputs/ reads the copy in the data record's checkpoints/ folder instead, so any single step can also be run alone.
# Needs R 4.5.2 with the packages in SESSION.md, Python 3 with numpy, and the data record unpacked at data_record/ (or the folder
# named by CDOE_DATA_RECORD). About 3 hours and up to 16 GB of memory on a laptop.
# Not included: the sensitivity analysis (bash Code/sensitivity/run_sensitivity.sh, about 20 hours more), the hour-of-the-week
# analysis (needs TomTom's hourly speeds) and the records in Code/records/ (see their README files).
set -euo pipefail
RS="${RSCRIPT:-Rscript}"; PY="${PYTHON:-python}"
step() { echo; echo "==== $* (started $(date +%H:%M:%S))"; "$@"; }
step "$RS" Code/01_car_distances.R 1
step "$RS" Code/02_walk_distances.R 1
step "$RS" Code/03_same_building.R 1
step "$PY" Code/04_dropoff_walks.py
step "$RS" Code/05_home_stop_walks.R 1
step "$RS" Code/06_stop_walks.R
step "$RS" Code/07_straight_line_choices.R 1
step "$RS" Code/08_route_search.R 1
step "$RS" Code/09_tables.R 1
step "$RS" Code/10_travel_times.R 1
step "$RS" Code/11_breakeven_speeds_in_text.R 1
step "$RS" Code/12_travel_time_figures.R
step "$RS" Code/13_metro_speed_figure.R
step "$RS" Code/14_bus_speed_figure.R
step "$RS" Code/15_monte_carlo_convergence_figure.R
step "$RS" Code/16_facility_targets_three_ways.R 1
step "$RS" Code/17_first_stop_three_ways.R 1
step "$RS" Code/18_facility_stops_three_ways.R
step "$RS" Code/19_distances_three_ways.R facilities
step "$RS" Code/19_distances_three_ways.R 1
step "$RS" Code/20_home_join_distances.R
step "$RS" Code/21_trip_paths.R 1
step "$RS" Code/22_facility_transit_figures.R
echo; echo "==== all steps finished $(date +%H:%M:%S); the outputs are in ${CDOE_OUT:-outputs/}"
