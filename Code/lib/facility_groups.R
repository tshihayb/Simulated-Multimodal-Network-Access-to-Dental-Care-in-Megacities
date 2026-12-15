# facility_groups.R: each dental facility's sector, subtype and region, the groupings of Supplementary Appendix Table 3 and
#   Supplementary Appendix Figures 11 to 14. Sourced by Code/19_distances_three_ways.R and Code/22_facility_transit_figures.R.
#   Sector and subtype: the facility file's (data record, points/facility_centres.csv); the subtype is the facility type without its
#   " with dental" or " with dental clinic" ending (for example "Hospital with dental" is the subtype "Hospital").
#   Region: the region of the official district the facility's building centre lies in (Data/regions_facilities.csv).
facility_groups <- function() {
  F_FC <- need(drec("points", "facility_centres.csv"), "cf5353ce")
  F_RG <- need(dat("regions_facilities.csv"), "78bef33f")
  FC <- data.table::fread(F_FC, colClasses = list(character = "id"))
  RG <- data.table::fread(F_RG, colClasses = list(character = "id"))
  stopifnot(nrow(FC) == 766L, nrow(RG) == 766L, !anyDuplicated(FC$id), setequal(FC$id, RG$id))
  data.table::data.table(id = FC$id, sector = FC$sector, subtype = sub(" with dental( clinic)?$", "", FC$type),
                         region = RG$region[match(FC$id, RG$id)])
}
