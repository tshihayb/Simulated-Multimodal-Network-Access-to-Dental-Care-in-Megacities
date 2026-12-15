# Agreement with Google Maps (Supplementary Appendix Table 1)

These scripts are the record of how the modelled distances were compared with Google Maps for Supplementary Appendix Table 1: the
rows of the uniform sample (car and walk, home to the dental facility and back, home to the nearest bus stop or metro station entrance)
and the rows of all facility pairs and transfer walks (the facilities' drives to and from their nearest bus stop and metro entrance, the
walks from those places to the facility, and every transfer walk between stops and stations).

**They cannot reproduce the table from the deposited files alone.** The comparison needs Google Maps' answers for each request, and
Google's terms do not allow those answers to be shared, so they are not deposited. A reader can ask Google Maps again with the
scripts below; Google Maps changes over time, so new answers will not give exactly the article's numbers.

## Files

| Script | What it does | Run time |
|---|---|---|
| `01_make_request_sheets.R` | Writes the request sheets for Google Maps from the deposited requests: `google_sheet_homes_walks_transfers.csv` (8,168 requests) and `google_sheet_clinic_drives.csv` (3,064) in the output folder, `validation/`. These are the sheets Google Maps was given, point for point. | seconds |
| `02_ask_google_maps.gs` | Google Apps Script, run inside a Google Sheet holding one request sheet (tab named `check`): asks Google Maps for each request (driving or walking, with alternative routes) and writes the answer beside it. Instructions are in the script's header. | about 1 hour per 5,000 requests |
| `03_compare_with_google.R` | Joins Google Maps' answers to the model's distances and computes the table's measures for every kind of trip: the median ratio (model / Google Maps' shortest route), the 95% limits of agreement (2.5th and 97.5th percentiles), the shares within 10% and 20%, Lin's concordance correlation and the median Google Maps distance. | under a minute |

Run from the repository's top folder, in this order: `Rscript Code/records/validation/01_make_request_sheets.R`; then the Apps Script
for each sheet (a Google Workspace account may ask for 10,000 directions a day, a personal account 1,000; the script waits for the limit
to reset by itself); download each finished sheet as `.xlsx` into the folder named by the environment variable `CDOE_GOOGLE_ANSWERS`
(default `Data/google_answers`); then `Rscript Code/records/validation/03_compare_with_google.R`.

## Deposited inputs (repo/Data/validation/)

| File | What |
|---|---|
| `google_check_requests.csv` | The requests of the 1,000 uniform-sample homes (drive there, drive back, walk, and the first leg to the nearest stop or entrance), the facilities' last walks from their nearest stop and metro entrance on foot, every transfer walk, and 9 homes with no walk on the walking network; for each: the kind of trip, the home, the facility and its sector, the stop or entrance, the two points (degrees) and the model's distance in metres. |
| `google_check_clinic_drives.csv` | Each facility's drives to and from its nearest bus stop and its nearest metro entrance (4 x 766), with the points and the model's distance. |
| `google_check_walks_final.csv` | The walks measured again on the final walking network, which gained two corner crossings after the requests were made. Each request keeps the two ends Google Maps was asked about. `model_m_first` is the distance in `google_check_requests.csv`; `model_m_final` replaces it (108 walks are shorter; nothing else changes). |

How the requests were drawn: 1,000 of the uniform sample's homes that have a walk and a drive to every facility, at random, 125 for each
pairing of the nearest, median, farthest or a random facility (by the drive) with the private or public sector. Each home asks for the
drive there, the drive back and the walk, all to the same facility, and for its first leg: half drive to the bus stop nearest by the
drive and walk to the metro entrance nearest on foot, the other half the reverse. Google Maps was given the model's own points: where
the home and the facility join the road (drives) or the pavement (walks), the stop's drop-off point (drives) or kerb place (walks), and
the entrance. The model's distances were measured on the deposited networks (`data_record/networks/`); the transfer walks are those the
transit network uses.

## Not deposited, and what that leaves out

- **Google Maps' answers** (the downloaded sheets). Without them `03_compare_with_google.R` stops at its first step.
- **The population-weighted sample's rows** of the table. That sample is not deposited.
- **The bus and metro segment rows** of the table (each bus ride from a stop to the next against Google Maps' line of the route, and
  each metro ride between neighbouring stations). They were compared with answers saved from Google Maps and the operator's journey
  planner, which cannot be shared either; their scripts are not in this folder.
- **The table's assembly.** The appendix's table was laid out from the comparison's rows and summary (written by
  `03_compare_with_google.R`) together with the rows above; the script that laid it out is not included, because it also reads the
  population-weighted sample's results.
- The table counts a ratio of exactly 1.1 or 0.9 (1.2 or 0.8) as within 10% (20%). The script tests the unrounded ratio, so an exact
  tie can be left out and a count can be one lower than the table's; no printed percentage changes.
