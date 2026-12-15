# Software versions

The results of version 2.0.0 were computed, and reproduced in testing, with the versions below (Windows 11, 64-bit).

- R 4.5.2
- Python 3.14.4 with numpy 2.4.6, Pillow 12.2.0 and shapely 2.1.2 (step 04, the hour-of-the-week figure, Figure 1 and the records of the regions and the sampling are written in Python)
- Google Chrome (headless), to render Supplementary Appendix Figure 23 at print size

## R packages used by the code

| Package | Version |
|---|---|
| codetools | 0.2-20 |
| data.table | 1.18.2.1 |
| dodgr | 0.4.3 |
| dplyr | 1.1.4 |
| ggh4x | 0.3.1 |
| ggnewscale | 0.5.2 |
| ggplot2 | 4.0.2 |
| ggrepel | 0.9.8 |
| ggspatial | 1.1.10 |
| igraph | 2.2.1 |
| jsonlite | 2.0.0 |
| magick | 2.9.0 |
| matrixStats | 1.5.0 |
| patchwork | 1.3.2 |
| ragg | 1.5.0 |
| RcppParallel | 5.1.11-1 |
| readxl | 1.4.5 |
| S7 | 0.2.1 |
| scales | 1.4.0 |
| sf | 1.0-24 |
| sfheaders | 0.4.5 |
| stringr | 1.6.0 |
| tibble | 3.3.1 |
| tidyr | 1.3.2 |
| viridisLite | 0.4.3 |

The route searches use dodgr with `heap = "set"`, which finds the exact shortest routes; other heaps of dodgr 0.4.3 can miss some.
