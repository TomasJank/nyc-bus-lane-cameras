# Do bus lane cameras speed up NYC buses?

Final project for STAT GR5702 (Exploratory Data Analysis and Visualization), Columbia University, Fall 2026. Tomas Jankauskas.

In March 2025 the MTA said buses with cameras move 5% faster in bus lanes. This project uses the MTA's and NYC DOT's own open data to check that claim. It compares each camera route's speed in the year before and the year after cameras arrived with routes that did not get cameras over the same months, at the route level and on segments inside bus lanes. It also looks at what the cameras actually catch.

Short answer: I could not find the speed-up in the open data. Whole routes changed +0.6% relative to comparison routes. Bus-lane segments changed −0.5% (26 segments on 10 routes). 76% of camera detections are double parking or blocked bus stops rather than bus lanes, and 44% never become a ticket. See `report.html` for the full write-up.

## Data

| Dataset | ID |
|---|---|
| [MTA Bus Automated Camera Enforcement Violations](https://data.ny.gov/d/kh8p-hcbm) | `kh8p-hcbm` |
| [MTA Bus Automated Camera Enforced Routes](https://data.ny.gov/d/ki2b-sg5y) | `ki2b-sg5y` |
| [MTA Bus Speeds](https://data.ny.gov/d/cudb-vcni) | `cudb-vcni` |
| [MTA Bus Route Segment Speeds: 2023-2024](https://data.ny.gov/d/58t6-89vi) | `58t6-89vi` |
| [MTA Bus Route Segment Speeds: Beginning 2025](https://data.ny.gov/d/kufs-yh3x) | `kufs-yh3x` |
| [MTA Central Business District Bus Speeds](https://data.ny.gov/d/r6db-kkzj) | `r6db-kkzj` |
| [NYC DOT Bus Lanes - Local Streets](https://data.cityofnewyork.us/d/ycrg-ses3) | `ycrg-ses3` |

The data is pulled through the Socrata API and aggregated on the server, so no file in `data/` is larger than 10 MB. The vehicle ID in the violations data is a hashed plate and is used only for counting.

## How to run

R 4.6 with tidyverse, sf, httr2, ragg, scales and rmarkdown. From this folder:

```
Rscript R/01_fetch.R            # pulls everything into data/ (20-30 min; skips files that exist)
Rscript R/02_route_speeds.R     # Q1: whole routes
Rscript R/03_segment_lanes.R    # classifies segments by bus lane coverage (about 4 min)
Rscript R/04_segment_speeds.R   # Q2: bus-lane segments
Rscript R/05_violations.R       # Q3: what the cameras catch
Rscript R/06_learning.R         # Q4: do detections fall over time
Rscript R/07_talk_figures.R     # the three presentation figures
Rscript -e 'rmarkdown::render("report.Rmd")'
```

Delete `data/` to pull fresh data. The pipeline was last run end to end from an empty `data/` on December 13, 2026.

## Files

```
R/                  numbered scripts, run in order; 00_common.R holds shared helpers
data/               raw aggregates from the API and result tables (q1_* ... q4_*)
figs/               analysis figures, one set per question
figs/talk/          the three presentation figures
slides/             slides.html and slides.pdf (6 slides, 5-minute talk)
report.Rmd/.html    the write-up
```

## AI use

Claude (Anthropic) was used throughout this project: brainstorming the topic, designing and writing the R code that pulls and analyzes the data, and drafting the graphs, slides, write-up and speaker notes. I reviewed the methods and results and am responsible for everything presented.
