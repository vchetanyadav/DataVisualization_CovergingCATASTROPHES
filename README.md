# DataVisualization_CovergingCATASTROPHES
Interactive data story on Australia's worst marine kill: how three environmental triggers converged in the 2025 SA algal bloom. Built in R with plotly &amp; leaflet.
# Converging Catastrophes

**The making of Australia's worst marine kill**

An interactive data story on the 2025 South Australian Karenia algal bloom,
the largest marine wildlife mortality event in Australia's recorded history.
Five multivariate R charts combining government water testing, citizen-science
mortality records, river flow data, and satellite sea-surface temperature reveal
how three slow-moving environmental triggers converged in 2025 — and why the
same conditions are loading again in early 2026.

**[View the published article →]( https://rpubs.com/chetan009/1440958)**

## Built with
- R (tidyverse, lubridate, sf)
- plotly & leaflet for interactive charts
- arcgislayers, rerddap, bomWater for data fetching
- RMarkdown → RPubs for publishing

## Data sources
1. Government of South Australia — Harmful Algal Bloom monitoring
2. iNaturalist — SA Marine Mortality Events 2025–2026 (117,366 observations)
3. Bureau of Meteorology — River Murray flow at Lock 10 Wentworth
4. NOAA — Optimum Interpolation SST v2.1

## Files
- `Assignment3.R` — data pipeline and chart building
- `assignment3.Rmd` — narrative article with embedded charts
- `data/` — cached RDS files for reproducibility
