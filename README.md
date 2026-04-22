# San Francisco Urban Forest — Data Visualisation

**Course:** Data Analytics with R · ESADE MIBA 2026  
**Group:** 13  
**Members:** Brice Da Costa, Baran Erdogan, Mats Hoffmann, Maria Angelica Mora Zamora, Hiroaki Nakano  
**Date:** March 2026

---

## Overview

A data portrait of San Francisco's urban canopy built on the SF Open Data street tree inventory. The project explores where trees concentrate, which species dominate, how biodiversity varies across neighbourhoods, and how municipal planting has evolved over five decades.

| Stat | Value |
|---|---|
| Trees in dataset | 190,300 |
| Unique species | 561 |
| Years covered | 1968 – 2020 |

The output is a single-page interactive infographic (`infographic_interactive.html`) with four panels — each clickable for a full-screen focus view with keyboard navigation.

---

## Project Structure

```
├── sf_trees_final.R                          Main analysis and plot generation script
├── infographic_interactive.html              Final interactive infographic (open in browser)
├── infographic.html                          Static fallback version
├── 09_sf_trees.RData                         Raw SF Open Data tree inventory
├── 09_sf_trees_dd.RData                      Data dictionary
├── Analysis_Neighborhoods_20260305.geojson   SF neighbourhood boundaries
├── Census_2020__Tracts_for_San_Francisco_20260311.geojson  Census tract boundaries
├── plots/
│   ├── plot_density.html                     Interactive 3D density map (Mapbox)
│   ├── plot_density_general.png              Static overview density map
│   ├── plot_density_zoomed.png               Zoomed static density map
│   ├── plot_diversity.png                    Shannon index choropleth
│   ├── plot_species.png                      Top 6 species small multiples
│   ├── plot_timeline.png                     Trees planted per year (plain)
│   ├── plot_timeline_annotated.png           Timeline with event annotations
│   └── plot_timeline_longer_annotated.png    Wide annotated timeline (infographic use)
└── data/
    └── roads/                                U.S. Census TIGER/Line road network (SF)
```

---

## The Four Visualisations

### 1. Where Trees Concentrate — 3D Density Map
A Mapbox-powered interactive map (`mapdeck`) extruding 250 m² grid cells to heights proportional to tree count. Road network overlaid as a faint skeleton for spatial context. Pitched at 50° with neighbourhood labels.

### 2. Species Diversity by Neighbourhood — Shannon Index Choropleth
Shannon diversity index (H) computed per census tract and mapped on a white-to-green gradient. Residential areas (Mission, Bernal Heights) rank highest; industrial zones (SoMa) and underinvested districts (Bayview Hunters Point) rank lowest.

### 3. Six Most Common Species — Small Multiples
Dot maps for the top 6 species (London Plane, Swamp Myrtle, Cherry Plum, Victorian Box, Indian Laurel Fig, NZ Xmas Tree) laid out in a 3×2 facet grid. Each panel shows the full city footprint so spatial clustering patterns are directly comparable.

### 4. Trees Planted Per Year, 1968–2020 — Timeline
Area + line chart showing annual planting volumes. Planting accelerated through the 1990s, peaked in 1998 and again in 2008 (~4,400 trees), then dropped sharply post-2018 — likely a data-entry lag rather than a policy reversal.

---

## How to Run

**Requirements:** R ≥ 4.2, RStudio recommended

**Install packages:**
```r
install.packages(c(
  "tidyverse", "sf", "lubridate", "scales",
  "mapdeck", "htmlwidgets"
))
```

**Run the analysis:**
```r
# Open Dataviz_Group_13_SF_TREES.Rproj in RStudio, then:
source("sf_trees_final.R")
```

All plots are saved to `plots/`. Open `infographic_interactive.html` in a browser to view the final dashboard.

> **Note:** The 3D density map requires a Mapbox token (`mapdeck`). The token is set inside `sf_trees_final.R` — replace it with your own if it expires.

---

## Tech Stack

| Category | Tools |
|---|---|
| Language | R ≥ 4.2 |
| Data wrangling | tidyverse (dplyr, tidyr, stringr, forcats) |
| Spatial analysis | sf, Census TIGER/Line roads |
| Visualisation | ggplot2, mapdeck (Mapbox 3D), htmlwidgets |
| Date handling | lubridate |
| Infographic | HTML + CSS + vanilla JS |

---

## Data Sources

- **SF Open Data** — Street tree inventory (190k+ records)
- **U.S. Census TIGER/Line 2017** — SF road network
- **SF Open Data** — Census 2020 tract boundaries
- **ESADE course materials** — Neighbourhood boundary GeoJSON
