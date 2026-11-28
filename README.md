# The geography of PNRR: regional discrepancies and the deficit in healthcare funding

How are the funds of Italy's National Recovery and Resilience Plan (PNRR) distributed across provinces and macro-regions, and how does the distribution relate to local economic conditions?

Final project for the course *Data, Information and Society* (Ca' Foscari International College, 2024). The written article is in [`Article-The geography of PNRR.pdf`](Article-The%20geography%20of%20PNRR.pdf).

## Summary

- The analysis uses project-level PNRR data, which I aggregate to provinces and NUTS-1 areas and break down by mission and component.
- Projects tagged "*Region* – all provinces" (about 32% of total funding) are allocated across that region's provinces. Projects of national scope are excluded from the provincial analysis.
- **Findings:** the South has the highest per-capita funding, and the North-East the lowest, about 36% below the North-West. At the provincial level, funding is only weakly correlated with GDP per capita and unemployment. In the South and the Islands, sustainable-mobility infrastructure accounts for over half of all funding. Healthcare funding is comparatively low.

## Repository structure

```
├── Article-The geography of PNRR.pdf
├── code/
│   ├── per missioni e componeneti 1.R   # main analysis: missions, components, per-capita funding
│   ├── map.R                            # choropleth maps by province/region
│   ├── innovation index.R               # correlation with the Regional Innovation Scoreboard
│   └── Script 1-old-patents etc.R       # earlier exploratory script (patents)
├── data/
│   ├── merged dataset right encoding.csv.gz   # PNRR project-level data (gzipped)
│   ├── merged dataset Sardegna fixed.csv.gz   # same, with Sardinian provinces harmonised
│   ├── *.shp / *.dbf / *.shx / *.prj          # ISTAT administrative boundaries (2021)
│   └── ...                                    # GDP, unemployment, population, health, patents
├── plots/                                     # figures, incl. an interactive HTML map
└── DIS 2 final project.Rproj
```

> The two project-level datasets (about 185 MB each as CSV) are stored gzip-compressed to stay under GitHub's file size limit. `read.csv()` reads `.csv.gz` files directly, so nothing needs to be unzipped by hand.

## Data sources

- PNRR projects: open data published by the Italian government ([Italia Domani](https://www.italiadomani.gov.it/))
- Population, employment and administrative boundaries: [ISTAT](https://www.istat.it/)
- Innovation index: European Commission, Regional Innovation Scoreboard
- Patents, GDP and value added per capita by province

## Reproducing the analysis

1. Open `DIS 2 final project.Rproj` in RStudio (paths use `here()`).
2. Install the packages:
   ```r
   install.packages(c("here", "tidyverse", "data.table", "plotly", "DT", "gghighlight",
                      "sf", "ggmap", "viridis", "classInt", "ggrepel", "shadowtext",
                      "readxl", "scales", "ggcharts", "devtools"))
   devtools::install_github("yutannihilation/ggsflabel")
   ```
3. Run `code/per missioni e componeneti 1.R`, then `code/map.R`.

## Author

Riccardo Gilioli
