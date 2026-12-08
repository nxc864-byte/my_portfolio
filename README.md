# Analyzing Global Volcanic Hazards Data (1500–2026)

This project examines global historical volcanic eruptions (1500–2026) to explore relationships between Volcanic Explosivity Index (VEI), volcano morphology, spatial distribution, and human fatalities. Using data from the NOAA NCEI Significant Volcanic Eruptions Database, along with global boundary datasets, it cleans raw eruption records and produces exploratory and spatial visualizations.

## Data sources

### `data/raw/volcano.tsv`

- **Name and Location:** `data/raw/volcano.tsv`
- **Title of the dataset:** NOAA NCEI Significant Volcanic Eruptions Database
- **Source:** <https://www.ncei.noaa.gov/products/natural-hazards/tsunamis-earthquakes-volcanoes/volcanoes>
- **Date of access:** September 2026

### Spatial boundary data (accessed via `rnaturalearth` and `maps::map_data("world")`)

- **Name and Location:** Loaded in `scripts/03_content/spatial_data_visualization.R` via `rnaturalearth` and in `scripts/03_content/exploratory_data_visualization.R` via `maps::map_data("world")`
- **Title of the dataset:** Natural Earth Country Boundaries (via `rnaturalearth`) and `maps` World Map Database
- **Source:** <https://www.naturalearthdata.com/> and <https://cran.r-project.org/package=maps>
- **Date of access:** November 2026

## Repository structure and contents

- `data`: Contains raw and processed datasets:
  - `data/raw/volcano.tsv`: Raw eruption records from NOAA NCEI
  - `data/processed/clean_volcanoes.rds`: Cleaned dataset for historical eruptions with valid coordinates
  
- `scripts`: Contains all R scripts
  - `scripts/01_processing/data_processing.R`: This file reads `data/raw/volcano.tsv`, standardizes volcano types, imputes missing VEI values to zero, adds vei_category and decade, filters to year >= 1500, and exports `data/processed/clean_volcanoes.rds`
  - `scripts/03_content/exploratory_data_visualization.R`: This file reads `data/processed/clean_volcanoes.rds` and `maps::map_data("world")`, creates exploratory and spatial plots, and exports `results/img/plot1_vei_vs_fatalities.png`, `results/img/plot2_volcano_type_deaths.png`, and `results/img/plot3_spatial_impact_map.png`
  - `scripts/03_content/spatial_data_visualization.R`: This file reads `data/processed/clean_volcanoes.rds` and `rnaturalearth` boundary data, creates multi-panel visualizations, and exports `results/img/vei_and_morphology_fatalities.png` and `results/img/spatial_eruptions_by_vei.png`
  
- `results`: Contains all outputs
  - `results/img/plot1_vei_vs_fatalities.png`: Log-scale boxplot and jitter plot of fatalities by VEI category for eruptions with nonzero deaths, exported by `scripts/03_content/exploratory_data_visualization.R`
  - `results/img/plot2_volcano_type_deaths.png`: Horizontal bar chart of total cumulative fatalities by volcano type, exported by `scripts/03_content/exploratory_data_visualization.R`
  - `results/img/plot3_spatial_impact_map.png`: Global map of major eruptions, scaled by fatalities and colored by volcano type, exported by `scripts/03_content/exploratory_data_visualization.R`
  - `results/img/vei_and_morphology_fatalities.png`: Multi-panel plot of VEI, volcano morphology, and fatalities, exported by `scripts/03_content/spatial_data_visualization.R`
  - `results/img/spatial_eruptions_by_vei.png`: Spatial multipanel map of eruptions by VEI using `rnaturalearth` boundaries, exported by `scripts/03_content/spatial_data_visualization.R`


## Final report

- **Report source and rendered output:** [Final Report (PDF)](final_report.pdf) (`final_report.qmd` in the repository root)

```text
my_portfolio/
├── data/
│   ├── raw/
│   │   └── volcano.tsv
│   └── processed/
│       └── clean_volcanoes.rds
├── results/
│   └── img/
│       ├── plot1_vei_vs_fatalities.png
│       ├── plot2_volcano_type_deaths.png
│       ├── plot3_spatial_impact_map.png
│       ├── vei_and_morphology_fatalities.png
│       └── spatial_eruptions_by_vei.png
├── scripts/
│   ├── 01_processing/
│   │   └── data_processing.R
│   └── 03_content/
│       ├── exploratory_data_visualization.R
│       └── spatial_data_visualization.R
├── .gitignore
├── .Rhistory
├── final_report.pdf
├── final_report.qmd
├── my_portfolio.Rproj
└── README.md
```