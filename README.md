# The Pro-Nuclear Backbone (VIAN 2026/27, Topic 3, Group A)

Code and data behind the charts and maps in the presentation.

## Files

| File | Produces |
|---|---|
| `download_data.py` | all raw datasets in `data/raw` |
| `s03_s05_s06_bubble_maps.R` | `output/s03_bubble_4var.png`, `output/s05_map_europe_land.png`, `output/s06_map_europe_generation.png` |
| `s04_radar_6var.R` | `output/s04_radar_6var.png`, `output/s04_radar_6var.csv` |
| `s08_capacity_factor_usa.R` | `output/s08_capacity_factor_usa.png`, `output/s08_capacity_factor_usa.csv` |

Slides 2 and 7 show figures taken directly from UNECE (2022) and IEA & NEA (2020); they have no code.

## How to run

1. Set the working directory to this folder.
2. Optional: `python download_data.py` downloads the data again (a copy downloaded on 1 December 2026 is already in `data/raw`).
3. Run the R scripts; each one creates the `output` folder if needed and installs missing R packages.

## Data

| File | Source | Licence |
|---|---|---|
| `owid-energy-data.csv` | Our World in Data, energy dataset (Ember, Energy Institute) | CC BY 4.0 |
| `unece_*.csv` | Our World in Data, environmental impacts of energy sources (based on UNECE 2022) | CC BY 4.0 |
| `deaths_per_twh.csv` | Our World in Data, death rates from energy production (not plotted) | CC BY 4.0 |
| `global_power_plant_database.csv` | World Resources Institute, Global Power Plant Database v1.3.0 | CC BY 4.0 |
| `ne_50m_admin_0_countries.geojson` | Natural Earth, Admin 0 countries 1:50m | public domain |
