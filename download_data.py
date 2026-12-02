# Downloads all raw datasets into data/raw (run once, from the project folder).
# Licences: Our World in Data and WRI = CC BY 4.0, Natural Earth = public domain.
import pathlib
import urllib.request

raw = pathlib.Path("data/raw")
raw.mkdir(parents=True, exist_ok=True)


def get(url, name):
    # OWID may refuse requests without a User-Agent header
    req = urllib.request.Request(url, headers={"User-Agent": "Our World In Data data fetch/1.0"})
    (raw / name).write_bytes(urllib.request.urlopen(req).read())
    print("ok", name)


OWID = "https://ourworldindata.org/grapher/"
CSV = ".csv?v=1&csvType=full&useColumnShortNames=false"

# [1] OWID energy dataset (Ember + Energy Institute): one row per country and year;
#     electricity mix shares, CO2 intensity (g CO2-eq/kWh), generation in TWh. Slides 3, 4, 5, 6.
get("https://raw.githubusercontent.com/owid/energy-data/master/owid-energy-data.csv", "owid-energy-data.csv")

# [2] Environmental impacts of electricity sources (OWID, based on UNECE 2022), one file per metric;
#     one row per technology. Only unece_land_use.csv is used (slide 5).
for metric in ["ghg_emissions", "land_use", "water_use", "freshwater_eutrophication"]:
    get(OWID + "impacts-of-energy-sources" + CSV + f"&impact_metric={metric}&sub_metric=na", f"unece_{metric}.csv")
get(OWID + "impacts-of-energy-sources" + CSV + "&impact_metric=metal_mineral_use&sub_metric=total", "unece_metal_mineral_use.csv")

# [3] Death rates per TWh (OWID, based on Markandya & Wilkinson 2007 and Sovacool et al. 2016). Not plotted.
get(OWID + "death-rates-from-energy-production-per-twh" + CSV, "deaths_per_twh.csv")

# [4] WRI Global Power Plant Database v1.3: plants with coordinates, capacity (MW)
#     and reported generation 2013-2019 (US only for 2019). Slides 5, 8.
get("https://raw.githubusercontent.com/wri/global-power-plant-database/master/output_database/global_power_plant_database.csv",
    "global_power_plant_database.csv")

# [5] Natural Earth 1:50m country borders. Slides 5, 6.
get("https://raw.githubusercontent.com/nvkelso/natural-earth-vector/master/geojson/ne_50m_admin_0_countries.geojson",
    "ne_50m_admin_0_countries.geojson")
