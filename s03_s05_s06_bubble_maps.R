# Slides 3, 5, 6: bubble chart (4 variables) and two maps of Europe, 2024
# Input:  data/raw/owid-energy-data.csv, unece_land_use.csv, global_power_plant_database.csv,
#         ne_50m_admin_0_countries.geojson
# Output: output/s03_bubble_4var.png, output/s05_map_europe_land.png, output/s06_map_europe_generation.png
# Run from the project folder (the one containing data/raw).

# ---- Setup: packages, folders, number formats, colours, theme, save helper ----------------
pkgs <- c("readr", "dplyr", "tidyr", "ggplot2", "scales", "sf", "ggrepel")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)
invisible(lapply(pkgs, library, character.only = TRUE))

data_dir <- c("data/raw", "data/data/raw")
data_dir <- data_dir[dir.exists(data_dir)][1]
if (is.na(data_dir)) stop("Folder data/raw not found. Set the working directory to the folder containing data/raw.")
out_dir <- "output"
dir.create(out_dir, showWarnings = FALSE)

options(scipen = 100)

fmt <- scales::label_number(big.mark = " ", decimal.mark = ".", style_negative = "minus")
num <- function(x, accuracy = 0.1) scales::number(x, accuracy = accuracy, big.mark = " ", decimal.mark = ".")
wrap <- function(x, n) paste(strwrap(x, n), collapse = "\n")

col_nuclear <- "#E07A1F"
col_solar   <- "#E9B400"

theme_set(
  theme_bw(base_size = 14) +
    theme(
      axis.text           = element_text(color = "black"),
      plot.title          = element_text(face = "bold", size = 15),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.subtitle       = element_text(colour = "grey25"),
      plot.caption        = element_text(colour = "grey40", size = 9, hjust = 0),
      panel.grid.minor    = element_blank()
    )
)

save_plot <- function(p, name, height_cm = 15.75, width_cm = 28) {
  ggsave(file.path(out_dir, paste0(name, ".png")), plot = p,
         width = width_cm, height = height_cm, units = "cm", dpi = 300, bg = "white")
}

# ---- Data -----------------------------------------------------------------------------------
year_used <- 2024

land_use <- read_csv(file.path(data_dir, "unece_land_use.csv"), show_col_types = FALSE) |>
  rename(tech = Entity, value = 3) |>
  select(tech, value)
land_nuclear <- land_use$value[land_use$tech == "Nuclear"]
land_ground  <- land_use$value[land_use$tech == "Solar PV, silicon (on-ground)"]

energy <- read_csv(file.path(data_dir, "owid-energy-data.csv"), show_col_types = FALSE)
gppd <- read_csv(file.path(data_dir, "global_power_plant_database.csv"),
                 show_col_types = FALSE, guess_max = 40000)
world <- st_read(file.path(data_dir, "ne_50m_admin_0_countries.geojson"), quiet = TRUE) |>
  st_make_valid()

iso_col <- if ("ISO_A3_EH" %in% names(world)) "ISO_A3_EH" else "ADM0_A3"
eu_iso <- world |> st_drop_geometry() |>
  filter(CONTINENT == "Europe", .data[[iso_col]] != "-99") |> pull(all_of(iso_col))

# ---- Slide 3: bubble chart (nuclear share, CO2 intensity, electricity per person, renewables share)
bub <- energy |>
  filter(year == year_used, iso_code %in% eu_iso, electricity_generation >= 5) |>
  select(country, nuclear_share_elec, carbon_intensity_elec,
         per_capita_electricity, renewables_share_elec) |>
  drop_na()

bub_nuc    <- bub |> filter(nuclear_share_elec >= 25)
bub_other  <- bub |> filter(nuclear_share_elec < 25)
med_nuc    <- median(bub_nuc$carbon_intensity_elec)
med_other  <- median(bub_other$carbon_intensity_elec)

labelled <- c("France", "Sweden", "Finland", "Slovakia", "Czechia", "Belgium",
              "Germany", "Poland", "Norway", "Spain", "Switzerland", "Ukraine")

s03_bubble <- ggplot(bub, aes(nuclear_share_elec, carbon_intensity_elec)) +
  geom_point(aes(size = per_capita_electricity, fill = renewables_share_elec),
             shape = 21, colour = "black", stroke = 0.3, alpha = 0.85) +
  geom_text_repel(data = filter(bub, country %in% labelled), aes(label = country),
                  size = 3.8, colour = "black", min.segment.length = 0,
                  segment.colour = "grey50", max.overlaps = Inf, seed = 1) +
  scale_fill_viridis_c(name = "Renewables share\nof electricity (%)", limits = c(0, 100),
                       option = "D", direction = -1) +
  scale_size_area(name = "Electricity use\nper person (kWh)", max_size = 12,
                  breaks = c(5000, 10000, 25000), labels = fmt) +
  scale_x_continuous(labels = function(x) paste0(x, " %"), breaks = seq(0, 70, 10)) +
  scale_y_continuous(labels = fmt, limits = c(0, NA)) +
  labs(title = "Nuclear share of electricity and carbon intensity in European countries",
       subtitle = sprintf("%d European countries with generation above 5 TWh, %d\nBubble size = electricity use per person, colour = renewables share",
                          nrow(bub), year_used),
       x = "Nuclear share of electricity generation",
       y = "Carbon intensity of electricity (g CO2-eq per kWh)",
       caption = "Source: Our World in Data energy dataset (Ember; Energy Institute Statistical Review of World Energy). Europe as defined by Natural Earth.")

# ---- Map helper: scale bar ---------------------------------------------------------------------
scale_bar <- function(x0, y0, length_km, unit_per_km, crs, n = 2, height_km = 30, size = 3.4) {
  seg <- length_km / n
  box <- function(i) {
    xa <- x0 + (i - 1) * seg * unit_per_km
    xb <- xa + seg * unit_per_km
    yb <- y0 + height_km * unit_per_km
    st_polygon(list(rbind(c(xa, y0), c(xb, y0), c(xb, yb), c(xa, yb), c(xa, y0))))
  }
  boxes <- st_sfc(lapply(seq_len(n), box), crs = crs)
  values <- seg * 0:n
  labs_sf <- st_sf(
    label = format(values, trim = TRUE),
    geometry = st_sfc(lapply(0:n, function(k)
      st_point(c(x0 + k * seg * unit_per_km, y0 - 0.5 * height_km * unit_per_km))), crs = crs)
  )
  pad <- 0.06 * length_km * unit_per_km
  bg <- st_sfc(st_polygon(list(rbind(
    c(x0 - pad, y0 - 2.6 * height_km * unit_per_km),
    c(x0 + length_km * unit_per_km + 3.2 * pad, y0 - 2.6 * height_km * unit_per_km),
    c(x0 + length_km * unit_per_km + 3.2 * pad, y0 + 1.8 * height_km * unit_per_km),
    c(x0 - pad, y0 + 1.8 * height_km * unit_per_km),
    c(x0 - pad, y0 - 2.6 * height_km * unit_per_km)))), crs = crs)
  list(
    geom_sf(data = st_sf(geometry = bg), fill = "white", colour = NA, alpha = 0.85, inherit.aes = FALSE),
    geom_sf(data = st_sf(geometry = boxes[seq(1, n, by = 2)]), fill = "black",
            colour = "black", linewidth = 0.3, inherit.aes = FALSE),
    geom_sf(data = st_sf(geometry = boxes[seq(2, n, by = 2)]), fill = "white",
            colour = "black", linewidth = 0.3, inherit.aes = FALSE),
    geom_sf_text(data = labs_sf, aes(label = label), size = size, vjust = 1, inherit.aes = FALSE),
    geom_sf_text(data = st_sf(label = "km", geometry = st_sfc(st_point(
                   c(x0 + length_km * unit_per_km + 0.6 * seg * unit_per_km, y0 - 0.5 * height_km * unit_per_km)), crs = crs)),
                 aes(label = label), size = size, vjust = 1, inherit.aes = FALSE)
  )
}

# ---- Map base: Europe without Russia, ETRS89 / LAEA Europe (EPSG:3035, equal-area) ------------
crs_laea <- 3035
excluded <- "RUS"
ex <- c(2.55e6, 5.95e6)
ey <- c(1.35e6, 5.45e6)

sf_use_s2(FALSE)
eu_base <- world |>
  filter(ADM0_A3 != "ATA") |>
  st_buffer(0) |> st_make_valid() |>
  st_crop(xmin = -25, xmax = 45, ymin = 33, ymax = 72) |>
  mutate(iso = .data[[iso_col]],
         group = case_when(iso == excluded ~ "excluded",
                           CONTINENT == "Europe" ~ "europe",
                           TRUE ~ "outside")) |>
  st_transform(crs_laea)
eu_base <- st_intersection(eu_base, st_as_sfc(st_bbox(
  c(xmin = ex[1], xmax = ex[2], ymin = ey[1], ymax = ey[2]), crs = st_crs(crs_laea))))
sf_use_s2(TRUE)

# ---- Country totals 2024; land needed for the nuclear output (nuclear vs ground-mounted PV) ----
eu_data <- energy |>
  filter(year == year_used, iso_code %in% setdiff(eu_iso, excluded)) |>
  select(iso_code, country, electricity_generation, nuclear_electricity)

nuc_twh <- sum(eu_data$nuclear_electricity, na.rm = TRUE)
n_nuc_countries <- sum(eu_data$nuclear_electricity > 0, na.rm = TRUE)

mwh <- nuc_twh * 1e6
a_nuc <- land_nuclear * mwh / 1e6
a_gnd <- land_ground * mwh / 1e6
r_gnd <- a_gnd / a_nuc

# Nuclear plants (WRI) located in European countries that generated nuclear power in 2024
nuc_eu <- gppd |>
  filter(primary_fuel == "Nuclear", country != excluded,
         longitude > -25, longitude < 45, latitude > 33, latitude < 72) |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
  st_transform(crs_laea)
nuc_eu <- nuc_eu[lengths(st_intersects(nuc_eu, st_union(filter(eu_base, group == "europe")))) > 0, ]
nuclear_countries <- eu_data$iso_code[eu_data$nuclear_electricity > 0 & !is.na(eu_data$nuclear_electricity)]
nuc_eu <- nuc_eu[nuc_eu$country %in% nuclear_countries, ]
n_plants <- nrow(nuc_eu)
n_plant_countries <- n_distinct(nuc_eu$country)

# ---- Slide 5: map of nuclear plants + Czechia comparison box ------------------------------------
background <- function() list(
  geom_sf(data = filter(eu_base, group == "outside"), fill = "grey96", colour = "white", linewidth = 0.15),
  geom_sf(data = filter(eu_base, group == "excluded"), fill = "white", colour = "grey70",
          linewidth = 0.25, linetype = "dashed")
)

leg_w <- 2.4e6
x_l <- ex[2] + 0.12e6
rect <- function(x0, x1, y0, y1)
  st_sfc(st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0)))), crs = crs_laea)
square <- function(xc, yc, side_km)
  rect(xc - side_km * 500, xc + side_km * 500, yc - side_km * 500, yc + side_km * 500)

cz <- eu_base |> filter(iso == "CZE") |> st_union()
cz_area <- as.numeric(st_area(cz)) / 1e6
bb <- st_bbox(cz)
cz_h <- bb["ymax"] - bb["ymin"]
y_top <- ey[2] - 1.05e6
k_zoom <- 2.4
cx <- x_l + leg_w / 2
cy <- y_top - 0.30e6 - k_zoom * cz_h / 2
ctr0 <- c((bb["xmin"] + bb["xmax"]) / 2, (bb["ymin"] + bb["ymax"]) / 2)
cz_shifted <- st_sfc((st_geometry(cz)[[1]] - ctr0) * k_zoom + c(cx, cy), crs = crs_laea)
side_g <- sqrt(a_gnd)
side_n <- sqrt(a_nuc)
sq_geom <- st_sf(fill = c(col_solar, col_nuclear),
                 geometry = c(square(cx - 0.25e6, cy, side_g * k_zoom),
                              square(cx + 0.35e6, cy, side_n * k_zoom)))
y_t1 <- cy - k_zoom * cz_h / 2 - 0.55e6
y_t2 <- y_t1 - 0.42e6
y_bot <- y_t2 - 0.30e6
sw <- st_sf(fill = c(col_solar, col_nuclear),
            geometry = c(square(x_l + 0.17e6, y_t1, 45), square(x_l + 0.17e6, y_t2, 45)))
sq_txt <- st_sf(lab = c(sprintf("Ground-mounted solar PV\n%s km2 (%.0f %% of Czechia)",
                                prettyNum(signif(a_gnd, 3), big.mark = " "), a_gnd / cz_area * 100),
                        sprintf("Nuclear\n%s km2 (%.1f %% of Czechia)",
                                prettyNum(signif(a_nuc, 3), big.mark = " "), a_nuc / cz_area * 100)),
                geometry = st_sfc(st_point(c(x_l + 0.30e6, y_t1)), st_point(c(x_l + 0.30e6, y_t2)), crs = crs_laea))
sq_tit <- st_sf(lab = c(sprintf("Same %.0f TWh, land needed", nuc_twh),
                        sprintf("Czechia (%s km2),\nenlarged %.1fx with the squares",
                                prettyNum(round(cz_area, -2), big.mark = " "), k_zoom)),
                geometry = st_sfc(st_point(c(x_l + 0.12e6, y_top - 0.10e6)),
                                  st_point(c(x_l + 0.12e6, cy - k_zoom * cz_h / 2 - 0.08e6)), crs = crs_laea))

s05_map <- ggplot() +
  background() +
  geom_sf(data = filter(eu_base, group == "europe"), fill = "grey88", colour = "white", linewidth = 0.15) +
  geom_sf(data = nuc_eu, aes(size = capacity_mw), shape = 21, fill = col_nuclear,
          colour = "black", stroke = 0.3, alpha = 0.85) +
  geom_sf(data = st_sf(geometry = rect(ex[1], ex[2], ey[1], ey[2])), fill = NA, colour = "grey50", linewidth = 0.4) +
  geom_sf(data = st_sf(geometry = rect(x_l, x_l + leg_w, y_bot, y_top)), fill = NA, colour = "grey50", linewidth = 0.4) +
  geom_sf(data = st_sf(geometry = cz_shifted), fill = "grey92", colour = "grey40", linewidth = 0.4) +
  geom_sf(data = sq_geom, aes(fill = I(fill)), colour = "grey20", linewidth = 0.3) +
  geom_sf(data = sw, aes(fill = I(fill)), colour = "grey20", linewidth = 0.3) +
  geom_sf_text(data = sq_txt, aes(label = lab), hjust = 0, size = 3.1, lineheight = 0.95) +
  geom_sf_text(data = filter(sq_tit, row_number() == 1), aes(label = lab), hjust = 0, vjust = 1, fontface = "bold", size = 3.6) +
  geom_sf_text(data = filter(sq_tit, row_number() == 2), aes(label = lab), hjust = 0, vjust = 1, size = 3.1, lineheight = 0.95) +
  scale_bar(x0 = ex[1] + 0.12e6, y0 = ey[1] + 0.15e6, length_km = 1000, unit_per_km = 1000,
            crs = crs_laea, n = 2, height_km = 40) +
  scale_size_area(max_size = 6, breaks = c(1000, 3000, 5000), labels = fmt, name = "Plant capacity (MW)") +
  coord_sf(crs = crs_laea, xlim = c(ex[1] - 0.02e6, x_l + leg_w + 0.02e6), ylim = ey + c(-0.02e6, 0.02e6),
           expand = FALSE, datum = NA) +
  # Land-use source: OWID dataset based on UNECE (2022); OWID files it under the year 2021.
  labs(x = NULL, y = NULL,
       title = wrap("Nuclear power plants in Europe and land needed for their output: nuclear vs ground-mounted solar PV", 56),
       subtitle = wrap(sprintf("%d plants in %d countries, nuclear output %.0f TWh/year (%d); comparison box enlarged",
                               n_plants, n_plant_countries, nuc_twh, year_used), 62),
       caption = wrap(sprintf("Europe without Russia (excluded, dashed outline). Sources: Our World in Data / Ember (nuclear output %d, %d countries); WRI Global Power Plant Database v1.3 (plant location, nameplate capacity; some plants of OWID countries may be missing, and single closed units in countries that still operate reactors, e.g. Belgium, may still be shown); life-cycle land use: Our World in Data, based on UNECE (2022); Natural Earth. Projection: ETRS89 / LAEA Europe (EPSG:3035), equal-area.",
                              year_used, n_nuc_countries), 105)) +
  theme(legend.position = c((x_l - (ex[1] - 0.02e6)) / (x_l + leg_w - ex[1] + 0.04e6) + 0.005, 0.995),
        legend.justification = c(0, 1), legend.direction = "vertical", legend.box.just = "left",
        legend.title = element_text(size = 11, face = "bold"), legend.text = element_text(size = 10),
        panel.grid = element_blank(), panel.border = element_blank(),
        axis.text = element_blank(), axis.ticks = element_blank())

# ---- Slide 6: total electricity generation by country (classed choropleth) ----------------------
breaks_gen <- c(0, 10, 25, 50, 100, 200, 400, Inf)
classes <- c("below 10", "10 to 25", "25 to 50", "50 to 100", "100 to 200", "200 to 400", "above 400")

gen_map <- eu_base |>
  filter(group == "europe") |>
  left_join(select(eu_data, iso_code, electricity_generation), by = c("iso" = "iso_code")) |>
  mutate(class = cut(electricity_generation, breaks = breaks_gen, labels = classes,
                     include.lowest = TRUE, right = FALSE),
         class = factor(if_else(is.na(class), "no data", as.character(class)),
                        levels = c(classes, "no data")))

top3 <- eu_data |> arrange(desc(electricity_generation)) |> slice_head(n = 3)
gen_total <- sum(eu_data$electricity_generation, na.rm = TRUE)
top3_share <- sum(top3$electricity_generation) / gen_total * 100
n_gen <- sum(!is.na(eu_data$electricity_generation))

s06_map <- ggplot() +
  background() +
  geom_sf(data = gen_map, aes(fill = class), colour = "white", linewidth = 0.15) +
  scale_bar(x0 = ex[1] + 0.12e6, y0 = ey[1] + 0.15e6, length_km = 1000, unit_per_km = 1000,
            crs = crs_laea, n = 2, height_km = 40) +
  scale_fill_manual(values = c(scales::brewer_pal(palette = "YlGnBu")(7), "grey80"),
                    name = "Electricity generation\n(TWh per year)", drop = FALSE) +
  coord_sf(crs = crs_laea, xlim = ex, ylim = ey, expand = FALSE, datum = NA) +
  labs(title = "Total electricity generation by country in Europe",
       subtitle = wrap(sprintf("Annual generation in %d, %d countries, Russia excluded; total %s TWh",
                               year_used, n_gen, prettyNum(round(gen_total), big.mark = "\u00a0")), 66),
       x = NULL, y = NULL,
       caption = wrap(sprintf("Totals per country, not per person, so large countries rank high. Sources: Our World in Data energy dataset (Ember; Energy Institute), %d; Natural Earth. Projection: ETRS89 / LAEA Europe (EPSG:3035), equal-area; the scale bar is exact at the projection centre only.", year_used), 95)) +
  theme(panel.border = element_rect(colour = "grey50"), panel.grid = element_blank(),
        axis.text = element_blank(), axis.ticks = element_blank(),
        legend.position = "right")

# ---- Save ----------------------------------------------------------------------------------------
save_plot(s03_bubble, "s03_bubble_4var")
save_plot(s05_map, "s05_map_europe_land", height_cm = 18, width_cm = 19.5)
save_plot(s06_map, "s06_map_europe_generation", height_cm = 16.5, width_cm = 17.8)

cat("Done. Figures saved in", normalizePath(out_dir), "\n")
