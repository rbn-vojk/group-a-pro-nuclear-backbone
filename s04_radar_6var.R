# Slide 4: 6-variable radar chart (small multiples), 8 European countries, 2024
# Input:  data/raw/owid-energy-data.csv (Our World in Data, Ember + Energy Institute, CC BY 4.0)
# Output: output/s04_radar_6var.png, output/s04_radar_6var.csv
# Run from the project folder (the one containing data/raw).

# ---- Setup -----------------------------------------------------------------------------

pkgs <- c("dplyr", "tidyr", "ggplot2", "scales")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)
invisible(lapply(pkgs, library, character.only = TRUE))

data_dir <- c("data/raw", "data/data/raw")
data_dir <- data_dir[dir.exists(data_dir)][1]
if (is.na(data_dir)) stop("Folder data/raw not found. Set the working directory to the folder containing data/raw.")
out_dir <- "output"
dir.create(out_dir, showWarnings = FALSE)

options(scipen = 100)

# 32 x 19 cm = 16:9 slide minus a small margin
sirka_cm <- 32
vyska_cm <- 19

uloz_graf <- function(graf, nazev, vyska = vyska_cm, sirka = sirka_cm) {
  ggsave(file.path(out_dir, paste0(nazev, ".png")), plot = graf,
         width = sirka, height = vyska, units = "cm", dpi = 300, bg = "white")
}

# ---- Data: 6 variables per country ---------------------------------------------------------

energie <- read.csv(file.path(data_dir, "owid-energy-data.csv"))

rok   <- 2024
zeme  <- c("France", "Sweden", "Finland", "Czechia",
           "Norway", "Germany", "Denmark", "Poland")

# Shares in % of generation, CO2 intensity in g CO2-eq/kWh (life cycle), generation per person in kWh
profil <- energie |>
  filter(country %in% zeme, year == rok) |>
  transmute(
    country,
    nuclear      = nuclear_share_elec,
    wind_solar   = wind_share_elec + solar_share_elec,
    hydro        = hydro_share_elec,
    fossil       = fossil_share_elec,
    co2          = carbon_intensity_elec,
    per_person   = per_capita_electricity
  )

stopifnot(nrow(profil) == length(zeme))   # every country has data for the year
profil

# ---- System type (colour) and panel order ----------------------------------------------------

# Rule on the current mix only, checked in this order: nuclear >= 25 %, hydro >= 25 %, otherwise no nuclear.
profil <- profil |>
  mutate(
    system = case_when(
      nuclear >= 25 ~ "Nuclear backbone (>= 25 % nuclear)",
      hydro >= 25   ~ "Hydro backbone (>= 25 % hydro)",
      TRUE          ~ "No nuclear"
    ),
    system = factor(system, levels = c("Nuclear backbone (>= 25 % nuclear)",
                                       "Hydro backbone (>= 25 % hydro)",
                                       "No nuclear")),
    country = reorder(country, co2)   # panels from lowest to highest CO2 intensity
  )

# ---- Radar geometry (drawn in x/y, so every polygon is closed) ---------------------------

# Axes clockwise from "Nuclear" at the top; fixed maximum per axis, same in all panels
osy <- tibble::tibble(
  promenna = c("nuclear", "wind_solar", "hydro", "fossil", "co2", "per_person"),
  popis    = c("Nuclear", "Wind + solar", "Hydro", "Fossil fuels",
               "CO2 intensity", "Electricity\nper person"),
  maximum  = c(100, 100, 100, 100, 700, 30000),
) |>
  mutate(
    poradi = row_number(),
    uhel = pi / 2 - (poradi - 1) * 2 * pi / n()   # radians, 0 = right
  )

# Data points: radius = value / axis maximum (capped at 1); labels just outside each point
body <- profil |>
  pivot_longer(nuclear:per_person, names_to = "promenna", values_to = "hodnota") |>
  left_join(osy, by = "promenna") |>
  mutate(
    r = pmin(hodnota / maximum, 1),
    x = r * cos(uhel),
    y = r * sin(uhel),
    r_txt = pmax(r + 0.15, 0.32),             # minimum distance keeps labels near the centre apart
    x_txt = r_txt * cos(uhel),
    y_txt = r_txt * sin(uhel),
    zarovnani_txt = case_when(cos(uhel) > 0.1 ~ 0, cos(uhel) < -0.1 ~ 1, TRUE ~ 0.5),
    text = case_when(
      promenna == "per_person" ~ paste0(format(round(hodnota / 1000, 1), nsmall = 1), "k"),
      TRUE                     ~ as.character(round(hodnota))
    )
  ) |>
  arrange(country, poradi)

# Grid: closed hexagons at 33 / 67 / 100 % of the axis maximum, spokes and axis titles
kruhy <- tidyr::expand_grid(uroven = c(1/3, 2/3, 1), osy |> select(poradi, uhel)) |>
  mutate(x = uroven * cos(uhel), y = uroven * sin(uhel)) |>
  arrange(uroven, poradi)

paprsky <- osy |> mutate(x = cos(uhel), y = sin(uhel))

popisky_os <- osy |>
  mutate(
    x = 0.98 * cos(uhel) + 0.08 * sign(round(cos(uhel), 2)),
    y = 1.30 * sin(uhel) + 0.20 * sign(round(sin(uhel), 2)) * (abs(cos(uhel)) > 0.1),
    zarovnani = case_when(x > 0.1 ~ 0, x < -0.1 ~ 1, TRUE ~ 0.5)
  )

# ---- Plot ------------------------------------------------------------------------------------

barvy <- c(
  "Nuclear backbone (>= 25 % nuclear)" = "#E66101",
  "Hydro backbone (>= 25 % hydro)"     = "#2C7FB8",
  "No nuclear"                             = "#5F6B7A"
)

radar <- ggplot() +
  geom_polygon(data = kruhy, aes(x, y, group = uroven),
               fill = NA, colour = "grey82", linewidth = 0.35) +
  geom_segment(data = paprsky, aes(x = 0, y = 0, xend = x, yend = y),
               colour = "grey82", linewidth = 0.35) +
  geom_text(data = popisky_os, aes(x, y, label = popis, hjust = zarovnani),
            size = 3.6, colour = "grey30", lineheight = 0.9) +
  geom_polygon(data = body, aes(x, y, group = country, fill = system, colour = system),
               alpha = 0.25, linewidth = 0.9) +
  geom_point(data = body, aes(x, y, colour = system), size = 2.1) +
  geom_text(data = body,
            aes(x_txt, y_txt, label = text, colour = system, hjust = zarovnani_txt),
            size = 3.6, fontface = "bold", show.legend = FALSE) +
  scale_fill_manual(values = barvy, drop = FALSE) +
  scale_colour_manual(values = barvy, drop = FALSE) +
  coord_equal(xlim = c(-1.72, 1.72), ylim = c(-1.38, 1.38), clip = "off") +   # fits a 16:9 panel grid
  facet_wrap(~ country, nrow = 2) +
  labs(
    title = paste0("European electricity profiles by carbon intensity and electricity per person,\n",
                   "8 European countries, ", rok),
    subtitle = paste0(
      "Share of generation by source (%), CO2 intensity of electricity (g CO2-eq/kWh) and ",
      "electricity generation per person (kWh). Panels ordered by CO2 intensity.\n",
      "Every axis has the same fixed scale in all panels ",
      "(grid rings = 33 / 67 / 100 % of the axis maximum)."
    ),
    caption = paste0(
      "Axis maxima: shares 100 %, CO2 intensity 700 g CO2-eq/kWh, electricity per person 30 000 kWh ",
      "(labels in thousands, k).\n",
      "System type describes the ", rok, " generation mix, checked in this order: ",
      "nuclear >= 25 % of generation; hydro >= 25 %; otherwise no nuclear.\n",
      "Germany closed its last reactors in April 2023 (nuclear share 30 % in 2000).\n",
      "Source: Our World in Data energy dataset (Ember; Energy Institute), ", rok, "."
    ),
    fill = "Electricity system", colour = "Electricity system"
  ) +
  theme_void(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 18, lineheight = 1.05, margin = margin(b = 4)),
    plot.subtitle = element_text(colour = "grey30", size = 11.5, lineheight = 1.1,
                                 margin = margin(b = 6)),
    plot.caption = element_text(colour = "grey40", size = 8.5, hjust = 0, lineheight = 1.1),
    plot.caption.position = "plot",
    plot.title.position = "plot",
    strip.text = element_text(face = "bold", size = 15, margin = margin(b = 2)),
    legend.position = "bottom",
    legend.margin = margin(4, 0, 2, 0),
    legend.title = element_text(face = "bold", size = 11.5),
    legend.text = element_text(size = 11),
    panel.spacing.x = unit(0.9, "cm"),
    panel.spacing.y = unit(0.3, "cm"),
    plot.margin = margin(8, 30, 6, 34)
  )

radar

uloz_graf(radar, "s04_radar_6var")

# ---- Table of plotted values (speaker notes, checks) ---------------------------------------

tabulka <- profil |>
  arrange(co2) |>
  mutate(across(nuclear:co2, \(x) round(x, 1)), per_person = round(per_person)) |>
  select(country, system, nuclear, wind_solar, hydro, fossil, co2, per_person)

tabulka
write.csv(tabulka, file.path(out_dir, "s04_radar_6var.csv"), row.names = FALSE)
