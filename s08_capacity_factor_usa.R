# Slide 8: capacity factor of US power plants by energy source, 2019 (box plots)
# Input:  data/raw/global_power_plant_database.csv (WRI Global Power Plant Database v1.3, CC BY 4.0)
# Output: output/s08_capacity_factor_usa.png, output/s08_capacity_factor_usa.csv
# Run from the project folder (the one containing data/raw).

# ---- Setup -----------------------------------------------------------------------------

pkgs <- c("dplyr", "ggplot2", "scales")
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

# ---- Data: one capacity factor per plant -------------------------------------------------

# Reported (measured) generation for 2019 exists only for US plants (source: U.S. EIA);
# other countries have older years and only part of their plants.
elektrarny <- read.csv(file.path(data_dir, "global_power_plant_database.csv"))

rok    <- 2019
zdroje <- c("Solar", "Wind", "Gas", "Coal", "Hydro", "Nuclear")

# Capacity factor = actual generation / generation at full capacity all year
# (GWh -> MWh x 1000; 8 760 h per year). Plants commissioned before the year = in operation all year.
kf <- elektrarny |>
  filter(country == "USA",
         primary_fuel %in% zdroje,
         capacity_mw > 0,
         commissioning_year < rok) |>
  mutate(
    vyroba_gwh = .data[[paste0("generation_gwh_", rok)]],
    kf = vyroba_gwh * 1000 / (capacity_mw * 8760)
  ) |>
  filter(!is.na(kf))

# Drop physically impossible values only (< 0 %: mostly pumped hydro; > 100 %: capacity errors).
# Statistical outliers stay in the data.
vyrazeno <- kf |>
  filter(kf < 0 | kf > 1) |>
  count(primary_fuel, name = "vyrazeno")
vyrazeno

kf <- kf |>
  filter(kf >= 0, kf <= 1)

# x-axis labels with number of plants; sources ordered by median
pocty <- kf |>
  count(primary_fuel) |>
  mutate(popis = paste0(primary_fuel, "\nn = ", format(n, big.mark = " ", trim = TRUE)))

kf <- kf |>
  left_join(pocty, by = "primary_fuel") |>
  mutate(
    popis = reorder(popis, kf, FUN = median),
    jadro = if_else(primary_fuel == "Nuclear", "Nuclear", "Other")
  )

# ---- Summary statistics per source (%, speaker notes, checks) ----------------------------

tabulka <- kf |>
  group_by(zdroj = primary_fuel) |>
  summarise(
    n       = n(),
    minimum = min(kf),
    Q1      = quantile(kf, 0.25),
    median  = median(kf),
    prumer  = mean(kf),
    Q3      = quantile(kf, 0.75),
    maximum = max(kf),
    .groups = "drop"
  ) |>
  arrange(median) |>
  mutate(across(minimum:maximum, \(x) round(100 * x, 1)))

tabulka
write.csv(tabulka, file.path(out_dir, "s08_capacity_factor_usa.csv"), row.names = FALSE)

# ---- Plot ------------------------------------------------------------------------------------

barvy <- c("Nuclear" = "#E66101", "Other" = "grey85")   # same orange as the radar chart

graf_kf <- ggplot(kf, aes(x = popis, y = kf, fill = jadro)) +
  geom_boxplot(width = 0.6, colour = "grey25", outlier.colour = "grey45",
               outlier.size = 1, outlier.alpha = 0.6) +
  stat_summary(geom = "point", fun = "mean", shape = 3, size = 3,     # mean = red cross
               stroke = 1.2, colour = "red") +
  scale_fill_manual(values = barvy, guide = "none") +
  scale_y_continuous(labels = label_percent(), limits = c(0, 1),
                     breaks = seq(0, 1, 0.25)) +
  labs(
    title = paste0("Capacity factor of US power plants by energy source, ", rok),
    subtitle = "One value per plant: actual annual generation / generation at full capacity for the whole year.",
    x = NULL,
    y = paste0("Capacity factor (", rok, ")"),
    caption = paste0(
      "Plants in operation for the whole year (commissioned before ", rok, "). ",
      "Values below 0 % or above 100 % excluded (physically impossible; mostly pumped hydro and capacity errors).\n",
      "Box = 25th-75th percentile, line = median, red cross = mean, whiskers = 1.5 x IQR, points = plants beyond the whiskers.\n",
      "Source: WRI Global Power Plant Database v1.3 (generation and capacity data from the U.S. EIA)."
    )
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 19, margin = margin(b = 4)),
    plot.subtitle = element_text(colour = "grey30", size = 12, margin = margin(b = 8)),
    plot.caption = element_text(colour = "grey40", size = 9, hjust = 0, lineheight = 1.1),
    plot.caption.position = "plot",
    plot.title.position = "plot",
    axis.text.x = element_text(size = 12, colour = "grey15", lineheight = 1.1),
    axis.text.y = element_text(size = 11),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.margin = margin(8, 14, 6, 10)
  )

graf_kf

uloz_graf(graf_kf, "s08_capacity_factor_usa")
