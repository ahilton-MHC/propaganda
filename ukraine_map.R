# ---------------------------------------------------------------------------
# Stylized map of Ukraine for "Does Propaganda Work?"
# Highlights the strip of Ukraine within 25 km of the Russian border
# (the `within_25km` variable in the survey and precinct data).
#
# Packages needed once:
#   install.packages(c("sf", "geodata", "ggtext", "sysfonts", "showtext"))
# ---------------------------------------------------------------------------

library(tidyverse)
library(here)
library(sf)
library(geodata)   # GADM boundaries (Crimea shown as part of Ukraine)
library(ggtext)    # coloured text in the subtitle
library(showtext)  # web fonts

sf_use_s2(FALSE)

# --- Fonts ------------------------------------------------------------------
# Match Quarto's cosmo theme, which uses Source Sans Pro (now "Source Sans 3")
font_add_google("Source Sans 3", "cosmo", regular.wt = 400, bold.wt = 600)
showtext_auto()
showtext_opts(dpi = 300)

# --- Palette ----------------------------------------------------------------
col_sea      <- "#e6ecef"
col_land     <- "#efece6"
col_russia   <- "#ddd3cc"
col_ukraine  <- "#fbf9f4"
col_border   <- "#b0463a"   # 25 km zone
col_ink      <- "#373a3c"   # cosmo body text colour
col_muted    <- "#8c8479"

# --- Data (downloaded once, then cached in data/gadm/) ----------------------
gadm_dir <- here("data", "gadm")
dir.create(gadm_dir, recursive = TRUE, showWarnings = FALSE)

oblasts <- gadm("UKR", level = 1, path = gadm_dir, resolution = 2) |>
  st_as_sf() |>
  st_make_valid()

russia <- gadm("RUS", level = 0, path = gadm_dir, resolution = 2) |>
  st_as_sf() |>
  st_make_valid()

neighbours <- world(resolution = 3, level = 0, path = gadm_dir) |>
  st_as_sf() |>
  st_make_valid() |>
  filter(!GID_0 %in% c("UKR", "RUS")) |>
  st_crop(xmin = 15, xmax = 45, ymin = 40, ymax = 57)

# --- Projection: equal-area, centred on Ukraine (units = metres) -----------
crs_ua <- "+proj=laea +lat_0=48.5 +lon_0=31.5 +datum=WGS84 +units=m"

oblasts    <- st_transform(oblasts, crs_ua)
russia     <- st_transform(russia, crs_ua) |>
  st_crop(xmin = -1.5e6, xmax = 2e6, ymin = -1e6, ymax = 1.2e6)
neighbours <- st_transform(neighbours, crs_ua)

ukraine <- st_union(oblasts)

# --- 25 km border zone ------------------------------------------------------
# Land border only: leave out Crimea so the narrow Kerch Strait isn't counted.
mainland <- oblasts |>
  filter(!str_detect(NAME_1, "Crimea|Sevastop")) |>
  st_union()

border_line <- st_boundary(mainland) |>
  st_intersection(st_buffer(st_union(russia), 5000))  # 5 km snapping tolerance

border_zone <- border_line |>
  st_buffer(25000) |>
  st_intersection(ukraine)

# --- Labels -----------------------------------------------------------------
to_map <- function(df) {
  st_as_sf(df, coords = c("lon", "lat"), crs = 4326) |> st_transform(crs_ua)
}

cities <- tribble(
  ~name,     ~lon,  ~lat,  ~hjust, ~nudge_x,
  "Kyiv",    30.52, 50.45, 0,      18000,
  "Lviv",    24.03, 49.84, 0,      18000,
  "Kharkiv", 36.23, 49.99, 1,     -18000,
  "Odesa",   30.73, 46.48, 0,      18000,
  "Dnipro",  35.05, 48.46, 1,     -18000,
  "Donetsk", 37.80, 48.00, 1,     -18000
) |> to_map()

countries <- tribble(
  ~name,      ~lon,  ~lat,
  "RUSSIA",   39.8,  51.8,
  "BELARUS",  27.8,  52.6,
  "POLAND",   21.6,  51.4,
  "MOLDOVA",  28.6,  47.1,
  "ROMANIA",  24.6,  46.2
) |> to_map()

seas <- tribble(
  ~name,           ~lon,  ~lat,
  "Black Sea",     32.0,  43.6,
  "Sea of Azov",   36.6,  46.25
) |> to_map()

ukraine_label <- tibble(name = "UKRAINE", lon = 31.2, lat = 48.9) |> to_map()

# --- Map extent -------------------------------------------------------------
bb  <- st_bbox(ukraine)
pad <- 140000
xlim <- c(bb["xmin"] - pad, bb["xmax"] + pad)
ylim <- c(bb["ymin"] - pad, bb["ymax"] + pad)

# --- Plot -------------------------------------------------------------------
ukraine_map <- ggplot() +
  # context
  geom_sf(data = neighbours, fill = col_land, colour = "white", linewidth = 0.4) +
  geom_sf(data = russia, fill = col_russia, colour = "white", linewidth = 0.4) +
  # Ukraine
  geom_sf(data = oblasts, fill = col_ukraine, colour = "#d9d3c7", linewidth = 0.25) +
  geom_sf(data = border_zone, fill = col_border, colour = NA, alpha = 0.55) +
  geom_sf(data = ukraine, fill = NA, colour = col_ink, linewidth = 0.45) +
  # cities
  geom_sf(data = cities, shape = 21, size = 1.8, stroke = 0.5,
          fill = "white", colour = col_ink) +
  geom_sf_text(data = cities,
               aes(label = name, hjust = hjust),
               nudge_x = cities$nudge_x,
               family = "cosmo", size = 3, colour = col_ink) +
  # place names
  geom_sf_text(data = countries, aes(label = name),
               family = "cosmo", size = 2.8, colour = col_muted,
               fontface = "bold") +
  geom_sf_text(data = seas, aes(label = name),
               family = "cosmo", fontface = "italic",
               size = 3.6, colour = "#7f939d") +
  geom_sf_text(data = ukraine_label, aes(label = name),
               family = "cosmo", fontface = "bold",
               size = 8, colour = "#c9c1b3") +
  coord_sf(crs = crs_ua, xlim = xlim, ylim = ylim, expand = FALSE,
           datum = NA) +
  labs(
    title = "Ukraine and its border with Russia",
    subtitle = glue::glue(
      "Precincts in the <span style='color:{col_border};'>**shaded strip**</span> ",
      "lie within 25 km of the Russian border, where Russian TV signals could reach"
    ),
    caption = "Boundaries: GADM. Crimea is shown as part of Ukraine; it was annexed by Russia in 2014."
  ) +
  theme_void(base_family = "cosmo") +
  theme(
    panel.background  = element_rect(fill = col_sea, colour = NA),
    plot.background   = element_rect(fill = "white", colour = NA),
    plot.title        = element_text(face = "plain",
                                     size = 20, colour = col_ink,
                                     margin = margin(b = 4)),
    plot.subtitle     = element_markdown(size = 11, colour = "#6c757d",
                                         margin = margin(b = 10)),
    plot.caption      = element_text(size = 8, colour = col_muted, hjust = 0,
                                     margin = margin(t = 8)),
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.margin       = margin(14, 14, 10, 14)
  )

ukraine_map
