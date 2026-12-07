library(DBI)
library(RPostgres)
library(sf)
library(tmap)
library(here)


GPKG <- here::here("maps", "wieselunco_spatial.gpkg")


# ── 2. Load layers ────────────────────────────────────────────────────────────
read_lyr <- function(nm) st_read(GPKG, layer = nm, quiet = TRUE)

feldscheunen <- read_lyr("feldscheunen")
strukturen <- read_lyr("strukturen")
sichtungen <- read_lyr("sichtungen")
korridore <- read_lyr("korridore")
patches <- read_lyr("patches")
gemeinden <- read_lyr("gemeinden")


sichtungen <- sichtungen[gemeinden, , ]

saniert <- feldscheunen[
  !is.na(feldscheunen$gebaeudezustand) &
    feldscheunen$gebaeudezustand == "saniert",
]
sichtungen_ok <- sichtungen[
  !is.na(sichtungen$status) &
    sichtungen$status %in% c(1, 2),
]

# ── 3. MAP 1 — Massnahmen ─────────────────────────────────────────────────────
tmap_mode("view")
size <- 1
map1 <- tm_shape(patches) +
  tm_polygons(
    fill = "#a6bddb",
    col = "#2b8cbe",
    fill_alpha = 0.2,
    lwd = 1,
    id = "name",
    group = "Patches"
  ) +

  tm_shape(korridore) +
  tm_polygons(
    fill = "zustand",
    fill.scale = tm_scale_categorical(
      values = c(
        "intakt" = "#1a9641",
        "leicht beeinträchtig" = "#a6d96a",
        "stark beeinträchtigt" = "#d7191c",
        "unterbrochen" = "#fdae61"
      )
    ),
    fill_alpha = 0.3,
    col = "#555555",
    lwd = 1.5,
    fill.legend = tm_legend(title = "Korridor-Zustand"),
    id = "name",
    group = "Korridore"
  ) +

  tm_shape(feldscheunen) +
  tm_dots(
    fill = "#aaaaaa",
    size = size,
    id = "kuerzel",
    group = "Alle Feldscheunen"
  ) +

  tm_shape(saniert) +
  tm_dots(
    fill = "#b35806",
    size = size,
    id = "kuerzel",
    group = "Sanierte Feldscheunen"
  ) +

  tm_shape(strukturen) +
  tm_dots(
    fill = "typ_name",
    fill.scale = tm_scale_categorical(values = "Set2"),
    fill.legend = tm_legend(title = "Struktur-Typ"),
    size = size,
    id = "typ_name",
    group = "Kleinstrukturen"
  ) +
  tm_basemap(c(
    "Esri Light Gray" = "https://services.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}",
    "Esri Imagery" = "https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}"
  )) +
  tm_title("Massnahmen – Wiesel und Co")

# ── 4. MAP 2 — Sichtungen ─────────────────────────────────────────────────────
map2 <-
  tm_shape(gemeinden) +
  tm_borders(col = "#444444", lwd = 1.5, group = "Gemeinden") +

  # tm_shape(korridore) +
  # tm_polygons(
  #   fill = "#a6bddb",
  #   col = "#2b8cbe",
  #   fill_alpha = 0.15,
  #   lwd = 1,
  #   id = "name",
  #   group = "Korridore"
  # ) +

  tm_shape(sichtungen_ok) +
  tm_dots(
    fill = "tierart",
    fill.scale = tm_scale_categorical(
      values = c(
        "Hermelin" = "#e41a1c",
        "Mauswiesel" = "#377eb8",
        "Iltis" = "#4daf4a",
        "Baummarder" = "#ff7f00",
        "Steinmarder" = "#984ea3"
      )
    ),
    fill.legend = tm_legend(title = "Tierart"),
    size = 1,
    id = "tierart",
    group = "Sichtungen",
    popup = tm_popup(
      vars = c(
        "Tierart" = "tierart",
        "Datum" = "datum",
        "Beschreibung" = "beschreibung"
        # "Art" = "sichtungsart",
        # "Notiz" = "beschreibung"
      )
    )
  ) +
  tm_basemap(c(
    "Esri Light Gray" = "https://services.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}",
    "Esri Imagery" = "https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}"
  )) +
  tm_title("Sichtungen – Wiesel und Co")

# ── 5. Save ───────────────────────────────────────────────────────────────────
fix_html_title <- function(file, title) {
  html <- readLines(file)
  html <- sub(
    "<title>leaflet</title>",
    paste0("<title>", title, "</title>"),
    html,
    fixed = TRUE
  )
  writeLines(html, file)
}

tmap_save(map1, "map_massnahmen.html")
fix_html_title("map_massnahmen.html", "Massnahmen \u2013 Wiesel und Co")

tmap_save(map2, "map_sichtungen.html")
fix_html_title("map_sichtungen.html", "Sichtungen \u2013 Wiesel und Co")

cat("Maps saved:\n  map_massnahmen.html\n  map_sichtungen.html\n")
