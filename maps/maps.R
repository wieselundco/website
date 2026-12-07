readRenviron(".env")

library(DBI)
library(RPostgres)
library(sf)
library(tmap)

GPKG <- "wieselunco_spatial.gpkg"

# ── 1. Build GeoPackage from PostgreSQL (once) ────────────────────────────────
if (!file.exists(GPKG)) {
  cat("Reading spatial layers from PostgreSQL...\n")

  pg <- dbConnect(
    Postgres(),
    user = "postgres",
    password = Sys.getenv("DB_PASSWORD"),
    host = "svma-s-01348.zhaw.ch",
    port = 5432,
    dbname = "wieselundco"
  )

  read_sf_pg <- function(query) {
    df <- dbGetQuery(pg, query)
    st_as_sf(df, wkt = "wkt", crs = 2056)
  }

  layers <- list(
    feldscheunen = read_sf_pg(
      "
      SELECT f.objectid, f.kuerzel, f.patch_id, f.korridor_id,
             gz.gebaeudezustand, gt.gebaeudetyp,
             ow.name AS oekologisch_wertvoll,
             ST_AsText(f.shape) AS wkt
      FROM wico.feldscheunen_point f
      LEFT JOIN wico.gebaeudezustaende    gz ON gz.gebaeudezustand_id      = f.gebaeudezustand_id
      LEFT JOIN wico.gebaeudetypen        gt ON gt.gebaeudetyp_id          = f.gebaeudetyp_id
      LEFT JOIN wico.oekologisch_wertvoll ow ON ow.id_oekologisch_wertvoll = f.oekologisch_wertvoll
      WHERE f.shape IS NOT NULL
    "
    ),

    strukturen = read_sf_pg(
      "
      SELECT s.struktur_id, s.aktion_id, s.bonus_status_id,
             mt.typ_name,
             ST_AsText(s.shape) AS wkt
      FROM wico.massnahmen_strukturen_point s
      LEFT JOIN wico.massnahmen_typen mt ON mt.typ_id = s.typ_id
      WHERE s.shape IS NOT NULL
    "
    ),

    sichtungen = read_sf_pg(
      "
      SELECT sp.objectid, sp.datum, sp.beschreibung, sp.kontakt, sp.status,
             sp.id_sichtungsart,
             ta.name  AS tierart,
             sa.name_sichtungsart AS sichtungsart,
             ST_AsText(sp.shape) AS wkt
      FROM wico.sichtungsmeldungen_point sp
      LEFT JOIN wico.tierarten      ta ON ta.tierart_id      = sp.tierart_id
      LEFT JOIN wico.sichtungsarten sa ON sa.id_sichtungsart = sp.id_sichtungsart
      WHERE sp.shape IS NOT NULL
        AND (sp.beschreibung IS NULL OR encode(sp.beschreibung::bytea, 'hex') NOT LIKE '%00%')
    "
    ),

    korridore = read_sf_pg(
      "
      SELECT k.objectid, k.name, k.code,
             z.zustand, p.prioritaet,
             ST_AsText(k.shape) AS wkt
      FROM wico.korridore_polygon k
      LEFT JOIN wico.zustand    z ON z.zustand_id    = k.zustand_id
      LEFT JOIN wico.prioritaet p ON p.prioritaet_id = k.prioritaet_id
      WHERE k.shape IS NOT NULL
    "
    ),

    patches = read_sf_pg(
      "
      SELECT objectid, name, quellpatch,
             ST_AsText(shape) AS wkt
      FROM wico.patch_polygon
      WHERE shape IS NOT NULL
    "
    ),

    gemeinden = read_sf_pg(
      "
      SELECT objectid, gemeindename,
             ST_AsText(shape) AS wkt
      FROM wico.meta_gemeinde_polygon
      WHERE shape IS NOT NULL
    "
    )
  )

  dbDisconnect(pg)

  for (nm in names(layers)) {
    st_write(layers[[nm]], GPKG, layer = nm, quiet = TRUE, delete_layer = TRUE)
    cat(sprintf("  %s: %d features\n", nm, nrow(layers[[nm]])))
  }
  cat("Saved to", GPKG, "\n")
}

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
  html <- sub("<title>leaflet</title>", paste0("<title>", title, "</title>"), html, fixed = TRUE)
  writeLines(html, file)
}

tmap_save(map1, "map_massnahmen.html")
fix_html_title("map_massnahmen.html", "Massnahmen \u2013 Wiesel und Co")

tmap_save(map2, "map_sichtungen.html")
fix_html_title("map_sichtungen.html", "Sichtungen \u2013 Wiesel und Co")

cat("Maps saved:\n  map_massnahmen.html\n  map_sichtungen.html\n")
