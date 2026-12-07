# Wiesel und Co — Database Knowledge

## Project overview

Wildlife corridor management project run by ZHAW in the district of Horgen/Wädenswil (canton Zürich, Switzerland). Tracks habitat patches and corridors for mustelids (Hermelin/stoat, Mauswiesel/weasel, Iltis/polecat), field barn conditions, conservation actions, and wildlife sightings.

## Local database

**File:** `wieselunco.duckdb`
**Schema:** `wico`
**Source:** PostgreSQL at `svma-s-01348.zhaw.ch:5432/wieselundco`

Geometry columns are stored as WKT strings (converted from PostGIS via `ST_AsText`). CRS is Swiss LV95 (EPSG:2056) — coordinates in the range x≈2'686'000, y≈1'236'000.

---

## Core spatial tables

### `feldscheunen_point` (105 rows)
Field barns — the central object of the project.

| column | type | notes |
|--------|------|-------|
| objectid | INTEGER | PK |
| shape | VARCHAR | WKT point, LV95 |
| kuerzel | VARCHAR | short code e.g. "Ho 16" |
| flurname_id | INTEGER | → flurnamen |
| besitzer_id / besitzer2_id | INTEGER | → kontakt |
| bewirtschafter_id / bewirtschafter2_id | INTEGER | → kontakt |
| gebaeudetyp_id | INTEGER | → gebaeudetypen |
| gebaeudezustand_id | INTEGER | → gebaeudezustaende |
| oekologisch_wertvoll | INTEGER | → oekologisch_wertvoll |
| landschaftstypisch_id | INTEGER | landscape typicality |
| patch_id | INTEGER | → patch_polygon |
| korridor_id | INTEGER | → korridore_polygon |
| id_zone | INTEGER | → zonen |
| svo_ueberkommunal | INTEGER | → svo_ueberkommunal |
| aenderungsdatum | TIMESTAMP | last modified |
| ensemble | INTEGER | part of ensemble (1=yes) |
| waende / dach / fundament | VARCHAR | structural notes |
| nutzung / nutzung_heute / nutzung_ursprung | VARCHAR/INT | usage |
| parzellennr / asseknr | INTEGER | cadastral numbers |

### `feldscheunen_point_3` (128 rows)
Earlier snapshot of field barns — same schema as `feldscheunen_point`. Contains 128 vs 105 rows; overlap unclear. Keep for comparison / historical analysis.

### `massnahmen_strukturen_point` (569 rows)
Physical conservation structures installed during actions (brush piles, stone piles, shrub groups, etc.).

| column | type | notes |
|--------|------|-------|
| struktur_id | INTEGER | PK |
| shape | VARCHAR | WKT point, LV95 |
| x_neu / y_neu | DOUBLE | coordinates (duplicates shape) |
| aktion_id | INTEGER | → massnahmen_aktionen |
| typ_id | INTEGER | → massnahmen_typen |
| bonus_status_id | INTEGER | → bonus_stati |
| beschreibung | VARCHAR | free text |

### `massnahmen_feldscheunen_point` (65 rows)
Field barns in the context of measures — same column structure as `feldscheunen_point` but with slightly different types on some boolean fields. Likely a measure-linked subset.

### `sichtungsmeldungen_point` (612 rows)
Wildlife sighting reports.

| column | type | notes |
|--------|------|-------|
| objectid | INTEGER | PK |
| shape | VARCHAR | WKT point, LV95 |
| datum | TIMESTAMP | sighting date |
| erfassungsdatum | DATE | entry date |
| tierart_id | INTEGER | → tierarten |
| id_sichtungsart | INTEGER | → sichtungsarten |
| id_genauigkeit_datum | INTEGER | → genauigikeiten_datum |
| id_lagegenauigkeit | INTEGER | → lagegenauigkeiten |
| status | INTEGER | **0=?, 1=ungeprüft, 2=geprüft** |
| beschreibung | VARCHAR | observer notes |
| kontakt | VARCHAR | observer name (free text) |
| imageurl | VARCHAR | URL to photo |
| x_koord / y_koord | DOUBLE | often NULL |

### `korridore_polygon` (28 rows)
Wildlife corridors as polygons.

| column | type | notes |
|--------|------|-------|
| objectid | INTEGER | PK |
| shape | VARCHAR | WKT polygon, LV95 |
| name | VARCHAR | e.g. "Sihlwald ↔ Horgenerberg (Süd)" |
| code | VARCHAR | 2-char code |
| prioritaet_id | INTEGER | → prioritaet |
| zustand_id | INTEGER | → zustand |
| hindernisse / massnahmen / beschreibung | VARCHAR | free text |
| transparency | INTEGER | display setting (40%) |

### `patch_polygon` (21 rows)
Habitat patches (source and stepping stone patches).

| column | type | notes |
|--------|------|-------|
| objectid | INTEGER | PK |
| shape | VARCHAR | WKT polygon, LV95 |
| name | VARCHAR | e.g. "Sihlwald", "Langnauerberg" |
| quellpatch | INTEGER | 1 = source patch |
| beschreibung | VARCHAR | long ecological description |
| code | VARCHAR | |
| transparency | INTEGER | display setting |

### `meta_gemeinde_polygon` (12 rows)
Municipalities: Horgen, Waedenswil, Huetten, Hirzel, Schönenberg, Hausen, Rifferswil, Knonau, Mettmenstetten, Affoltern, Ottenbach, Obfelden.

---

## Core non-spatial tables

### `kontakt` (358 rows)
People — landowners, farmers, volunteers, project staff.

| column | type | notes |
|--------|------|-------|
| kontakt_id | INTEGER | PK |
| nachname / vorname | VARCHAR | |
| strasse / plz / ort | VARCHAR/INT | address |
| tel1 / tel2 / email1 / email2 | VARCHAR | |
| bewirtschafter | BOOLEAN | is a farmer |
| institution | INTEGER | FK (table unknown) |
| funktion / hilfsangebot / kommentar | VARCHAR | role, offers, notes |

### `massnahmen_aktionen` (181 rows)
Conservation actions/events (site visits, workshops, barn renovations, etc.).

| column | type | notes |
|--------|------|-------|
| aktion_id | INTEGER | PK |
| datum | DATE | |
| flurname_id | INTEGER | → flurnamen (also free-text `flurname`) |
| korridor_id | INTEGER | → korridore_polygon |
| patch_id | INTEGER | → patch_polygon |
| meta_gemeinde_id | INTEGER | → meta_gemeinde_polygon |
| meta_realisierungsmodell_id | INTEGER | → meta_realisierungsmodel |
| status | INTEGER | action status code |
| freiwilligen_stunden | DOUBLE | volunteer hours |
| bewirtschafter / landbesitzer | INTEGER | counts |
| teilnehmerliste / newsletter_abo / eintrag_zk | BOOLEAN | flags |
| kommentar / todo | VARCHAR | free text |

### `flurnamen` (167 rows)
Named fields/parcels, linked to municipalities.

### `interessensgruppen` (123 rows)
Interest groups (Ackerbaustelle Hirzel, Horgen, etc.) — organisations or local groups involved in the project.

---

## Link tables

| table | rows | links |
|-------|------|-------|
| `korridor_patches` | 47 | korridore ↔ patch_polygon |
| `massnahmen_aktionen_interessensgruppen` | 88 | massnahmen_aktionen ↔ interessensgruppen |
| `massnahmen_aktionen_teilnehmer` | 215 | massnahmen_aktionen ↔ kontakt |
| `verk_kontakte_taten` | 290 | kontakt ↔ taten (with date) |
| `verkn_kontakt_interessensgruppe` | 428 | kontakt ↔ interessensgruppen |
| `verkn_feldscheunen_klassifizierungen` | 2 | feldscheunen ↔ klassifizierungen |
| `verkn_feldscheunen_kontakte` | 0 | (empty) |
| `massnahmen_feldscheunen` | 0 | (empty) |
| `verkn_gebaeudetypen_massnahmen_feldscheunen` | 2 | gebaeudetypen ↔ feldscheunen (measures) |

---

## Lookup tables

| table | rows | values (sample) |
|-------|------|-----------------|
| `tierarten` | 6 | Hermelin, Mauswiesel, Iltis, … |
| `sichtungsarten` | 10 | Sichtbeobachtung, Todfund, Verkehrsopfer, … |
| `gebaeudetypen` | 7 | Feldstall, Sennhütte, Streuhütte, … |
| `gebaeudezustaende` | 5 | baufällig, saniert, guter Zustand, … |
| `massnahmen_typen` | 8 | Asthaufen, Steinhaufen, Gebueschgruppe, … |
| `prioritaet` | 3 | niedrig, mittel, hoch |
| `zustand` | 4 | intakt, leicht beeinträchtig, stark beeinträchtigt, … |
| `zonen` | 8 | Landwirtschaftszone, Wald, Erholungszone, … |
| `oekologisch_wertvoll` | 5 | unbestimmt, zumindest funktionaler Unterschlupf, ja (funktionaler + naturnahe Umgebung), … |
| `bonus_stati` | 22 | kein Bonus, 1. Bonus bezahlt, … |
| `lagegenauigkeiten` | 4 | genau, 10–50 m, 50–250 m, … |
| `genauigikeiten_datum` | 5 | genau, +- 1 Woche, +- 1 Monat, … |
| `klassifizierungen` | 5 | nicht störend / störend für Landschaftsbild, … |
| `klassifizierungstypen` | 2 | Basiskriterium, Endkriterium |
| `meta_realisierungsmodel` | 4 | gemeinsam, wicoz, selbst, … |
| `meta_vereinb_status` | 12 | noch nicht zurückerhalten, keine (Verzicht), … |
| `svo_ueberkommunal` | 10 | I Naturschutzzonen, II Naturschutzumgebungszonen, … |
| `interessensgruppen` | 123 | Ackerbaustelle Hirzel, Ackerbaustelle Horgen, … |
| `taten` | 129 | Ackerbaustelle, Adressate Exkursion, … |

---

## Media / attachment tables

### `bilder` (11 rows)
Image metadata for field barns. `bild` stores relative paths like `images/feldscheunen/27217.jpg`. Images not stored in DB.

### `sichtungsmeldungen_point__attach` (31 rows)
Binary attachments (photos/videos) linked to sightings via `rel_objectid → sichtungsmeldungen_point.objectid`. Large: 76 MB total. Column `data` is BLOB — skip when querying unless specifically needed.

---

## Can be ignored

| table | reason |
|-------|--------|
| `i13`, `i17`, `i21`, `i23`, `i25`, `i26`, `i30`, `i35`, `i37` | ArcGIS ID sequence counters, 1 row each |
| `status_sichtung` | empty |

---

## Key relationships diagram (simplified)

```
meta_gemeinde_polygon
    ↑ (via meta_gemeinde_id)
    massnahmen_aktionen ←→ kontakt          (via massnahmen_aktionen_teilnehmer)
         ↓ (via aktion_id)                  (via massnahmen_aktionen_interessensgruppen)
    massnahmen_strukturen_point             interessensgruppen
         → massnahmen_typen                      ↑
                                           kontakt ←→ taten  (via verk_kontakte_taten)
    korridore_polygon ←→ patch_polygon     (via korridor_patches)
         ↑                  ↑
    feldscheunen_point ──────┘
         → flurnamen → meta_gemeinde_polygon
         → kontakt (besitzer/bewirtschafter)
         → gebaeudetypen, gebaeudezustaende, zonen

    sichtungsmeldungen_point → tierarten, sichtungsarten
```
