# RioBigal Explorer: technical note

How the app works today and the traps we already hit. Last update: 2026-12-25 (v1.6, Birds page).
What comes next is in [ROADMAP.md](ROADMAP.md). User-facing documentation is in the [README](../README.md).

> The GitHub repository is public. Keep coordinates, e-mail addresses and keys out of this file.

## 1. Overview

R Shiny app (bslib, leaflet, echarts4r, reactable), bilingual ES/EN, no database: it reads the partners' xlsx files.

```
xlsx (./data or Google Drive) -> readers -> db (list of tables) -> build_obs() -> obs (one table) -> filters -> pages
                                               |-> checklists (butterflies, birds): own page + Overview, never in obs
```

| File | Role |
|---|---|
| `app.R` | layout, sidebar filters, server wiring, caches |
| `R/data_clean.R` | one reader per workbook, normalisers (dates, hours, names, trails, sky) |
| `R/data_sync.R` | local or Drive source, parse cache, `load_db()`, `build_obs()`, quality issues |
| `R/geo.R` | UTM to lon/lat, monitoring points, scatter around cameras |
| `R/mod_map.R` | map page |
| `R/mod_stats.R` | every other page: UI in `stats_ui`, chart builders, `stats_server` |
| `R/media.R` | species photos, checklist treemaps, table of the Overview tree (`taxo_data()`) |
| `R/icons.R`, `R/theme.R` | icons, IUCN pills, colours, echarts defaults |
| `R/i18n.R` + `i18n/translation.csv` | dictionary: `tt()` static UI, `tr()` server text, `trv()` data categories, `tip()` tooltips |
| `www/app.js` | language swap, 3D map, PDF export, navbar fitting |
| `www/charts.js` | custom echarts renderers (violin, pictogram, bubble pack, discovery) |
| `www/tree.js` | Overview taxonomic tree, plain SVG drawn from the flat table of `taxo_data()`: opens as many ranks as stay readable for its size |
| `www/butterflies.js` | checklist treemap (butterflies `bf`, birds `bd`) and the butterfly species grid |

## 2. Two kinds of data

**Monitoring** (camera traps, primates, herpetofauna, tracks): each row is a record with a date. `build_obs()` merges them
into one table. The filters, map, species page and Overview charts all use it.

**Checklists** (butterflies, birds): each row is a species, with no date, count or place. They have their own page, and appear in
the Overview as tree branches and inside the *Species* and *Threatened species* totals (the sidebar gives the parts). They
add no records. `build_inv()` puts them in one table (`inv`), next to `obs`. Class, family, species and "threatened only" filters apply
to both (`taxon_ok()` in `app.R`); year and month only to `obs`. `taxa()` lists every taxon of both kinds: names, filter choices and
tree clicks read it. A checklist species has a Species page without charts (`sp_dated_row()`).

**One definition of a species count**: `is_sp()`, so no blanks and no "Genus sp.". `species_parts()` gives the total in the Overview tile
and in the sidebar. The map says "species on the map" because it only holds monitored, placed records.

**Threatened = VU, EN or CR on a Red List of Ecuador, never IUCN** (decided 2026-12-25). Monitored species: `ref/redlist_ec.csv`, from
BIOWEB (`tools/fetch_ec_redlist.R`, one request at a time: it answers 429 otherwise). Birds: the workbook's EC Redlist column. Species
without a national category (28 of 125, among them all those BIOWEB files under another name) show no badge and are not counted. The
reptile list dates from 2005.

To add another checklist: write a reader in `data_clean.R`, register it in `READERS` and `FILE_PATTERNS`, add its page to
`stats_ui` and `app.R`, its rows in `build_inv()`, its colour in `CLASS_COL`, its count in `species_parts()` with the `n_…` label, and the translations.

## 3. Workbooks

Files are recognised by a word in their name (`FILE_PATTERNS`); if several match, the higher "PU" number wins, then the most recently modified. Headers are
matched loosely. A file that can't be read keeps its last valid version, and the error goes to `db$errors`.

### Birds (`birds` / `aves`), added in v1.6

One sheet, 492 rows, 491 species, 23 orders, 55 families, 314 genera.

| Column | Use |
|---|---|
| Scientific / English / Spanish Name | species key and common names |
| Habitat | Forest 426, Open/Disturbed 60, River 5 |
| Abundance | A, VC, C, FC, U, R, VR (abundant to very rare). The observers' assessment, not a count |
| Evidence | any of P, R, Sp; blank for 22 species. Spelling order varies (`Sp,R,P`), the reader normalises it |
| IUCN Status / EC Redlist | only the Ecuadorian one is used: 18 species are VU, EN or CR |
| SACC_order | taxonomic sequence; the file is sorted by it |
| ID, CERO ID, Book Include | not shown |

- **No family or order in the file.** They come from `ref/taxonomy.csv` by genus, built by `tools/fetch_bird_taxonomy.R`
  (iNaturalist). Check: in SACC order each family must form one unbroken block. All 55 do, and `tests/test_clean.R` enforces it.
- *Hylophilus olivaceus* is listed twice with different abundance (R and VR). The first row is kept.
- `Sp` is not explained in the file, so the page shows the code as it is. See the open questions in the roadmap.

## 4. Conventions

- **Colour follows the entity**: sources (`SOURCE_COL`), animal classes (`CLASS_COL`), trails (official map), butterfly families (`BF_COL`), bird orders (`BD_COL`).
- **Linked photos**: bird and butterfly species without a bundled picture use a link in `ref/species_photos.csv` (open licences only). `sp_img()`
  returns the bundled file or the link. The visitor's browser loads it from iNaturalist's open-data storage; no API call at run time. Without internet, or if a photo is removed there, the plain disc stays. Every `<img>` that can show one needs `crossorigin="anonymous"`, or the exports hang.
- **Photos** are bundled in `www/species/`, openly licensed, from iNaturalist. Keep the bundle small: one per butterfly genus;
  for birds, one species per family plus the red-listed ones. Credits are in `ref/species_media.csv`.
- **Limits are shown on the page**: survey effort warning, approximate positions, inventory note.
- Every control has a tooltip, and every text exists in ES and EN.

## 5. Traps already met

- echarts4r: named R vectors become JSON objects (use `unname()`); `e_grid()` adds a grid instead of editing it (`grid_set()`);
  default axes break sunburst and polar charts (`no_axes()`).
- Fonts must use `font_google(local = FALSE)`: local fonts were copied on every render.
- Excel sheets formatted down to the last row can weigh hundreds of MB: `read_text()` skips anything over 60 MB.
- `find_sheet()` returned `NA` when no sheet name matched, instead of the first sheet. Fixed in v1.6.
- "Numero de salidas" in the primate workbook is not survey effort: effort is computed from the outings.
- GBIF gave `NE` for names it has no IUCN link for (the giant otter). IUCN categories are gone from the site since v1.6.
- BIOWEB marks the mammal Red List as not Ecuadorian (`is_from_ecuador` false): use `is_local`.
- "Mazama sp," (comma) was counted as a species until v1.6; `clean_binomial()` now drops trailing commas.
- bslib restyles value boxes under about 300 px wide: check the Overview tiles at laptop and phone widths.
- A hidden tab has zero width: treemaps redraw through a `ResizeObserver`.

## 6. Run, test, release

`Rscript` is not on the PATH: use `C:\Program Files\R\R-4.4.2\bin\Rscript.exe`.

| Action | Command |
|---|---|
| Run on local files | `Rscript -e "Sys.setenv(DATA_SOURCE='local'); shiny::runApp(port = 4321)"` |
| Data checks | `Rscript tests/test_clean.R` and `Rscript tests/test_wx.R` |
| Click-through check, app running | `Rscript tools/e2e.R <outdir>` |
| Drive connection | `Rscript tools/check_drive.R` |
| New species: Ecuador category | `Rscript tools/fetch_ec_redlist.R` |
| New species photos | `Rscript tools/fetch_species_images.R` |
| Photo links after a checklist change | `Rscript tools/fetch_photo_links.R` (several minutes the first time; after that it only looks up new names) |
| New bird genera | `Rscript tools/fetch_bird_taxonomy.R` |

Release, in this order: upload the new workbooks to Drive, run the checks with `DATA_SOURCE=drive`, run `tools/write_manifest.R`
(it stores file checksums), commit, push `prod`. Posit Connect Cloud deploys from `prod`; `main` is then fast-forwarded to it.
