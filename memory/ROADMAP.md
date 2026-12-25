# RioBigal Explorer: roadmap

Last update: 2026-12-25. Technical details are in [TECHNICAL_NOTE.md](TECHNICAL_NOTE.md).

## Done

| Version | Date | Content |
|---|---|---|
| v0.1 | 2026-09-26 | Map, Overview, species, cameras, primates, herpetofauna, tracks; Google Drive sync |
| v1.3 | 2026-10-13 | 3D terrain view, credits |
| v1.4 | 2026-11-02 | New partner data, official points, survey effort, Butterflies page |
| v1.5 | 2026-11-06 | Closed sidebar, navbar scaling, tree zoom, past satellite images |
| v1.6 | 2026-12-25 | Birds page, one species count across the site, Ecuador-only threat status, new taxonomic tree, linked photos, phone layout |

### v1.6 in detail

- [x] Reader, taxonomy and tests for the bird checklist
- [x] Birds page: treemap, abundance, habitat, threatened species, evidence, species table
- [x] Overview: birds in the tree, counted in the *Species* (1 240) and *Threatened in Ecuador* (40) totals; parts in the sidebar
- [x] Taxonomic tree rebuilt: drawn from a light table, opens by branch down to species with photos; the Overview opens about four times faster
- [x] Photos for most bird and butterfly species, loaded from iNaturalist
- [x] Abundance chart: one bird per species, coloured from abundant to very rare; checklist figures as tiles
- [x] Nathan's comments, round 1: one species total
- [x] Round 2 (2026-12-25 review, all five axes): Ecuador-only threat status, one species count everywhere, records without species shown,
  birds and butterflies in the filters, names and Species page, chart readability, phone layout, first-visit text
- [x] Nathan's comments, rounds 2 and 3; validated 2026-12-25
- [x] Bird workbook on Drive; when two versions of a workbook are there, the higher PU number is read
- [ ] Nathan completes the first-visit text (`intro_title`, `intro_text` in `i18n/translation.csv`)

## Open questions

**Birds, for the partners**
- What does `Sp` mean in *Evidence*: specimen, or seen? It is the only evidence for 59 species, 52 of them very rare.
- *Hylophilus olivaceus* is listed twice, as Rare and as Very rare. Which one is right?
- 22 species have no evidence noted. Is that intended?

**Herpetofauna, decided without asking the partners**
- *Anolis fuscifacies*, *Chironius fuscifacies*, *Ranitomeya midas*, *Pristimantis mariae* and *P. rodymastax* are unknown to the references: kept as genus only. *P. enigmatis* became *P. enigmaticus*. One line each in `ref/synonyms.csv` to undo.

**Older**
- 10 camera IDs (about 125 photos) still have no position.
- Herpetofauna records are placed at random along their trail: no monitoring point is noted.
- 10 ticked Hedylidae butterflies have no name and are left out.
- Esri Wayback terms of use are still to be checked, now that the site is public.
- Navbar still to be checked on a very wide (UHD) screen.

## Ideas

- Dates and places for bird sightings would open the map, the filters and seasonality to birds.
- Bring back the hidden Data quality page once the navbar has room for it.
- Forest-loss overlay (Hansen) on the map: proposed, not decided.

## Decided against

Don't propose these again:

- Effort-corrected camera statistics: there are no deployment dates, a warning is shown instead.
- PDF or Quarto report inside the app, and a data-entry form: too complex.
- Gallery of the team's own photos.
- One photo per species for large groups: the bundle would be too heavy (birds and butterflies use links instead).
- Placing cameras from the map: removed in v1.4.
