# Run from project root: Rscript tests/test_clean.R
Sys.setenv(DATA_SOURCE = "local")  # checks run on ./data, whatever .Renviron says
source("R/geo.R"); source("R/data_clean.R"); source("R/data_sync.R")
near <- function(a, b, tol = 1e-3) isTRUE(all(abs(a - b) < tol))

# coordinates
ll <- utm_to_lonlat(230108, 9940583)
stopifnot(near(ll$lat, -0.53708, 1e-4), near(ll$lon, -77.42483, 1e-4))
stopifnot(identical(norm_code(c("PNS13", "Bam 3", "SAL 1", "300 m de la Y")), c("SAL 13", "BAM 3", "SAL 1", NA)))
stopifnot(identical(norm_code(c("PIA 24", "PIA 25", "PIA 3")), c("PIA 1", "PIA 2", "PIA 3")))

# partner camera list: both dash styles and an optional colon; other lines are ignored
pc <- parse_cameras(c("UBICACION", "C1 : 18 M 229000 9940000  - Altura: 900 m", "Rail Cam: 18 M 229100 9940100 – Altura: 910 m", "C5: 18 M 229200 9940200 – Altura 920 m"))
stopifnot(identical(pc$camera_id, c("C1", "RAIL CAM", "C5")), identical(pc$alt, c(900, 910, 920)), near(pc$lat[1], utm_to_lonlat(229000, 9940000)$lat, 1e-5))
# photos scatter around their camera the same way each time, thinning outward, none past the cap
set.seed(42); sd1 <- scatter_camera(rep(-0.54, 5000), rep(-77.42, 5000))
set.seed(42); sd2 <- scatter_camera(rep(-0.54, 5000), rep(-77.42, 5000))
sdm <- sqrt((sd1$lat + 0.54)^2 + (sd1$lon + 77.42)^2) * 111320
stopifnot(identical(sd1, sd2), max(sdm) <= 75, mean(sdm <= 50) > 0.93, mean(sdm <= 50) < 0.98, mean(sdm <= 12.5) > 3 * mean(sdm > 37.5 & sdm <= 50))
stopifnot(all(is.na(scatter_camera(NA_real_, NA_real_)$lat)))

# primate trend index: starts at 100, a constant rate stays flat, a falling rate falls, zero-count years are fine
ti <- trend_index(c(10, 10, 10, 10), c(100, 100, 100, 100), 2015:2018)
stopifnot(near(ti$trend, rep(100, 4), 1e-3), near(ti$index, rep(100, 4), 1e-3))
ti <- trend_index(c(20, 10, 0, 5), c(100, 100, 100, 100), 2015:2018)
stopifnot(near(ti$trend[1], 100, 1e-6), ti$trend[4] < ti$trend[1], ti$index[3] == 0, all(ti$trend > 0))

# dates and times
stopifnot(identical(as_date_any(c("41624", "06//12/2023", "2023-12-06", "?")),
                    as.Date(c("2013-12-16", "2023-12-06", "2023-12-06", NA))))
h <- as_hour(c("0.58472222222222225", "13.5", "1.4791666666666667", "13:30", "?"))
stopifnot(near(h[1:4], c(14.0333, 13.5, 11.5, 13.5)), is.na(h[5]))

# names
syn <- data.frame(raw = c("Dasyprocta fulginosa", "Homo erectus"), accepted = c("Dasyprocta fuliginosa", "Homo sapiens"))
stopifnot(identical(clean_binomial(c("dasyprocta Fulginosa", "Tayassu pecari pecari", "Mazama ?", "Prismantis cf. lanthanites",
                                     "Sp. Sp.", "?", "Bolitoglossa spe", "Homo erectus", "Mazama sp,", NA), syn),
                    c("Dasyprocta fuliginosa", "Tayassu pecari", "Mazama sp.", "Prismantis lanthanites",
                      NA, NA, "Bolitoglossa sp.", "Homo sapiens", "Mazama sp.", NA)))
stopifnot(identical(canon_trail(c("Bamboo Trail + Payamino Trail", "PNS y Limite parque", "hot lip loop", "Guadia Trail", "xyz", NA)),
                    c("Bamboo Trail", "PNS Trail", "Hot Lip Loop", "Guadua Trail", NA, NA)))

# primate effort: one outing per date + transect + start; bad times give no hours; a sighting anywhere marks the outing
ef <- monkey_effort(data.frame(date = as.Date(c("2020-01-01", "2020-01-01", "2020-01-02", NA)), outing = c("a", "a", "b", "c"),
                               hours = c(5, 5, -1, 2), sighting = c(FALSE, TRUE, FALSE, TRUE)))
stopifnot(nrow(ef) == 2, identical(ef$hours, c(5, NA)), identical(ef$sighted, c(TRUE, FALSE)))
stopifnot(identical(canon(c("Sandero de animales", "bano de lodo", "adulto y juvenile"), c(SITE_RULES, AGE_RULES)),
                    c("Sendero de animales", "Baño de lodo", "Adulto + juvenil")))
stopifnot(as.character(moon_phase(as.Date("2024-01-11"))) == "Nueva")

# independent events: same cam+species within 30 min = one event
ev <- independent_events(c("C1", "C1", "C1", "C2"), rep("Tapirus terrestris", 4),
                         as.Date(rep("2020-01-01", 4)), c(10, 10.25, 11, 10))
stopifnot(length(unique(ev)) == 3, ev[1] == ev[2], ev[3] != ev[2])

# icons, moon glyphs and translations of every data category (ES and EN)
for (f in c("R/i18n.R", "R/icons.R", "R/theme.R", "R/media.R", "R/mod_map.R", "R/mod_stats.R")) source(f)
stopifnot(length(unique(MOON_URI)) == 8, all(nzchar(ICON_PATH)), all(ACTIVITY_ICON %in% names(ICON_PATH)))
cats <- list(moon = unname(MOON_ES), site = names(SITE_RULES), age = names(AGE_RULES), sub = names(SUBSTRATE_ICON),
             act = names(ACTIVITY_ICON), cls = c("Mamífero", "Anfibio", "Reptil", "Ave"), hab = names(HABITAT_ICON), abu = BIRD_ABUNDANCE)
for (p in names(cats)) for (lg in c("es", "en")) {
  miss <- cats[[p]][is.na(DICT[[lg]][paste0(p, "_", cats[[p]])])]
  if (length(miss)) stop(sprintf("missing %s translation for %s_: %s", lg, p, paste(miss, collapse = ", ")))
}
stopifnot(trv("Llena", "moon", "en") == "Full", trv("unknown value", "moon", "en") == "unknown value")

# butterfly tree and grid: species vs subspecies counts, largest first, unnamed-only families left out of the grid
bfx <- data.frame(family = c("A", "A", "A", "B", "C"), subfamily = c("S", "S", NA, "T", "U"), genus = c("G", "G", "H", "K", "L"),
                  binomial = c("G x", "G x", "H y", "K z", "L w"), subspecies = c("a", "b", NA, NA, NA), present = c(TRUE, TRUE, TRUE, TRUE, FALSE))
bt <- bf_tree(bfx, c(A = "#111111", B = "#222222"))
stopifnot(identical(vapply(bt, `[[`, "", "name"), c("A", "B")), bt[[1]]$n == 2, bt[[1]]$v == 3, bt[[1]]$kids[[1]]$name == "S",
          bt[[1]]$kids[[1]]$kids[[1]]$kids[[1]]$n == 2)
bg <- bf_grid(bfx, c(A = "#111111", B = "#222222"))
stopifnot(identical(vapply(bg, `[[`, "", "name"), c("A", "B")), bg[[1]]$subs[[1]]$obs == "1")
bfx2 <- data.frame(family = "A", subfamily = c("S", "T"), genus = "G", binomial = "G x", subspecies = c("a", "b"), present = c(FALSE, TRUE))
bg2 <- bf_grid(bfx2, c(A = "#111111"))
stopifnot(length(bg2[[1]]$subs) == 1, bg2[[1]]$subs[[1]]$name == "T", bg2[[1]]$subs[[1]]$obs == "1")

# checklists as one table: observed species once each
bfx$class <- "Insecto"; bfx$order <- "Lepidoptera"; bfx$ec <- NA
ix <- build_inv(list(butterflies = bfx))
stopifnot(identical(ix$binomial, c("G x", "H y", "K z")))
# Overview tree table: records counted per species, "sp." rows kept but not counted as species, a missing order still has a branch
tox <- data.frame(class = "Anfibio", order = c("Anura", "Anura", NA), family = "F", genus = "A", binomial = c("A b", "A b", "A sp."), ec = c("VU", "VU", NA))
td <- taxo_data(tox, ix, "en")
stopifnot(length(td$name) == 5, sum(td$sp) == 4, identical(as.integer(td$n), c(2L, 1L, 0L, 0L, 0L)), "?" %in% td$order$l, names(td$cls) == c("Anfibio", "Insecto"),
          !length(taxo_data(tox[0, ], ix[0, ], "en")$name))
# abundance rows: one bird per species, names escaped
ab <- as.character(bird_abundance(data.frame(order = "O", family = "F", binomial = c("A b", "C d"), common_en = c("Say's <x>", NA), common_es = NA, abundance = c("VR", "A")), "en"))
stopifnot(lengths(regmatches(ab, gregexpr("<i ", ab))) == 2, regexpr("C d", ab) < regexpr("A b", ab), !grepl("<x>", ab, fixed = TRUE))
# one definition of a species: no blanks, no "sp."; an empty origin is left out
pt <- species_parts(c("A b", "A b", "A sp.", NA), ix)
stopifnot(identical(pt$monitored, 1L), pt$butterflies == 3, is.null(pt$birds), parts_line(pt, "en") == "1 monitored · 3 butterflies", parts_line(pt[1], "en") == "")
# an empty selection gives empty pages, not errors
stopifnot(identical(top_species(data.frame(binomial = character())), character()))
stopifnot(!length(bf_tree(bfx[0, ], BF_COL)), !length(bf_grid(bfx[0, ], BF_COL)), !length(bd_tree(ix[0, ])))

# bird tree: orders by size, a family shows a photo from the species inside it, orders without a colour of their own share one
bdx <- data.frame(order = c("Passeriformes", "Passeriformes", "Suliformes"), family = c("F", "F", "P"), genus = c("G", "H", "K"),
                  binomial = c("G x", "H y", "K z"), ec = c("LC", "VU", "LC"), class = "Ave", common_es = NA, common_en = NA)
bd <- bd_tree(bdx)
stopifnot(identical(vapply(bd, `[[`, "", "name"), c("Passeriformes", "Suliformes")), bd[[1]]$n == 2, bd[[1]]$col == BD_COL[["Passeriformes"]],
          bd[[2]]$col == BD_OTHER, is.null(bd[[1]]$kids[[1]]$kids[[1]]$kids[[1]]$kids))
# linked photos: open licences only, one row per species, never one that is already bundled
stopifnot(!anyDuplicated(SPECIES_PHOTOS$binomial), SPECIES_PHOTOS$license %in% c("cc0", "cc-by", "cc-by-sa", "cc-by-nc"), nzchar(SPECIES_PHOTOS$attribution),
          grepl("^[0-9]+[.][A-Za-z]+$", SPECIES_PHOTOS$photo), !SPECIES_PHOTOS$binomial %in% SPECIES_MEDIA$binomial[!is.na(SPECIES_MEDIA$file)])

# two versions of a workbook: the higher PU number is read even if the old file is the more recent one
vd <- tempfile(); dir.create(vd); vf <- file.path(vd, c("Animal Tracks  LIMPIA PU 64.xlsx", "Animal tracks V2025-10 PU 61.xlsx")); invisible(file.create(vf))
Sys.setFileTime(vf[1], Sys.time() - 1e5); stopifnot(basename(find_files(vd)[["tracks"]]) == basename(vf[1]))

# real data (skipped if the xlsx folder is absent)
if (dir.exists("data") && length(list.files("data", "xlsx$"))) {
  db <- load_db()
  stopifnot(!length(db$errors), nrow(db$photos) == 7038, nrow(db$herps) > 4700, nrow(db$monkeys) > 1000, nrow(db$tracks) > 1500)
  stopifnot(nrow(db$balises) == 230, !anyNA(db$balises$trail), !anyNA(db$balises$alt), all(db$balises$lat > -0.6 & db$balises$lat < -0.49))
  o <- build_obs(db, read_stations())
  stopifnot(nrow(o) == nrow(db$photos) + sum(db$monkeys$sighting) + nrow(db$herps) + nrow(db$tracks))
  # camera positions: photos of placed cameras get a position, the others stay off the map; older files without altitude still read
  st <- read_stations(); ph0 <- o[o$source == "photo", ]
  stopifnot(identical(!is.na(ph0$lat), ph0$station %in% st$camera_id))
  if (nrow(st)) stopifnot(sum(!is.na(st$alt)) == 14, st$lat > -0.6, st$lat < -0.49)
  ld <- LOCAL_DIR; LOCAL_DIR <- tempdir(); writeLines(c("camera_id,lat,lon,set_at", "X,-0.5,-77.4,2026"), file.path(LOCAL_DIR, STATIONS))
  old_st <- read_stations(); LOCAL_DIR <- ld
  stopifnot(nrow(old_st) == 1, is.na(old_st$alt))
  # herp class follows the taxonomic order; blank families are filled from the genus
  ho <- db$fam$order[match(db$herps$family, db$fam$family)]
  stopifnot(!any(db$herps$class %in% "Anfibio" & ho %in% "Squamata"), !any(db$herps$class %in% "Reptil" & ho %in% c("Anura", "Caudata", "Gymnophiona")),
            !any(!is.na(db$herps$binomial) & is.na(db$herps$family)), all(is.na(db$herps$class) == (is.na(db$herps$family) & is.na(db$herps$binomial))))
  # v1.4: survey effort, points, activities, butterflies
  ef <- monkey_effort(db$monkeys)
  stopifnot(sum(ef$year == 2015) == 108, abs(sum(ef$hours, na.rm = TRUE) - 3240) < 10)
  mp <- db$monkeys[db$monkeys$sighting, ]
  stopifnot(mean(!is.na(mp$balise)) > 0.99, all(unique(stats::na.omit(mp$activity)) %in% names(ACTIVITY_ICON)))
  raw_act <- clean_chr(db$monkeys$activity_raw); stopifnot(!length(setdiff(raw_act[is.na(db$monkeys$activity)], NA)))
  bf <- db$butterflies[db$butterflies$present, ]
  stopifnot(length(unique(bf$binomial)) == 625, !anyNA(bf$family))
  # birds: one row per species, every genus classified, only known categories
  bd <- db$birds
  stopifnot(nrow(bd) == 491, !anyDuplicated(bd$binomial), !anyNA(bd$family), !anyNA(bd$order), all(bd$abundance %in% BIRD_ABUNDANCE),
            all(bd$habitat %in% names(HABITAT_ICON)), all(bd$ec %in% names(IUCN_COL)), sum(bd$evidence == "P+R+Sp") == 155)
  stopifnot(identical(rle(bd$family)$values, unique(bd$family)))  # the file is in SACC order: a split family means a wrong genus
  # v1.2: weather, orders, ERA5 join, IUCN
  raw_sky <- c(db$herps$sky_raw, db$monkeys$sky_raw); sky <- c(db$herps$sky, db$monkeys$sky)
  miss_sky <- unique(raw_sky[is.na(sky) & !is.na(clean_chr(raw_sky))])
  if (length(miss_sky)) stop("sky values not mapped: ", paste(miss_sky, collapse = ", "))
  stopifnot(all(db$monkeys$hum >= 0 & db$monkeys$hum <= 100, na.rm = TRUE))
  stopifnot(all(stats::na.omit(unique(db$herps$family)) %in% db$fam$family))
  for (lg in c("es", "en")) stopifnot(!anyNA(DICT[[lg]][paste0("sky_", SKY_LEVELS)]))
  if (!is.null(db$wx)) { ph <- o[o$source == "photo" & !is.na(o$date) & !is.na(o$hour) & o$date < Sys.Date() - 10, ]
    stopifnot(mean(!is.na(ph$sky)) > 0.99) }
  # threat = Ecuador only: every monitored species was looked up, and the giant otter is not "Not Evaluated"
  msp <- setdiff(unique(o$binomial[is_sp(o$binomial)]), "Homo sapiens")
  if (length(miss <- setdiff(msp, REDLIST_EC$binomial))) stop("run tools/fetch_ec_redlist.R, new species: ", paste(miss, collapse = ", "))
  stopifnot(all(stats::na.omit(REDLIST_EC$ec) %in% names(IUCN_COL)), sp_ec("Pteronura brasiliensis") == "CR")
  # names no reference knows stay at genus level
  stopifnot(!c("Pristimantis mariae", "Pristimantis rodymastax", "Ranitomeya midas", "Anolis fuscifacies", "Chironius fuscifacies") %in% msp)
  iv <- build_inv(db); stopifnot(nrow(iv) == 491 + 625, !anyDuplicated(iv$binomial), !iv$binomial %in% msp)
  q <- quality_issues(db, read_stations())
  stopifnot("date_invalid" %in% q$issue)
  cat(sprintf("obs %d | located %d | species %d | issues %d\n", nrow(o), sum(!is.na(o$lat)), length(unique(stats::na.omit(o$binomial))), nrow(q)))
  print(table(o$source, o$prec, useNA = "ifany"))
  print(table(q$issue))
}
cat("all checks passed\n")
