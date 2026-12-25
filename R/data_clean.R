# Readers for the xlsx workbooks -> tidy data frames, plus the shared normalizers.
# Every sheet is read as text and parsed here, so type drift in edited xlsx files can't break readxl.

NA_TOKENS <- c("", "?", "??", "???", "n/a", "na", "nd", "-", "_", ".", "x?", "sp. sp.", "sin avistamiento")

strip_accents <- function(x) iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = "")
norm_key <- function(x) gsub("[^a-z0-9]", "", tolower(strip_accents(x)))

clean_chr <- function(x) {
  x <- trimws(gsub("[\\s ]+", " ", sub("^[¿?]+ *", "", as.character(x)), perl = TRUE))
  x[tolower(x) %in% NA_TOKENS] <- NA
  x
}
num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", x)))

# Excel serial ("41624"), ISO ("2023-12-06") or d/m/Y with stray slashes ("06//12/2023") -> Date
as_date_any <- function(x) {
  x <- clean_chr(x)
  n <- num(x)
  d <- as.Date(ifelse(!is.na(n) & n > 20000 & n < 80000, n, NA), origin = "1899-12-30")
  s <- is.na(d) & !is.na(x)
  if (any(s)) {
    y <- gsub("/+", "/", x[s])
    p <- as.Date(y, format = "%d/%m/%Y")
    p[is.na(p)] <- as.Date(y[is.na(p)], format = "%Y-%m-%d")
    d[s] <- p
  }
  d[!is.na(d) & (d < as.Date("2000-01-01") | d > Sys.Date() + 1)] <- NA
  d
}

# Excel day fraction ("0.5847"), Excel datetime serial ("1.4791"), decimal hours ("13.5") or "13:30" -> decimal hour
as_hour <- function(x) {
  x <- clean_chr(x)
  n <- num(x)
  h <- rep(NA_real_, length(x))
  frac <- !is.na(n) & (n < 1 | (n < 2 & nchar(sub("^[^.]*\\.?", "", x)) > 4))
  h[frac] <- (n[frac] %% 1) * 24
  dec <- !is.na(n) & !frac & n < 24
  h[dec] <- n[dec]
  hm <- is.na(h) & grepl("^\\d{1,2}[:h]\\d{2}", x %||% "")
  if (any(hm)) {
    p <- strsplit(sub("^(\\d{1,2})[:h](\\d{2}).*", "\\1 \\2", x[hm]), " ")
    h[hm] <- vapply(p, function(v) as.numeric(v[1]) + as.numeric(v[2]) / 60, 0)
  }
  h[!is.na(h) & h >= 24] <- NA
  h
}
`%||%` <- function(a, b) if (is.null(a)) b else a

# "dasyprocta Fuliginosa", "Tayassu pecari pecari", "Mazama ?", "Prismantis cf. lanthanites" -> species-level binomial
clean_binomial <- function(x, synonyms = NULL) {
  x <- clean_chr(x)
  x <- gsub("\\b(cf|aff)\\.?\\s", "", x, ignore.case = TRUE)
  w <- strsplit(tolower(x), " ")
  out <- vapply(w, function(v) {
    v <- sub("[,;]+$", "", v); v <- v[v != ""]  # "Mazama sp," is a genus, not a species
    if (!length(v) || is.na(v[1]) || v[1] %in% c("sp", "sp.", "?")) return(NA_character_)
    g <- paste0(toupper(substr(v[1], 1, 1)), substr(v[1], 2, nchar(v[1])))
    if (length(v) == 1 || v[2] %in% c("sp", "sp.", "spe", "?", "spp", "spp.")) return(paste(g, "sp."))
    paste(g, gsub("[?]", "", v[2]))
  }, "")
  if (!is.null(synonyms)) {
    k <- match(out, synonyms$raw)
    out[!is.na(k)] <- synonyms$accepted[k[!is.na(k)]]
  }
  out[out %in% c("", "NA")] <- NA
  out
}

canon <- function(x, rules, default = NA_character_) {
  k <- tolower(strip_accents(clean_chr(x)))
  out <- rep(default, length(k))
  for (nm in rev(names(rules))) out[!is.na(k) & grepl(rules[[nm]], k)] <- nm
  out
}

SITE_RULES <- c("Sendero de animales" = "s[ae]nderos? de animales", "Saladero" = "saladero",
                "Estero" = "^estero", "Baño de lodo" = "bano de lodo", "Lugar de paso" = "lieu de passage")
AGE_RULES  <- c("Adulto + juvenil" = "adult.*(juv|bebe|petit|jeune)|(juv|bebe).*adult",
                "Cría" = "bebe|cria|petit", "Juvenil" = "juv|jeune", "Adulto" = "adult")
SEX_RULES  <- c("Macho" = "^(m|macho|male)$", "Hembra" = "^(h|f|hembra|female|femelle)$")

# Canonical trail names match the PDF legend so they join with the balise polylines.
TRAIL_RULES <- c("PNS Trail" = "pn ?s|parque|sumaco", "Bigal Trail" = "bigal|bigual|bigail",
                 "Palms Trail" = "palm", "Bamboo Trail" = "bamb|bandoo", "Payamino Trail" = "payamin",
                 "Suno Trail" = "suno", "BRRS Trail" = "brrs|\\bval\\b", "Piha Trail" = "piha|\\bpia\\b",
                 "Jacob's Trail" = "jacob|jaco", "Hot Lip Loop" = "hot ?lip", "Palestina Trail" = "palestin",
                 "Guadua Trail" = "guad", "Cyrilo's Trail" = "cyril|ciril", "Camp Loop" = "camp",
                 "Entrance Trail" = "entra")
# First trail mentioned in free text such as "Bamboo Trail + Payamino Trail"
canon_trail <- function(x) {
  k <- tolower(strip_accents(clean_chr(x)))
  pos <- vapply(TRAIL_RULES, function(p) { r <- regexpr(p, k); ifelse(is.na(r) | r < 0, Inf, r) }, numeric(length(k)))
  pos <- matrix(pos, nrow = length(k))
  best <- apply(pos, 1, which.min)
  ifelse(is.finite(pos[cbind(seq_along(k), best)]), names(TRAIL_RULES)[best], NA_character_)
}

# Sky state from free-text field notes ("Semi nublado", "Lluviendo", "Sol"...) -> 5 states
# (earlier rules win: "Semi despejado" is partly cloudy, "Lluvia ligera" is rain)
SKY_RULES <- c("Parcial" = "semi|variable|parcial", "Lluvia" = "lluv|llov|lluen", "Niebla" = "neblin|niebla|bruma",
               "Despejado" = "despej|^sol|soleado|solei", "Nublado" = "nubla|nuebl|cubiert|covier|muglad|nuage")
SKY_LEVELS <- c("Despejado", "Parcial", "Nublado", "Lluvia", "Niebla")
canon_sky <- function(x) canon(x, SKY_RULES)

# 8 moon phases computed from the date (field notes use 30+ spellings; the astronomical value is consistent).
MOON_ES <- c("New" = "Nueva", "Waxing crescent" = "Creciente", "First quarter" = "Cuarto creciente",
             "Waxing gibbous" = "Gibosa creciente", "Full" = "Llena", "Waning gibbous" = "Gibosa menguante",
             "Last quarter" = "Cuarto menguante", "Waning crescent" = "Menguante")
moon_phase <- function(d) {
  out <- rep(NA_character_, length(d)); ok <- !is.na(d)
  if (any(ok)) out[ok] <- MOON_ES[as.character(lunar::lunar.phase(d[ok], name = 8))]
  factor(out, levels = MOON_ES)
}

# Map normalized header -> our column names. spec: c(new = "regex on norm_key(header)"); `need` must be found.
pick <- function(d, spec, need, file) {
  keys <- norm_key(names(d))
  cols <- lapply(spec, function(p) { j <- grep(p, keys)[1]; if (is.na(j)) NULL else j })
  miss <- if (isTRUE(attr(d, "skipped"))) character() else intersect(need, names(spec)[vapply(cols, is.null, TRUE)])
  if (length(miss)) stop(sprintf("%s: columnas faltantes / missing columns: %s", basename(file), paste(miss, collapse = ", ")), call. = FALSE)
  out <- as.data.frame(lapply(cols, function(j) if (is.null(j)) rep(NA_character_, nrow(d)) else as.character(d[[j]])),
                       stringsAsFactors = FALSE)
  names(out) <- names(spec)
  out
}

# Last row a sheet claims to use (<dimension ref="A1:AP1048538">), read from the first bytes of its XML without
# unpacking the whole file. Formatting applied to entire columns makes Excel store up to ~1M empty rows: the herp
# workbook was 438 MB of XML for 4 834 data rows and crashed the 1 GB cloud server.
sheet_extent <- function(path, sheet) {
  rd <- function(part) { con <- unz(path, part, "rb"); on.exit(close(con)); rawToChar(readBin(con, "raw", 5e6)) }
  wb <- rd("xl/workbook.xml"); rels <- rd("xl/_rels/workbook.xml.rels")
  tag <- grep(sprintf('name="%s"', sheet), regmatches(wb, gregexpr("<sheet [^>]*>", wb))[[1]], fixed = TRUE, value = TRUE)[1]
  rid <- sub('.*r:id="([^"]+)".*', "\\1", tag)
  rel <- grep(sprintf('Id="%s"', rid), regmatches(rels, gregexpr("<Relationship [^>]*>", rels))[[1]], fixed = TRUE, value = TRUE)[1]
  target <- sub("^/?(xl/)?", "", sub('.*Target="([^"]+)".*', "\\1", rel))
  part <- file.path("xl", target)
  con <- unz(path, part, "rb"); on.exit(close(con))
  head <- rawToChar(readBin(con, "raw", 4000))
  z <- utils::unzip(path, list = TRUE)
  list(rows = as.numeric(sub('.*<dimension ref="[A-Z]+[0-9]+:[A-Z]+([0-9]+)".*', "\\1", head)),
       mb = z$Length[z$Name == part] / 1e6)  # unpacked XML size: what readxl has to hold in memory
}
MAX_SHEET_MB <- 60  # a few thousand real rows is ~5 MB of XML
SKIPPED <- new.env()  # messages about sheets skipped by read_text(), collected by load_db()

read_text <- function(path, sheet, skip = 0) {
  ext <- tryCatch(sheet_extent(path, sheet), error = function(e) NULL)
  if (isTRUE(ext$mb > MAX_SHEET_MB)) {
    # skip the sheet instead of crashing: the reader returns an empty table and load_db() reports why
    SKIPPED$msgs <- c(SKIPPED$msgs, sprintf(paste0("%s, hoja/sheet '%s': %.0f MB (formato hasta la fila %s / formatting down to row %s). ",
                        "Delete the empty rows below the data in Excel (select the first empty row, Ctrl+Shift+Down, ",
                        "right-click > Delete), save and press refresh."),
                 basename(path), sheet, ext$mb, format(ext$rows, big.mark = " "), format(ext$rows, big.mark = " ")))
    d <- data.frame(.row = integer()); attr(d, "skipped") <- TRUE
    return(d)
  }
  d <- suppressMessages(readxl::read_excel(path, sheet = sheet, col_types = "text", skip = skip, .name_repair = "unique_quiet"))
  d$.row <- seq_len(nrow(d)) + skip + 1  # Excel row number, for the data-quality page
  d
}

# Pick the sheet whose name matches `pattern`, otherwise the first one (sheet names carry dates that change).
find_sheet <- function(path, pattern) {
  s <- readxl::excel_sheets(path)
  s[c(grep(pattern, s, ignore.case = TRUE), 1)[1]]
}

with_common <- function(x, file, sheet, d) {
  x$.row <- d$.row; x$.file <- rep(basename(file), nrow(x)); x$.sheet <- rep(sheet, nrow(x))
  x
}

read_photos <- function(path, syn) {
  sh <- find_sheet(path, "global|base")
  d <- read_text(path, sh)
  x <- pick(d, c(camera = "^camara", common_es = "^commonnamespanish", date = "^fechacaptura", time = "^horacaptura",
                 temp_c = "ambiente.?c$", class = "^clase", genus_raw = "^genero", binomial_raw = "^binomial",
                 n = "animales$", age = "^edad", sex = "^sexo", site = "^typedesite", notes = "^notes"),
            need = c("camera", "date", "binomial_raw"), path)
  x <- with_common(x, path, sh, d)
  x <- x[rowSums(!is.na(x[, c("camera", "date", "binomial_raw")])) > 0, ]
  x$camera <- toupper(clean_chr(x$camera))
  x$date <- as_date_any(x$date); x$hour <- as_hour(x$time); x$time <- NULL
  x$binomial <- clean_binomial(x$binomial_raw, syn)
  x$common_es <- clean_chr(x$common_es)
  x$temp_c <- num(x$temp_c)
  x$n <- num(x$n)
  x$age <- canon(x$age, AGE_RULES); x$sex <- canon(x$sex, SEX_RULES); x$site <- canon(x$site, SITE_RULES)
  x$event <- independent_events(x$camera, x$binomial, x$date, x$hour)
  x
}

# New event when > gap_min minutes since the previous photo of the same species at the same camera.
independent_events <- function(camera, binomial, date, hour, gap_min = 30) {
  t <- as.numeric(date) * 1440 + ifelse(is.na(hour), 0, hour * 60)
  o <- order(camera, binomial, t)
  key <- paste(camera, binomial)[o]
  new <- c(TRUE, key[-1] != key[-length(key)] | is.na(t[o][-1]) | diff(t[o]) > gap_min)
  ev <- integer(length(t)); ev[o] <- cumsum(new)
  ev
}

read_monkeys <- function(path, syn) {
  sh <- find_sheet(path, "^base$")
  d <- read_text(path, sh)
  x <- pick(d, c(trail_raw = "^transecto", sendero = "^sendero", km = "^kmsal", date = "^fecha", time = "^hora$",
                 start = "^horainicio", end = "^horafinal", common_es = "^animalspanish",
                 common_en = "^animalenglish", binomial_raw = "^binomial", dist = "^distancia", height = "^altura",
                 group = "grupo$", activity = "^actividad", alt = "^altitud",
                 sky_raw = "^clima$", temp = "^c.?$", hum = "^humedad"),
            need = c("trail_raw", "date", "binomial_raw"), path)
  x <- with_common(x, path, sh, d)
  x$date <- as_date_any(x$date)
  x$sighting <- !is.na(clean_chr(x$binomial_raw)) | !is.na(clean_chr(x$common_es))
  # rows without a sighting are outings that saw no primates: they count as effort. Undated ones are notes (COVID row).
  x <- x[x$sighting | !is.na(x$date), ]
  x$hour <- as_hour(x$time); x$time <- NULL
  x$outing <- paste(x$date, x$trail_raw, x$start)
  x$hours <- as_hour(x$end) - as_hour(x$start)
  x$binomial <- clean_binomial(x$binomial_raw, syn)
  x$trail <- canon_trail(ifelse(is.na(x$sendero), x$trail_raw, x$sendero))
  x$balise <- ifelse(toupper(trimws(x$km)) %in% "BRRS", "CAMP/BRRS", norm_code(x$km))
  for (v in c("dist", "height", "group", "alt", "temp", "hum")) x[[v]] <- num(x[[v]])
  x$hum <- ifelse(!is.na(x$hum) & x$hum <= 1, x$hum * 100, x$hum)  # sheet stores humidity as a fraction
  x$temp[!is.na(x$temp) & (x$temp < 5 | x$temp > 45)] <- NA
  x$sky <- canon_sky(x$sky_raw)
  x$activity_raw <- x$activity
  x$activity <- canon(x$activity, c("Comiendo" = "comi|aliment", "Desplazándose" = "despla|movi|pasa|salt|escal",
                                    "Vocalizando" = "vocal|grit|cant", "Descansando" = "descan|durm",
                                    "Inmóvil" = "imobil|inmobil|inmovil", "Interactuando" = "interact",
                                    "Jugando" = "jug", "Huyendo" = "huy|fug"), default = NA)
  x
}

# One row per primate outing (date + transect + start time). hours is NA when the times are missing or inconsistent.
monkey_effort <- function(m) {
  m <- m[!is.na(m$date), ]
  e <- do.call(rbind, lapply(split(m, m$outing), function(d)
    data.frame(outing = d$outing[1], date = d$date[1], hours = d$hours[1], sighted = any(d$sighting))))
  e$hours[!is.na(e$hours) & e$hours <= 0] <- NA
  e$year <- as.integer(format(e$date, "%Y")); e$month <- as.integer(format(e$date, "%m"))
  e[order(e$date), ]
}

read_herps <- function(path, syn) {
  sh <- find_sheet(path, "^base$")
  d <- read_text(path, sh, skip = 2)
  x <- pick(d, c(trail_raw = "^transectono", date = "^fechas", time = "^hora$", family = "^familia",
                 binomial_raw = "^geniusandspecies", substrate = "^sustrato", height = "^alturasp",
                 lt = "^lt$", suborder = "^surborder", alt = "^altitud",
                 age_a = "^a$", age_j = "^j$", age_h = "^h$", sex_m = "^m$", sex_h = "^he$",
                 sky_raw = "^clima$", temp = "^temp", hum = "^hygro", disturb = "^gradodeintervencion"),
            need = c("trail_raw", "date", "family", "binomial_raw"), path)
  x <- with_common(x, path, sh, d)
  x <- x[!is.na(clean_chr(x$binomial_raw)) | !is.na(clean_chr(x$family)), ]
  x$date <- as_date_any(x$date); x$hour <- as_hour(x$time); x$time <- NULL
  x$binomial <- clean_binomial(x$binomial_raw, syn)
  x$family <- clean_chr(x$family)
  x$family <- ifelse(is.na(x$family), NA, paste0(toupper(substr(x$family, 1, 1)), tolower(substring(x$family, 2))))
  x$family[x$family %in% c("Leuperidae")] <- "Leiuperidae"
  x$family[x$family %in% c("Gymnophtalmidae")] <- "Gymnophthalmidae"
  x$family[x$family %in% c("Colibride", "Calubridae")] <- "Colubridae"
  x$trail <- canon_trail(x$trail_raw)
  x$substrate <- canon(x$substrate, c("Hoja" = "hoja|leaf", "Rama" = "rama|branch", "Suelo" = "suelo|tierra|ground",
                                      "Tronco" = "tronco|trunk|arbol|palo", "Tallo" = "tallo|stem", "Raíz" = "raiz",
                                      "Bromelia" = "bromel", "Helecho" = "helecho", "Liana" = "liana|bejuco",
                                      "Agua" = "agua|water|rio|quebrada", "Piedra" = "piedra|roca"), default = "Otro")
  x$height <- num(x$height); x$lt <- num(x$lt); x$alt <- num(x$alt)
  x$temp <- num(x$temp); x$hum <- num(x$hum); x$disturb <- num(x$disturb)
  x$temp[!is.na(x$temp) & (x$temp < 5 | x$temp > 45)] <- NA
  x$hum[!is.na(x$hum) & (x$hum < 1 | x$hum > 100)] <- NA
  x$sky <- canon_sky(x$sky_raw)
  mark <- function(v) !is.na(clean_chr(v))
  # field-sheet codes: A = adult, J = juvenile, H = egg / hatchling; M = male, He = female
  x$age <- ifelse(mark(x$age_a), "Adulto", ifelse(mark(x$age_j), "Juvenil", ifelse(mark(x$age_h), "Neonato", NA)))
  x$sex <- ifelse(mark(x$sex_m), "Macho", ifelse(mark(x$sex_h), "Hembra", NA))
  # a blank family comes from another record of the same genus; a record with neither family nor name stays unclassified
  g <- sub(" .*", "", x$binomial); known <- !is.na(x$family); blank <- !known & !is.na(g)
  x$family[blank] <- x$family[known][match(g[blank], g[known])]
  x$class <- ifelse(is.na(x$family) & is.na(x$binomial), NA,
                    ifelse(grepl("serpentes|sauria|amphisb", tolower(x$suborder)) |
                             x$family %in% c("Colubridae", "Viperidae", "Elapidae", "Boidae", "Iguanidae", "Gymnophthalmidae",
                                             "Dactyloidae", "Polychrotidae", "Teiidae", "Sphaerodactylidae", "Tropiduridae",
                                             "Alopoglossidae", "Phyllodactylidae", "Sauria", "Serpentes"),
                           "Reptil", "Anfibio"))
  x[, c("age_a", "age_j", "age_h", "sex_m", "sex_h")] <- NULL
  x
}

read_tracks <- function(path, syn) {
  sh <- find_sheet(path, "data$|^2\\. ?data$")
  d <- read_text(path, sh)
  x <- pick(d, c(trail_raw = "^transect$|^sendero$", km = "^kmtransect|^lugar$", common_es = "^name$|^nombre$|^commonnamespanish",
                 date = "^fecha", genus_raw = "^genero", species_raw = "^especi", len = "^longueur|^largo",
                 wid = "^largeur|^ancho", notes = "^notes|^notas"),
            need = c("date", "genus_raw", "species_raw"), path)
  x <- with_common(x, path, sh, d)
  x <- x[!is.na(clean_chr(x$genus_raw)) | !is.na(clean_chr(x$common_es)), ]
  x$date <- as_date_any(x$date)
  x$binomial_raw <- ifelse(is.na(x$genus_raw), NA, paste(x$genus_raw, ifelse(is.na(x$species_raw), "sp.", x$species_raw)))
  x$binomial <- clean_binomial(x$binomial_raw, syn)
  x$common_es <- clean_chr(x$common_es)
  x$trail <- canon_trail(x$trail_raw)
  x$balise <- norm_code(x$km)
  x$len <- num(sub("\\s*cm.*", "", x$len)); x$wid <- num(sub("\\s*cm.*", "", x$wid))
  x
}

# Encounter trend of one species: Poisson rate per survey hour, as an index where the fitted first year = 100.
# index = the yearly rates on that scale. Zero-count years are valid; the fit stays positive.
trend_index <- function(n, hours, year) {
  b <- stats::coef(suppressWarnings(stats::glm(n ~ I(year - year[1]) + offset(log(hours)), family = stats::poisson())))
  list(index = 100 * (n / hours) / exp(b[[1]]), trend = 100 * exp(b[[2]] * (year - year[1])))
}

# Reserve butterfly checklist: every taxon of the reference list, `present` = ticked in the RIO BIGAL column.
read_butterflies <- function(path, syn = NULL) {
  sh <- find_sheet(path, "especies|qry")
  d <- read_text(path, sh)
  x <- pick(d, c(family = "^strfamilia", subfamily = "^strsubfamilia", genus = "^strgenero", species = "^strespecie",
                 subspecies = "^strsubespecie", present = "^riobigal", previous = "^strnombreanterior"),
            need = c("family", "genus", "species", "present"), path)
  for (v in names(x)) x[[v]] <- clean_chr(x[[v]])
  x <- x[!is.na(x$genus), ]  # shortcut: drops 10 ticked Hedylidae rows that have no name; keep them once the partners name them
  x$present <- !is.na(x$present)
  # the family is blank on some rows: take it from another row of the same genus
  fam <- x[!is.na(x$family), ]
  miss <- is.na(x$family)
  x$family[miss] <- fam$family[match(x$genus[miss], fam$genus)]
  x$binomial <- ifelse(is.na(x$species), paste(x$genus, "sp."), paste(x$genus, x$species))
  x$class <- "Insecto"; x$order <- "Lepidoptera"; x$ec <- NA  # no Red List of Ecuador for butterflies
  x
}

# Reserve bird checklist: one row per species, no dates or places. Family and order come from ref/taxonomy.csv (load_db).
BIRD_ABUNDANCE <- c("A", "VC", "C", "FC", "U", "R", "VR")  # most to least abundant
read_birds <- function(path, syn = NULL) {
  sh <- find_sheet(path, "birds|aves")
  d <- read_text(path, sh)
  x <- pick(d, c(common_en = "^englishname", common_es = "^spanishname", binomial_raw = "^scientificname", habitat = "^habitat",
                 iucn = "^iucn", ec = "^ecredlist", evidence = "^evidence", abundance = "^abundance"),
            need = c("binomial_raw", "habitat", "iucn", "ec", "evidence", "abundance"), path)
  x <- with_common(x, path, sh, d)
  x$binomial <- clean_binomial(x$binomial_raw)
  x <- x[!is.na(x$binomial) & !duplicated(x$binomial), ]  # a species listed twice keeps its first row
  x$genus <- sub(" .*", "", x$binomial); x$class <- "Ave"
  for (v in c("common_en", "common_es", "habitat")) x[[v]] <- clean_chr(x[[v]])
  for (v in c("iucn", "ec", "abundance")) x[[v]] <- toupper(clean_chr(x[[v]]))
  # "Sp,R,P" and "Sp,P,R" are the same evidence: always written in the order P, R, Sp
  ev <- strsplit(tolower(ifelse(is.na(x$evidence), "", x$evidence)), "[^a-z]+")
  x$evidence <- vapply(ev, function(v) paste(c("P", "R", "Sp")[c("p", "r", "sp") %in% v], collapse = "+"), "")
  x
}

load_ref <- function(dir = "ref") {
  syn <- utils::read.csv(file.path(dir, "synonyms.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  tax <- utils::read.csv(file.path(dir, "taxonomy.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  fam <- utils::read.csv(file.path(dir, "family_order.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  wf <- file.path(dir, "weather_hourly.csv.gz")  # ERA5 reanalysis, tools/fetch_weather.R
  wx <- if (file.exists(wf)) utils::read.csv(gzfile(wf), stringsAsFactors = FALSE) else NULL
  list(syn = syn, tax = tax, fam = fam, wx = wx)
}

# Locate each workbook in a folder by name pattern (friends may bump version suffixes like "PU 61" -> "PU 62").
FILE_PATTERNS <- c(photos = "global", monkeys = "primates|monos", herps = "herpeto", tracks = "tracks|huellas",
                   balises = "coordenadas", butterflies = "butterfly|mariposa", birds = "birds|aves")
find_files <- function(dir) {
  f <- list.files(dir, pattern = "\\.xlsx$", full.names = TRUE)
  f <- f[!grepl("^~\\$", basename(f))]
  # an old and a new version can both match: the higher "PU nn" in the name wins, then the newest file. Dates alone fail on Drive,
  # where the old workbooks were uploaded after the new ones. shortcut: a new version without a PU number loses to one that has it
  pu <- suppressWarnings(as.integer(sub(".*PU ?([0-9]+).*", "\\1", basename(f)))); pu[is.na(pu)] <- 0L
  f <- f[order(pu, file.mtime(f), decreasing = TRUE)]
  vapply(FILE_PATTERNS, function(p) f[grep(p, basename(f), ignore.case = TRUE)[1]] %||% NA_character_, "")
}
