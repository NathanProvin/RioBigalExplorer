# Coordinate parsing and trail geometry. Reserve sits in UTM zone 18 South (EPSG:32718).

utm_to_lonlat <- function(e, n) {
  out <- matrix(NA_real_, length(e), 2)
  ok <- !is.na(e) & !is.na(n) & e > 1e5 & e < 9e5 & n > 9e6 & n < 1e7
  if (any(ok)) {
    p <- sf::st_as_sf(data.frame(e = e[ok], n = n[ok]), coords = c("e", "n"), crs = 32718)
    out[ok, ] <- sf::st_coordinates(sf::st_transform(p, 4326))
  }
  data.frame(lon = out[, 1], lat = out[, 2])
}

# Official monitoring points: title rows, then ID | CODIGO | X | Y | TRAMO in UTM metres.
read_points_xlsx <- function(path) {
  d <- suppressMessages(readxl::read_excel(path, sheet = 1, col_types = "text", skip = 2, .name_repair = "unique_quiet"))
  x <- pick(d, c(code = "^codigo$", e = "^x$", n = "^y$", trail = "^tramo$"), need = c("code", "e", "n", "trail"), path)
  x <- x[!is.na(x$code), ]
  ll <- utm_to_lonlat(num(x$e), num(x$n))
  x$lon <- ll$lon; x$lat <- ll$lat
  # the sheets call DAN 1-6 Payamino Trail, the point list calls them Main Track
  x$trail[x$trail %in% "Main Track"] <- "Payamino Trail"
  x
}

# Partner's camera list, one per line: "C1 : 18 M 229000 9940000 - Altura: 900 m" -> camera_id, lat, lon, alt
parse_cameras <- function(lines) {
  m <- regmatches(lines, regexec("^\\s*(.+?)\\s*:\\s*18\\s*M\\s+(\\d{6})\\s+(\\d{7})\\D*(\\d+)\\s*m\\s*$", lines, perl = TRUE))
  m <- do.call(rbind, m[lengths(m) == 5])
  ll <- utm_to_lonlat(as.numeric(m[, 3]), as.numeric(m[, 4]))
  data.frame(camera_id = toupper(m[, 2]), lat = round(ll$lat, 6), lon = round(ll$lon, 6), alt = as.numeric(m[, 5]))
}

# Random position around a camera, dense near it and thinning outward with no visible edge: truncated exponential distance
# (about 95% within 50 m). The reserve is near the equator, so 1 degree = 111 320 m both ways.
scatter_camera <- function(lat, lon, mean_m = 17, cap_m = 75) {
  a <- stats::runif(length(lat), 0, 2 * pi)
  d <- -mean_m * log(1 - stats::runif(length(lat)) * (1 - exp(-cap_m / mean_m)))
  data.frame(lat = lat + d * sin(a) / 111320, lon = lon + d * cos(a) / 111320)
}

# Field-sheet spellings of balise prefixes -> PDF prefixes
CODE_ALIAS <- c(DAM = "DAN", PNS = "SAL", PNST = "SAL", PALM = "BEN", BRRS = "VAL")
# Misnumbered in the partners' point list: these two sit at the start of Piha Trail, before PIA 3
CODE_FIX <- c("PIA 24" = "PIA 1", "PIA 25" = "PIA 2")

# "SAL 1", "PNS13", "Bam 3" -> "SAL 1", "SAL 13", "BAM 3"
norm_code <- function(x) {
  x <- toupper(trimws(x))
  m <- regmatches(x, regexec("^([A-Z]{2,4})\\s*(\\d{1,3})$", x))
  vapply(m, function(v) {
    if (length(v) != 3) return(NA_character_)
    p <- if (v[2] %in% names(CODE_ALIAS)) CODE_ALIAS[[v[2]]] else v[2]
    code <- paste(p, as.integer(v[3]))
    if (code %in% names(CODE_FIX)) CODE_FIX[[code]] else code
  }, character(1))
}

# Balises = official point list + the few codes only known from older GPS work (ref/balises_extra.csv),
# altitude from ref/balise_alt.csv (tools/fetch_elevation.R).
build_balises <- function(xlsx_path, extra_csv = "ref/balises_extra.csv", alt_csv = "ref/balise_alt.csv") {
  x <- read_points_xlsx(xlsx_path)
  x$code <- ifelse(is.na(norm_code(x$code)), toupper(x$code), norm_code(x$code))
  e <- utils::read.csv(extra_csv, stringsAsFactors = FALSE)
  b <- rbind(x[, c("code", "trail", "lon", "lat")], e[!e$code %in% x$code, c("code", "trail", "lon", "lat")])
  a <- if (file.exists(alt_csv)) utils::read.csv(alt_csv, stringsAsFactors = FALSE)
  b$alt <- if (!is.null(a)) a$alt[match(b$code, a$code)] else NA_real_
  b$num <- as.integer(sub("^\\D+", "", b$code))
  b[order(b$trail, b$code, b$num), ]
}

# One polyline per code prefix (a trail can have several prefixes), balises connected in numeric order.
trail_lines <- function(balises) {
  b <- balises[!is.na(balises$num) & !is.na(balises$trail), ]
  b$prefix <- sub(" \\d+$", "", b$code)
  split(b[order(b$prefix, b$num), c("lon", "lat", "trail", "prefix")], b$prefix[order(b$prefix, b$num)])
}
