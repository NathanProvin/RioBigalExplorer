# Ecuador Red List category of every monitored species, from BIOWEB Ecuador (PUCE, bioweb.bio). Birds carry theirs in the partners' file.
# Only national lists are used (`is_local`; BIOWEB's `is_from_ecuador` is wrong for the mammal list), never the global IUCN one.
# Species it doesn't know stay blank.
# Rewrites ref/redlist_ec.csv: re-run it when new species appear. Run from project root: Rscript tools/fetch_ec_redlist.R
Sys.setenv(DATA_SOURCE = "local")
source("R/geo.R"); source("R/data_clean.R"); source("R/data_sync.R")
# names used in the field sheets -> the name BIOWEB files them under (each is listed there as a synonym)
ALIAS <- c("Mustela africana" = "Neogale africana", "Pecari tajacu" = "Dicotyles tajacu", "Microsciurus mimulus" = "Leptosciurus mimulus",
           "Mazama zamora" = "Mazama americana", "Mazama murelia" = "Passalites nemorivagus", "Saimiri cassiquiarensis" = "Saimiri macrodon",
           "Nymphargus puyoensis" = "Nymphargus mariae", "Hypodactylus nigrovittatus" = "Niceforonia nigrovittata",
           "Hypsiboas punctatus" = "Boana punctata", "Potamites cochranae" = "Gelanesaurus cochranae")
SITE <- c("Anfibio" = 2, "Reptil" = 3, "Mamífero" = 4)

db <- load_db(); o <- build_obs(db, read_stations())
o <- o[!is.na(o$binomial) & !is.na(o$class) & !grepl(" sp\\.$", o$binomial) & o$binomial != "Homo sapiens", ]
sp <- unique(o[, c("binomial", "class")])

# about 2 minutes: one request at a time, waiting as long as the service asks (429 + Retry-After)
fetch <- function(name, site) {
  url <- sprintf("https://api.bioweb.bio/api/public/taxon/species/%s?withDetails=true&websiteId=%d", utils::URLencode(name, reserved = TRUE), site)
  for (try in 1:4) {
    r <- tryCatch(curl::curl_fetch_memory(url), error = function(e) NULL)
    if (!is.null(r) && r$status_code %in% c(200L, 404L)) return(r)
    wait <- if (!is.null(r)) suppressWarnings(as.numeric(curl::parse_headers_list(r$headers)[["retry-after"]])) else 5
    Sys.sleep(if (length(wait) && !is.na(wait)) min(wait + 1, 90) else 30)
  }
  stop("no answer for ", name, ": nothing written, run again")
}
res <- Map(function(n, c) fetch(if (n %in% names(ALIAS)) ALIAS[[n]] else n, SITE[[c]]), sp$binomial, sp$class)

rows <- lapply(seq_along(res), function(i) {
  row <- data.frame(binomial = sp$binomial[i], ec = NA, list = NA, assessed = NA)
  if (res[[i]]$status_code == 404L) { cat("  - unknown to BIOWEB:", sp$binomial[i], "\n"); return(row) }
  t <- jsonlite::fromJSON(rawToChar(res[[i]]$content), simplifyVector = FALSE)$threatStatuses
  t <- Filter(function(x) !is.null(x$threat_status) && !is.null(x$redList), t)
  latest <- function(x) x[[order(vapply(x, function(a) a$evaluated_at %||% "", ""), decreasing = TRUE)[1]]]
  ec <- Filter(function(x) isTRUE(x$is_local) && x$redList$id != 1, t)  # 1 = IUCN
  if (length(unique(vapply(ec, `[[`, "", "threat_status"))) > 1)
    cat("  several:", sp$binomial[i], paste(vapply(ec, function(x) paste(x$threat_status, x$evaluated_at %||% "?", x$redList$name, if (isTRUE(x$is_active)) "*"), ""), collapse = " | "), "\n")
  if (length(ec)) { b <- latest(ec); row$ec <- b$threat_status; row$list <- b$redList$name; row$assessed <- b$evaluated_at %||% NA }
  row
})
out <- do.call(rbind, rows)
utils::write.csv(out[order(out$binomial), ], "ref/redlist_ec.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat(sum(!is.na(out$ec)), "/", nrow(out), "species with an Ecuadorian category\n")
