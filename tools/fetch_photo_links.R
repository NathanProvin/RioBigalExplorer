# Re-runnable: one openly licensed iNaturalist photo per checklist species (birds, butterflies) that has none in www/species.
# Only the link and the credit are stored (ref/species_photos.csv): the visitor's browser loads the pictures it shows from
# iNaturalist's open-data bucket, so the app stays small and never calls the API. Rows already found are kept.
# Run from project root: Rscript tools/fetch_photo_links.R
Sys.setenv(DATA_SOURCE = "local")
for (f in c("geo", "data_clean", "data_sync", "icons", "media")) source(sprintf("R/%s.R", f), encoding = "UTF-8")
OK_LICENSES <- c("cc0", "cc-by", "cc-by-sa", "cc-by-nc")
OPEN_DATA <- "^https://inaturalist-open-data\\.s3\\.amazonaws\\.com/photos/"
out_csv <- "ref/species_photos.csv"

inv <- build_inv(load_db())
old <- if (file.exists(out_csv)) utils::read.csv(out_csv, stringsAsFactors = FALSE, encoding = "UTF-8")
todo <- setdiff(inv$binomial[is.na(sp_media(inv$binomial)$file)], old$binomial)
cat(length(todo), "species to look up\n")

api <- function(path) {
  Sys.sleep(1.1)  # iNaturalist asks for <= 1 request / second
  tryCatch(jsonlite::fromJSON(paste0("https://api.inaturalist.org/v1/", path), simplifyVector = FALSE)$results, error = function(e) { cat("  !", conditionMessage(e), "\n"); NULL })
}
row_of <- function(b, p) if (!is.null(p) && isTRUE(p$license_code %in% OK_LICENSES) && grepl(OPEN_DATA, p$url %||% ""))
  data.frame(binomial = b, photo = sub("/square\\.", ".", sub(OPEN_DATA, "", p$url)), license = p$license_code, attribution = gsub("\\s+", " ", p$attribution))
found <- list(); ids <- character()  # ids: taxa whose default photo isn't open, looked at again below
take <- function(b, t) { r <- row_of(b, t$default_photo); if (is.null(r)) ids[b] <<- t$id else found[[b]] <<- r }

# 1. every species observed in Ecuador, 500 per request: covers most names with a dozen calls
for (taxon in c(3, 47224)) for (page in 1:8) {
  r <- api(sprintf("observations/species_counts?taxon_id=%d&place_id=7512&hrank=species&lrank=species&per_page=500&page=%d", taxon, page))
  for (x in r) if (x$taxon$name %in% todo) take(x$taxon$name, x$taxon)
  if (length(r) < 500) break
}
# 2. the others by name (older synonyms, species with no observation in the country); the search is fuzzy, so the name must match
rest <- setdiff(todo, c(names(found), names(ids))); cat(length(found), "found,", length(ids), "without an open default photo,", length(rest), "by name\n")
for (b in rest) {
  hit <- api(sprintf("taxa?q=%s&rank=species&per_page=1", utils::URLencode(b, reserved = TRUE)))
  if (length(hit) && b %in% c(hit[[1]]$name, hit[[1]]$matched_term)) take(b, hit[[1]])
}
# 3. first open photo among the taxon's others, 30 taxa per request
for (g in split(ids, (seq_along(ids) - 1) %/% 30)) for (t in api(paste0("taxa/", paste(g, collapse = ",")))) for (b in names(g)[g == t$id])
  for (p in t$taxon_photos) if (is.null(found[[b]])) found[[b]] <- row_of(b, p$photo)

res <- rbind(old, do.call(rbind, unname(found)))
utils::write.csv(res[order(res$binomial), ], out_csv, row.names = FALSE, fileEncoding = "UTF-8")
cat(nrow(res), "links; no photo:", paste(setdiff(todo, res$binomial), collapse = ", "), "\n")
