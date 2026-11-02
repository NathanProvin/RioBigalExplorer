# One-off (re-runnable): altitude of every monitoring point (Copernicus 90 m surface model, Open-Meteo elevation API,
# free, no key). Re-run when points are added to the coordinates workbook.
# Run from project root: Rscript tools/fetch_elevation.R
source("R/geo.R"); source("R/data_clean.R")
b <- build_balises(find_files("data")[["balises"]], alt_csv = "")
chunks <- split(seq_len(nrow(b)), ceiling(seq_len(nrow(b)) / 50))  # fromJSON only treats text under 2 084 bytes as a URL
alt <- unlist(lapply(chunks, function(i) {
  Sys.sleep(1)
  url <- sprintf("https://api.open-meteo.com/v1/elevation?latitude=%s&longitude=%s",
                 paste(round(b$lat[i], 6), collapse = ","), paste(round(b$lon[i], 6), collapse = ","))
  jsonlite::fromJSON(url)$elevation
}))
stopifnot(length(alt) == nrow(b), all(alt > 300 & alt < 2500))  # sanity: the reserve sits around 1 000 m
utils::write.csv(data.frame(code = b$code, alt = round(alt)), "ref/balise_alt.csv", row.names = FALSE)
cat(nrow(b), "points, altitude", paste(range(round(alt)), collapse = "-"), "m\n")
