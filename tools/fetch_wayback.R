# One-off (re-runnable): the distinct satellite images Esri World Imagery Wayback holds over the reserve, for the map timeline.
# Wayback has ~200 releases since 2014, but most repeat the same picture here: each release's "tilemap" says which release
# really holds a tile, so only releases bringing new imagery are kept, with the capture date from the metadata service.
# Run from project root: Rscript tools/fetch_wayback.R   (about 2 minutes; free service, no key)
source("R/geo.R"); source("R/data_clean.R")
b <- build_balises(find_files("data")[["balises"]], alt_csv = "")
lat <- mean(range(b$lat, na.rm = TRUE)); lon <- mean(range(b$lon, na.rm = TRUE))
z <- 14  # ~10 m/px: the zoom the reserve is viewed at
x0 <- floor((lon + 180) / 360 * 2^z); y0 <- floor((1 - asinh(tan(lat * pi / 180)) / pi) / 2 * 2^z)
tiles <- expand.grid(dx = c(-1, 0, 1), dy = c(-1, 0, 1))  # 3 × 3 tiles ≈ 7 km square around the centre

cfg <- jsonlite::fromJSON("https://s3-us-west-2.amazonaws.com/config.maptiles.arcgis.com/waybackconfig.json")
rel <- data.frame(release = as.integer(names(cfg)),
                  published = as.Date(sub(".*Wayback (\\d{4}-\\d{2}-\\d{2}).*", "\\1", vapply(cfg, `[[`, "", "itemTitle"))),
                  meta = vapply(cfg, `[[`, "", "metadataLayerUrl"))
rel <- rel[order(rel$published), ]
base <- "https://wayback.maptiles.arcgis.com/arcgis/rest/services/World_Imagery/WMTS/1.0.0/default028mm/MapServer/tilemap"
key <- vapply(rel$release, function(r) paste(vapply(seq_len(nrow(tiles)), function(i) {
  m <- tryCatch(jsonlite::fromJSON(sprintf("%s/%d/%d/%d/%d", base, r, z, y0 + tiles$dy[i], x0 + tiles$dx[i])), error = function(e) NULL)
  if (is.null(m$select)) "" else as.character(m$select[1])
}, ""), collapse = "-"), "")
stopifnot(sum(nzchar(gsub("-", "", key))) > nrow(rel) / 2)  # most requests answered
keep <- rel[c(TRUE, key[-1] != key[-length(key)]), ]

# capture date of the picture at the centre, from that release's metadata layers (the one covering zoom z)
captured <- function(meta) {
  n <- length(jsonlite::fromJSON(paste0(meta, "?f=json"))$layers$id)
  for (l in seq_len(n) - 1) {
    q <- jsonlite::fromJSON(sprintf("%s/%d/query?f=json&geometry=%f,%f&geometryType=esriGeometryPoint&inSR=4326&spatialRel=esriSpatialRelIntersects&outFields=SRC_DATE,MinMapLevel,MaxMapLevel&returnGeometry=false",
                                    meta, l, lon, lat))
    a <- q$features$attributes
    if (length(a) && !is.na(a$SRC_DATE[1]) && a$MinMapLevel[1] <= z && a$MaxMapLevel[1] >= z)
      return(as.Date(as.character(a$SRC_DATE[1]), "%Y%m%d"))
  }
  as.Date(NA)
}
keep$captured <- do.call(c, lapply(keep$meta, function(m) tryCatch(captured(m), error = function(e) as.Date(NA))))
keep$captured[is.na(keep$captured)] <- keep$published[is.na(keep$captured)]  # no metadata: fall back to the release date
keep <- keep[!duplicated(keep$captured), ]
keep <- keep[order(keep$captured), c("release", "published", "captured")]
utils::write.csv(keep, "ref/wayback.csv", row.names = FALSE)
print(keep, row.names = FALSE)
