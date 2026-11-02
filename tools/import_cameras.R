# One-off (re-runnable): camera positions from the partner's Word document -> stations.csv, on Drive and in data/.
# Coordinates stay in those private files, never in git. Cameras not in the document keep their current position.
# Run from project root: Rscript tools/import_cameras.R
Sys.setenv(DATA_SOURCE = "drive")
source("R/geo.R"); source("R/data_clean.R"); source("R/data_sync.R")
doc <- list.files("data", "camaras.*\\.docx$", full.names = TRUE, ignore.case = TRUE)[1]
con <- unz(doc, "word/document.xml", "rb"); x <- rawToChar(readBin(con, "raw", 5e6)); close(con)
Encoding(x) <- "UTF-8"
cams <- parse_cameras(strsplit(gsub("<[^>]+>", "", gsub("</w:p>", "\n", x, fixed = TRUE)), "\n")[[1]])

b <- build_balises(find_files("data")[["balises"]])
stopifnot(nrow(cams) == 14, !anyDuplicated(cams$camera_id),
          cams$lat > min(b$lat) - 0.01, cams$lat < max(b$lat) + 0.01, cams$lon > min(b$lon) - 0.01, cams$lon < max(b$lon) + 0.01)

old <- read_stations()
cams$set_at <- format(Sys.time(), "%Y-%m-%d %H:%M")
st <- rbind(old[!old$camera_id %in% cams$camera_id, c("camera_id", "lat", "lon", "alt", "set_at")], cams[, c("camera_id", "lat", "lon", "alt", "set_at")])
write_stations(st)
utils::write.csv(st, file.path(LOCAL_DIR, STATIONS), row.names = FALSE)
back <- read_stations()
stopifnot(setequal(back$camera_id, st$camera_id), all(abs(back$lat[match(st$camera_id, back$camera_id)] - st$lat) < 1e-6))
cat(nrow(back), "stations on Drive:", paste(back$camera_id, collapse = ", "), "\n")
