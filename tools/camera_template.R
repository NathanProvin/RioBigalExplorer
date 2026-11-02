# One-off: the form asking the field team where each camera stands (data/Camera_positions_to_fill.xlsx).
# Needs writexl (dev only, not on the server). Run from project root: Rscript tools/camera_template.R
source("R/geo.R"); source("R/data_clean.R")
p <- read_photos(find_files("data")[["photos"]], NULL)
p <- p[!is.na(p$camera) & p$camera != "?", ]
d <- do.call(rbind, lapply(split(p, p$camera), function(x) data.frame(
  `Cámara` = x$camera[1], Fotos = nrow(x),
  `Primera foto` = as.character(min(x$date, na.rm = TRUE)), `Última foto` = as.character(max(x$date, na.rm = TRUE)),
  `Punto de monitoreo (ej. DAN 10)` = "", `UTM X (si no hay punto)` = "", `UTM Y (si no hay punto)` = "",
  `¿Se movió? (sí/no; si sí, una fila por posición, con fechas)` = "", Notas = "", check.names = FALSE)))
d <- d[order(-d$Fotos), ]
writexl::write_xlsx(d, "data/Camera_positions_to_fill.xlsx")
cat(nrow(d), "cameras written\n")
