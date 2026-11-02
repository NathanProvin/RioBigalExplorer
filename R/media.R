# Species pictures + English common names (ref/species_media.csv, built by tools/fetch_species_images.R).
# Pictures live in www/species/ and are served as "species/<file>".

SPECIES_MEDIA <- if (file.exists("ref/species_media.csv"))
  utils::read.csv("ref/species_media.csv", stringsAsFactors = FALSE, encoding = "UTF-8") else
  data.frame(binomial = character(), file = character(), common_en = character(), license = character(), attribution = character(), inat_url = character())

sp_media <- function(binomial) SPECIES_MEDIA[match(binomial, SPECIES_MEDIA$binomial), ]
sp_img <- function(binomial) { f <- sp_media(binomial)$file; ifelse(is.na(f) | !file.exists(file.path("www/species", f)), NA, paste0("species/", f)) }

# Common name in the current language: English from iNaturalist, Spanish from the field sheets
sp_common <- function(binomial, common_es, lang) {
  en <- sp_media(binomial)$common_en
  out <- if (lang == "en") ifelse(is.na(en), common_es, en) else ifelse(is.na(common_es), en, common_es)
  ifelse(is.na(out), "", paste0(toupper(substr(out, 1, 1)), substring(out, 2)))  # sentence case, not Title Case
}

# Round profile picture; falls back to a silhouette of the animal group on a cream disc
sp_avatar <- function(binomial, class = NA, size = 64, ring = NULL, family = NA) {
  src <- sp_img(binomial)
  style <- sprintf("width:%dpx;height:%dpx;%s", size, size, if (!is.null(ring)) sprintf("box-shadow:0 0 0 3px %s;", ring) else "")
  m <- sp_media(binomial)
  if (!is.na(src))
    return(htmltools::tags$img(class = "sp-avatar", src = src, style = style, loading = "lazy",
                               title = if (!is.na(m$attribution)) paste0(m$attribution, " · iNaturalist")))
  ico <- if (identical(class, "Mamífero")) "paw" else herp_icon(family)
  htmltools::span(class = "sp-avatar sp-avatar-empty", style = style, html_icon(ico, "#8FA88A", paste0(round(size * 0.5), "px")))
}

# Butterfly page: nested inventory for the treemap (family > subfamily > genus > species > subspecies).
# v = taxa inside (tile area), n = species inside, or subspecies for a species. Family and subfamily tiles show their largest child's photo.
BF_LEVELS <- c("family", "subfamily", "genus", "binomial", "subspecies")
bf_node <- function(d, lev = 1) {
  nm <- d[[BF_LEVELS[lev]]][1]
  node <- list(name = nm, rank = lev, v = nrow(d),
               n = if (lev <= 3) length(unique(d$binomial)) else if (lev == 4) sum(!is.na(d$subspecies)) else 0)
  if (lev < 5) {
    key <- BF_LEVELS[lev + 1]; d <- d[!is.na(d[[key]]), ]
    if (nrow(d)) {
      kids <- unname(lapply(split(d, d[[key]]), bf_node, lev + 1))
      node$kids <- kids[order(-vapply(kids, `[[`, 0, "v"))]
    }
  }
  # photos stop at the genus to keep the bundle small; a species tile has one only if that species already has a photo
  src <- if (lev == 3) paste(nm, "sp.") else if (lev == 4) nm
  if (!is.null(src) && !is.na(sp_img(src))) {
    node$img <- sp_img(src); node$credit <- sp_media(src)$attribution
  } else if (lev < 3) for (k in node$kids) if (!is.null(k$img)) { node$img <- k$img; node$credit <- k$credit; break }
  node
}
bf_tree <- function(a, col) {
  d <- a[a$present & !is.na(a$family), ]
  d$subfamily[is.na(d$subfamily)] <- "—"
  fams <- unname(lapply(split(d, d$family), function(f) { n <- bf_node(f); n$col <- col[[n$name]]; n }))
  fams[order(-vapply(fams, `[[`, 0, "v"))]
}
# Every species of the reference list, observed or not, by family and subfamily; names and flags are packed into strings
# so one-species groups keep their shape in JSON. Families with no named observed species (Hedylidae) are left out:
# their ticked rows have no names, so showing them all as unseen would be false.
bf_grid <- function(a, col) {
  a <- a[!is.na(a$family), ]
  a$subfamily[is.na(a$subfamily)] <- "—"
  # one square per species, even when its subspecies sit in different subfamilies: observed rows win
  s <- a[order(!a$present), ]; s <- s[!duplicated(paste(s$family, s$binomial)), c("family", "subfamily", "binomial", "present")]
  fam_n <- tapply(s$present, s$family, sum)
  fams <- names(sort(fam_n[fam_n > 0], decreasing = TRUE))
  unname(lapply(fams, function(f) {
    d <- s[s$family == f, ]; subs <- names(sort(table(d$subfamily), decreasing = TRUE))
    shades <- grDevices::colorRampPalette(c(col[[f]], "#FFFFFF"))(10)[c(1, 3, 5)]
    list(name = f, col = col[[f]], subs = unname(lapply(seq_along(subs), function(i) {
      x <- d[d$subfamily == subs[i], ]; x <- x[order(-x$present, x$binomial), ]
      list(name = subs[i], col = shades[(i - 1) %% 3 + 1], sp = paste(x$binomial, collapse = "|"),
           obs = paste(as.integer(x$present), collapse = ""))
    })))
  }))
}

# Butterfly branch of the Overview tree. Inventory only (no record counts), open down to species.
# Species show their genus photo, flagged.
BF_TREE_COL <- "#C9A227"
bf_branch <- function(a) {
  d <- a[a$present & !is.na(a$family), ]; d <- d[!duplicated(d$binomial), ]
  style <- list(color = BF_TREE_COL)
  lbl <- function(size, italic = FALSE) list(show = TRUE, fontSize = size, fontStyle = if (italic) "italic" else "normal", color = BF_TREE_COL)
  fams <- unname(lapply(split(d, d$family), function(f) {
    gens <- unname(lapply(split(f, f$genus), function(g) {
      img <- sp_img(paste(g$genus[1], "sp."))
      pic <- if (!is.na(img)) list(img = img, genus_photo = TRUE)
      c(list(name = g$genus[1], inv = TRUE, n = nrow(g), itemStyle = style, label = lbl(9, TRUE),
             children = unname(lapply(g$binomial, function(s) c(list(name = s, inv = TRUE, itemStyle = style, symbolSize = 5, label = lbl(8, TRUE)), pic)))), pic)
    }))
    list(name = f$family[1], inv = TRUE, n = nrow(f), itemStyle = style, label = lbl(10), children = gens)
  }))
  list(name = "Lepidoptera", inv = TRUE, n = nrow(d), itemStyle = style, label = lbl(11), children = fams)
}
