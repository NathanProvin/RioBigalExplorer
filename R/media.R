# Species pictures + English common names (ref/species_media.csv, built by tools/fetch_species_images.R).
# Pictures live in www/species/ and are served as "species/<file>".

SPECIES_MEDIA <- if (file.exists("ref/species_media.csv"))
  utils::read.csv("ref/species_media.csv", stringsAsFactors = FALSE, encoding = "UTF-8") else
  data.frame(binomial = character(), file = character(), common_en = character(), license = character(), attribution = character(), inat_url = character())

SPECIES_MEDIA$file[!file.exists(file.path("www/species", SPECIES_MEDIA$file))] <- NA
sp_media <- function(binomial) SPECIES_MEDIA[match(binomial, SPECIES_MEDIA$binomial), ]
# Checklist species without a bundled picture: a link to iNaturalist's open-data photos, loaded by the visitor's browser only when shown.
# Links and credits come from tools/fetch_photo_links.R, so nothing calls the iNaturalist API while the app runs.
SPECIES_PHOTOS <- if (file.exists("ref/species_photos.csv")) utils::read.csv("ref/species_photos.csv", stringsAsFactors = FALSE, encoding = "UTF-8") else
  data.frame(binomial = character(), photo = character(), license = character(), attribution = character())
# picture and credit by name, worked out once; "(c) Name, some rights reserved (CC BY-NC), uploaded by Name" -> "(c) Name, CC BY-NC"
PHOTOS <- local({
  m <- SPECIES_MEDIA[!is.na(SPECIES_MEDIA$file), ]; p <- SPECIES_PHOTOS[!SPECIES_PHOTOS$binomial %in% m$binomial, ]
  key <- c(m$binomial, p$binomial); by <- gsub("\\s+", " ", c(m$attribution, p$attribution)); lic <- c(m$license, p$license)
  list(img = stats::setNames(c(sprintf("species/%s", m$file), sprintf("https://inaturalist-open-data.s3.amazonaws.com/photos/%s", sub(".", "/small.", p$photo, fixed = TRUE))), key),
       credit = stats::setNames(ifelse(is.na(by), NA, paste0(sub(",? (some|no) rights reserved.*", "", by), ", ", ifelse(lic == "cc0", "CC0", toupper(sub("cc-", "CC ", lic))))), key))
})
sp_img <- function(binomial) unname(PHOTOS$img[as.character(binomial)])
sp_credit <- function(binomial) unname(PHOTOS$credit[as.character(binomial)])

# Threat category = Red Lists of Ecuador only, never the global IUCN one. Monitored species: ref/redlist_ec.csv (tools/fetch_ec_redlist.R);
# birds carry theirs in their workbook. NA = not on a list we have.
REDLIST_EC <- utils::read.csv("ref/redlist_ec.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
sp_ec <- function(binomial) REDLIST_EC$ec[match(binomial, REDLIST_EC$binomial)]

# The one definition of a species count: identified to species, so no blanks and no "Genus sp."
is_sp <- function(binomial) !is.na(binomial) & !grepl(" sp\\.$", binomial)
# Species per origin (no species has two), for the totals and the line under them
species_parts <- function(binomial, inv) Filter(function(n) n > 0, list(monitored = length(unique(binomial[is_sp(binomial)])),
  birds = sum(inv$class == "Ave"), butterflies = sum(inv$class == "Insecto")))
parts_line <- function(p, lang) if (length(p) < 2) "" else
  paste(mapply(function(k, n) sprintf(tr(paste0("n_", k), lang), n), names(p), p), collapse = " · ")

# Common name in the current language: English from iNaturalist (birds: from their list), Spanish from the field sheets
sp_common <- function(binomial, common_es, lang, en = sp_media(binomial)$common_en) {
  out <- if (lang == "en") ifelse(is.na(en), common_es, en) else ifelse(is.na(common_es), en, common_es)
  ifelse(is.na(out), "", paste0(toupper(substr(out, 1, 1)), substring(out, 2)))  # sentence case, not Title Case
}

# Round profile picture; falls back to a silhouette of the animal group on a cream disc
sp_avatar <- function(binomial, class = NA, size = 64, ring = NULL, family = NA) {
  src <- sp_img(binomial); credit <- sp_credit(binomial)
  style <- sprintf("width:%dpx;height:%dpx;%s", size, size, if (!is.null(ring)) sprintf("box-shadow:0 0 0 3px %s;", ring) else "")
  if (!is.na(src))
    return(htmltools::tags$img(class = "sp-avatar", crossorigin = "anonymous", src = src, style = style, loading = "lazy",
                               title = if (!is.na(credit)) paste0(credit, " · iNaturalist")))
  ico <- if (identical(class, "Mamífero")) "paw" else if (identical(class, "Ave")) "crow" else herp_icon(family)
  htmltools::span(class = "sp-avatar sp-avatar-empty", style = style, html_icon(ico, "#8FA88A", paste0(round(size * 0.5), "px")))
}

# Butterfly and bird pages: nested inventory for the treemap, one rank per level (genus is always rank 3, species rank 4).
# v = taxa inside (tile area), n = species inside, or subspecies for a species. Tiles above the species without their own photo show their largest child's.
BF_LEVELS <- c("family", "subfamily", "genus", "binomial", "subspecies")
BD_LEVELS <- c("order", "family", "genus", "binomial")
bf_node <- function(d, lev = 1, keys = BF_LEVELS, lab = identity) {
  nm <- d[[keys[lev]]][1]
  node <- list(name = if (lev == 4) lab(nm) else nm, rank = lev, v = nrow(d),
               n = if (lev <= 3) length(unique(d$binomial)) else if (lev == 4) sum(!is.na(d$subspecies)) else 0)
  if (lev < length(keys)) {
    key <- keys[lev + 1]; d <- d[!is.na(d[[key]]), ]
    if (nrow(d)) {
      kids <- unname(lapply(split(d, d[[key]]), bf_node, lev + 1, keys, lab))
      node$kids <- kids[order(-vapply(kids, `[[`, 0, "v"))]
    }
  }
  # bundled photos stop at the genus; species tiles use theirs or a linked one (sp_img)
  src <- if (lev == 3) paste(nm, "sp.") else if (lev == 4) nm
  if (!is.null(src) && !is.na(sp_img(src))) {
    node$img <- sp_img(src); node$credit <- sp_credit(src)
  } else if (lev < 4) {  # borrowed from inside, a bundled (hand-checked) photo first
    k <- Filter(function(k) !is.null(k$img), node$kids); k <- k[order(vapply(k, function(k) startsWith(k$img, "https:"), NA))]
    if (length(k)) node[c("img", "credit")] <- k[[1]][c("img", "credit")]
  }
  node
}
bf_tree <- function(a, col) {
  d <- a[a$present & !is.na(a$family), ]
  d$subfamily[is.na(d$subfamily)] <- "—"
  fams <- unname(lapply(split(d, d$family), function(f) { n <- bf_node(f); n$col <- col[[n$name]]; n }))
  fams[order(-vapply(fams, `[[`, 0, "v"))]
}
bd_tree <- function(b, lab = identity) {
  ords <- unname(lapply(split(b, b$order), function(o) { n <- bf_node(o, keys = BD_LEVELS, lab = lab); n$col <- unname(BD_COL[n$name]) %|NA|% BD_OTHER; n }))
  ords[order(-vapply(ords, `[[`, 0, "v"))]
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

# Everything the Overview tree needs, as one flat table (www/tree.js builds the branches): a row per species, monitored or from a checklist
taxo_data <- function(o, inv, lang, nm = identity) {
  k <- c("class", "order", "family", "genus", "binomial", "ec")
  o <- o[!is.na(o$binomial) & !is.na(o$class), ]
  n <- table(o$binomial); m <- o[!duplicated(o$binomial), ]; if (is.null(m$genus)) m$genus <- sub(" .*", "", m$binomial)
  d <- rbind(m[k], inv[k]); d[c("order", "family")][is.na(d[c("order", "family")])] <- "?"
  d <- d[order(match(d$class, names(CLASS_COL))), ]
  own <- sp_img(d$binomial); g <- paste(d$genus, "sp."); img <- ifelse(is.na(own), sp_img(g), own)
  rank <- function(v) { f <- factor(v); list(l = I(levels(f)), i = I(as.integer(f))) }
  cl <- unique(d$class)
  c(lapply(stats::setNames(d[k[1:4]], k[1:4]), rank),
    list(name = I(nm(d$binomial)), key = I(d$binomial), sp = I(as.integer(is_sp(d$binomial))), n = I(as.integer(ifelse(d$binomial %in% names(n), n[d$binomial], 0))),
         ec = I(d$ec), img = I(img), own = I(!is.na(own)), credit = I(ifelse(is.na(own), sp_credit(g), sp_credit(d$binomial))),
         cls = stats::setNames(lapply(cl, function(x) list(label = trv(x, "cls", lang), col = CLASS_COL[[x]], icon = icon_uri(CLASS_ICON[[x]], "#FBF8F0"))), cl),
         ec_col = as.list(IUCN_COL)))
}
