# Re-runnable: family and order of every bird genus in the checklist, from iNaturalist, added to ref/taxonomy.csv.
# The birds workbook has no family column. Genera already in the file are kept, so re-running only adds new ones.
# Run from project root: Rscript tools/fetch_bird_taxonomy.R
Sys.setenv(DATA_SOURCE = "local")
source("R/geo.R"); source("R/data_clean.R"); source("R/data_sync.R")
tax <- load_ref()$tax
b <- read_birds(find_files("data")[["birds"]])
todo <- setdiff(b$genus, tax$genus)
cat(length(todo), "genera to add\n"); if (!length(todo)) quit()

# every active bird taxon (iNaturalist taxon 3) of one rank
taxa <- function(rank) {
  out <- NULL; page <- 1
  repeat {
    Sys.sleep(1.1)  # iNaturalist asks for <= 1 request / second
    r <- jsonlite::fromJSON(sprintf("https://api.inaturalist.org/v1/taxa?taxon_id=3&rank=%s&per_page=200&page=%d", rank, page))
    out <- rbind(out, r$results[, c("id", "name", "ancestor_ids")])
    if (nrow(out) >= r$total_results) return(out)
    page <- page + 1
  }
}
fam <- taxa("family"); ord <- taxa("order"); gen <- taxa("genus")
anc <- function(ids, up) up$name[match(intersect(ids, up$id)[1], up$id)]
g <- gen[match(todo, gen$name), ]
new <- data.frame(genus = todo, family = vapply(g$ancestor_ids, anc, "", up = fam), order = vapply(g$ancestor_ids, anc, "", up = ord), class = "Ave")
miss <- is.na(new$family) | is.na(new$order)
if (any(miss)) cat("not found, add by hand:", paste(new$genus[miss], collapse = ", "), "\n")
utils::write.csv(rbind(tax, new[!miss, ]), "ref/taxonomy.csv", row.names = FALSE, quote = FALSE, fileEncoding = "UTF-8")
cat(sum(!miss), "added\n")
