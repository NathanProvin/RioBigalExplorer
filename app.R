# RioBigal Explorer — wildlife monitoring dashboard for the Reserva Biológica del Río Bigal.
# Files in R/ are sourced automatically by Shiny. Run locally: shiny::runApp()
library(shiny)
library(bslib)
# The server function defines many closures; byte-compiling them for every new session cost ~2.5 s per visitor
invisible(compiler::enableJIT(0))

DB0 <- load_db()  # parsed once per process; sessions share it until someone hits "refresh"

# Taxonomy/date columns every source table gets so the same filters apply everywhere
prep_src <- function(d, tax, class = "Mamífero", fam = NULL) {
  d$genus <- sub(" .*", "", d$binomial)
  if (is.null(d$family)) d$family <- tax$family[match(d$genus, tax$genus)]
  if (is.null(d$class)) d$class <- class
  d$order <- tax$order[match(d$genus, tax$genus)]
  d$ec <- sp_ec(d$binomial)
  if (!is.null(fam)) d$order <- ifelse(is.na(d$order), fam$order[match(d$family, fam$family)], d$order)
  d$year <- as.integer(format(d$date, "%Y"))
  d$month <- as.integer(format(d$date, "%m"))
  d$ym <- as.Date(format(d$date, "%Y-%m-01"))
  d
}

asset <- function(f) paste0(f, "?v=", as.integer(file.mtime(file.path("www", f))))
month_choices <- function(lang) stats::setNames(1:12, vapply(sprintf("m%02d", 1:12), tr, "", lang = lang))

ui <- page_navbar(
  id = "nav", window_title = "RioBigal Explorer", theme = bigal_theme(), fillable = "map", lang = "es",
  title = tags$span(class = "brand", bsicons::bs_icon("feather"), tags$span(HTML("<span class='brand-rio'>Rio</span>Bigal"), tags$b("Explorer"))),
  header = tags$head(
    # version from the file date: browsers otherwise keep old copies after an update, and charts built by new code fail
    tags$link(rel = "stylesheet", href = asset("styles.css")), tags$script(src = asset("app.js")), tags$script(src = asset("charts.js")), tags$script(src = asset("butterflies.js")), tags$script(src = asset("tree.js")),
    # PDF export (client side snapshot of the current page)
    tags$script(src = "https://cdn.jsdelivr.net/npm/html-to-image@1.11.11/dist/html-to-image.js", defer = NA),
    tags$script(src = "https://cdn.jsdelivr.net/npm/jspdf@2.5.1/dist/jspdf.umd.min.js", defer = NA),
    # 3D terrain view (map layers panel)
    tags$script(src = "https://cdn.jsdelivr.net/npm/maplibre-gl@4.7.1/dist/maplibre-gl.js", defer = NA),
    tags$link(rel = "stylesheet", href = "https://cdn.jsdelivr.net/npm/maplibre-gl@4.7.1/dist/maplibre-gl.css"),
    tags$link(rel = "icon", href = "data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 16 16'><circle cx='8' cy='8' r='7' fill='%231E4D2B'/></svg>")
  ),
  sidebar = sidebar(
    id = "sb", width = 290, open = "closed", class = "filters",
    title = tags$div(class = "sb-title", bsicons::bs_icon("funnel"), tt("filters")),
    tip(sliderInput("f_years", tt("years"), min = 2007, max = 2025, value = c(2007, 2025), sep = "", ticks = FALSE), "tip_f_years"),
    tip(selectizeInput("f_class", tt("class"), choices = NULL, multiple = TRUE, options = list(placeholder = "—")), "tip_f_class"),
    tip(selectizeInput("f_family", tt("family"), choices = NULL, multiple = TRUE, options = list(placeholder = "—")), "tip_f_family"),
    tip(selectizeInput("f_species", tt("species"), choices = NULL, multiple = TRUE,
                       options = list(placeholder = tr("search_species"), openOnFocus = FALSE, maxOptions = 30)), "tip_f_species"),
    tip(selectizeInput("f_months", tt("months"), choices = month_choices("es"), multiple = TRUE, options = list(placeholder = "—")), "tip_f_months"),
    tip(input_switch("f_threat", tagList(tags$span(class = "iucn-dot"), tt("threatened_only")), FALSE), "tip_f_threat"),
    tip(actionButton("f_reset", tagList(bsicons::bs_icon("arrow-counterclockwise"), tt("reset_filters")), class = "btn-reset w-100"), "tip_f_reset"),
    tags$hr(),
    uiOutput("filter_summary"),
    tags$div(class = "credits", tt("made_by"), " Nathan Provin · ",
             tags$a(href = "https://github.com/NathanProvin/RioBigalExplorer", target = "_blank", rel = "noopener",
                    bsicons::bs_icon("github"), "GitHub"))
  ),
  nav_panel(tt("nav_map"), value = "map", icon = bsicons::bs_icon("globe-americas"), map_ui()),
  nav_panel(tt("nav_overview"), value = "overview", icon = bsicons::bs_icon("grid-1x2"), stats_ui$panorama()),
  nav_panel(tt("nav_species"), value = "species", icon = bsicons::bs_icon("search-heart"), stats_ui$species()),
  nav_panel(tt("nav_cameras"), value = "cameras", icon = bsicons::bs_icon("camera"), stats_ui$cameras()),
  nav_panel(tt("nav_primates"), value = "primates", icon = bsicons::bs_icon("tree"), stats_ui$primates()),
  nav_panel(tt("nav_herps"), value = "herps", icon = bsicons::bs_icon("droplet"), stats_ui$herps()),
  nav_panel(tt("nav_tracks"), value = "tracks", icon = bsicons::bs_icon("signpost-split"), stats_ui$tracks()),
  nav_panel(tt("nav_butterflies"), value = "butterflies", icon = html_icon("butterfly"), stats_ui$butterflies()),
  nav_panel(tt("nav_birds"), value = "birds", icon = html_icon("crow"), stats_ui$birds()),
  # shortcut: Data quality tab hidden, the bar has no room with Butterflies and Birds; bring it back once there is a place for it
  # nav_panel(tt("nav_quality"), value = "quality", icon = bsicons::bs_icon("clipboard-check"), stats_ui$quality()),
  nav_spacer(),
  nav_item(tip(radioButtons("names", NULL, inline = TRUE, choiceNames = list(tt("names_latin"), tt("names_common")),
                            choiceValues = c("latin", "common")), "tip_names", "bottom")),
  nav_item(tip(tags$button(id = "pdf_export", type = "button", class = "btn-pdf", bsicons::bs_icon("arrow-down"), tags$span("PDF")),
               "tip_pdf", "bottom")),
  nav_item(tip(radioButtons("lang", NULL, c(ES = "es", EN = "en"), inline = TRUE), "tip_lang", "bottom")),
  nav_item(uiOutput("synced", inline = TRUE)),
  nav_item(tip(actionButton("refresh", NULL, icon = bsicons::bs_icon("arrow-repeat"), class = "btn-nav"), "tip_refresh", "bottom")),
  nav_item(tip(tags$button(id = "fs_toggle", type = "button", class = "btn btn-default btn-nav", `aria-label` = "Full screen",
                           tags$span(class = "fs-on", bsicons::bs_icon("arrows-fullscreen")),
                           tags$span(class = "fs-off", bsicons::bs_icon("fullscreen-exit"))), "tip_fullscreen", "bottom"))
)

server <- function(input, output, session) {
  lang <- reactive(input$lang %||% "es")
  # Deep links: .../#species opens that page
  observe({
    h <- sub("^#", "", session$clientData$url_hash)
    if (nzchar(h)) nav_select("nav", h)
  })
  # ...?lang=en opens the app in English
  observeEvent(session$clientData$url_search, {
    q <- parseQueryString(session$clientData$url_search)
    if (isTRUE(q$lang %in% c("es", "en"))) updateRadioButtons(session, "lang", selected = q$lang)
  }, once = TRUE)
  observeEvent(lang(), {
    set_language(session, lang())
    updateSelectizeInput(session, "f_months", choices = month_choices(lang()), selected = isolate(input$f_months))
  })

  db <- reactiveVal(DB0)
  stations <- reactiveVal(tryCatch(read_stations(), error = function(e) {
    showNotification(conditionMessage(e), type = "error"); data.frame(camera_id = character(), lat = numeric(), lon = numeric(), alt = numeric(), set_at = character())
  }))

  observeEvent(input$refresh, {
    id <- showNotification(tr("syncing", lang()), duration = NULL, type = "message")
    new <- tryCatch(load_db(prev = db()), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    removeNotification(id)
    if (is.null(new)) return()
    DB0 <<- new; db(new)
    try(stations(read_stations()))
    if (length(new$errors)) showNotification(tagList(tags$b(tr("load_errors", lang())), tags$br(), paste(new$errors, collapse = "; ")),
                                             type = "warning", duration = 12)
    else showNotification(tr("synced_ok", lang()), type = "message", duration = 3)
  })
  # icon only: the date moved to the hover text so the bar fits on one row
  output$synced <- renderUI(tags$span(class = "synced", title = paste(tr("last_sync", lang()), format(db()$synced, "%d/%m %H:%M")), bsicons::bs_icon("cloud-check")))

  # identical for every visitor until the data or the camera stations change: cached app-wide (bindCache)
  obs_all <- reactive(build_obs(db(), stations())) |> bindCache(db()$synced, stations())
  src_all <- reactive({
    d <- db(); tax <- d$tax
    list(photos = prep_src(d$photos, tax), monkeys = prep_src(d$monkeys, tax),
         herps = prep_src(d$herps, tax, class = NULL, fam = d$fam), tracks = prep_src(d$tracks, tax))
  }) |> bindCache(db()$synced)

  inv_all <- reactive(build_inv(db())) |> bindCache(db()$synced)
  # Every taxon of the site, monitored or from a checklist, once: the names, the filter choices and the clicks on the tree read this table
  taxa <- reactive({
    k <- c("class", "family", "binomial", "common_es", "common_en")
    o <- obs_all(); o <- o[!is.na(o$binomial) & !o$binomial %in% "Homo sapiens", ]
    o <- o[order(is.na(o$common_es)), ]; o <- o[!duplicated(o$binomial), ]; o$common_en <- sp_media(o$binomial)$common_en
    t <- rbind(o[k], inv_all()[k]); t <- t[order(t$binomial), ]
    t$common <- sp_common(t$binomial, t$common_es, lang(), t$common_en)
    t
  })

  # Species display names: Latin (identity) or common name in the current language. binomial stays the key everywhere.
  spn <- reactive({
    if (!identical(input$names, "common")) return(identity)
    b <- taxa()$binomial; lab <- taxa()$common
    lab[!nzchar(lab)] <- b[!nzchar(lab)]  # no common name: keep the Latin one
    d <- lab %in% lab[duplicated(lab)]; lab[d] <- sprintf("%s (%s)", lab[d], b[d])  # labels must stay unique (axes, factor levels)
    tab <- stats::setNames(lab, b)
    function(x) { v <- unname(tab[as.character(x)]); ifelse(is.na(v), as.character(x), v) }
  })

  # ---- global filters ----
  observe({
    o <- obs_all(); y <- range(o$year, na.rm = TRUE)
    updateSliderInput(session, "f_years", min = y[1], max = y[2], value = y)
  })
  observe({
    cl <- intersect(names(CLASS_COL), taxa()$class)
    updateSelectizeInput(session, "f_class", choices = stats::setNames(cl, trv(cl, "cls", lang())), selected = isolate(input$f_class))
  })
  observe({
    o <- taxa(); if (length(input$f_class)) o <- o[o$class %in% input$f_class, ]
    updateSelectizeInput(session, "f_family", choices = sort(unique(stats::na.omit(o$family))), selected = isolate(input$f_family))
  })
  # the browser only knows the species it has listed so far, so a selection has to travel with the choices
  set_species <- function(selected) {
    o <- taxa()
    if (length(input$f_class)) o <- o[o$class %in% input$f_class, ]
    if (length(input$f_family)) o <- o[o$family %in% input$f_family, ]
    b <- o$binomial; nm <- spn()
    # the label carries both names so typing either one finds the species
    other <- if (identical(input$names, "common")) b else o$common
    lab <- ifelse(nzchar(other) & other != nm(b), paste(nm(b), other, sep = " · "), nm(b))
    updateSelectizeInput(session, "f_species", choices = stats::setNames(b, lab), selected = selected, server = TRUE,
                         options = list(placeholder = tr("search_species", lang()), openOnFocus = FALSE, maxOptions = 30))
  }
  observe(set_species(isolate(input$f_species)))
  observeEvent(input$f_reset, {
    y <- range(obs_all()$year, na.rm = TRUE)
    updateSliderInput(session, "f_years", value = y)
    for (id in c("f_class", "f_family", "f_species", "f_months")) updateSelectizeInput(session, id, selected = character())
    update_switch("f_threat", value = FALSE)
  })
  # A click on a species in the overview tree sets the filter
  observeEvent(input$sunburst_click, {
    o <- taxa(); k <- input$sunburst_click
    if (k %in% o$binomial) set_species(k)
    else if (k %in% o$family) updateSelectizeInput(session, "f_family", selected = k)
    else if (k %in% o$class) updateSelectizeInput(session, "f_class", selected = k)
  })

  # what is asked of the animal itself: also applies to the checklists, which have no dates
  taxon_ok <- function(d) {
    keep <- rep(TRUE, nrow(d))
    if (length(input$f_class)) keep <- keep & d$class %in% input$f_class
    if (length(input$f_family)) keep <- keep & d$family %in% input$f_family
    if (length(input$f_species)) keep <- keep & d$binomial %in% input$f_species
    if (isTRUE(input$f_threat)) keep <- keep & d$ec %in% IUCN_THREAT
    keep
  }
  apply_filters <- function(d) {
    keep <- taxon_ok(d)
    y <- input$f_years
    if (length(y) == 2) keep <- keep & (is.na(d$year) | (d$year >= y[1] & d$year <= y[2]))
    if (length(input$f_months)) keep <- keep & d$month %in% as.integer(input$f_months)
    keep <- keep & !d$binomial %in% "Homo sapiens"  # people in camera photos are never shown
    d[keep, ]
  }
  obs <- reactive(apply_filters(obs_all())) |> debounce(300)
  src <- reactive(lapply(src_all(), apply_filters)) |> debounce(300)
  inv <- reactive({ i <- inv_all(); i[taxon_ok(i), ] }) |> debounce(300)

  output$filter_summary <- renderUI({
    o <- obs(); l <- lang(); p <- species_parts(o$binomial, inv())
    tags$div(class = "summary",
      lapply(names(SOURCE_COL), function(s) tags$div(class = "sum-row",
        tags$span(class = "sum-ico", html_icon(SOURCE_ICON[[s]], SOURCE_COL[[s]])),
        tags$span(tr(paste0("src_", s), l)), tags$b(format(sum(o$source == s), big.mark = " ")))),
      tags$div(class = "sum-row total", tags$span(tr("species_n", l)), tags$b(format(sum(unlist(p)), big.mark = " "))),
      tags$div(class = "sum-parts", parts_line(p, l)))
  })

  map_server(input, output, session, obs, db, stations, lang, spn)
  stats_server(input, output, session, obs, src, inv, taxon_ok, db, stations, lang, spn)
}

shinyApp(ui, server)
