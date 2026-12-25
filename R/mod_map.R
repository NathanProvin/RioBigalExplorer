# Landing page: satellite map + floating toolbox (basemap, layers, colour by, time animation).

COLOR_BY <- c("source", "species", "class", "family", "trail", "moon", "hour", "year", "date", "prec")
OTHER_COL <- "#B8B3A3"
RAMP <- grDevices::colorRampPalette(c("#FBEFC5", "#E9B44C", "#C4502F", "#7A2618"))  # warm sequential, reads on satellite imagery
HOUR_COL <- c(night = "#2B3A67", twilight = "#D9822B", day = "#E8C547")
# Past satellite images over the reserve (Esri World Imagery Wayback, from 2014), shown by the timeline. Built by tools/fetch_wayback.R.
WAYBACK <- if (file.exists("ref/wayback.csv")) utils::read.csv("ref/wayback.csv", colClasses = c("integer", "Date", "Date"))
WAYBACK_URL <- "https://wayback.maptiles.arcgis.com/arcgis/rest/services/World_Imagery/WMTS/1.0.0/default028mm/MapServer/tile/%d/{z}/{y}/{x}"

map_ui <- function() {
  sw <- function(id, key, tipkey, value = TRUE, icon = NULL, col = NULL) {
    ico <- if (!is.null(icon)) htmltools::span(class = "sw-ico", html_icon(icon, col))
    tip(bslib::input_switch(id, htmltools::tagList(ico, tt(key)), value), tipkey, "right")
  }
  src_sw <- function(s) sw(paste0("lyr_", s), paste0("src_", s), paste0("tip_lyr_", s), icon = SOURCE_ICON[[s]], col = SOURCE_COL[[s]])
  htmltools::div(
    class = "map-wrap",
    leaflet::leafletOutput("map", height = "100%"),
    htmltools::div(
      class = "glass toolbox",
      bslib::accordion(
        id = "toolbox", open = FALSE, multiple = TRUE,
        bslib::accordion_panel(
          tt("layers"), value = "layers", icon = bsicons::bs_icon("layers"),
          htmltools::div(class = "base-row",
            tip(shiny::radioButtons("basemap", NULL, inline = TRUE, choiceNames = list(tt("base_sat"), tt("base_topo")),
                                    choiceValues = c("sat", "topo")), "tip_basemap", "right"),
            tip(htmltools::div(class = "btn-3d", shiny::checkboxInput("lyr_3d", "3D", FALSE)), "tip_lyr_3d", "right")),
          src_sw("photo"), src_sw("monkey"), src_sw("herp"), src_sw("track"),
          htmltools::hr(),
          sw("lyr_trails", "trails", "tip_lyr_trails"),
          sw("lyr_bal_names", "balise_names", "tip_lyr_bal_names", value = FALSE),
          sw("lyr_cam_names", "camera_names", "tip_lyr_cam_names", value = FALSE),
          sw("lyr_balises", "balises", "tip_lyr_balises", value = FALSE),
          sw("lyr_heat", "heatmap", "tip_lyr_heat", value = TRUE),
          htmltools::hr(),
          tip(shiny::selectInput("color_by", tt("color_by"), choices = stats::setNames(COLOR_BY, vapply(paste0("cb_", COLOR_BY), tr, "")),
                                 selectize = FALSE), "tip_color_by", "right")
        ),
        bslib::accordion_panel(
          tt("time_anim"), value = "time", icon = bsicons::bs_icon("play-circle"),
          sw("anim_on", "anim_enable", "tip_anim_enable", value = FALSE),
          shiny::conditionalPanel(
            "input.anim_on",
            shiny::sliderInput("anim_t", NULL, min = as.Date("2011-01-01"), max = Sys.Date(), value = as.Date("2011-01-01"),
                               step = 31, ticks = FALSE, animate = shiny::animationOptions(interval = 300)),
            tip(shiny::radioButtons("anim_mode", NULL, inline = TRUE,
                                    choiceNames = list(tt("anim_cumulative"), tt("anim_month")),
                                    choiceValues = c("cum", "month")), "tip_anim_mode")
          )
        )
      )
    ),
    # first visit only: www/app.js shows it and remembers that it was closed. Its text is intro_text in i18n/translation.csv
    htmltools::div(id = "intro", class = "glass intro", hidden = NA,
      htmltools::h2(tt("intro_title")), htmltools::p(tt("intro_text")),
      htmltools::tags$button(type = "button", class = "btn btn-primary btn-sm", tt("intro_ok"))),
    shiny::uiOutput("map_legend"),
    htmltools::div(class = "glass map-count", shiny::uiOutput("map_count", inline = TRUE))
  )
}

popup_html <- function(o, lang) {
  img <- sp_img(o$binomial)
  # a handful of distinct pills / icons: build each once and look them up (htmltools per record took ~9 s for 13k points)
  pills <- vapply(names(IUCN_COL), function(k) as.character(iucn_pill(k, lang)), "")
  pill <- unname(pills[o$ec %||% rep(NA, nrow(o))]); pill[is.na(pill)] <- ""
  icons <- vapply(SOURCE_ICON, function(i) as.character(html_icon(i)), "")
  sprintf("<div class='pop'>%s<div><div class='pop-src' style='--c:%s'>%s %s</div><b><i>%s</i></b> %s<br>%s<div class='pop-meta'>%s · %s<br>%s: %s</div></div></div>",
          ifelse(is.na(img), "", sprintf("<img class='pop-img' src='%s'>", img)),
          SOURCE_COL[o$source], unname(icons[o$source]),
          trv(o$source, "src", lang),
          ifelse(is.na(o$binomial), "?", o$binomial), pill, sp_common(o$binomial, o$common_es, lang),
          format(o$date, "%d/%m/%Y"), ifelse(is.na(o$trail), ifelse(is.na(o$station), "", o$station), o$trail),
          tr("location", lang), trv(ifelse(is.na(o$prec), "none", o$prec), "prec", lang))
}

hour_period <- function(h) ifelse(is.na(h), NA, ifelse(h < 5 | h >= 19, "night", ifelse(h < 6 | h >= 18, "twilight", "day")))

# Colour for each record + legend description, for the "colour by" choice
color_scheme <- function(o, by, lang, nm = identity) {
  cat_top <- function(v, labels = v, n = 7, pal = PAL) {
    top <- names(utils::head(sort(table(v), decreasing = TRUE), n))
    col <- ifelse(v %in% top, pal[match(v, top)], OTHER_COL)
    lab <- labels[match(top, v)]
    list(col = col, legend = data.frame(label = c(lab, if (any(!v %in% top)) tr("other", lang)),
                                        col = c(pal[seq_along(top)], if (any(!v %in% top)) OTHER_COL), italic = FALSE))
  }
  switch(by,
    source = list(col = unname(SOURCE_COL[o$source]),
                  legend = data.frame(label = trv(names(SOURCE_COL), "src", lang), col = unname(SOURCE_COL), italic = FALSE,
                                      icon = unname(SOURCE_ICON))),
    species = { r <- cat_top(o$binomial, nm(o$binomial)); r$legend$italic <- identical(nm, identity); r },
    class = { k <- names(CLASS_COL)[names(CLASS_COL) %in% o$class]
              list(col = ifelse(is.na(o$class), OTHER_COL, unname(CLASS_COL[o$class])),
                   legend = data.frame(label = trv(k, "cls", lang), col = unname(CLASS_COL[k]), italic = FALSE)) },
    family = cat_top(o$family),
    trail = list(col = ifelse(is.na(TRAIL_COL[o$trail]), OTHER_COL, unname(TRAIL_COL[o$trail])),
                 legend = data.frame(label = c(names(TRAIL_COL)[names(TRAIL_COL) %in% o$trail], tr("no_trail", lang)),
                                     col = c(unname(TRAIL_COL)[names(TRAIL_COL) %in% o$trail], OTHER_COL), italic = FALSE)),
    moon = { lit <- (1 - cos(2 * pi * (seq_along(MOON_ES) - 1) / 8)) / 2
             pc <- grDevices::colorRampPalette(c("#34453A", "#8FA88A", "#F1E3AE"))(101)[round(lit * 100) + 1]
             list(col = ifelse(is.na(o$moon), OTHER_COL, pc[as.integer(o$moon)]),
                  legend = data.frame(label = trv(MOON_ES, "moon", lang), col = pc, italic = FALSE, img = MOON_URI)) },
    hour = { p <- hour_period(o$hour)
             list(col = ifelse(is.na(p), OTHER_COL, unname(HOUR_COL[p])),
                  legend = data.frame(label = c(tr("p_night", lang), tr("p_twilight", lang), tr("p_day", lang), tr("no_time", lang)),
                                      col = c(unname(HOUR_COL), OTHER_COL), italic = FALSE)) },
    year = , date = {
      v <- if (by == "year") o$year else as.numeric(o$date)
      r <- range(v, na.rm = TRUE); pal <- RAMP(100)
      k <- pmin(100, pmax(1, round(99 * (v - r[1]) / max(1, diff(r))) + 1))
      lab <- if (by == "year") r else format(as.Date(r, origin = "1970-01-01"), "%m/%Y")
      list(col = ifelse(is.na(v), OTHER_COL, pal[k]), ramp = list(from = lab[1], to = lab[2], cols = pal[c(1, 33, 66, 100)])) },
    prec = cat_top(o$prec, trv(o$prec, "prec", lang), 6)
  )
}

map_server <- function(input, output, session, obs, db, stations, lang, spn) {
  hist_shown <- NA  # Wayback release currently drawn over the satellite basemap
  output$map <- leaflet::renderLeaflet({
    hist_shown <<- NA
    b <- db()$balises
    leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE, zoomControl = FALSE)) |>
      leaflet::addProviderTiles("Esri.WorldImagery", group = "sat") |>
      leaflet::addProviderTiles("Esri.WorldTopoMap", group = "topo") |>
      leaflet::hideGroup(if (identical(shiny::isolate(input$basemap), "topo")) "sat" else "topo") |>
      htmlwidgets::onRender("function(el, x){ L.control.zoom({position:'bottomright'}).addTo(this); }") |>
      leaflet::addScaleBar(position = "bottomright", options = leaflet::scaleBarOptions(imperial = FALSE)) |>
      leaflet::fitBounds(min(b$lon, na.rm = TRUE), min(b$lat, na.rm = TRUE), max(b$lon, na.rm = TRUE), max(b$lat, na.rm = TRUE))
  })
  shiny::observeEvent(input$basemap, {
    other <- setdiff(c("sat", "topo"), input$basemap)
    leaflet::leafletProxy("map") |> leaflet::showGroup(input$basemap) |> leaflet::hideGroup(other)
  }, ignoreInit = TRUE)

  # Timeline on: the satellite image of that time (latest capture before the date; the oldest one before 2014)
  hist_img <- shiny::reactive({
    if (!length(WAYBACK) || !nrow(WAYBACK) || !isTRUE(input$anim_on) || is.null(input$anim_t)) return(NULL)
    WAYBACK[max(1, findInterval(as.Date(input$anim_t), WAYBACK$captured)), ]
  })
  shiny::observe({
    w <- hist_img(); r <- if (is.null(w)) NA else w$release
    if (identical(r, hist_shown)) return()  # the slider moves every 300 ms: only swap tiles when the image changes
    hist_shown <<- r
    p <- leaflet::leafletProxy("map") |> leaflet::removeTiles("sat_hist")
    if (!is.na(r)) leaflet::addTiles(p, sprintf(WAYBACK_URL, r), layerId = "sat_hist", group = "sat",
                                     attribution = "Esri World Imagery Wayback")
  })

  # 3D terrain view (www/app.js): MapLibre over the leaflet map, trails and balises draped on the relief
  shiny::observeEvent(input$lyr_3d, {
    if (!isTRUE(input$lyr_3d)) return(session$sendCustomMessage("map3d", list(on = FALSE)))
    b <- db()$balises; b <- b[!is.na(b$lon) & !is.na(b$lat), ]
    feat <- function(geom, props) list(type = "Feature", properties = props, geometry = geom)
    col <- function(t) { v <- unname(TRAIL_COL[t]); ifelse(is.na(v), "#FFFFFF", v) }
    trails <- lapply(unname(trail_lines(b)), function(ln)
      feat(list(type = "LineString", coordinates = unname(Map(c, ln$lon, ln$lat))), list(col = col(ln$trail[1]))))
    pts <- lapply(seq_len(nrow(b)), function(i)
      feat(list(type = "Point", coordinates = c(b$lon[i], b$lat[i])), list(code = b$code[i], col = col(b$trail[i]))))
    session$sendCustomMessage("map3d", list(on = TRUE, trails = list(type = "FeatureCollection", features = trails),
                                            balises = list(type = "FeatureCollection", features = pts)))
  }, ignoreInit = TRUE)

  # Colour-by labels follow the language
  shiny::observeEvent(lang(), {
    shiny::updateSelectInput(session, "color_by", choices = stats::setNames(COLOR_BY, vapply(paste0("cb_", COLOR_BY), tr, "", lang = lang())),
                             selected = shiny::isolate(input$color_by))
  }, ignoreInit = TRUE)

  # Trails and balises
  shiny::observe({
    b <- db()$balises
    p <- leaflet::leafletProxy("map") |> leaflet::clearGroup("trails") |> leaflet::clearGroup("balises") |> leaflet::clearGroup("bal_names")
    if (isTRUE(input$lyr_bal_names))
      p <- leaflet::addCircleMarkers(p, b$lon, b$lat, radius = 2, stroke = FALSE, fillColor = "#FFFFFF", fillOpacity = 0.9,
                                     group = "bal_names", label = b$code,
                                     labelOptions = leaflet::labelOptions(permanent = TRUE, direction = "top", offset = c(0, -2),
                                                                          className = "bal-label"))
    if (isTRUE(input$lyr_trails)) {
      for (ln in trail_lines(b)) {
        col <- unname(TRAIL_COL[ln$trail[1]]) %||% "#FFFFFF"
        p <- leaflet::addPolylines(p, ln$lon, ln$lat, color = col, weight = 3, opacity = 0.9, group = "trails",
                                   label = ln$trail[1], highlightOptions = leaflet::highlightOptions(weight = 6, bringToFront = TRUE))
      }
    }
    if (isTRUE(input$lyr_balises))
      p <- leaflet::addCircleMarkers(p, b$lon, b$lat, radius = 3, color = "#FFFFFF", weight = 1, fillColor = unname(TRAIL_COL[b$trail]),
                                     fillOpacity = 1, group = "balises",
                                     label = sprintf("%s · %s%s", b$code, b$trail, ifelse(is.na(b$alt), "", paste0(" · ", b$alt, " m"))))
  })

  # Observations shown on the map = global filters + layer switches + animation time
  map_obs <- shiny::reactive({
    o <- obs()
    keep <- c(photo = isTRUE(input$lyr_photo), monkey = isTRUE(input$lyr_monkey), herp = isTRUE(input$lyr_herp), track = isTRUE(input$lyr_track))
    o <- o[o$source %in% names(keep)[keep] & !is.na(o$lat), ]
    if (isTRUE(input$anim_on) && !is.null(input$anim_t)) {
      t <- as.Date(format(input$anim_t, "%Y-%m-01"))
      o <- if (identical(input$anim_mode, "month")) o[!is.na(o$ym) & o$ym == t, ] else o[!is.na(o$ym) & o$ym <= t, ]
    }
    o
  })
  # Colours are computed on the unanimated selection so they stay fixed while the timeline plays
  scheme <- shiny::reactive({
    o <- obs(); o <- o[!is.na(o$lat), ]
    list(o = o, s = color_scheme(o, input$color_by %||% "source", lang(), spn()))
  })
  rec_col <- function(o) { sc <- scheme(); sc$s$col[match(o$rid, sc$o$rid)] }

  shiny::observe({
    o <- map_obs(); l <- lang(); by <- input$color_by %||% "source"; nm <- spn()
    p <- leaflet::leafletProxy("map") |> leaflet::clearGroup("obs") |> leaflet::clearGroup("heat")
    if (!nrow(o)) return()
    if (isTRUE(input$lyr_heat)) {
      leaflet.extras::addHeatmap(p, o$lon, o$lat, intensity = 1, radius = 15, blur = 18, max = 1, minOpacity = 0.15, group = "heat",
                                 gradient = HEAT_GRADIENT)
      return()
    }
    o$col <- rec_col(o)
    d <- o
    if (nrow(d)) {
      # shape cue besides colour: tracks = hollow ring, direct observations = filled dot
      tr_ <- d$source == "track"
      # popups are built on click (map_marker_click): sending 13k popup HTML strings made the first load ~10 s slower
      p <- leaflet::addCircleMarkers(p, d$lon, d$lat, radius = ifelse(tr_, 4.5, 4), stroke = TRUE, weight = ifelse(tr_, 1.8, 0.8),
                                     color = ifelse(tr_, d$col, "#FFFFFF"), fillColor = d$col, fillOpacity = ifelse(tr_, 0.15, 0.9),
                                     group = "obs", layerId = paste0("r", d$rid), label = ifelse(is.na(d$binomial), "?", nm(d$binomial)))
    }
  })

  shiny::observeEvent(input$map_marker_click, {
    id <- input$map_marker_click$id
    if (is.null(id) || !startsWith(id, "r")) return()
    o <- obs(); r <- o[o$rid == as.integer(sub("^r", "", id)), ]
    if (!nrow(r)) return()
    leaflet::leafletProxy("map") |> leaflet::clearPopups() |> leaflet::addPopups(r$lon, r$lat, popup_html(r, lang()))
  })

  output$map_legend <- shiny::renderUI({
    s <- scheme()$s; l <- lang(); by <- input$color_by %||% "source"
    if (isTRUE(input$lyr_heat)) return(NULL)
    body <- if (!is.null(s$ramp)) htmltools::div(class = "leg-ramp",
                htmltools::span(s$ramp$from), htmltools::span(class = "ramp", style = sprintf("background:linear-gradient(90deg,%s)", paste(s$ramp$cols, collapse = ","))),
                htmltools::span(s$ramp$to)) else
      lapply(seq_len(nrow(s$legend)), function(i) {
        lg <- s$legend[i, ]
        sw <- if (!is.null(lg$img) && !is.na(lg$img)) htmltools::tags$img(src = lg$img, class = "leg-moon") else
          if (!is.null(lg$icon) && !is.na(lg$icon)) htmltools::span(class = "leg-ico", html_icon(lg$icon, lg$col)) else
            htmltools::span(class = "legend-dot", style = paste0("background:", lg$col))
        htmltools::div(class = "leg-row", sw, htmltools::span(class = if (isTRUE(lg$italic)) "fst-italic", lg$label))
      })
    htmltools::div(class = "glass map-legend", htmltools::div(class = "leg-title", tr(paste0("cb_", by), l)), body)
  })

  output$map_count <- shiny::renderUI({
    o <- map_obs(); l <- lang()
    t <- if (isTRUE(input$anim_on) && !is.null(input$anim_t)) htmltools::span(class = "count-date", paste(tr(sprintf("m%02d", as.integer(format(input$anim_t, "%m"))), l), format(input$anim_t, "%Y")))
    # photos whose camera has no position yet are invisible: say so
    hidden <- if (isTRUE(input$lyr_photo)) sum(obs()$source == "photo" & is.na(obs()$lat)) else 0
    hint <- if (hidden > 0) htmltools::span(class = "count-hint", bsicons::bs_icon("camera"), sprintf(tr("photos_hidden", l), format(hidden, big.mark = " ")))
    w <- hist_img()
    img <- if (!is.null(w) && !identical(input$basemap, "topo"))
      htmltools::span(class = "count-hint count-img", bsicons::bs_icon("image"), sprintf(tr("imagery_from", l), format(w$captured, "%m/%Y")),
                      if (as.Date(input$anim_t) < w$captured) paste0(" (", tr("imagery_oldest", l), ")"))
    htmltools::tagList(t, htmltools::tags$b(format(nrow(o), big.mark = " ")), tr("records", l), " · ",
                       htmltools::tags$b(length(unique(o$binomial[is_sp(o$binomial)]))), tr("species_map", l), hint, img)
  })

  # Animation slider follows the data's date range
  shiny::observe({
    r <- range(obs()$ym, na.rm = TRUE)
    if (all(is.finite(r))) shiny::updateSliderInput(session, "anim_t", min = r[1], max = r[2], value = r[1])
  })

  # Camera names: an option, drawn like the marker names but in the camera colour
  shiny::observe({
    st <- stations()
    p <- leaflet::leafletProxy("map") |> leaflet::clearGroup("stations")
    if (nrow(st) && isTRUE(input$lyr_cam_names))
      leaflet::addCircleMarkers(p, st$lon, st$lat, radius = 3, stroke = FALSE, fillColor = "#E8C547", fillOpacity = 1,
                                group = "stations", label = st$camera_id,
                                labelOptions = leaflet::labelOptions(permanent = TRUE, direction = "top", offset = c(0, -2), className = "cam-label"))
  })
}
