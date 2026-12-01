# =============================================================================
# Dashboard Copernicus Marine (CMEMS) - Shiny
# =============================================================================

library(shiny)
library(bslib)
library(plotly)
library(DT)
library(dplyr)
library(tidyr)
library(lubridate)

DATA_DIR <- "data"
dir.create(DATA_DIR, showWarnings = FALSE)

VARIABLES <- list(
  sst = list(
    label    = "Température de surface (SST)",
    dataset  = "cmems_mod_glo_phy-thetao_anfc_0.083deg_P1D-m",
    variable = "thetao", depth = 0.494, unit = "°C", colors = "RdYlBu"
  ),
  zos = list(
    label    = "Hauteur de mer géostrophique (zos)",
    dataset  = "cmems_mod_glo_phy_anfc_0.083deg_P1D-m",
    variable = "zos", depth = NULL, unit = "m", colors = "RdBu"
  ),
  sla = list(
    label    = "Anomalie du niveau de la mer (SLA, DUACS)",
    dataset  = "cmems_obs-sl_glo_phy-ssh_my_allsat-l4-duacs-0.125deg_P1D-m",
    variable = "sla", depth = NULL, unit = "m", colors = "RdBu"
  ),
  vagues = list(
    label    = "Hauteur significative des vagues (VHM0)",
    dataset  = "cmems_mod_glo_wav_anfc_0.083deg_PT3H-i",
    variable = "VHM0", depth = NULL, unit = "m", colors = "PuBu"
  )
)

ZONES <- list(
  "Méditerranée"         = c(xmin = -6,  xmax = 36,  ymin = 30, ymax = 46),
  "Golfe de Gascogne"    = c(xmin = -10, xmax = -1,  ymin = 43, ymax = 49),
  "Manche / Mer du Nord" = c(xmin = -5,  xmax = 9,   ymin = 49, ymax = 58),
  "Mondial"              = c(xmin = -180, xmax = 180, ymin = -80, ymax = 90)
)

as_date_any <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, c("POSIXct", "POSIXt"))) return(as.Date(x))
  as.Date(x, origin = "1970-01-01")
}

load_netcdf <- function(path, variable) {
  if (!requireNamespace("terra", quietly = TRUE)) {
    stop("Le package 'terra' est requis pour lire les fichiers NetCDF.")
  }
  r <- tryCatch(
    terra::rast(path, subds = variable),
    error = function(e) terra::rast(path)
  )
  tt <- terra::time(r)
  if (is.null(tt) || anyNA(tt)) tt <- seq_len(terra::nlyr(r))
  tt <- as_date_any(tt)

  d <- terra::as.data.frame(r, xy = TRUE, na.rm = TRUE)
  names(d)[1:2] <- c("lon", "lat")
  val_cols <- setdiff(names(d), c("lon", "lat"))
  layer_idx <- match(val_cols, names(r))
  layer_idx[is.na(layer_idx)] <- seq_along(val_cols)[is.na(layer_idx)]
  names(d)[match(val_cols, names(d))] <- paste0("t", seq_along(val_cols))

  d |>
    pivot_longer(cols = starts_with("t"), names_to = "tstep", values_to = "value") |>
    mutate(
      tstep = as.integer(sub("^t", "", tstep)),
      date  = as_date_any(tt[layer_idx[tstep]]),
      value = as.numeric(value)
    ) |>
    select(lon, lat, date, value)
}

generate_demo <- function() {
  set.seed(42)
  lons <- seq(-6, 36, by = 0.5)
  lats <- seq(30, 46, by = 0.5)
  dates <- seq(today() - years(1), today(), by = "3 days")

  grid <- expand_grid(lon = lons, lat = lats) |>
    mutate(base = 21 - 0.25 * (lat - 30) + 1.5 * sin(2 * pi * lon / 25))

  expand_grid(grid, date = dates) |>
    mutate(
      value = base +
        6 * sin(2 * pi * (yday(date) - 200) / 365.25) +
        rnorm(n(), sd = 0.4)
    ) |>
    select(lon, lat, date, value)
}

ui <- page_sidebar(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  title = tagList(
    tags$span("🌊 Dashboard Copernicus Marine", class = "fs-4 fw-bold")
  ),

  sidebar = sidebar(
    selectInput(
      "variable", "Variable",
      choices = setNames(names(VARIABLES), sapply(VARIABLES, `[[`, "label"))
    ),
    selectInput("zone", "Zone géographique", choices = names(ZONES)),
    dateRangeInput(
      "daterange", "Période",
      start = today() - years(1), end = today(),
      min = today() - years(3), max = today()
    ),
    actionButton("reload", "Recharger les données", class = "btn-primary w-100"),
    uiOutput("source_note")
  ),

  layout_columns(
    col_widths = c(3, 3, 3, 3),
    value_box("Moyenne (dernière date)", textOutput("stat_mean"), theme = "primary"),
    value_box("Minimum", textOutput("stat_min"), theme = "info"),
    value_box("Maximum", textOutput("stat_max"), theme = "warning"),
    value_box("Tendance (par décennie)", textOutput("stat_trend"), theme = "secondary")
  ),

  navset_card_tab(
    nav_panel(
      "Carte",
      card(
        sliderInput(
          "map_date", "Date affichée",
          min = today() - years(1), max = today(), value = today(),
          animate = animationOptions(interval = 400, loop = TRUE),
          timeFormat = "%Y-%m-%d", width = "100%"
        ),
        plotlyOutput("map", height = "560px"),
        footer = tags$small(
          "Cliquez sur la carte pour afficher la série temporelle du point."
        )
      )
    ),
    nav_panel("Séries temporelles", card(plotlyOutput("ts", height = "560px"))),
    nav_panel(
      "Statistiques",
      card(plotlyOutput("hist", height = "300px"),
           plotlyOutput("monthly", height = "300px"))
    ),
    nav_panel(
      "Données",
      card(DTOutput("table"), footer = downloadButton("dl_csv", "Exporter en CSV"))
    )
  )
)

server <- function(input, output, session) {
  reload_trigger <- reactiveVal(0)
  source_label <- reactiveVal("Données de démonstration (synthétiques)")

  dataset <- reactive({
    reload_trigger()
    cfg <- VARIABLES[[input$variable]]
    path <- file.path(DATA_DIR, paste0(cfg$variable, ".nc"))
    if (file.exists(path)) {
      tryCatch(
        {
          d <- load_netcdf(path, cfg$variable)
          source_label(paste("NetCDF CMEMS :", cfg$dataset))
          d
        },
        error = function(e) {
          showNotification(
            paste("Lecture NetCDF impossible :", conditionMessage(e),
                  "- données de démonstration utilisées."),
            type = "warning", duration = 8
          )
          source_label("Données de démonstration (synthétiques)")
          generate_demo()
        }
      )
    } else {
      showNotification(
        "Aucun fichier data/<variable>.nc : mode démonstration (données synthétiques).",
        type = "message", duration = 8
      )
      source_label("Données de démonstration (synthétiques)")
      generate_demo()
    }
  }) |>
    bindEvent(input$variable, input$reload, ignoreNULL = FALSE)

  observeEvent(input$reload, reload_trigger(reload_trigger() + 1))

  bbox <- reactive(ZONES[[input$zone]])

  filtered <- reactive({
    d <- dataset()
    bb <- bbox()
    d |>
      filter(
        date >= input$daterange[1], date <= input$daterange[2],
        lon >= bb["xmin"], lon <= bb["xmax"],
        lat >= bb["ymin"], lat <= bb["ymax"]
      )
  })

  cfg_current <- reactive(VARIABLES[[input$variable]])

  observe({
    dates <- sort(unique(filtered()$date))
    req(length(dates) > 0)
    updateSliderInput(session, "map_date",
                      min = min(dates), max = max(dates), value = max(dates))
  })

  output$map <- renderPlotly({
    d <- filtered()
    req(nrow(d) > 0)
    avail <- sort(unique(d$date))
    sel_date <- if (input$map_date %in% avail) input$map_date else max(avail)

    dsel <- d |>
      filter(date == sel_date) |>
      mutate(lon = as.numeric(lon), lat = as.numeric(lat),
             value = as.numeric(value))
    req(nrow(dsel) > 0)

    lons <- sort(unique(dsel$lon))
    lats <- sort(unique(dsel$lat))
    z <- dsel |>
      mutate(lon = as.character(lon), lat = as.character(lat)) |>
      complete(lon = as.character(lons), lat = as.character(lats)) |>
      pivot_wider(names_from = lon, values_from = value) |>
      select(-lat, all_of(as.character(lons))) |>
      as.matrix()
    storage.mode(z) <- "numeric"

    cfg <- cfg_current()
    plot_ly(
      x = lons, y = lats, z = z,
      type = "heatmap",
      colors = cfg$colors,
      colorbar = list(title = list(text = cfg$unit, side = "right")),
      hovertemplate = paste0(
        "lon: %{x:.2f}°<br>lat: %{y:.2f}°<br>%{z:.2f} ",
        cfg$unit, "<extra></extra>"
      ),
      source = "map"
    ) |>
      layout(
        title = paste(cfg$label, "-", format(sel_date, "%d/%m/%Y")),
        xaxis = list(title = "Longitude"),
        yaxis = list(title = "Latitude"),
        margin = list(t = 50)
      )
  })

  click_point <- reactive({
    ev <- event_data("plotly_click", source = "map")
    if (is.null(ev)) NULL else c(lon = as.numeric(ev$x), lat = as.numeric(ev$y))
  })

  ts_spatial <- reactive({
    filtered() |>
      group_by(date) |>
      summarise(
        moyenne = mean(value, na.rm = TRUE),
        ecart_type = sd(value, na.rm = TRUE),
        .groups = "drop"
      )
  })

  ts_point <- reactive({
    p <- click_point()
    req(p)
    filtered() |>
      filter(abs(lon - p["lon"]) <= 0.3, abs(lat - p["lat"]) <= 0.3) |>
      group_by(date) |>
      summarise(moyenne = mean(value, na.rm = TRUE), .groups = "drop")
  })

  output$ts <- renderPlotly({
    cfg <- cfg_current()
    tsdf <- ts_spatial()
    req(nrow(tsdf) > 0)

    fig <- plot_ly(
      data = tsdf, x = ~date, y = ~moyenne,
      type = "scatter", mode = "lines",
      name = "Moyenne zone", line = list(color = "#2c7fb8")
    ) |>
      add_ribbons(
        data = tsdf, x = ~date,
        ymin = ~moyenne - ecart_type, ymax = ~moyenne + ecart_type,
        name = "±1 écart-type", line = list(width = 0),
        fillcolor = "rgba(44,127,184,0.2)"
      )

    p <- click_point()
    if (!is.null(p)) {
      tp <- ts_point()
      if (nrow(tp) > 0) {
        fig <- fig |>
          add_lines(
            data = tp, x = ~date, y = ~moyenne,
            name = sprintf("Point (%.1f, %.1f)", p["lon"], p["lat"]),
            line = list(color = "#d95f02", dash = "dash")
          )
      }
    }

    fig |>
      layout(title = cfg$label,
             xaxis = list(title = "Date"),
             yaxis = list(title = cfg$unit))
  })

  output$hist <- renderPlotly({
    d <- filtered()
    req(nrow(d) > 0)
    plot_ly(data = d, x = ~value, type = "histogram", nbinsx = 40) |>
      layout(title = "Distribution des valeurs",
             xaxis = list(title = cfg_current()$unit),
             yaxis = list(title = "Effectif"))
  })

  output$monthly <- renderPlotly({
    mdf <- ts_spatial() |>
      mutate(mois = floor_date(date, "month")) |>
      group_by(mois) |>
      summarise(moyenne = mean(moyenne, na.rm = TRUE), .groups = "drop")
    req(nrow(mdf) > 0)
    plot_ly(data = mdf, x = ~mois, y = ~moyenne, type = "bar") |>
      layout(title = "Moyenne mensuelle sur la zone",
             xaxis = list(title = "Mois"),
             yaxis = list(title = cfg_current()$unit))
  })

  latest_stats <- reactive({
    ts <- ts_spatial()
    req(nrow(ts) > 0)
    last <- ts$moyenne[ts$date == max(ts$date)]
    fit <- lm(moyenne ~ date, data = ts)
    list(
      mean = last,
      min = min(ts$moyenne, na.rm = TRUE),
      max = max(ts$moyenne, na.rm = TRUE),
      trend = coef(fit)[2] * 365.25 * 10
    )
  })

  fmt_stat <- function(x, digits = 2) formatC(x, format = "f", digits = digits)

  output$stat_mean <- renderText({
    paste(fmt_stat(latest_stats()$mean), cfg_current()$unit)
  })
  output$stat_min <- renderText({
    paste(fmt_stat(latest_stats()$min), cfg_current()$unit)
  })
  output$stat_max <- renderText({
    paste(fmt_stat(latest_stats()$max), cfg_current()$unit)
  })
  output$stat_trend <- renderText({
    paste0(ifelse(latest_stats()$trend >= 0, "+", ""),
           fmt_stat(latest_stats()$trend), " ", cfg_current()$unit)
  })

  output$table <- renderDT({
    datatable(ts_spatial(), rownames = FALSE,
              colnames = c("Date", "Moyenne", "Écart-type"),
              options = list(pageLength = 10, language = "fr"))
  })

  output$dl_csv <- downloadHandler(
    filename = function() {
      paste0("copernicus_", input$variable, "_",
             format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) write.csv(filtered(), file, row.names = FALSE)
  )

  output$source_note <- renderUI({
    tags$small(class = "text-muted",
               HTML(paste0("Source : ", htmltools::htmlEscape(source_label()))))
  })
}

shinyApp(ui, server)
