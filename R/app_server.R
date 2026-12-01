app_server <- function(input, output, session) {
  buildings <- load_buildings()
  transit_layers <- load_gtfs_layers()
  network_cache <- new_r5_network_cache()
  detail_time_cache <- new.env(parent = emptyenv())
  opportunity_cutoffs <- c(5L, 10L, 15L, 25L, 30L, 45L)
  opportunity_type_labels <- c(
    centro_convivencia = "Centro de convivência",
    ru = "Refeitório universitário",
    biblioteca = "Biblioteca"
  )
  opportunity_type_colors <- c(
    centro_convivencia = "#009E73", ru = "#D55E00", biblioteca = "#7254B3"
  )
  current_points <- shiny::reactive({
    apply_building_categories(buildings$points, state$categories)
  })

  state <- shiny::reactiveValues(
    results = NULL,
    results_stale = FALSE,
    calculation_running = FALSE,
    editing_building_id = NULL,
    opportunity_coverage = NULL,
    opportunity_coverage_stale = TRUE,
    opportunity_calculation_running = FALSE,
    opportunity_status = "Abra esta aba para calcular a cobertura das oportunidades existentes.",
    route = NULL,
    calculation_locations = NULL,
    calculation_departure = NULL,
    calculation_mode = NULL,
    detail_destinations = NULL,
    detail_context = NULL,
    stop_travel_times = NULL,
    stop_travel_time_matrix = NULL,
    stop_isochrones = NULL,
    stop_travel_times_origin = NULL,
    stop_travel_times_departure = NULL,
    stop_travel_times_status = "Selecione uma parada de origem e calcule os tempos.",
    categories = load_building_categories(buildings$points),
    status = tryCatch(
      paste0("Pronto. Rede OSM: ", basename(network_inputs()$osm)),
      error = function(error) conditionMessage(error)
    ),
    metric_columns = character()
  )

  experimental_tuesday <- function(clock_time) {
    next_tuesday_at(clock_time)
  }

  hourly_departures <- shiny::reactive({
    shiny::req(input$departure_hour, input$departure_line)
    date <- as.Date(experimental_tuesday("10:40"), tz = v0_config$timezone)
    gtfs_departures_by_stop(
      gtfs_feed_files(), date, as.integer(input$departure_hour), input$departure_line
    )
  })

  output$hourly_departures_status <- shiny::renderText({
    data <- hourly_departures()
    date <- as.Date(experimental_tuesday("10:40"), tz = v0_config$timezone)
    if (is.null(data) || nrow(data) == 0L) {
      return(paste("Sem serviço GTFS ativo na terça-feira", format(date, "%d/%m/%Y"), "para esse filtro."))
    }
    paste0(
      "Terça-feira, ", format(date, "%d/%m/%Y"), " · ",
      sprintf("%02d:00–%02d:59", as.integer(input$departure_hour), as.integer(input$departure_hour)),
      " · ", sum(data$partidas), " partidas agendadas nas paradas exibidas."
    )
  })

  output$hourly_departures_table <- shiny::renderTable({
    data <- hourly_departures()
    if (is.null(data) || nrow(data) == 0L) return(data.frame())
    data |>
      dplyr::arrange(dplyr::desc(partidas), stop_name) |>
      dplyr::transmute(Parada = stop_name, Partidas = as.integer(partidas))
  }, striped = TRUE, bordered = FALSE, spacing = "s", rownames = FALSE)

  output$hourly_departures_map <- leaflet::renderLeaflet({
    data <- transit_layers$stops
    if (nrow(data) == 0L) return(leaflet::leaflet())
    counts <- hourly_departures()
    if (!is.null(counts) && nrow(counts)) {
      data <- dplyr::left_join(data, dplyr::select(counts, stop_id, partidas), by = "stop_id")
    } else {
      data$partidas <- 0L
    }
    data$partidas <- tidyr::replace_na(data$partidas, 0L)
    max_count <- max(data$partidas, na.rm = TRUE)
    if (max_count > 0) {
      palette <- leaflet::colorNumeric(
        viridisLite::viridis(256, option = "C"), domain = c(0, max_count),
        na.color = "#aab4c2"
      )
      fill <- palette(data$partidas)
    } else {
      palette <- NULL
      fill <- rep("#aab4c2", nrow(data))
    }
    bounds <- sf::st_bbox(data)
    map <- leaflet::leaflet() |>
      leaflet::addTiles(
        urlTemplate = "https://tiles.stadiamaps.com/tiles/alidade_smooth/{z}/{x}/{y}{r}.png",
        attribution = "&copy; <a href='https://stadiamaps.com/attribution/'>Stadia Maps</a> &copy; OpenStreetMap contributors"
      ) |>
      leaflet::addCircleMarkers(
        data = data, radius = ~pmin(14, 4 + sqrt(partidas) * 2),
        color = "#263b50", weight = 1.2, fillColor = fill, fillOpacity = 0.9,
        label = ~paste0(stop_name, " · ", partidas, " partidas")
      ) |>
      leaflet::fitBounds(bounds[["xmin"]], bounds[["ymin"]], bounds[["xmax"]], bounds[["ymax"]])
    if (!is.null(palette)) {
      map <- map |> leaflet::addLegend(
        position = "bottomleft", pal = palette, values = c(0, max_count),
        title = "Partidas por parada", labFormat = leaflet::labelFormat(digits = 0)
      )
    }
    map
  })

  output$travel_time_origin_ui <- shiny::renderUI({
    stops <- transit_layers$stops
    shiny::selectInput(
      "travel_time_origin", "Parada de origem",
      choices = stats::setNames(stops$stop_id, stops$stop_name),
      selected = if (nrow(stops)) stops$stop_id[[1L]] else NULL
    )
  })

  output$stop_travel_times_status <- shiny::renderText(state$stop_travel_times_status)

  output$stop_travel_times_table <- shiny::renderTable({
    times <- state$stop_travel_times
    if (is.null(times) || nrow(times) == 0L || is.null(input$travel_time_cutoff)) {
      return(times)
    }
    times |>
      dplyr::filter(`Tempo (min)` <= as.numeric(input$travel_time_cutoff))
  }, striped = TRUE, bordered = FALSE, spacing = "s", rownames = FALSE)

  output$stop_travel_times_map <- leaflet::renderLeaflet({
    stops <- transit_layers$stops
    if (nrow(stops) == 0L) return(leaflet::leaflet())
    times <- state$stop_travel_time_matrix
    isochrones <- state$stop_isochrones
    colors_by_cutoff <- c(
      `5` = "#5ab45a", `10` = "#9fcd55", `15` = "#f1df65",
      `25` = "#ffc44f", `30` = "#ff9145", `45` = "#f05235",
      `60` = "#c9272c"
    )
    if (!is.null(isochrones) && nrow(isochrones)) {
      isochrones <- sf::st_transform(isochrones, 4326)
      cutoff_values <- sort(unique(as.integer(isochrones$isochrone)))
      bounds <- sf::st_bbox(isochrones)
    } else {
      cutoff_values <- integer()
      bounds <- sf::st_bbox(stops)
    }
    if (!is.null(times) && nrow(times)) {
      stops <- dplyr::left_join(
        stops,
        dplyr::select(times, to_id, travel_time_p50),
        by = c("stop_id" = "to_id")
      )
    } else {
      stops$travel_time_p50 <- NA_real_
    }
    reachable <- stops$travel_time_p50[is.finite(stops$travel_time_p50)]
    if (length(reachable)) {
      time_palette <- leaflet::colorNumeric(
        viridisLite::viridis(256, option = "D"), domain = range(reachable),
        na.color = "#aab4c2"
      )
      fills <- time_palette(stops$travel_time_p50)
    } else {
      time_palette <- NULL
      fills <- rep("#aab4c2", nrow(stops))
    }
    map <- leaflet::leaflet() |>
      leaflet::addTiles(
        urlTemplate = "https://tiles.stadiamaps.com/tiles/alidade_smooth/{z}/{x}/{y}{r}.png",
        attribution = "&copy; <a href='https://stadiamaps.com/attribution/'>Stadia Maps</a> &copy; OpenStreetMap contributors"
      )

    if (length(cutoff_values)) {
      for (cutoff in sort(cutoff_values, decreasing = TRUE)) {
        band <- isochrones[as.integer(isochrones$isochrone) == cutoff, , drop = FALSE]
        color <- if (as.character(cutoff) %in% names(colors_by_cutoff)) {
          colors_by_cutoff[[as.character(cutoff)]]
        } else {
          "#d94732"
        }
        map <- map |> leaflet::addPolygons(
          data = band, group = paste(cutoff, "min"),
          color = "#ffffff", weight = 0.7, opacity = 0.85,
          fillColor = color, fillOpacity = 0.62,
          label = paste("Até", cutoff, "minutos")
        )
      }
      selected_cutoff <- suppressWarnings(as.integer(input$travel_time_cutoff))
      if (length(selected_cutoff) == 1L && !is.na(selected_cutoff) && selected_cutoff %in% cutoff_values) {
        selected_area <- isochrones[
          as.integer(isochrones$isochrone) == selected_cutoff, , drop = FALSE
        ]
        map <- map |> leaflet::addPolygons(
          data = selected_area, group = "Limite selecionado",
          color = "#7046a8", weight = 3, opacity = 1,
          fill = FALSE, fillOpacity = 0,
          label = paste("Limite selecionado:", selected_cutoff, "minutos")
        )
      }
    }

    map <- map |>
      leaflet::addCircleMarkers(
        data = stops, radius = 7, color = "#263b50", weight = 1.2,
        fillColor = fills, fillOpacity = 0.9,
        label = ~ifelse(
          is.finite(travel_time_p50),
          paste0(stop_name, " · ", round(travel_time_p50, 1), " min"),
          paste0(stop_name, " · não alcançada")
        )
      ) |>
      leaflet::fitBounds(bounds[["xmin"]], bounds[["ymin"]], bounds[["xmax"]], bounds[["ymax"]])
    if (length(cutoff_values)) {
      present_cutoffs <- cutoff_values[as.character(cutoff_values) %in% names(colors_by_cutoff)]
      map <- map |> leaflet::addLegend(
        position = "bottomleft",
        colors = unname(colors_by_cutoff[as.character(present_cutoffs)]),
        labels = paste(present_cutoffs, "min"), title = "Tempo de viagem",
        opacity = 0.75
      )
    }
    map
  })

  shiny::observeEvent(input$calculate_stop_travel_times, {
    shiny::req(input$travel_time_origin, input$travel_time_departure)
    tryCatch({
      origin <- transit_layers$stops |>
        dplyr::filter(stop_id == input$travel_time_origin) |>
        sf::st_drop_geometry() |>
        dplyr::transmute(id = stop_id, lon = stop_lon, lat = stop_lat)
      destinations <- transit_layers$stops |>
        sf::st_drop_geometry() |>
        dplyr::transmute(id = stop_id, lon = stop_lon, lat = stop_lat)
      if (nrow(origin) != 1L || nrow(destinations) == 0L) {
        stop("Não foi possível localizar a parada de origem ou os destinos.", call. = FALSE)
      }
      departure <- experimental_tuesday(input$travel_time_departure)
      state$stop_travel_times_status <- "Calculando tempos no R5…"
      state$stop_isochrones <- NULL
      state$stop_travel_time_matrix <- NULL
      state$stop_travel_times <- NULL
      network <- network_cache$get()
      times <- r5r::travel_time_matrix(
        r5r_network = network,
        origins = origin,
        destinations = destinations,
        mode = c("WALK", "TRANSIT"),
        departure_datetime = departure,
        time_window = 1L,
        percentiles = 50L,
        max_trip_duration = 60L,
        verbose = FALSE
      ) |>
        as.data.frame() |>
        dplyr::filter(from_id == input$travel_time_origin) |>
        dplyr::inner_join(
          dplyr::select(sf::st_drop_geometry(transit_layers$stops), stop_id, stop_name),
          by = c("to_id" = "stop_id")
        ) |>
        dplyr::arrange(travel_time_p50, stop_name)
      isochrones <- r5r::isochrone(
        r5r_network = network,
        origins = origin,
        mode = c("WALK", "TRANSIT"),
        cutoffs = c(5L, 10L, 15L, 25L, 30L, 45L, 60L),
        departure_datetime = departure,
        time_window = 1L,
        max_walk_time = 30L,
        polygon_output = TRUE,
        zoom = 10L,
        progress = FALSE,
        verbose = FALSE
      )
      if (!inherits(isochrones, "sf") || nrow(isochrones) == 0L) {
        stop("O R5 não retornou polígonos de tempo para esta parada e horário.", call. = FALSE)
      }
      state$stop_isochrones <- isochrones
      state$stop_travel_time_matrix <- times
      state$stop_travel_times <- times |>
        dplyr::filter(is.finite(travel_time_p50)) |>
        dplyr::transmute(Parada = stop_name, `Tempo (min)` = round(travel_time_p50, 1))
      state$stop_travel_times_origin <- input$travel_time_origin
      state$stop_travel_times_departure <- departure
      state$stop_travel_times_status <- paste0(
        "Terça-feira, ", format(departure, "%d/%m/%Y às %H:%M", tz = v0_config$timezone),
        " · Faixas de 5 a 60 minutos; a tabela lista as paradas alcançadas dentro do limite escolhido."
      )
    }, error = function(error) {
      state$stop_isochrones <- NULL
      state$stop_travel_time_matrix <- NULL
      state$stop_travel_times <- NULL
      state$stop_travel_times_status <- paste(
        "Falha no cálculo:", clean_error_message(error)
      )
      shiny::showNotification(state$stop_travel_times_status, type = "error", duration = NULL)
    })
  }, ignoreInit = TRUE)

  existing_opportunity_sites <- function() {
    points <- current_points()
    opportunity_fields <- c(
      centro_convivencia = "centro_convivencia",
      ru = "ru",
      biblioteca = "bibliotecas"
    )
    dplyr::bind_rows(lapply(names(opportunity_fields), function(type) {
      field <- opportunity_fields[[type]]
      selected <- points[points[[field]] == 1L, , drop = FALSE]
      if (nrow(selected) == 0L) return(NULL)
      data.frame(
        id = paste0("existing_", type, "_", selected$id),
        nome = selected$nome,
        tipo = type,
        lon = selected$lon,
        lat = selected$lat,
        stringsAsFactors = FALSE
      )
    }))
  }

  all_opportunity_sites <- function() {
    existing_opportunity_sites()
  }

  empty_opportunity_coverage <- function() {
    result <- data.frame(Oportunidade = unname(opportunity_type_labels), check.names = FALSE)
    for (cutoff in opportunity_cutoffs) result[[paste0(cutoff, " min")]] <- 0L
    result
  }

  calculate_opportunity_coverage <- function() {
    if (isTRUE(state$opportunity_calculation_running)) return(invisible(NULL))
    state$opportunity_calculation_running <- TRUE
    state$opportunity_status <- "Calculando cobertura pela rede R5…"
    on.exit(state$opportunity_calculation_running <- FALSE, add = TRUE)

    tryCatch({
      sites <- all_opportunity_sites()
      coverage <- empty_opportunity_coverage()
      if (nrow(sites) > 0L) {
        network <- network_cache$get()
        origins <- as.data.frame(current_points()) |>
          dplyr::select(id, lon, lat)
        times <- r5r::travel_time_matrix(
          r5r_network = network,
          origins = origins,
          destinations = dplyr::select(sites, id, lon, lat),
          mode = mode_to_r5r(input$analysis_mode),
          departure_datetime = next_tuesday_1040(),
          time_window = 1L,
          percentiles = 50L,
          max_trip_duration = max(opportunity_cutoffs),
          verbose = FALSE
        ) |>
          as.data.frame()
        if (!"travel_time_p50" %in% names(times)) {
          stop("O R5 não retornou tempos de viagem para a cobertura.", call. = FALSE)
        }

        for (type in names(opportunity_type_labels)) {
          destination_ids <- sites$id[sites$tipo == type]
          category_times <- times |>
            dplyr::filter(to_id %in% destination_ids, !is.na(travel_time_p50)) |>
            dplyr::group_by(from_id) |>
            dplyr::summarise(best_time = min(travel_time_p50), .groups = "drop")
          for (cutoff in opportunity_cutoffs) {
            coverage[coverage$Oportunidade == unname(opportunity_type_labels[[type]]),
                     paste0(cutoff, " min")] <- sum(category_times$best_time <= cutoff)
          }
        }
      }
      state$opportunity_coverage <- coverage
      state$opportunity_coverage_stale <- FALSE
      state$opportunity_status <- paste0(
        "Cobertura por edificações · modo ",
        unname(mode_definitions()[[normalize_mode(input$analysis_mode)]]),
        " · terça-feira, 10:40."
      )
    }, error = function(error) {
      state$opportunity_coverage_stale <- TRUE
      state$opportunity_status <- paste(
        "Falha ao calcular cobertura:", clean_error_message(error)
      )
      shiny::showNotification(state$opportunity_status, type = "error", duration = NULL)
    })
  }

  show_opportunity_editor <- function(building_id) {
    building_id <- as.character(building_id)
    shiny::req(building_id %in% names(state$categories))
    state$editing_building_id <- building_id
    building_name <- buildings$points$nome[match(building_id, buildings$points$id)]
    selected <- intersect(state$categories[[building_id]], names(opportunity_type_labels))
    shiny::showModal(shiny::modalDialog(
      title = paste("Oportunidades em", building_name),
      shiny::checkboxGroupInput(
        "edit_opportunity_types", "Tipos que existem nesta edificação",
        choices = opportunity_type_labels,
        selected = selected
      ),
      easyClose = TRUE,
      size = "s",
      footer = shiny::tagList(
        shiny::actionButton("save_opportunity_building", "Salvar alterações"),
        shiny::modalButton("Cancelar")
      )
    ))
  }

  session$onSessionEnded(function() network_cache$stop())

  output$status <- shiny::renderText(state$status)
  output$route_status <- shiny::renderText({
    if (is.null(state$route)) "" else state$route$status
  })
  output$metrics_status <- shiny::renderText({
    if (isTRUE(state$results_stale)) {
      "As categorias ou o modo de viagem mudaram. Recalcule para atualizar os resultados."
    } else {
      ""
    }
  })
  output$building_count <- shiny::renderText(
    paste("Edificações no mapa:", nrow(buildings$points))
  )
  output$opportunities_status <- shiny::renderText(state$opportunity_status)
  output$opportunity_coverage <- shiny::renderTable({
    if (is.null(state$opportunity_coverage) || isTRUE(state$opportunity_coverage_stale)) {
      return(NULL)
    }
    state$opportunity_coverage
  }, striped = TRUE, hover = TRUE, spacing = "s", rownames = FALSE)
  output$opportunity_building_list <- shiny::renderUI({
    categories <- state$categories
    lapply(names(opportunity_type_labels), function(type) {
      ids <- names(categories)[vapply(categories, function(values) type %in% values, logical(1))]
      section_rows <- if (length(ids) == 0L) {
        shiny::tags$p("Nenhuma edificação marcada.")
      } else {
        lapply(ids, function(id) {
          name <- buildings$points$nome[match(id, buildings$points$id)]
          shiny::tags$div(
            class = "opportunity-building-row",
            shiny::tags$span(name),
            shiny::tags$button(
              type = "button", class = "opportunity-building-edit",
              `data-building-id` = id, "Editar"
            )
          )
        })
      }
      shiny::tags$section(
        class = "opportunity-list-section",
        shiny::tags$h4(unname(opportunity_type_labels[[type]])),
        section_rows
      )
    })
  })

  selected_metric_columns <- shiny::reactive({
    shiny::req(input$analysis_mode, input$analysis_opportunities, input$analysis_cutoffs)
    as.vector(unlist(lapply(input$analysis_opportunities, function(opportunity) {
      paste0(
        input$analysis_mode, "_", opportunity, "_",
        as.integer(input$analysis_cutoffs), "min"
      )
    })))
  })

  output$metrics <- shiny::renderUI({
    if (is.null(state$results)) {
      return(shiny::div(
        class = "metrics-empty",
        if (isTRUE(state$calculation_running)) {
          "Calculando os indicadores de acessibilidade…"
        } else {
          "Os indicadores serão calculados ao abrir esta aba. Você também pode iniciar o cálculo pelo botão no painel lateral."
        }
      ))
    }
    if (isTRUE(state$results_stale)) {
      return(shiny::div("Recalcule os indicadores após alterar as categorias ou os pontos de interesse."))
    }
    selected_columns <- intersect(
      selected_metric_columns(), intersect(state$metric_columns, names(state$results))
    )
    shiny::validate(shiny::need(length(selected_columns) > 0L, "Selecione oportunidades e limiares de tempo."))
    values <- sf::st_drop_geometry(state$results)
    metric_names <- unname(metric_labels()[selected_columns])
    header <- shiny::tags$tr(lapply(c("Edificação", metric_names), shiny::tags$th))
    rows <- lapply(seq_len(nrow(values)), function(row_index) {
      cells <- list(shiny::tags$td(values$nome[[row_index]]))
      cells <- c(cells, lapply(selected_columns, function(column) {
        shiny::tags$td(shiny::tags$button(
          type = "button",
          class = "metric-detail-trigger",
          `data-building-id` = values$id[[row_index]],
          `data-metric-column` = column,
          as.character(values[[column]][[row_index]])
        ))
      }))
      do.call(shiny::tags$tr, cells)
    })
    shiny::tags$table(
      class = "table table-striped table-hover",
      shiny::tags$thead(header),
      do.call(shiny::tags$tbody, rows)
    )
  })

  output$accessibility_plot <- shiny::renderPlot({
    shiny::req(state$results)
    shiny::validate(shiny::need(!isTRUE(state$results_stale), "Recalcule para atualizar o modo ou as classificações."))
    selected_columns <- intersect(
      selected_metric_columns(), intersect(state$metric_columns, names(state$results))
    )
    shiny::validate(shiny::need(length(selected_columns) > 0L, "Selecione oportunidades e limiares de tempo."))

    plot_data <- sf::st_drop_geometry(state$results) |>
      dplyr::select(nome, dplyr::all_of(selected_columns)) |>
      tidyr::pivot_longer(
        cols = dplyr::all_of(selected_columns),
        names_to = c("mode", "opportunity", "cutoff"),
        names_pattern = "^([^_]+)_([^_]+)_([0-9]+)min$",
        values_to = "accessible"
      ) |>
      dplyr::mutate(
        cutoff = factor(paste0(cutoff, " min"),
                        levels = paste0(sort(as.integer(input$analysis_cutoffs)), " min")),
        opportunity = factor(
          opportunity,
          levels = input$analysis_opportunities,
          labels = unname(opportunity_definitions()[input$analysis_opportunities])
        )
      )

    ggplot2::ggplot(plot_data, ggplot2::aes(x = "", y = accessible)) +
      ggplot2::geom_boxplot(
        width = 0.45, fill = "#dce9f5", color = "#225b87", outlier.shape = NA
      ) +
      ggplot2::geom_jitter(width = 0.12, alpha = 0.45, size = 1.6, color = "#2677a8") +
      ggplot2::facet_grid(rows = ggplot2::vars(cutoff), cols = ggplot2::vars(opportunity)) +
      ggplot2::labs(
        x = NULL,
        y = "Oportunidades alcançáveis por edificação",
        title = paste("Modo:", unname(mode_definitions()[[input$analysis_mode]]))
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        strip.text = ggplot2::element_text(face = "bold", color = "#17385d"),
        axis.text.x = ggplot2::element_blank(),
        axis.ticks.x = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank()
      )
  })

  output$destination_details <- shiny::renderTable({
    shiny::req(state$detail_destinations)
    state$detail_destinations
  }, striped = TRUE, hover = TRUE, spacing = "s", rownames = FALSE)

  shiny::observeEvent(input$building_category_change, {
    change <- input$building_category_change
    id <- as.character(change$id)
    category <- as.character(change$category)
    shiny::req(id %in% names(state$categories))
    shiny::req(category %in% c(
      "edificio_aula", "centro_convivencia", "ru", "biblioteca"
    ))
    categories <- state$categories
    selected_categories <- categories[[id]]
    if (isTRUE(change$checked)) {
      selected_categories <- union(selected_categories, category)
    } else {
      selected_categories <- setdiff(selected_categories, category)
    }
    categories[[id]] <- selected_categories
    state$categories <- categories
    if (!is.null(state$results)) state$results_stale <- TRUE
    state$opportunity_coverage_stale <- TRUE
    building_name <- buildings$points$nome[match(id, buildings$points$id)]
    state$status <- paste0(
      "Categoria atualizada para ", building_name,
      ". As alterações valem somente nesta sessão."
    )
    if (identical(input$results_tabs, "Oportunidades")) {
      calculate_opportunity_coverage()
    }
  })

  shiny::observeEvent(input$analysis_mode, {
    if (!is.null(state$results) && !identical(input$analysis_mode, state$calculation_mode)) {
      state$results_stale <- TRUE
    }
    state$opportunity_coverage_stale <- TRUE
    if (identical(input$results_tabs, "Oportunidades")) {
      calculate_opportunity_coverage()
    }
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$results_tabs, {
    if (identical(input$results_tabs, "Oportunidades") &&
        isTRUE(state$opportunity_coverage_stale)) {
      calculate_opportunity_coverage()
    }
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$opportunity_building_edit, {
    show_opportunity_editor(input$opportunity_building_edit$id)
  })

  shiny::observeEvent(input$opportunities_map_marker_click, {
    click <- input$opportunities_map_marker_click
    shiny::req(is.list(click), click$id %in% names(state$categories))
    show_opportunity_editor(click$id)
  })

  shiny::observeEvent(input$save_opportunity_building, {
    id <- state$editing_building_id
    shiny::req(!is.null(id), id %in% names(state$categories))
    selected <- input$edit_opportunity_types
    if (is.null(selected)) selected <- character()
    selected <- intersect(as.character(selected), names(opportunity_type_labels))
    categories <- state$categories
    preserve <- setdiff(categories[[id]], names(opportunity_type_labels))
    categories[[id]] <- unique(c(preserve, selected))
    state$categories <- categories
    state$editing_building_id <- NULL
    state$results_stale <- !is.null(state$results)
    state$opportunity_coverage_stale <- TRUE
    building_name <- buildings$points$nome[match(id, buildings$points$id)]
    state$status <- paste0(
      "Oportunidades atualizadas para ", building_name,
      ". As alterações valem somente nesta sessão."
    )
    session$sendCustomMessage("resetBuildingCategoryState", list(id = id))
    shiny::removeModal()
    if (identical(input$results_tabs, "Oportunidades")) {
      calculate_opportunity_coverage()
    }
  })

  shiny::observeEvent(input$metric_detail_request, {
    request <- input$metric_detail_request
    tryCatch({
      shiny::req(state$results, state$calculation_locations, state$calculation_departure)
      if (isTRUE(state$results_stale)) {
        stop("Os indicadores ficaram desatualizados. Recalcule antes de abrir os detalhes.", call. = FALSE)
      }
      building_id <- as.character(request$id)
      column <- as.character(request$column)
      shiny::req(building_id %in% state$results$id)
      shiny::req(column %in% state$metric_columns, column %in% names(state$results))
      specification <- metric_specification(column)
      locations <- state$calculation_locations
      origin <- locations[locations$id == building_id, c("id", "lon", "lat"), drop = FALSE]
      destination_ids <- locations$id[
        locations[[specification$opportunity]] > 0L
      ]
      if (nrow(origin) != 1L) stop("Não foi possível localizar a edificação de origem.", call. = FALSE)

      cache_key <- paste(
        building_id, specification$mode, as.numeric(state$calculation_departure),
        network_cache_key(), sep = "|"
      )
      if (exists(cache_key, envir = detail_time_cache, inherits = FALSE)) {
        times <- get(cache_key, envir = detail_time_cache, inherits = FALSE)
      } else {
        network <- network_cache$get()
        times <- r5r::travel_time_matrix(
          r5r_network = network,
          origins = origin,
          destinations = locations[, c("id", "lon", "lat"), drop = FALSE],
          mode = mode_to_r5r(specification$mode),
          departure_datetime = state$calculation_departure,
          time_window = 1L,
          percentiles = 50L,
          max_trip_duration = max(v0_config$cutoffs),
          verbose = FALSE
        ) |>
          as.data.frame()
        assign(cache_key, times, envir = detail_time_cache)
      }

      time_column <- "travel_time_p50"
      if (!time_column %in% names(times)) {
        stop("O R5 não retornou tempos de viagem para detalhar esta contagem.", call. = FALSE)
      }
      times <- times |>
        dplyr::filter(
          from_id == building_id,
          to_id %in% destination_ids,
          !is.na(.data[[time_column]]),
          .data[[time_column]] < specification$cutoff
        ) |>
        dplyr::inner_join(
          dplyr::select(buildings$points, id, nome),
          by = c("to_id" = "id")
        )
      if (identical(specification$opportunity, "edificacoes") &&
          !any(times$to_id == building_id)) {
        origin_name <- buildings$points$nome[match(building_id, buildings$points$id)]
        times <- dplyr::bind_rows(times, data.frame(
          from_id = building_id,
          to_id = building_id,
          travel_time_p50 = 0L,
          nome = origin_name,
          stringsAsFactors = FALSE
        ))
      }
      times <- dplyr::arrange(times, .data[[time_column]], nome)

      state$detail_destinations <- data.frame(
        Destino = times$nome,
        `Tempo total (min)` = times[[time_column]],
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      state$detail_context <- list(
        origin_name = buildings$points$nome[match(building_id, buildings$points$id)],
        mode = specification$mode,
        opportunity = specification$opportunity,
        cutoff = specification$cutoff,
        departure = state$calculation_departure
      )
      context <- state$detail_context
      count <- nrow(state$detail_destinations)
      shiny::showModal(shiny::modalDialog(
        title = paste("Destinos alcançáveis a partir de", context$origin_name),
        shiny::p(
          paste0(
            "Modo: ", unname(mode_definitions()[[context$mode]]),
            " · Categoria: ", unname(opportunity_definitions()[[context$opportunity]]),
            " · Limite: ", context$cutoff, " min",
            " · Partida: ", format(
              context$departure, "%d/%m/%Y às %H:%M", tz = v0_config$timezone
            )
          )
        ),
        shiny::p("Os tempos são totais entre a origem e cada destino; para transporte público incluem caminhada e espera. O valor mostrado é a mediana estimada pelo R5."),
        shiny::p(paste(count, if (count == 1L) "destino encontrado." else "destinos encontrados.")),
        if (count == 0L) {
          shiny::p("Nenhum destino dessa categoria foi alcançado dentro do limite de tempo.")
        } else {
          shiny::tableOutput("destination_details")
        },
        easyClose = TRUE,
        size = "l",
        footer = shiny::modalButton("Fechar")
      ))
    }, error = function(error) {
      state$detail_context <- NULL
      state$detail_destinations <- NULL
      shiny::showNotification(
        paste("Não foi possível abrir os destinos:", clean_error_message(error)),
        type = "error", duration = NULL
      )
    })
  })

  shiny::observeEvent(
    list(input$route_origin, input$route_destination, input$route_mode),
    {
      state$route <- NULL
    },
    ignoreInit = TRUE
  )

  output$map <- leaflet::renderLeaflet({
    bbox <- sf::st_bbox(buildings$points)
    bbox_values <- as.numeric(bbox[c("xmin", "ymin", "xmax", "ymax")])
    route <- NULL
    has_route <- !is.null(state$route$geometry) && nrow(state$route$geometry) > 0L
    if (has_route) {
      route <- sf::st_transform(state$route$geometry, 4326)
      route_bbox <- sf::st_bbox(route)
      bbox_values <- c(
        min(bbox_values[[1]], route_bbox[["xmin"]]),
        min(bbox_values[[2]], route_bbox[["ymin"]]),
        max(bbox_values[[3]], route_bbox[["xmax"]]),
        max(bbox_values[[4]], route_bbox[["ymax"]])
      )
    }
    if (any(!is.finite(bbox_values))) {
      stop("Não foi possível determinar a extensão geográfica das edificações.")
    }
    points_for_map <- if (is.null(state$results) || isTRUE(state$results_stale)) {
      current_points()
    } else {
      state$results
    }
    metric_column <- input$map_metric
    has_metric <- !is.null(state$results) && !isTRUE(state$results_stale) &&
      length(metric_column) == 1L && metric_column %in% names(points_for_map)
    if (has_metric) {
      metric_values <- points_for_map[[metric_column]]
      palette_name <- if (input$map_palette %in% c("viridis", "magma", "inferno")) {
        input$map_palette
      } else {
        "viridis"
      }
      palette_option <- switch(palette_name, viridis = "D", magma = "A", inferno = "B")
      metric_palette <- leaflet::colorNumeric(
        viridisLite::viridis(256, option = palette_option),
        domain = metric_values, na.color = "#aab4c2"
      )
    }

    map <- leaflet::leaflet() |>
      leaflet::addTiles(
        urlTemplate = "https://tiles.stadiamaps.com/tiles/alidade_smooth/{z}/{x}/{y}{r}.png",
        attribution = "&copy; <a href='https://stadiamaps.com/attribution/' target='_blank'>Stadia Maps</a> &copy; <a href='https://openmaptiles.org/' target='_blank'>OpenMapTiles</a> &copy; <a href='https://www.openstreetmap.org/copyright' target='_blank'>OpenStreetMap</a> contributors",
        options = leaflet::tileOptions(maxZoom = 20)
      ) |>
      leaflet::addPolygons(
        data = buildings$polygons,
        group = "Edificações (áreas)", color = "#4e6278", weight = 1.8,
        opacity = 0.95, fillColor = "#c1cedb", fillOpacity = 0.28, popup = ~name
      ) |>
      leaflet::fitBounds(
        bbox_values[[1]], bbox_values[[2]], bbox_values[[3]], bbox_values[[4]]
      )

    if (has_route) {
      map <- map |>
        leaflet::addPolylines(
          data = route, group = "Rota calculada", color = "#ffffff",
          weight = 11, opacity = 0.95
        ) |>
        leaflet::addPolylines(
          data = route, group = "Rota calculada", color = "#c62828",
          weight = 6, opacity = 1,
          label = ~paste(mode, "·", segment_duration, "min"),
          popup = ~paste0("<strong>", mode, "</strong><br>", segment_duration, " min")
        )
    }

    points_for_map$popup_html <- building_popup_html(points_for_map)
    point_palette <- if (has_metric) {
      metric_palette(metric_values)
    } else {
      colors <- rep("#397fca", nrow(points_for_map))
      colors[points_for_map$ru == 1L] <- "#e87535"
      colors[points_for_map$bibliotecas == 1L] <- "#7254b3"
      colors
    }
    map <- map |>
      leaflet::addCircleMarkers(
        data = points_for_map,
        group = "Edificações (pontos)", radius = 5,
        layerId = ~id,
        color = if (has_metric) "#344258" else "#1f5da8",
        fillColor = point_palette, fillOpacity = 0.9,
        weight = 1,
        popup = ~popup_html
      )

    if (nrow(transit_layers$stops) > 0L) {
      stop_icon <- leaflet::awesomeIcons(
        icon = "bus", library = "fa",
        markerColor = "darkblue", iconColor = "white"
      )
      map <- map |>
        leaflet::addAwesomeMarkers(
          data = transit_layers$stops,
          group = "Paradas BUZUFBA", icon = stop_icon,
          label = ~paste0("Parada BUZUFBA · ", stop_name)
        )
    }
    line_colors <- c(
      B1 = "#0072B2", B2 = "#E69F00", B3 = "#009E73",
      B4 = "#CC79A7", B5 = "#D55E00"
    )
    line_codes <- intersect(names(line_colors), unique(transit_layers$routes$line_code))
    for (line_code in line_codes) {
      line_data <- transit_layers$routes[
        transit_layers$routes$line_code == line_code, , drop = FALSE
      ]
      line_group <- paste("Linha", line_code)
      map <- map |>
        leaflet::addPolylines(
          data = line_data, group = line_group,
          color = line_colors[[line_code]], weight = 4,
          opacity = 0.9, label = ~paste(line_code, "·", route_name)
        )
    }

    overlay_groups <- c(
      "Edificações (áreas)", "Edificações (pontos)",
      if (nrow(transit_layers$stops) > 0L) "Paradas BUZUFBA",
      if (length(line_codes) > 0L) paste("Linha", line_codes),
      if (!is.null(state$route$geometry)) "Rota calculada"
    )
    map <- map |>
      leaflet::addLayersControl(
        overlayGroups = overlay_groups,
        options = leaflet::layersControlOptions(collapsed = FALSE)
      )
    if (nrow(transit_layers$stops) > 0L) {
      map <- map |> leaflet::hideGroup("Paradas BUZUFBA")
    }
    for (line_code in line_codes) {
      map <- map |> leaflet::hideGroup(paste("Linha", line_code))
    }
    if (has_metric) {
      map <- map |>
        leaflet::addLegend(
          position = "bottomleft", pal = metric_palette, values = metric_values,
          title = unname(metric_labels()[[metric_column]]),
          labFormat = leaflet::labelFormat(digits = 0)
        )
    }
    map
  })

  output$opportunities_map <- leaflet::renderLeaflet({
    points <- current_points()
    bbox <- sf::st_bbox(points)
    point_categories <- state$categories[points$id]
    points$opportunity_color <- vapply(point_categories, function(categories) {
      selected <- intersect(names(opportunity_type_colors), categories)
      if (length(selected) == 0L) "#98a5b3" else opportunity_type_colors[[selected[[1L]]]]
    }, character(1))
    points$opportunity_radius <- vapply(point_categories, function(categories) {
      if (length(intersect(names(opportunity_type_colors), categories)) == 0L) 6 else 9
    }, numeric(1))
    map <- leaflet::leaflet() |>
      leaflet::addTiles(
        urlTemplate = "https://tiles.stadiamaps.com/tiles/alidade_smooth/{z}/{x}/{y}{r}.png",
        attribution = "&copy; <a href='https://stadiamaps.com/attribution/' target='_blank'>Stadia Maps</a> &copy; <a href='https://openmaptiles.org/' target='_blank'>OpenMapTiles</a> &copy; <a href='https://www.openstreetmap.org/copyright' target='_blank'>OpenStreetMap</a> contributors",
        options = leaflet::tileOptions(maxZoom = 20)
      ) |>
      leaflet::addPolygons(
        data = buildings$polygons,
        color = "#485d73", weight = 2, opacity = 0.98,
        fillColor = "#c1cedb", fillOpacity = 0.32, popup = ~name
      ) |>
      leaflet::addCircleMarkers(
        data = points, layerId = ~id, radius = ~opportunity_radius,
        color = "#263b50", fillColor = ~opportunity_color,
        fillOpacity = 0.95, weight = 1.4, label = ~nome
      ) |>
      leaflet::fitBounds(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]])

    map |>
      leaflet::addLegend(
        position = "bottomleft",
        colors = c("#98a5b3", unname(opportunity_type_colors[names(opportunity_type_labels)])),
        labels = c(
          "Sem oportunidade marcada", unname(opportunity_type_labels)
        ),
        title = "Edificações",
        opacity = 1
      )
  })

  run_accessibility_calculation <- function() {
    shiny::req(input$analysis_mode)
    if (isTRUE(state$calculation_running)) return(invisible(NULL))
    state$calculation_running <- TRUE
    on.exit(state$calculation_running <- FALSE, add = TRUE)
    shiny::req(input$analysis_mode)
    shiny::withProgress(message = "Calculando indicadores", value = 0, {
      tryCatch({
        shiny::incProgress(0.15, detail = "Validando dados e carregando a rede R5")
        network <- network_cache$get()
        locations <- as_r5_locations(current_points())
        departure <- next_tuesday_1040()
        selected_modes <- normalize_modes(input$analysis_mode)

        shiny::incProgress(0.25, detail = "Calculando oportunidades e limiares")
        access <- calculate_accessibility(
          network = network,
          locations = locations,
          modes = selected_modes,
          departure_datetime = departure
        )

        results <- dplyr::left_join(current_points(), access, by = "id")
        columns <- intersect(metric_columns(selected_modes), names(results))
        for (column in columns) {
          values <- results[[column]]
          values[is.na(values)] <- 0
          values <- as.integer(round(values))
          if (grepl("_edificacoes_", column, fixed = TRUE)) {
            # Na V0 cada edificação também é uma oportunidade no próprio ponto.
            values <- pmax(values, 1L)
          }
          results[[column]] <- values
        }

        state$results <- results
        state$results_stale <- FALSE
        state$metric_columns <- columns
        state$calculation_locations <- locations
        state$calculation_departure <- departure
        state$calculation_mode <- selected_modes[[1L]]
        state$detail_context <- NULL
        state$detail_destinations <- NULL
        metric_options <- metric_labels(selected_modes)
        selected_metric <- if (input$map_metric %in% names(metric_options)) {
          input$map_metric
        } else {
          names(metric_options)[[1]]
        }
        shiny::updateSelectInput(
          session, "map_metric", choices = choices_from_labels(metric_options),
          selected = selected_metric
        )
        state$status <- paste0(
          "Modo ", unname(mode_definitions()[[selected_modes[[1L]]]]),
          " calculado para ", format(departure, "%d/%m/%Y às %H:%M", tz = v0_config$timezone),
          ". Refeitórios: ", sum(locations$ru),
          "; bibliotecas: ", sum(locations$bibliotecas), "."
        )
      }, error = function(error) {
        state$status <- paste("Falha no cálculo:", clean_error_message(error))
        shiny::showNotification(state$status, type = "error", duration = NULL)
      })
    })
  }

  shiny::observeEvent(input$calculate, {
    run_accessibility_calculation()
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$results_tabs, {
    if (identical(input$results_tabs, "Tabela") &&
        (is.null(state$results) || isTRUE(state$results_stale))) {
      run_accessibility_calculation()
    }
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$calculate_route, {
    shiny::req(input$route_origin, input$route_destination, input$route_mode)
    shiny::withProgress(message = "Calculando rota", value = 0, {
      tryCatch({
        shiny::incProgress(0.2, detail = "Montando ou carregando a rede R5")
        network <- network_cache$get()
        route <- calculate_itinerary(
          network = network,
          locations = as_r5_locations(current_points()),
          origin_id = input$route_origin,
          destination_id = input$route_destination,
          mode = normalize_mode(input$route_mode),
          departure_datetime = next_tuesday_1040()
        )

        if (nrow(route) == 0L) {
          stop("O R5 não encontrou uma rota para este par.", call. = FALSE)
        }
        route <- sf::st_transform(route, 4326)
        if (all(sf::st_is_empty(route))) {
          stop("O R5 encontrou o itinerário, mas não retornou geometria para desenhá-lo.", call. = FALSE)
        }
        state$route <- list(
          geometry = route,
          status = paste0(
            round(unique(route$total_duration)[[1]], 1), " min · ",
            round(unique(route$total_distance)[[1]]), " m"
          )
        )

      }, error = function(error) {
        state$route <- list(status = paste("Falha:", clean_error_message(error)))
        shiny::showNotification(state$route$status, type = "error", duration = NULL)
      })
    })
  })

}
