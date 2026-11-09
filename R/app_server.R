app_server <- function(input, output, session) {
  buildings <- load_buildings()
  transit_layers <- load_gtfs_layers()
  network_cache <- new_r5_network_cache()
  detail_time_cache <- new.env(parent = emptyenv())
  current_points <- shiny::reactive({
    apply_building_categories(buildings$points, state$categories)
  })

  state <- shiny::reactiveValues(
    results = NULL,
    results_stale = FALSE,
    calculation_running = FALSE,
    route = NULL,
    calculation_locations = NULL,
    calculation_departure = NULL,
    calculation_mode = NULL,
    detail_destinations = NULL,
    detail_context = NULL,
    categories = load_building_categories(buildings$points),
    status = tryCatch(
      paste0("Pronto. Rede OSM: ", basename(network_inputs()$osm)),
      error = function(error) conditionMessage(error)
    ),
    metric_columns = character()
  )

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
    shiny::req(category %in% c("edificio_aula", "ru", "biblioteca"))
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
    building_name <- buildings$points$nome[match(id, buildings$points$id)]
    state$status <- paste0(
      "Categoria atualizada para ", building_name,
      ". As alterações valem somente nesta sessão."
    )
  })

  shiny::observeEvent(input$analysis_mode, {
    if (!is.null(state$results) && !identical(input$analysis_mode, state$calculation_mode)) {
      state$results_stale <- TRUE
    }
  }, ignoreInit = TRUE)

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
      metric_palette <- leaflet::colorNumeric(
        "YlOrRd", domain = metric_values, na.color = "#aab4c2"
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
        group = "Edificações (áreas)", color = "#7d8fa6", weight = 1,
        fillColor = "#c9d5e3", fillOpacity = 0.18, popup = ~name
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
    if (nrow(transit_layers$routes) > 0L) {
      map <- map |>
        leaflet::addPolylines(
          data = transit_layers$routes,
          group = "Linhas BUZUFBA", color = "#e36431", weight = 3,
          opacity = 0.85, label = ~route_name
        )
    }

    overlay_groups <- c(
      "Edificações (áreas)", "Edificações (pontos)",
      if (nrow(transit_layers$stops) > 0L) "Paradas BUZUFBA",
      if (nrow(transit_layers$routes) > 0L) "Linhas BUZUFBA",
      if (!is.null(state$route$geometry)) "Rota calculada"
    )
    map <- map |>
      leaflet::addLayersControl(
        overlayGroups = overlay_groups,
        options = leaflet::layersControlOptions(collapsed = FALSE)
      )
    if (has_metric) {
      map <- map |>
        leaflet::addLegend(
          position = "bottomright", pal = metric_palette, values = metric_values,
          title = unname(metric_labels()[[metric_column]]),
          labFormat = leaflet::labelFormat(digits = 0)
        )
    }
    map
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
