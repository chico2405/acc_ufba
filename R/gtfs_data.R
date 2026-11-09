read_gtfs_table <- function(zip_path, table_name) {
  members <- utils::unzip(zip_path, list = TRUE)$Name
  member <- members[tolower(basename(members)) == paste0(table_name, ".txt")]
  if (length(member) == 0L) return(NULL)

  tryCatch(
    utils::read.csv(
      unz(zip_path, member[[1]]),
      stringsAsFactors = FALSE,
      check.names = FALSE,
      na.strings = c("", "NA")
    ),
    error = function(error) NULL
  )
}

empty_gtfs_layers <- function() {
  list(
    stops = sf::st_sf(
      stop_name = character(), geometry = sf::st_sfc(crs = 4326)
    ),
    routes = sf::st_sf(
      shape_id = character(), route_name = character(),
      geometry = sf::st_sfc(crs = 4326)
    )
  )
}

load_gtfs_layers <- function(gtfs_files = gtfs_feed_files()) {
  if (length(gtfs_files) == 0L) return(empty_gtfs_layers())

  stops <- lapply(gtfs_files, function(zip_path) {
    table <- read_gtfs_table(zip_path, "stops")
    required <- c("stop_lat", "stop_lon")
    if (is.null(table) || !all(required %in% names(table))) return(NULL)

    if (!"stop_name" %in% names(table)) table$stop_name <- "Parada BUZUFBA"
    table$stop_name[is.na(table$stop_name) | table$stop_name == ""] <- "Parada BUZUFBA"
    table$stop_lat <- suppressWarnings(as.numeric(table$stop_lat))
    table$stop_lon <- suppressWarnings(as.numeric(table$stop_lon))
    table$feed <- tools::file_path_sans_ext(basename(zip_path))
    table |>
      dplyr::filter(is.finite(stop_lat), is.finite(stop_lon)) |>
      dplyr::select(feed, stop_name, stop_lat, stop_lon)
  }) |>
    dplyr::bind_rows()

  if (nrow(stops) == 0L) {
    stops_sf <- empty_gtfs_layers()$stops
  } else {
    stops_sf <- sf::st_as_sf(
      stops,
      coords = c("stop_lon", "stop_lat"),
      crs = 4326,
      remove = FALSE
    )
  }

  routes <- lapply(gtfs_files, function(zip_path) {
    table <- read_gtfs_table(zip_path, "shapes")
    required <- c("shape_id", "shape_pt_sequence", "shape_pt_lat", "shape_pt_lon")
    if (is.null(table) || !all(required %in% names(table))) return(NULL)

    table$shape_pt_sequence <- suppressWarnings(as.numeric(table$shape_pt_sequence))
    table$shape_pt_lat <- suppressWarnings(as.numeric(table$shape_pt_lat))
    table$shape_pt_lon <- suppressWarnings(as.numeric(table$shape_pt_lon))
    table <- table |>
      dplyr::filter(
        !is.na(shape_id), is.finite(shape_pt_sequence),
        is.finite(shape_pt_lat), is.finite(shape_pt_lon)
      ) |>
      dplyr::arrange(shape_id, shape_pt_sequence)
    if (nrow(table) == 0L) return(NULL)

    grouped <- split(table, table$shape_id)
    grouped <- grouped[vapply(grouped, nrow, integer(1)) >= 2L]
    if (length(grouped) == 0L) return(NULL)

    trips <- read_gtfs_table(zip_path, "trips")
    route_table <- read_gtfs_table(zip_path, "routes")
    route_names <- stats::setNames(character(), character())
    if (!is.null(trips) && !is.null(route_table) &&
        all(c("shape_id", "route_id") %in% names(trips)) &&
        all(c("route_id", "route_short_name", "route_long_name") %in% names(route_table))) {
      trip_routes <- dplyr::inner_join(
        dplyr::select(trips, shape_id, route_id),
        dplyr::select(route_table, route_id, route_short_name, route_long_name),
        by = "route_id"
      ) |>
        dplyr::filter(!is.na(shape_id)) |>
        dplyr::mutate(route_label = dplyr::case_when(
          !is.na(route_short_name) & nzchar(route_short_name) &
            !is.na(route_long_name) & nzchar(route_long_name) ~
            paste0(route_short_name, " · ", route_long_name),
          !is.na(route_short_name) & nzchar(route_short_name) ~ route_short_name,
          !is.na(route_long_name) & nzchar(route_long_name) ~ route_long_name,
          TRUE ~ route_id
        )) |>
        dplyr::distinct(shape_id, route_label)
      route_names <- vapply(names(grouped), function(shape_id) {
        labels <- unique(trip_routes$route_label[trip_routes$shape_id == shape_id])
        if (length(labels) == 0L) shape_id else paste(labels, collapse = " / ")
      }, character(1))
    } else {
      route_names <- stats::setNames(names(grouped), names(grouped))
    }

    sf::st_sf(
      shape_id = names(grouped),
      route_name = unname(route_names[names(grouped)]),
      geometry = sf::st_sfc(lapply(grouped, function(shape) {
        sf::st_linestring(as.matrix(shape[, c("shape_pt_lon", "shape_pt_lat")]))
      }), crs = 4326)
    )
  }) |>
    dplyr::bind_rows()

  if (nrow(routes) == 0L) routes <- empty_gtfs_layers()$routes
  list(stops = stops_sf, routes = routes)
}
