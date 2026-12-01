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
      feed = character(), stop_id = character(), stop_name = character(),
      geometry = sf::st_sfc(crs = 4326)
    ),
    routes = sf::st_sf(
      shape_id = character(), line_code = character(), route_name = character(),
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
    if (!"stop_id" %in% names(table)) return(NULL)
    table$stop_name[is.na(table$stop_name) | table$stop_name == ""] <- "Parada BUZUFBA"
    table$stop_lat <- suppressWarnings(as.numeric(table$stop_lat))
    table$stop_lon <- suppressWarnings(as.numeric(table$stop_lon))
    table$feed <- tools::file_path_sans_ext(basename(zip_path))
    table |>
      dplyr::filter(is.finite(stop_lat), is.finite(stop_lon)) |>
      dplyr::select(feed, stop_id, stop_name, stop_lat, stop_lon)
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
    if (is.null(trips) || is.null(route_table) ||
        !all(c("shape_id", "route_id") %in% names(trips)) ||
        !all(c("route_id", "route_short_name") %in% names(route_table))) {
      return(NULL)
    }
    if (!"route_long_name" %in% names(route_table)) {
      route_table$route_long_name <- route_table$route_short_name
    }

    trip_routes <- dplyr::inner_join(
      dplyr::select(trips, shape_id, route_id),
      dplyr::select(route_table, route_id, route_short_name, route_long_name),
      by = "route_id"
    ) |>
      dplyr::filter(
        !is.na(shape_id), route_short_name %in% paste0("B", 1:5),
        shape_id %in% names(grouped)
      ) |>
      dplyr::transmute(
        shape_id = as.character(shape_id),
        line_code = as.character(route_short_name),
        route_name = dplyr::if_else(
          !is.na(route_long_name) & nzchar(route_long_name),
          as.character(route_long_name), as.character(route_short_name)
        )
      ) |>
      dplyr::distinct() |>
      dplyr::arrange(line_code, shape_id)
    if (nrow(trip_routes) == 0L) return(NULL)

    sf::st_sf(
      trip_routes,
      geometry = sf::st_sfc(lapply(trip_routes$shape_id, function(shape_id) {
        shape <- grouped[[shape_id]]
        sf::st_linestring(as.matrix(shape[, c("shape_pt_lon", "shape_pt_lat")]))
      }), crs = 4326)
    )
  }) |>
    dplyr::bind_rows()

  if (nrow(routes) == 0L) routes <- empty_gtfs_layers()$routes
  list(stops = stops_sf, routes = routes)
}

gtfs_active_services <- function(zip_path, service_date) {
  date_key <- format(as.Date(service_date), "%Y%m%d")
  calendar <- read_gtfs_table(zip_path, "calendar")
  exceptions <- read_gtfs_table(zip_path, "calendar_dates")
  active <- character()

  if (!is.null(calendar) && all(c("service_id", "start_date", "end_date") %in% names(calendar))) {
    weekday_columns <- c(
      "sunday", "monday", "tuesday", "wednesday", "thursday", "friday", "saturday"
    )
    weekday_column <- weekday_columns[[as.POSIXlt(as.Date(service_date))$wday + 1L]]
    if (!is.null(weekday_column) && weekday_column %in% names(calendar)) {
      date_number <- as.numeric(date_key)
      start_number <- suppressWarnings(as.numeric(calendar$start_date))
      end_number <- suppressWarnings(as.numeric(calendar$end_date))
      weekday_active <- suppressWarnings(as.integer(calendar[[weekday_column]])) == 1L
      active <- as.character(calendar$service_id[
        weekday_active & start_number <= date_number & end_number >= date_number
      ])
    }
  }

  if (!is.null(exceptions) && all(c("service_id", "date", "exception_type") %in% names(exceptions))) {
    todays <- exceptions[as.character(exceptions$date) == date_key, , drop = FALSE]
    active <- setdiff(active, as.character(todays$service_id[todays$exception_type == 2]))
    active <- union(active, as.character(todays$service_id[todays$exception_type == 1]))
  }
  active
}

gtfs_departures_by_stop <- function(gtfs_files, service_date, hour, line_code = "all") {
  hour <- as.integer(hour)
  if (length(hour) != 1L || is.na(hour) || hour < 0L || hour > 23L) {
    stop("Selecione uma hora entre 00:00 e 23:59.", call. = FALSE)
  }

  dplyr::bind_rows(lapply(gtfs_files, function(zip_path) {
    stops <- read_gtfs_table(zip_path, "stops")
    trips <- read_gtfs_table(zip_path, "trips")
    stop_times <- read_gtfs_table(zip_path, "stop_times")
    routes <- read_gtfs_table(zip_path, "routes")
    required <- list(
      stops = c("stop_id", "stop_name"),
      trips = c("trip_id", "service_id", "route_id"),
      stop_times = c("trip_id", "stop_id", "departure_time"),
      routes = c("route_id", "route_short_name")
    )
    tables <- list(stops = stops, trips = trips, stop_times = stop_times, routes = routes)
    valid <- all(vapply(names(required), function(name) {
      !is.null(tables[[name]]) && all(required[[name]] %in% names(tables[[name]]))
    }, logical(1)))
    if (!valid) return(NULL)

    active_services <- gtfs_active_services(zip_path, service_date)
    if (length(active_services) == 0L) return(NULL)
    scheduled_hour <- suppressWarnings(as.integer(substr(stop_times$departure_time, 1L, 2L)))
    hour_matches <- scheduled_hour %% 24L == hour
    trips_active <- trips[trips$service_id %in% active_services, , drop = FALSE]
    if (!identical(line_code, "all")) {
      route_ids <- routes$route_id[as.character(routes$route_short_name) == line_code]
      trips_active <- trips_active[trips_active$route_id %in% route_ids, , drop = FALSE]
    }
    departures <- stop_times[
      stop_times$trip_id %in% trips_active$trip_id & !is.na(hour_matches) & hour_matches,
      , drop = FALSE
    ]
    counts <- dplyr::count(departures, stop_id, name = "partidas")
    dplyr::left_join(
      dplyr::select(stops, stop_id, stop_name), counts, by = "stop_id"
    ) |>
      dplyr::mutate(partidas = tidyr::replace_na(partidas, 0L),
                    feed = tools::file_path_sans_ext(basename(zip_path)))
  }))
}
