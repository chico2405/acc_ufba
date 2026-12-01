make_travel_time_hexes <- function(
  isochrones,
  cellsize_m = 350,
  padding_m = 700,
  projection = 31984
) {
  if (!inherits(isochrones, "sf") || nrow(isochrones) == 0L ||
      !"isochrone" %in% names(isochrones)) {
    stop("A camada de isócronas não contém áreas válidas para criar a malha.", call. = FALSE)
  }
  if (!is.finite(cellsize_m) || cellsize_m <= 0 ||
      !is.finite(padding_m) || padding_m < 0) {
    stop("O tamanho dos hexágonos ou a margem espacial é inválido.", call. = FALSE)
  }

  maximum_cutoff <- max(as.numeric(isochrones$isochrone), na.rm = TRUE)
  reachable_area <- isochrones[
    as.numeric(isochrones$isochrone) == maximum_cutoff, , drop = FALSE
  ] |>
    sf::st_transform(projection) |>
    sf::st_geometry() |>
    sf::st_union()
  study_area <- sf::st_buffer(reachable_area, dist = padding_m)
  grid <- sf::st_make_grid(
    study_area,
    cellsize = cellsize_m,
    square = FALSE,
    what = "polygons"
  )
  keep <- lengths(sf::st_intersects(grid, study_area)) > 0L
  grid <- grid[keep]
  if (length(grid) == 0L) {
    stop("Não foi possível gerar hexágonos ao redor da área alcançável.", call. = FALSE)
  }

  hexes <- sf::st_sf(
    hex_id = sprintf("hex_%05d", seq_along(grid)),
    geometry = grid
  )
  centers <- sf::st_transform(sf::st_centroid(hexes), 4326)
  coordinates <- sf::st_coordinates(centers)
  destinations <- data.frame(
    id = paste0("hex__", hexes$hex_id),
    lon = coordinates[, 1],
    lat = coordinates[, 2],
    stringsAsFactors = FALSE
  )

  list(hexes = sf::st_transform(hexes, 4326), destinations = destinations)
}

make_departure_hex_grid <- function(
  stops,
  cellsize_m = 350,
  padding_m = 700,
  projection = 31984
) {
  if (!inherits(stops, "sf") || nrow(stops) == 0L ||
      !"stop_id" %in% names(stops)) {
    return(list(hexes = NULL, stop_lookup = data.frame()))
  }
  if (!is.finite(cellsize_m) || cellsize_m <= 0 ||
      !is.finite(padding_m) || padding_m < 0) {
    stop("O tamanho dos hexágonos ou a margem espacial é inválido.", call. = FALSE)
  }

  stops_projected <- sf::st_transform(stops, projection)
  stop_area <- sf::st_convex_hull(
    sf::st_buffer(sf::st_union(sf::st_geometry(stops_projected)), dist = padding_m)
  )
  grid <- sf::st_make_grid(
    stop_area,
    cellsize = cellsize_m,
    square = FALSE,
    what = "polygons"
  )
  keep <- lengths(sf::st_intersects(grid, stop_area)) > 0L
  grid <- grid[keep]
  if (length(grid) == 0L) {
    stop("Não foi possível gerar hexágonos ao redor das paradas.", call. = FALSE)
  }

  hexes <- sf::st_sf(
    hex_id = sprintf("departure_hex_%05d", seq_along(grid)),
    geometry = grid
  )
  assigned_hex <- sf::st_nearest_feature(stops_projected, hexes)
  stop_lookup <- data.frame(
    stop_id = as.character(stops$stop_id),
    stop_name = as.character(stops$stop_name),
    hex_id = hexes$hex_id[assigned_hex],
    stringsAsFactors = FALSE
  )
  list(hexes = sf::st_transform(hexes, 4326), stop_lookup = stop_lookup)
}

aggregate_departures_to_hexes <- function(hex_grid, departures) {
  if (is.null(hex_grid$hexes) || nrow(hex_grid$hexes) == 0L) {
    return(NULL)
  }
  stop_data <- if (is.data.frame(departures) &&
                   all(c("stop_id", "partidas") %in% names(departures))) {
    dplyr::left_join(
      hex_grid$stop_lookup,
      dplyr::select(departures, stop_id, partidas),
      by = "stop_id"
    )
  } else {
    hex_grid$stop_lookup
  } |>
    dplyr::mutate(partidas = tidyr::replace_na(partidas, 0L))
  by_hex <- stop_data |>
    dplyr::group_by(hex_id) |>
    dplyr::summarise(
      partidas = sum(as.integer(partidas)),
      numero_paradas = dplyr::n_distinct(stop_id),
      nomes_paradas = paste(sort(unique(stop_name)), collapse = ", "),
      .groups = "drop"
    )
  dplyr::left_join(hex_grid$hexes, by_hex, by = "hex_id") |>
    dplyr::mutate(
      partidas = tidyr::replace_na(partidas, 0L),
      numero_paradas = tidyr::replace_na(numero_paradas, 0L),
      nomes_paradas = tidyr::replace_na(nomes_paradas, "Sem parada")
    )
}
