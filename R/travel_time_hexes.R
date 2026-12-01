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
