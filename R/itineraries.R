calculate_itinerary <- function(network, locations, origin_id, destination_id,
                                mode, departure_datetime) {
  mode <- normalize_mode(mode)
  if (identical(origin_id, destination_id)) {
    stop("Origem e destino precisam ser diferentes.", call. = FALSE)
  }
  if (mode == "transit" && length(gtfs_feed_files()) == 0L) {
    stop("Para calcular transporte coletivo, adicione o GTFS do BUZUFBA em data/network/.", call. = FALSE)
  }

  origins <- locations[locations$id == origin_id, c("id", "lon", "lat")]
  destinations <- locations[locations$id == destination_id, c("id", "lon", "lat")]
  if (nrow(origins) != 1L || nrow(destinations) != 1L) {
    stop("Não foi possível localizar a origem ou o destino selecionado.", call. = FALSE)
  }

  r5r::detailed_itineraries(
    r5r_network = network,
    origins = origins,
    destinations = destinations,
    mode = mode_to_r5r(mode),
    departure_datetime = departure_datetime,
    time_window = 1L,
    max_trip_duration = 120L,
    shortest_path = TRUE,
    all_to_all = FALSE,
    verbose = FALSE
  )
}
