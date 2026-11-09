normalize_mode <- function(mode) {
  value <- tolower(trimws(as.character(mode)))
  aliases <- c(
    walk = "walk", caminhada = "walk",
    car = "car", carro = "car",
    transit = "transit", "buzufba + caminhada" = "transit"
  )
  normalized <- unname(aliases[value])
  if (anyNA(normalized)) {
    unknown <- unique(as.character(mode)[is.na(normalized)])
    stop("Modo de transporte desconhecido: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  normalized
}

normalize_modes <- function(modes) {
  unique(normalize_mode(modes))
}

mode_to_r5r <- function(mode) {
  mode <- normalize_mode(mode)
  switch(
    mode,
    walk = "WALK",
    car = "CAR",
    transit = c("WALK", "TRANSIT"),
    stop("Modo de transporte desconhecido: ", mode, call. = FALSE)
  )
}

calculate_accessibility <- function(network, locations, modes, departure_datetime,
                                    cutoffs = v0_config$cutoffs) {
  modes <- normalize_modes(modes)
  if (length(modes) == 0L) stop("Selecione ao menos um modo de transporte.", call. = FALSE)
  if ("transit" %in% modes && length(gtfs_feed_files()) == 0L) {
    stop("Para calcular transporte coletivo, adicione o GTFS do BUZUFBA em data/network/.", call. = FALSE)
  }

  outputs <- lapply(modes, function(profile) {
    result <- r5r::accessibility(
      r5r_network = network,
      origins = locations[, c("id", "lon", "lat")],
      destinations = locations,
      opportunities_colnames = names(opportunity_definitions()),
      mode = mode_to_r5r(profile),
      departure_datetime = departure_datetime,
      time_window = 1L,
      percentiles = 50L,
      decay_function = "step",
      cutoffs = cutoffs,
      max_trip_duration = max(cutoffs),
      verbose = FALSE
    ) |>
      as.data.frame()
    result$profile <- profile
    result
  }) |>
    dplyr::bind_rows()

  wide <- tidyr::pivot_wider(
    outputs,
    id_cols = id,
    names_from = c(profile, opportunity, cutoff),
    values_from = accessibility,
    names_glue = "{profile}_{opportunity}_{cutoff}min"
  )

  wide
}
