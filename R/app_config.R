v0_config <- local({
  # Caminhos relativos evitam problemas de locale em diretórios Windows com acentos.
  app_root <- "."
  network_dir <- file.path(app_root, "data", "network")

  list(
    app_root = app_root,
    data_dir = file.path(app_root, "data"),
    network_dir = network_dir,
    buildings_file = file.path(app_root, "data", "edif_ufba.gpkg"),
    outputs_dir = file.path(app_root, "outputs"),
    cutoffs = c(15L, 30L, 45L, 60L),
    timezone = "America/Bahia"
  )
})

# The active feed is discovered when needed, rather than captured when R sources
# this file. This keeps network setup and a future feed-upload workflow flexible.
gtfs_feed_files <- function(config = v0_config) {
  if (!dir.exists(config$network_dir)) return(character())
  list.files(
    config$network_dir, pattern = "\\.zip$",
    full.names = TRUE, ignore.case = TRUE
  )
}

available_modes <- function(config = v0_config) {
  c("walk", "car", if (length(gtfs_feed_files(config)) > 0L) "transit")
}

mode_definitions <- function() {
  c(walk = "Caminhada", car = "Carro", transit = "BUZUFBA + caminhada")
}

choices_from_labels <- function(labels) {
  stats::setNames(names(labels), unname(labels))
}

opportunity_definitions <- function() {
  c(
    edificacoes = "Edificações",
    centro_convivencia = "Centros de convivência",
    ru = "Refeitórios",
    bibliotecas = "Bibliotecas"
  )
}

clean_error_message <- function(error) {
  message <- conditionMessage(error)
  message <- gsub("\033\\[[0-9;]*[[:alpha:]]", "", message)
  message <- gsub("[[:cntrl:]]", " ", message)
  trimws(gsub("[[:space:]]+", " ", message))
}

metric_columns <- function(modes = available_modes()) {
  as.vector(unlist(lapply(modes, function(mode) {
    as.vector(unlist(lapply(names(opportunity_definitions()), function(opportunity) {
      paste0(mode, "_", opportunity, "_", v0_config$cutoffs, "min")
    })))
  })))
}

metric_labels <- function(modes = available_modes()) {
  mode_names <- mode_definitions()
  opportunity_names <- opportunity_definitions()
  columns <- metric_columns(modes)
  labels <- vapply(columns, function(column) {
    pieces <- strsplit(sub("min$", "", column), "_", fixed = TRUE)[[1]]
    cutoff <- pieces[length(pieces)]
    opportunity <- paste(pieces[2L:(length(pieces) - 1L)], collapse = "_")
    mode <- pieces[[1L]]
    paste0(mode_names[[mode]], " · ", opportunity_names[[opportunity]], " · ", cutoff, " min")
  }, character(1))
  stats::setNames(labels, columns)
}

metric_specification <- function(column) {
  for (mode in names(mode_definitions())) {
    for (opportunity in names(opportunity_definitions())) {
      for (cutoff in v0_config$cutoffs) {
        expected <- paste0(mode, "_", opportunity, "_", cutoff, "min")
        if (identical(as.character(column), expected)) {
          return(list(mode = mode, opportunity = opportunity, cutoff = cutoff))
        }
      }
    }
  }
  stop("Indicador desconhecido: ", column, call. = FALSE)
}

next_tuesday_1040 <- function(timezone = v0_config$timezone) {
  today <- Sys.Date()
  weekday <- as.POSIXlt(today, tz = timezone)$wday
  days_until_tuesday <- (2L - weekday) %% 7L
  date <- today + days_until_tuesday
  datetime <- as.POSIXct(
    paste(date, "10:40:00"), format = "%Y-%m-%d %H:%M:%S", tz = timezone
  )
  if (datetime <= Sys.time()) {
    date <- date + 7L
    datetime <- as.POSIXct(
      paste(date, "10:40:00"), format = "%Y-%m-%d %H:%M:%S", tz = timezone
    )
  }
  datetime
}

next_tuesday_at <- function(clock_time = "10:40", timezone = v0_config$timezone) {
  if (length(clock_time) != 1L || !grepl("^(?:[01][0-9]|2[0-3]):[0-5][0-9]$", clock_time)) {
    stop("Horário inválido; use HH:MM.", call. = FALSE)
  }
  today <- as.Date(format(Sys.time(), "%Y-%m-%d", tz = timezone))
  weekday <- as.POSIXlt(today, tz = timezone)$wday
  date <- today + ((2L - weekday) %% 7L)
  datetime <- as.POSIXct(
    paste(date, paste0(clock_time, ":00")),
    format = "%Y-%m-%d %H:%M:%S", tz = timezone
  )
  if (datetime <= Sys.time()) {
    date <- date + 7L
    datetime <- as.POSIXct(
      paste(date, paste0(clock_time, ":00")),
      format = "%Y-%m-%d %H:%M:%S", tz = timezone
    )
  }
  datetime
}
