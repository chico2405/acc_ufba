find_java_21 <- function() {
  local_app_data <- Sys.getenv("LOCALAPPDATA", unset = "")
  candidates <- c(
    Sys.getenv("JAVA_HOME", unset = ""),
    if (nzchar(local_app_data)) file.path(
      local_app_data, "R", "cache", "R", "rJavaEnv", "installed",
      "windows", "x64", "21"
    ),
    "C:/Program Files/Java/jdk-21",
    "C:/Program Files/Eclipse Adoptium/jdk-21"
  )
  candidates <- unique(candidates[nzchar(candidates)])
  valid <- candidates[vapply(candidates, function(path) {
    release_file <- file.path(path, "release")
    if (!file.exists(file.path(path, "bin", "java.exe")) || !file.exists(release_file)) {
      return(FALSE)
    }
    release <- readLines(release_file, warn = FALSE)
    any(grepl('^JAVA_VERSION="21([.]|")', release))
  }, logical(1))]
  if (length(valid)) return(normalizePath(valid[[1]], winslash = "/", mustWork = TRUE))
  NULL
}

configure_java_21 <- function() {
  java_home <- find_java_21()
  if (is.null(java_home)) {
    stop(
      paste(
        "O R5 precisa do JDK 21, mas não encontrei java.exe.",
        "Instale/configure o JDK 21 e reinicie a sessão do R."
      ),
      call. = FALSE
    )
  }

  # Define o Java antes de o r5r iniciar a JVM nesta sessão do R.
  Sys.setenv(JAVA_HOME = java_home)
  java_bin <- file.path(java_home, "bin")
  current_path <- Sys.getenv("PATH")
  if (!startsWith(tolower(current_path), tolower(java_bin))) {
    Sys.setenv(PATH = paste(java_bin, current_path, sep = .Platform$path.sep))
  }
  java_home
}

network_inputs <- function(config = v0_config) {
  if (!dir.exists(config$network_dir)) {
    stop("Pasta da rede não encontrada: ", config$network_dir, call. = FALSE)
  }

  osm_files <- list.files(
    config$network_dir, pattern = "\\.osm\\.pbf$",
    full.names = TRUE, ignore.case = TRUE
  )
  if (length(osm_files) != 1L) {
    stop("A pasta da rede deve conter exatamente um arquivo .osm.pbf.", call. = FALSE)
  }

  gtfs_files <- list.files(
    config$network_dir, pattern = "\\.zip$",
    full.names = TRUE, ignore.case = TRUE
  )
  list(osm = osm_files[[1]], gtfs = gtfs_files)
}

build_r5_network <- function(config = v0_config) {
  java_home <- configure_java_21()
  message("Usando JDK 21 em: ", java_home)
  inputs <- network_inputs(config)
  cache_file <- file.path(config$network_dir, "network.dat")
  cache_is_stale <- file.exists(cache_file) && any(
    file.info(c(inputs$osm, inputs$gtfs))$mtime > file.info(cache_file)$mtime,
    na.rm = TRUE
  )
  r5r::build_network(
    data_path = config$network_dir,
    overwrite = cache_is_stale,
    verbose = FALSE
  )
}

network_cache_key <- function(config = v0_config) {
  inputs <- network_inputs(config)
  files <- unique(c(inputs$osm, inputs$gtfs))
  info <- file.info(files)
  if (anyNA(info$size) || anyNA(info$mtime)) {
    stop("Não foi possível verificar os arquivos que formam a rede R5.", call. = FALSE)
  }
  file_signatures <- paste(
    normalizePath(files, winslash = "/", mustWork = TRUE),
    info$size,
    as.numeric(info$mtime),
    sep = "|"
  )
  paste(c(normalizePath(config$network_dir, winslash = "/"), file_signatures), collapse = "\n")
}

new_r5_network_cache <- function(config = v0_config) {
  cache <- new.env(parent = emptyenv())
  cache$network <- NULL
  cache$key <- NULL

  get_network <- function() {
    key <- network_cache_key(config)
    if (!is.null(cache$network) && identical(cache$key, key)) {
      return(cache$network)
    }

    if (!is.null(cache$network)) {
      stop_r5_network(cache$network)
      cache$network <- NULL
      cache$key <- NULL
    }

    network <- build_r5_network(config)
    cache$network <- network
    cache$key <- key
    network
  }

  stop_network <- function() {
    if (!is.null(cache$network)) stop_r5_network(cache$network)
    cache$network <- NULL
    cache$key <- NULL
    invisible(NULL)
  }

  list(get = get_network, stop = stop_network)
}

stop_r5_network <- function(network) {
  if (!is.null(network)) {
    try(r5r::stop_r5(network), silent = TRUE)
  }
  invisible(NULL)
}
