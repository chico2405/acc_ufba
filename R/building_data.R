normalize_osm_text <- function(value) {
  value <- iconv(value, from = "UTF-8", to = "ASCII//TRANSLIT")
  tolower(ifelse(is.na(value), "", value))
}

# Categorias iniciais. "edificio_aula" é aplicada a todas as edificações;
# as oportunidades são adicionais, cumulativas e editáveis na sessão.
DEFAULT_BUILDING_CATEGORIES <- list(
  # Categoria disponível por padrão, sem edificações pré-marcadas.
  centro_convivencia = character(),
  ru = c(
    "PAC - Pavilhao de Aulas do Canela",
    "Faculdade de Filosofia e Ciencias Humanas da UFBA",
    "Restaurante Universitário da UFBA (Ondina)"
  ),
  biblioteca = c(
    "Biblioteca Universitária Reitor Macedo Costa",
    "Biblioteca Universitária de Saúde Professor Álvaro Rubim de Pinho",
    "Biblioteca Universitária de Ciências e Tecnologia Omar Catunda",
    "Biblioteca Universitária Isaías Alves"
  )
)
DEFAULT_CLASSROOM_EXCLUSIONS <- c(
  "Restaurante Universitário da UFBA (Ondina)"
)

default_building_categories <- function(points) {
  normalized_names <- normalize_osm_text(points$nome)
  categories <- stats::setNames(
    rep(list("edificio_aula"), nrow(points)), points$id
  )
  classroom_exclusions <- normalized_names %in% normalize_osm_text(
    DEFAULT_CLASSROOM_EXCLUSIONS
  )
  categories[classroom_exclusions] <- lapply(
    categories[classroom_exclusions], function(values) setdiff(values, "edificio_aula")
  )
  for (category in names(DEFAULT_BUILDING_CATEGORIES)) {
    matches <- normalized_names %in% normalize_osm_text(
      DEFAULT_BUILDING_CATEGORIES[[category]]
    )
    for (id in points$id[matches]) {
      categories[[id]] <- unique(c(categories[[id]], category))
    }
  }
  categories
}

load_building_categories <- function(points) {
  default_building_categories(points)
}

apply_building_categories <- function(points, categories) {
  category_sets <- categories[points$id]
  points$category <- vapply(
    category_sets, function(value) paste(value, collapse = ", "), character(1)
  )
  points$edificio_aula <- as.integer(vapply(
    category_sets, function(value) "edificio_aula" %in% value, logical(1)
  ))
  points$ru <- as.integer(vapply(
    category_sets, function(value) "ru" %in% value, logical(1)
  ))
  points$bibliotecas <- as.integer(vapply(
    category_sets, function(value) "biblioteca" %in% value, logical(1)
  ))
  points$centro_convivencia <- as.integer(vapply(
    category_sets, function(value) "centro_convivencia" %in% value, logical(1)
  ))
  points
}

building_choices <- function(points) {
  stats::setNames(points$id, make.unique(points$nome))
}

building_popup_html <- function(points) {
  category_labels <- c(
    edificio_aula = "Edifício de aula",
    centro_convivencia = "Centro de convivência",
    ru = "Restaurante universitário",
    biblioteca = "Biblioteca"
  )
  vapply(seq_len(nrow(points)), function(index) {
    id <- htmltools::htmlEscape(as.character(points$id[[index]]), attribute = TRUE)
    title <- htmltools::htmlEscape(as.character(points$nome[[index]]))
    checks <- vapply(names(category_labels), function(category) {
      checked <- category %in% strsplit(points$category[[index]], ", ", fixed = TRUE)[[1]]
      checked_attribute <- if (checked) " checked" else ""
      paste0(
        "<label><input type='checkbox' class='building-category-checkbox'",
        " data-building-id='", id, "' data-category='", category, "'",
        checked_attribute, "> ", category_labels[[category]], "</label>"
      )
    }, character(1))
    paste0(
      "<div class='building-category-popup' data-building-id='", id, "'>",
      "<strong>", title, "</strong>", paste(checks, collapse = ""), "</div>"
    )
  }, character(1))
}

load_buildings <- function(path = v0_config$buildings_file) {
  if (!file.exists(path)) {
    stop("Arquivo de edificações não encontrado: ", path, call. = FALSE)
  }

  polygons <- sf::st_read(path, quiet = TRUE)
  if (!"name" %in% names(polygons)) {
    stop("O GeoPackage precisa ter uma coluna 'name'.", call. = FALSE)
  }
  if (!"osm_id" %in% names(polygons)) {
    stop("O GeoPackage precisa ter uma coluna 'osm_id'.", call. = FALSE)
  }

  names <- as.character(polygons$name)
  missing_names <- is.na(names) | trimws(names) == ""
  names[missing_names] <- paste("Edificação", which(missing_names))
  ids <- as.character(polygons$osm_id)
  missing_ids <- is.na(ids) | trimws(ids) == ""
  ids[missing_ids] <- paste0("edificacao_", which(missing_ids))
  if (anyDuplicated(ids)) ids <- make.unique(ids)

  points <- polygons |>
    sf::st_transform(31984) |>
    sf::st_point_on_surface() |>
    sf::st_transform(4326)
  coordinates <- sf::st_coordinates(points)
  points$id <- ids
  points$nome <- names
  points$lon <- coordinates[, 1]
  points$lat <- coordinates[, 2]
  categories <- load_building_categories(points)
  points <- apply_building_categories(points, categories)

  list(polygons = sf::st_transform(polygons, 4326), points = points)
}

as_r5_locations <- function(
  points,
  selected_ru_ids = points$id[points$ru == 1L],
  selected_library_ids = points$id[points$bibliotecas == 1L]
) {
  data.frame(
    id = points$id,
    lon = points$lon,
    lat = points$lat,
    edificacoes = 1L,
    edificio_aula = as.integer(points$edificio_aula == 1L),
    centro_convivencia = as.integer(points$centro_convivencia == 1L),
    ru = as.integer(points$ru == 1L & points$id %in% selected_ru_ids),
    bibliotecas = as.integer(
      points$bibliotecas == 1L & points$id %in% selected_library_ids
    ),
    stringsAsFactors = FALSE
  )
}
