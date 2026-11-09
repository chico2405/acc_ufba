source(file.path("R", "app_config.R"), local = TRUE)
source(file.path("R", "building_data.R"), local = TRUE)
source(file.path("R", "app_ui.R"), local = TRUE)

build_v0_ui(v0_config, load_buildings()$points)
