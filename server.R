options(java.parameters = c("-Xmx2G", "-XX:ActiveProcessorCount=4"))

source(file.path("R", "app_config.R"), local = TRUE)
source(file.path("R", "building_data.R"), local = TRUE)
source(file.path("R", "gtfs_data.R"), local = TRUE)
source(file.path("R", "r5_network.R"), local = TRUE)
source(file.path("R", "accessibility.R"), local = TRUE)
source(file.path("R", "itineraries.R"), local = TRUE)
source(file.path("R", "travel_time_hexes.R"), local = TRUE)
source(file.path("R", "app_ui.R"), local = TRUE)
source(file.path("R", "app_server.R"), local = TRUE)

shiny::shinyServer(app_server)
