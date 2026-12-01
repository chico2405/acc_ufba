build_v0_ui <- function(config = v0_config, buildings = NULL) {
  modes <- available_modes(config)
  mode_choices <- choices_from_labels(mode_definitions()[modes])
  metric_choices <- choices_from_labels(metric_labels(modes))
  location_choices <- if (is.null(buildings)) character() else {
    building_choices(buildings)
  }
  cutoff_choices <- stats::setNames(
    as.character(config$cutoffs), paste(config$cutoffs, "minutos")
  )
  opportunity_choices <- choices_from_labels(opportunity_definitions())
  initial_mode <- if ("transit" %in% modes) "transit" else modes[[1L]]

  shinydashboard::dashboardPage(
    skin = "blue",
    header = shinydashboard::dashboardHeader(title = "Acessibilidade BUZUFBA"),
    sidebar = shinydashboard::dashboardSidebar(
      width = 330,
      shiny::div(
        class = "sidebar-analysis-controls",
        shiny::h4(class = "sidebar-title", "Análise de Acessibilidade UFBA"),
        shiny::selectizeInput(
          "analysis_opportunities", "Oportunidades",
          choices = opportunity_choices,
          selected = unname(opportunity_choices), multiple = TRUE,
          options = list(plugins = list("remove_button"),
                         placeholder = "Selecione oportunidades")
        ),
        shiny::selectizeInput(
          "analysis_cutoffs", "Limiares de Tempo",
          choices = cutoff_choices,
          selected = unname(cutoff_choices), multiple = TRUE,
          options = list(plugins = list("remove_button"),
                         placeholder = "Selecione os tempos")
        ),
        shiny::selectInput(
          "analysis_mode", "Modo de viagem", choices = mode_choices,
          selected = initial_mode
        ),
        shiny::actionButton(
          "calculate", "Calcular acessibilidade",
          class = "btn-primary", width = "100%"
        ),
        shiny::div(class = "status-box", shiny::textOutput("status", inline = TRUE)),
        shiny::hr(),
        shiny::h4(class = "sidebar-title", "Visualização"),
        shiny::selectInput(
          "map_metric", "Variável do Mapa", choices = metric_choices,
          selected = unname(metric_choices[[1L]])
        ),
        shiny::selectInput(
          "map_palette", "Escala de cor",
          choices = c("Viridis" = "viridis", "Magma" = "magma", "Inferno" = "inferno"),
          selected = "viridis"
        ),
        shiny::hr(),
        shiny::h4(class = "sidebar-title", "Traçar uma rota"),
        shiny::selectizeInput(
          "route_origin", "Origem", choices = location_choices,
          selected = if (length(location_choices)) unname(location_choices[[1L]]) else NULL
        ),
        shiny::selectizeInput(
          "route_destination", "Destino", choices = location_choices,
          selected = if (length(location_choices) > 1L) unname(location_choices[[2L]]) else NULL
        ),
        shiny::selectInput(
          "route_mode", "Modo", choices = mode_choices, selected = initial_mode
        ),
        shiny::actionButton("calculate_route", "Calcular rota", width = "100%"),
        shiny::textOutput("route_status"),
        shiny::textOutput("building_count")
      )
    ),
    body = shinydashboard::dashboardBody(
      shiny::tags$head(
        shiny::tags$style(shiny::HTML("
          body { background: #f3f6fa; color: #17243a; }
          .content-wrapper, .right-side { background: #f3f6fa; }
          .main-header .logo { font-weight: 700; }
          .main-sidebar { background: #17385d; }
          .sidebar-analysis-controls { padding: 14px 14px 24px; }
          .sidebar-title { color: #fff; font-weight: 700; margin: 10px 0 18px; }
          .sidebar .control-label { color: #edf3fb; font-weight: 600; }
          .sidebar .shiny-input-container { width: 100%; margin-bottom: 16px; }
          .sidebar .selectize-input, .sidebar .form-control { color: #17243a; }
          .sidebar hr { border-top: 1px solid rgba(255,255,255,.25); margin: 22px 0; }
          .sidebar .status-box { padding: 10px; border-radius: 7px; background: #eaf1f9; color: #213a59; margin-top: 12px; }
          .content { padding: 18px; }
          .box { border-top-width: 3px; border-radius: 5px; }
          .table-wrap { overflow-x: auto; max-height: 70vh; }
          .table { background: #fff; font-size: 12px; }
          .metrics-stale { color: #9b4b00; font-weight: 600; }
          .metrics-empty { padding: 18px; border: 1px solid #d7e2ee; border-radius: 6px; background: #fff; color: #35485f; }
          .opportunity-help { padding: 12px 14px; border-radius: 6px; background: #eaf1f9; color: #213a59; margin-bottom: 12px; }
          .opportunity-list-section { background: #fff; border: 1px solid #d7e2ee; border-radius: 6px; margin: 10px 0; padding: 12px 16px; }
          .opportunity-building-row { display: flex; align-items: center; justify-content: space-between; gap: 12px; padding: 7px 0; border-top: 1px solid #edf1f5; }
          .opportunity-building-edit { border: 1px solid #2677a8; border-radius: 4px; padding: 4px 10px; color: #1c5c83; background: white; }
          .metric-detail-trigger { border: 0; padding: 2px 5px; background: transparent; color: #1f5da8; cursor: pointer; font: inherit; }
          .metric-detail-trigger:hover, .metric-detail-trigger:focus { text-decoration: underline; color: #123054; }
          .metric-detail-trigger:disabled { color: #68778a; cursor: default; text-decoration: none; }
          .accessibility-chart { min-height: 400px; }
        ")),
        shiny::tags$script(shiny::HTML("
          (function startAppInteractions() {
            if (!window.jQuery || !window.Shiny) {
              window.setTimeout(startAppInteractions, 100);
              return;
            }
            var $ = window.jQuery;
            window.ufbaCategoryState = window.ufbaCategoryState || {};
            window.Shiny.addCustomMessageHandler('resetBuildingCategoryState', function(payload) {
              if (window.ufbaCategoryState) delete window.ufbaCategoryState[payload.id];
            });

            $(document).on('change', '.building-category-checkbox', function() {
              var checkbox = this;
              var id = checkbox.getAttribute('data-building-id');
              var category = checkbox.getAttribute('data-category');
              var popup = checkbox.closest('.building-category-popup');
              if (!window.ufbaCategoryState[id]) {
                window.ufbaCategoryState[id] = {};
                popup.querySelectorAll('.building-category-checkbox').forEach(function(item) {
                  window.ufbaCategoryState[id][item.getAttribute('data-category')] = item.checked;
                });
              }
              window.ufbaCategoryState[id][category] = checkbox.checked;
              window.Shiny.setInputValue('building_category_change', {
                id: id, category: category, checked: checkbox.checked,
                nonce: Date.now() + Math.random()
              }, {priority: 'event'});
            });

            $(document).on('click', '.opportunity-building-edit', function() {
              window.Shiny.setInputValue('opportunity_building_edit', {
                id: this.getAttribute('data-building-id'),
                nonce: Date.now() + Math.random()
              }, {priority: 'event'});
            });

            $(document).on('click', '.metric-detail-trigger:not(:disabled)', function() {
              window.Shiny.setInputValue('metric_detail_request', {
                id: this.getAttribute('data-building-id'),
                column: this.getAttribute('data-metric-column'),
                nonce: Date.now() + Math.random()
              }, {priority: 'event'});
            });

            function syncPopupCategories() {
              var widget = window.HTMLWidgets && window.HTMLWidgets.find('#map');
              if (!widget || !widget.getMap) {
                window.setTimeout(syncPopupCategories, 200);
                return;
              }
              var map = widget.getMap();
              if (map._ufbaCategoryPopupSyncInstalled) return;
              map._ufbaCategoryPopupSyncInstalled = true;
              map.on('popupopen', function(event) {
                var popup = event.popup.getElement();
                var content = popup && popup.querySelector('.building-category-popup');
                if (!content) return;
                var id = content.getAttribute('data-building-id');
                if (!window.ufbaCategoryState[id]) {
                  window.ufbaCategoryState[id] = {};
                  content.querySelectorAll('.building-category-checkbox').forEach(function(item) {
                    window.ufbaCategoryState[id][item.getAttribute('data-category')] = item.checked;
                  });
                }
                content.querySelectorAll('.building-category-checkbox').forEach(function(item) {
                  var category = item.getAttribute('data-category');
                  item.checked = Boolean(window.ufbaCategoryState[id][category]);
                });
              });
            }

            $(document).on('shiny:connected', function() {
              window.ufbaCategoryState = {};
              syncPopupCategories();
            });
            syncPopupCategories();
          })();
        "))
      ),
      shiny::tabsetPanel(
        id = "results_tabs",
        shiny::tabPanel(
          "Mapa e gráficos",
          shinydashboard::box(
            title = "Mapa de acessibilidade", width = 12,
            status = "primary", solidHeader = TRUE,
            leaflet::leafletOutput("map", height = "58vh")
          ),
          shinydashboard::box(
            title = "Distribuição de oportunidades alcançáveis", width = 12,
            status = "primary", solidHeader = TRUE,
            shiny::plotOutput("accessibility_plot", height = "560px")
          )
        ),
        shiny::tabPanel(
          "Tabela",
          shiny::h3("Indicadores por edificação"),
          shiny::div(class = "metrics-stale", shiny::textOutput("metrics_status")),
          shiny::p("Clique em uma contagem para ver os destinos alcançados e o tempo de viagem até cada um."),
          shiny::div(class = "table-wrap", shiny::uiOutput("metrics"))
        ),
        shiny::tabPanel(
          "Oportunidades",
          shiny::h3("Cobertura das oportunidades"),
          shiny::div(
            class = "opportunity-help",
            "Clique no ponto de uma edificação para abrir a janela de categorias. Marque todos os tipos de oportunidade presentes; uma edificação pode ter mais de um. Os pontos usam uma cor única, pois as categorias podem se sobrepor. As alterações valem só nesta sessão. A cobertura usa o modo selecionado e a partida de terça-feira às 10:40."
          ),
          shiny::textOutput("opportunities_status"),
          shinydashboard::box(
            title = "Edificações do campus · clique em um ponto para editar",
            width = 12, status = "primary", solidHeader = TRUE,
            leaflet::leafletOutput("opportunities_map", height = "58vh")
          ),
          shinydashboard::box(
            title = "Edificações alcançáveis por oportunidade",
            width = 12, status = "primary", solidHeader = TRUE,
            shiny::tableOutput("opportunity_coverage"),
            shiny::uiOutput("opportunity_building_list")
          )
        ),
        shiny::tabPanel(
          "Experimentos GeoReDUS",
          shiny::p(class = "opportunity-help", paste(
            "Protótipos inspirados nas camadas Partidas por Hora (Estações) e Tempos de viagem (Indicadores).",
            "As contagens usam o calendário ativo do GTFS. Em Tempos de viagem, o R5 desenha as áreas alcançáveis por faixas de minutos e lista as paradas dentro da área."
          )),
          shiny::tabsetPanel(
            id = "georedus_experiment_tabs",
            shiny::tabPanel(
              "Partidas por hora",
              shiny::fluidRow(
                shiny::column(
                  4,
                  shiny::selectInput(
                    "departure_hour", "Hora de partida",
                    choices = stats::setNames(0:23, sprintf("%02d:00–%02d:59", 0:23, 0:23)),
                    selected = "10"
                  ),
                  shiny::selectInput(
                    "departure_line", "Linha BUZUFBA",
                    choices = c("Todas as linhas" = "all", stats::setNames(paste0("B", 1:5), paste0("Linha B", 1:5))),
                    selected = "all"
                  ),
                  shiny::textOutput("hourly_departures_status"),
                  shiny::div(class = "table-wrap", shiny::tableOutput("hourly_departures_table"))
                ),
                shiny::column(
                  8,
                  shinydashboard::box(
                    title = "Partidas agendadas por parada",
                    width = 12, status = "primary", solidHeader = TRUE,
                    leaflet::leafletOutput("hourly_departures_map", height = "62vh")
                  )
                )
              )
            ),
            shiny::tabPanel(
              "Tempos de viagem",
              shiny::fluidRow(
                shiny::column(
                  4,
                  shiny::uiOutput("travel_time_origin_ui"),
                  shiny::selectInput(
                    "travel_time_departure", "Horário de partida",
                    choices = stats::setNames(
                      sprintf("%02d:%02d", rep(0:23, each = 6), rep(seq(0, 50, 10), 24)),
                      sprintf("%02d:%02d", rep(0:23, each = 6), rep(seq(0, 50, 10), 24))
                    ),
                    selected = "10:40"
                  ),
                  shiny::selectInput(
                    "travel_time_cutoff", "Destacar limite no mapa",
                    choices = stats::setNames(
                      c("15", "30", "45", "60"),
                      paste(c(15, 30, 45, 60), "minutos")
                    ),
                    selected = "30"
                  ),
                  shiny::actionButton(
                    "calculate_stop_travel_times", "Calcular tempos de viagem",
                    class = "btn-primary", width = "100%"
                  ),
                  shiny::textOutput("stop_travel_times_status"),
                  shiny::div(class = "table-wrap", shiny::tableOutput("stop_travel_times_table"))
                ),
                shiny::column(
                  8,
                  shinydashboard::box(
                    title = "Área alcançável por tempo de viagem",
                    width = 12, status = "primary", solidHeader = TRUE,
                    leaflet::leafletOutput("stop_travel_times_map", height = "62vh")
                  )
                )
              )
            )
          )
        )
      )
    )
  )
}
