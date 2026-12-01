# ---- Aba 8: Mapa mundial (onde está a carga?) ----
vars_map <- c("Incidência (por 100 mil)" = "e_inc_100k", "Mortalidade (por 100 mil)" = "e_mort_100k",
              "Taxa de detecção (%)" = "c_cdr", "Mortes por TB associadas ao HIV (%)" = "prop_hiv",
              "Casos estimados" = "e_inc_num")

mod_mapa_ui <- function(id) {
  ns <- NS(id)
  aba("Onde está a carga de tuberculose?",
      inputs = tagList(
        selectInput(ns("v"), "Variável", choices = vars_map),
        sliderInput(ns("ano"), "Ano (use ▶ para animar)", min = anos[1], max = anos[2], value = 2023,
                    sep = "", step = 1, animate = animationOptions(interval = 900, loop = FALSE)),
        checkboxInput(ns("log"), "Escala logarítmica (log10)", value = TRUE),
        selectInput(ns("reg"), "Região", choices = c("Todas", ordem))),
      card_plot(ns, "g", "Mapa por país", h = "520px"),
      card_tab(ns, "t", "Países exibidos no mapa"),
      leitura = "Países sem dado (ou com valor zero na escala log) aparecem em cinza. A escala de cores é fixa entre os anos, para que a animação seja comparável.")
}

mod_mapa_server <- function(id) moduleServer(id, function(input, output, session) {
  base <- reactive({
    tb |> filter(!is.na(iso3), !is.na(.data[[input$v]])) |>
      mutate(valor = .data[[input$v]]) |>
      filter(if (input$log) valor > 0 else TRUE)
  })
  d <- reactive({
    x <- base() |> filter(year == input$ano)
    if (input$reg != "Todas") x <- x |> filter(regiao == input$reg)
    x
  })
  output$g <- renderPlotly({
    dd <- d(); req(nrow(dd) > 0)
    rng <- range(base()$valor)                         # escala fixa entre anos
    z   <- if (input$log) log10(dd$valor) else dd$valor
    zr  <- if (input$log) log10(rng) else rng
    cb  <- list(title = if (input$log) "log10" else "")
    if (input$log) {
      tv <- 10^(ceiling(zr[1]):floor(zr[2]))
      cb <- list(title = "", tickvals = log10(tv), ticktext = format(tv, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE))
    }
    plot_ly(type = "choropleth", locations = dd$iso3, z = z, zmin = zr[1], zmax = zr[2],
            text = paste0(dd$pais, ": ", f(dd$valor, ifelse(input$v == "e_inc_num", 0, 2))), hoverinfo = "text",
            colorscale = "Viridis", reversescale = TRUE, colorbar = cb) |>
      layout(geo = list(showframe = FALSE, showcoastlines = FALSE, projection = list(type = "natural earth"),
                        showland = TRUE, landcolor = "#e5e5e5"),
             margin = list(l = 0, r = 0, t = 10, b = 0))
  })
  output$t <- renderDT({
    nm <- names(vars_map)[vars_map == input$v]
    d() |> arrange(desc(valor)) |>
      transmute(`País` = pais, `Região` = regiao, !!nm := f(valor, ifelse(input$v == "e_inc_num", 0, 2))) |>
      dt_tab()
  })
})
