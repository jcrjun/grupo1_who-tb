# ---- Aba 9: Rankings (quem lidera em taxa e em número de casos?) ----
mets_rank <- c("Incidência (por 100 mil)" = "e_inc_100k", "Casos estimados" = "e_inc_num",
               "Mortalidade (por 100 mil)" = "e_mort_100k", "Mortes estimadas" = "e_mort_num")

mod_rankings_ui <- function(id) {
  ns <- NS(id)
  aba("Quem lidera em taxa e em número de casos?",
      inputs = tagList(
        selectInput(ns("ano"), "Ano", choices = anos[2]:anos[1], selected = 2023),
        selectInput(ns("m"), "Métrica", choices = mets_rank),
        sliderInput(ns("n"), "Quantos países (top N)", min = 5, max = 30, value = 10, step = 1),
        selectInput(ns("reg"), "Região", choices = c("Todas", ordem))),
      uiOutput(ns("msg")),
      card_plot(ns, "g", "Ranking de países", h = "520px"),
      card_tab(ns, "t", "Ranking completo (posição, país, valor)"),
      leitura = "Taxas altas aparecem em países pequenos, enquanto o número absoluto de casos se concentra em países muito populosos; por isso os dois rankings diferem.")
}

mod_rankings_server <- function(id) moduleServer(id, function(input, output, session) {
  d <- reactive({
    x <- tb |> filter(year == as.integer(input$ano), !is.na(.data[[input$m]])) |>
      mutate(valor = .data[[input$m]])
    if (input$reg != "Todas") x <- x |> filter(regiao == input$reg)
    x |> arrange(desc(valor)) |> mutate(pos = row_number())
  })
  dig <- reactive(if (input$m %in% c("e_inc_num", "e_mort_num")) 0 else 2)

  output$msg <- renderUI({
    b <- d() |> filter(iso3 == "BRA")
    if (nrow(b) == 0) return(NULL)
    div(class = "alert alert-info py-2",
        paste0("Brasil: ", b$pos, "º lugar entre ", nrow(d()), " países (", f(b$valor, dig()), ")."))
  })

  output$g <- renderPlotly({
    x <- d() |> slice_head(n = input$n) |>
      mutate(regiao = factor(regiao, levels = ordem), pais = factor(pais, levels = rev(pais)))
    req(nrow(x) > 0)
    plot_ly() |>
      add_segments(data = x, x = 0, xend = ~valor, y = ~pais, yend = ~pais,
                   line = list(color = "grey65", width = 2), showlegend = FALSE, hoverinfo = "none") |>
      add_markers(data = x, x = ~valor, y = ~pais, color = ~regiao, colors = cols_de(x$regiao),
                  marker = list(size = 12),
                  text = ~paste0(pais, ": ", f(valor, dig())), hoverinfo = "text") |>
      layout(xaxis = list(title = names(mets_rank)[mets_rank == input$m]), yaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.15))
  })
  output$t <- renderDT({
    nm <- names(mets_rank)[mets_rank == input$m]
    d() |> transmute(`Posição` = pos, `País` = pais, `Região` = regiao, !!nm := f(valor, dig())) |> dt_tab()
  })
})
