# ---- Aba 4: Pandemia (houve ruptura em 2020-2021?) ----
mod_pandemia_ui <- function(id) {
  ns <- NS(id)
  aba("Houve uma ruptura em 2020–2021?",
      inputs = tagList(
        radioButtons(ns("ind"), "Indicador", c("Incidência" = "inc", "Mortalidade" = "mort"), inline = TRUE),
        selectInput(ns("nivel"), "Nível", choices = c("Mundo", ordem), selected = "Mundo"),
        sliderInput(ns("per"), "Janela de anos", min = anos[1] + 1, max = anos[2],
                    value = c(2015, anos[2]), sep = "", step = 1)),
      card_plot(ns, "g", "Variação percentual em relação ao ano anterior"),
      card_tab(ns, "t", "Taxas e variação anual"),
      leitura = "Em 2020 a mortalidade global aumentou e em 2021–2022 a incidência subiu, rompendo uma queda de anos; parte da ruptura reflete como a OMS incorpora a queda de notificações nas estimativas.")
}

mod_pandemia_server <- function(id) moduleServer(id, function(input, output, session) {
  dat <- reactive({
    serie |> filter(regiao == input$nivel) |> arrange(year) |>
      mutate(valor = .data[[input$ind]], var = (valor / lag(valor) - 1) * 100) |>
      filter(year >= input$per[1], year <= input$per[2])
  })
  output$g <- renderPlotly({
    d <- dat(); cor <- ifelse(d$year %in% 2020:2021, "#c0392b", col_ind[[input$ind]])
    plot_ly(x = d$year, y = d$var, type = "bar", marker = list(color = cor),
            text = paste0(d$year, ": ", f(d$var), "%"), hoverinfo = "text") |>
      layout(xaxis = list(title = "", dtick = 1), yaxis = list(title = "Variação anual (%)"))
  })
  output$t <- renderDT({
    dat() |> transmute(Ano = year, `Taxa por 100 mil` = f(valor), `Variação anual (%)` = f(var)) |> dt_tab()
  })
})
