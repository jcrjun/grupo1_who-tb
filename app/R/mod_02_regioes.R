# ---- Aba 2: Regiões no tempo (como cada região evoluiu?) ----
mod_regioes_ui <- function(id) {
  ns <- NS(id)
  aba("Como cada região da OMS evoluiu?",
      inputs = tagList(
        checkboxGroupInput(ns("reg"), "Regiões", choices = ordem, selected = ordem),
        radioButtons(ns("ind"), "Indicador", c("Incidência" = "inc", "Mortalidade" = "mort"), inline = TRUE),
        radioButtons(ns("esc"), "Escala do eixo y", c("Linear" = "lin", "Logarítmica" = "log"), inline = TRUE),
        checkboxInput(ns("mundo"), "Mostrar o mundo", value = TRUE)),
      card_plot(ns, "g", "Taxas por 100 mil habitantes, 2000–2023"),
      card_tab(ns, "t", "Taxas por região em anos selecionados"),
      leitura = "África e Sudeste Asiático concentram as maiores taxas. A escala logarítmica facilita comparar regiões de níveis muito diferentes.")
}

mod_regioes_server <- function(id) moduleServer(id, function(input, output, session) {
  dat <- reactive({
    req(input$reg)
    g <- c(input$reg, if (input$mundo) "Mundo")
    serie |> filter(regiao %in% g) |> mutate(valor = .data[[input$ind]])
  })
  output$g <- renderPlotly(plot_linhas(dat(), ylab = ind_lab[[input$ind]], log = input$esc == "log"))
  output$t <- renderDT({
    dat() |> filter(year %in% c(2000, 2010, 2019, 2020, 2021, 2023)) |>
      transmute(`Região` = regiao, year, valor = f(valor)) |>
      pivot_wider(names_from = year, values_from = valor) |> dt_tab()
  })
})
