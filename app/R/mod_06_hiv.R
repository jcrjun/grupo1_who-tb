# ---- Aba 6: TB e HIV (quanto das mortes está ligado ao HIV?) ----
mets_hiv <- c("% das mortes por TB associadas ao HIV" = "prop_hiv",
              "Mortalidade por TB-HIV (por 100 mil)" = "hiv100k",
              "Mortes por TB-HIV (número)" = "e_mort_tbhiv_num")

mod_hiv_ui <- function(id) {
  ns <- NS(id)
  aba("Quanto das mortes por TB está ligado ao HIV?",
      inputs = tagList(
        checkboxGroupInput(ns("reg"), "Regiões", choices = ordem, selected = ordem),
        selectInput(ns("met"), "Métrica", choices = mets_hiv),
        sliderInput(ns("per"), "Período", min = anos[1], max = anos[2], value = anos, sep = ""),
        checkboxInput(ns("mundo"), "Mostrar o mundo", value = TRUE)),
      card_plot(ns, "g", "Mortes por TB associadas ao HIV"),
      card_tab(ns, "t", "Valores por ano e região"),
      leitura = "Na África a participação do HIV caiu, compatível com a expansão da terapia antirretroviral; em regiões de carga baixa o HIV pesa mais dentro de uma carga menor. Os dados não separam o efeito do controle do HIV, do tratamento da TB e dos métodos de estimativa.")
}

mod_hiv_server <- function(id) moduleServer(id, function(input, output, session) {
  dat <- reactive({
    req(input$reg)
    serie |> filter(regiao %in% c(input$reg, if (input$mundo) "Mundo"),
                    year >= input$per[1], year <= input$per[2]) |>
      mutate(valor = .data[[input$met]])
  })
  output$g <- renderPlotly(plot_linhas(dat(), ylab = ind_lab[[input$met]]))
  output$t <- renderDT({
    dig <- if (input$met == "e_mort_tbhiv_num") 0 else 2
    dat() |> transmute(Ano = year, regiao, valor = f(valor, dig)) |>
      pivot_wider(names_from = regiao, values_from = valor) |> arrange(desc(Ano)) |> dt_tab()
  })
})
