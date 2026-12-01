# ---- Aba 1: Panorama global (como está a TB no mundo?) ----
ind_glob <- c("Incidência (por 100 mil)" = "inc", "Mortalidade (por 100 mil)" = "mort",
              "Casos estimados" = "e_inc_num", "Mortes estimadas" = "e_mort_num")

mod_panorama_ui <- function(id) {
  ns <- NS(id)
  aba("Como está a tuberculose no mundo?",
      inputs = tagList(
        selectInput(ns("ind"), "Indicador", choices = ind_glob, selected = "inc"),
        sliderInput(ns("anos"), "Período", min = anos[1], max = anos[2], value = anos, sep = "")),
      uiOutput(ns("cards")),
      card_plot(ns, "g", "Evolução global (faixa cinza: 2020–2021, pandemia de COVID-19)"),
      card_tab(ns, "t", "Valores globais por ano"),
      leitura = "A mortalidade caiu muito mais que a incidência; em números absolutos os casos pouco mudaram porque a população cresceu. Valores globais são somas de todos os países.")
}

mod_panorama_server <- function(id) moduleServer(id, function(input, output, session) {
  dat <- reactive(global |> filter(year >= input$anos[1], year <= input$anos[2]))

  output$cards <- renderUI({
    g0 <- global |> filter(year == 2000); g1 <- global |> filter(year == 2023)
    layout_columns(col_widths = c(4, 4, 4),
      value_box("Incidência em 2023", paste0(f(g1$inc), " por 100 mil"),
                paste0(f((g1$inc / g0$inc - 1) * 100, 1), "% desde 2000"), theme = "primary"),
      value_box("Mortalidade em 2023", paste0(f(g1$mort), " por 100 mil"),
                paste0(f((g1$mort / g0$mort - 1) * 100, 1), "% desde 2000"), theme = "danger"),
      value_box("Mortes ligadas ao HIV em 2023", paste0(f(g1$prop_hiv, 1), "%"),
                paste0("em 2000: ", f(g0$prop_hiv, 1), "%"), theme = "secondary"))
  })

  output$g <- renderPlotly({
    d <- dat(); v <- input$ind; cor <- col_ind[[v]]
    plot_ly(x = d$year, y = d[[v]], type = "scatter", mode = "lines+markers",
            line = list(color = cor, width = 2.5), marker = list(color = cor, size = 6),
            text = paste0(d$year, ": ", f(d[[v]], ifelse(v %in% c("inc", "mort"), 2, 0))),
            hoverinfo = "text") |>
      layout(shapes = list(faixa), xaxis = list(title = ""), yaxis = list(title = ind_lab[[v]]))
  })

  output$t <- renderDT({
    d <- dat() |> transmute(Ano = year,
      `Casos (milhões)` = f(e_inc_num / 1e6), `Incidência (por 100 mil)` = f(inc),
      `Mortes (mil)` = f(e_mort_num / 1e3, 0), `Mortalidade (por 100 mil)` = f(mort),
      `Mortes com HIV (%)` = f(prop_hiv))
    dt_tab(d)
  })
})
