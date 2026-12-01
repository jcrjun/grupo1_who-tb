# ---- Aba 3: Tendências (qual o ritmo médio de queda?) ----
mod_tendencias_ui <- function(id) {
  ns <- NS(id)
  aba("Qual é o ritmo médio de variação anual em cada região?",
      inputs = tagList(
        radioButtons(ns("ind"), "Indicador",
                     c("Incidência e mortalidade" = "ambos", "Incidência" = "inc", "Mortalidade" = "mort")),
        sliderInput(ns("per"), "Período da regressão", min = anos[1], max = anos[2],
                    value = anos, sep = "", step = 1),
        checkboxGroupInput(ns("reg"), "Regiões", choices = c(ordem, "Mundo"), selected = c(ordem, "Mundo"))),
      card_plot(ns, "g", "Variação média anual (%) com IC 95% (regressão log-linear)"),
      card_tab(ns, "t", "Estimativas por região"),
      leitura = "Valores negativos indicam queda anual média. A regressão é refeita com o período escolhido; períodos que incluem 2020–2021 embutem o efeito da pandemia.")
}

mod_tendencias_server <- function(id) moduleServer(id, function(input, output, session) {
  dat <- reactive({
    req(input$reg, input$per[2] - input$per[1] >= 2)
    inds <- if (input$ind == "ambos") c("inc", "mort") else input$ind
    map_dfr(inds, \(v) tendencia(serie |> filter(regiao %in% input$reg), v, input$per[1], input$per[2]) |>
              mutate(ind = ifelse(v == "inc", "Incidência", "Mortalidade")))
  })
  output$g <- renderPlotly({
    d <- dat() |> mutate(regiao = factor(regiao, levels = rev(c(ordem, "Mundo"))))
    p <- plot_ly()
    for (i in unique(d$ind)) {
      di <- d |> filter(ind == i); cor <- if (i == "Incidência") "cornflowerblue" else "tomato"
      p <- add_trace(p, x = di$pct, y = di$regiao, type = "scatter", mode = "markers", name = i,
                     marker = list(color = cor, size = 9),
                     error_x = list(type = "data", symmetric = FALSE, color = cor,
                                    array = di$hi - di$pct, arrayminus = di$pct - di$lo),
                     text = paste0(di$regiao, " - ", i, ": ", f(di$pct), "% [", f(di$lo), "; ", f(di$hi), "]"),
                     hoverinfo = "text")
    }
    layout(p, xaxis = list(title = "Variação média anual (%)", zeroline = TRUE),
           yaxis = list(title = ""), legend = list(orientation = "h", y = -0.2))
  })
  output$t <- renderDT({
    dat() |> transmute(`Região` = regiao, Indicador = ind, `Variação anual (%)` = f(pct),
                       `IC 95%` = paste0("[", f(lo), "; ", f(hi), "]"), `Valor-p` = fp(p)) |>
      arrange(Indicador, `Região`) |> dt_tab()
  })
})
