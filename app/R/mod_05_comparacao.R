# ---- Aba 5: Comparação entre regiões (as regiões diferem de fato?) ----
vars_cmp <- c("Incidência (por 100 mil)" = "e_inc_100k", "Mortalidade (por 100 mil)" = "e_mort_100k",
              "Taxa de detecção (%)" = "c_cdr")

mod_comparacao_ui <- function(id) {
  ns <- NS(id)
  aba("As regiões diferem de fato?",
      inputs = tagList(
        selectInput(ns("ano"), "Ano", choices = anos[2]:anos[1], selected = 2023),
        selectInput(ns("v"), "Variável", choices = vars_cmp),
        radioButtons(ns("alpha"), "Nível de significância", c("1%" = 0.01, "5%" = 0.05, "10%" = 0.10),
                     selected = 0.05, inline = TRUE),
        checkboxInput(ns("log"), "Escala logarítmica no boxplot", value = TRUE)),
      layout_columns(col_widths = c(6, 6),
        card_plot(ns, "box", "Distribuição por região (cada ponto é um país)"),
        card_plot(ns, "heat", "Teste de Dunn: valor-p ajustado (Holm)")),
      layout_columns(col_widths = c(5, 7),
        card_tab(ns, "t_kw", "Kruskal-Wallis"),
        card_tab(ns, "t_med", "Mediana [Q1–Q3] por região")),
      card_tab(ns, "t_dunn", "Comparações par a par (Dunn com correção de Holm)"),
      leitura = "Kruskal-Wallis testa se as distribuições diferem entre regiões; o teste de Dunn mostra quais pares diferem (células laranja = diferença significativa). ε² é o tamanho de efeito.")
}

mod_comparacao_server <- function(id) moduleServer(id, function(input, output, session) {
  d <- reactive({
    tb |> filter(year == as.integer(input$ano), !is.na(.data[[input$v]]), !is.na(regiao)) |>
      mutate(valor = .data[[input$v]], regiao = factor(regiao, levels = ordem))
  })
  dn <- reactive(dunn(d()$valor, as.character(d()$regiao)))

  output$box <- renderPlotly({
    dd <- d() |> filter(if (input$log) valor > 0 else TRUE)
    plot_ly(x = dd$regiao, y = dd$valor, color = dd$regiao, colors = cols_de(dd$regiao),
            type = "box", boxpoints = "all", jitter = 0.4, pointpos = 0,
            text = dd$pais, hoverinfo = "text+y") |>
      layout(showlegend = FALSE, xaxis = list(title = ""),
             yaxis = list(title = names(vars_cmp)[vars_cmp == input$v], type = if (input$log) "log" else "linear"))
  })

  output$heat <- renderPlotly({
    a  <- as.numeric(input$alpha); x <- dn()
    full <- bind_rows(x, x |> rename(grupo1 = grupo2, grupo2 = grupo1)) |>
      mutate(sig = as.numeric(p.adj < a), lab = fp(p.adj))
    ann <- map(seq_len(nrow(full)), \(i) list(x = full$grupo1[i], y = full$grupo2[i], text = full$lab[i],
                                              showarrow = FALSE, font = list(size = 10)))
    plot_ly(x = factor(full$grupo1, levels = ordem), y = factor(full$grupo2, levels = rev(ordem)),
            z = full$sig, type = "heatmap", showscale = FALSE,
            colorscale = list(c(0, "#f0f0f0"), c(1, "#f4a259")),
            text = paste0(full$grupo1, " × ", full$grupo2, "<br>p ajustado: ", full$lab), hoverinfo = "text") |>
      layout(annotations = ann, xaxis = list(title = "", tickangle = -30), yaxis = list(title = ""))
  })

  output$t_kw <- renderDT({
    dd <- d(); kw <- kruskal.test(dd$valor ~ dd$regiao); n <- nrow(dd)
    tibble(n = n, `H (χ²)` = f(kw$statistic), gl = kw$parameter, `Valor-p` = fp(kw$p.value),
           `ε²` = f(kw$statistic / (n - 1), 3)) |> dt_tab()
  })
  output$t_med <- renderDT({
    d() |> group_by(`Região` = regiao) |>
      summarise(n = n(), `Mediana [Q1–Q3]` = resumo(valor), .groups = "drop") |> dt_tab()
  })
  output$t_dunn <- renderDT({
    dn() |> transmute(`Comparação` = paste(grupo1, "×", grupo2), z = f(z),
                      `Valor-p ajustado (Holm)` = fp(p.adj),
                      Significativa = ifelse(p.adj < as.numeric(input$alpha), "Sim", "Não")) |>
      arrange(`Comparação`) |> dt_tab()
  })
})
