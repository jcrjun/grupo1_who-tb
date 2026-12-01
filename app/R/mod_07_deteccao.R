# ---- Aba 7: Detecção e mortalidade (detectar mais se associa a morrer menos?) ----
ys_det <- c("Mortalidade (por 100 mil)" = "e_mort_100k", "Incidência (por 100 mil)" = "e_inc_100k",
            "Razão de letalidade" = "cfr")
paises_op <- tb |> distinct(iso3, pais) |> filter(!is.na(iso3)) |> arrange(pais)
paises_ch <- setNames(paises_op$iso3, paises_op$pais)

mod_deteccao_ui <- function(id) {
  ns <- NS(id)
  aba("Países que detectam mais casos têm menor mortalidade?",
      inputs = tagList(
        selectInput(ns("ano"), "Ano", choices = anos[2]:anos[1], selected = 2023),
        selectInput(ns("y"), "Variável do eixo y", choices = ys_det),
        checkboxInput(ns("log"), "Escala logarítmica no eixo y", value = TRUE),
        checkboxGroupInput(ns("reg"), "Regiões", choices = ordem, selected = ordem),
        selectizeInput(ns("dest"), "Destacar países", choices = paises_ch, multiple = TRUE,
                       selected = c("BRA", "IND", "CHN"))),
      card_plot(ns, "g", "Taxa de detecção × variável escolhida (tamanho = população)", h = "480px"),
      layout_columns(col_widths = c(5, 7),
        card_tab(ns, "t_sp", "Correlação de Spearman (ano e filtros escolhidos)"),
        card_tab(ns, "t_m", "Modelo misto, todos os anos (log da mortalidade)")),
      leitura = "Associação ecológica entre estimativas, não causalidade: a taxa de detecção é uma razão entre notificados e estimados, então erros na estimativa da incidência afetam os dois lados. Países com detecção acima de 100% são mantidos como fornecidos pela OMS.")
}

mod_deteccao_server <- function(id) moduleServer(id, function(input, output, session) {
  d <- reactive({
    req(input$reg)
    tb |> filter(year == as.integer(input$ano), regiao %in% input$reg, !is.na(c_cdr),
                 !is.na(.data[[input$y]]), !is.na(e_pop_num)) |>
      mutate(y = .data[[input$y]], regiao = factor(regiao, levels = ordem)) |>
      filter(if (input$log) y > 0 else TRUE)
  })

  output$g <- renderPlotly({
    dd <- d(); req(nrow(dd) > 3)
    p <- plot_ly() |>
      add_markers(data = dd, x = ~c_cdr, y = ~y, color = ~regiao, colors = cols_de(dd$regiao),
                  size = ~e_pop_num, sizes = c(6, 50), marker = list(opacity = 0.65),
                  text = ~paste0(pais, "<br>Detecção: ", f(c_cdr, 1), "%<br>", f(y, 3)), hoverinfo = "text")
    # suavização loess (em log, se escolhido)
    ok <- tryCatch({
      df <- data.frame(x = dd$c_cdr, yy = if (input$log) log(dd$y) else dd$y)
      m  <- loess(yy ~ x, data = df)
      xs <- seq(min(df$x), max(df$x), length.out = 100)
      pr <- predict(m, newdata = data.frame(x = xs))
      data.frame(x = xs, y = if (input$log) exp(pr) else pr)
    }, error = function(e) NULL)
    if (!is.null(ok))
      p <- add_lines(p, data = ok, x = ~x, y = ~y, inherit = FALSE, name = "Tendência (loess)",
                     line = list(color = "black", width = 2), hoverinfo = "none")
    dst <- dd |> filter(iso3 %in% input$dest)
    if (nrow(dst) > 0)
      p <- add_text(p, data = dst, x = ~c_cdr, y = ~y, text = ~pais, inherit = FALSE,
                    textposition = "top center", showlegend = FALSE, hoverinfo = "none")
    layout(p, xaxis = list(title = "Taxa de detecção (%)"),
           yaxis = list(title = names(ys_det)[ys_det == input$y], type = if (input$log) "log" else "linear"),
           legend = list(orientation = "h", y = -0.2))
  })

  output$t_sp <- renderDT({
    dd <- d(); req(nrow(dd) > 3)
    ct <- suppressWarnings(cor.test(dd$c_cdr, dd$y, method = "spearman", exact = FALSE))
    tibble(Par = paste("Detecção ×", names(ys_det)[ys_det == input$y]), n = nrow(dd),
           `ρ de Spearman` = f(unname(ct$estimate), 3), `Valor-p` = fp(ct$p.value)) |> dt_tab()
  })
  output$t_m <- renderDT(dt_tab(tab_m1))
})
