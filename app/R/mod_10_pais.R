# ---- Aba 10: Perfil do país (país frente à região e ao mundo) ----
inds_pais <- c("Incidência (por 100 mil)" = "inc", "Mortalidade (por 100 mil)" = "mort",
               "Taxa de detecção (%)" = "cdr", "Mortes por TB associadas ao HIV (%)" = "prop_hiv")
col_pais <- c(inc = "e_inc_100k", mort = "e_mort_100k", cdr = "c_cdr", prop_hiv = "prop_hiv")

mod_pais_ui <- function(id) {
  ns <- NS(id)
  aba("Como está um país frente à sua região e ao mundo?",
      inputs = tagList(
        selectInput(ns("pais"), "País", choices = paises_ch, selected = "BRA"),
        selectInput(ns("ind"), "Indicador", choices = inds_pais),
        checkboxGroupInput(ns("comp"), "Comparar com",
                           c("Região do país" = "reg", "Mundo" = "mun", "Outro país" = "out"),
                           selected = c("reg", "mun")),
        conditionalPanel(sprintf("input['%s'] && input['%s'].indexOf('out') > -1", ns("comp"), ns("comp")),
                         selectInput(ns("pais2"), "Outro país", choices = paises_ch, selected = "IND"))),
      uiOutput(ns("msg")),
      card_plot(ns, "g", "País × região × mundo"),
      card_tab(ns, "t", "Valores em anos selecionados"),
      leitura = "Para a taxa de detecção, região e mundo são médias ponderadas pela incidência dos países. Valores de países pequenos podem oscilar bastante entre anos.")
}

mod_pais_server <- function(id) moduleServer(id, function(input, output, session) {
  serie_pais <- function(iso, ind) {
    x <- tb |> filter(iso3 == iso)
    tibble(serie = x$pais[1], year = x$year, valor = x[[col_pais[[ind]]]])
  }
  dat <- reactive({
    req(input$pais)
    iso <- input$pais; ind <- input$ind
    rg  <- tb$regiao[tb$iso3 == iso][1]
    out <- serie_pais(iso, ind)
    if ("reg" %in% input$comp)
      out <- bind_rows(out, serie |> filter(regiao == rg) |>
                         transmute(serie = paste("Região:", rg), year, valor = .data[[ind]]))
    if ("mun" %in% input$comp)
      out <- bind_rows(out, serie |> filter(regiao == "Mundo") |> transmute(serie = "Mundo", year, valor = .data[[ind]]))
    if ("out" %in% input$comp && !is.null(input$pais2))
      out <- bind_rows(out, serie_pais(input$pais2, ind))
    out
  })

  output$msg <- renderUI({
    d <- dat(); alvo <- unique(d$serie)[1]
    ult <- d |> filter(year == max(year))
    v <- ult$valor[ult$serie == alvo]; ref <- ult |> filter(startsWith(serie, "Região:"))
    if (length(v) == 0 || is.na(v) || nrow(ref) == 0 || is.na(ref$valor)) return(NULL)
    dif <- (v / ref$valor - 1) * 100
    div(class = "alert alert-info py-2",
        paste0("Em ", max(d$year), ", ", alvo, " (", f(v), ") está ", f(abs(dif), 0), "% ",
               ifelse(dif >= 0, "acima", "abaixo"), " da média da região (", f(ref$valor), ")."))
  })

  output$g <- renderPlotly({
    d <- dat(); nomes <- unique(d$serie)
    cols <- setNames(c("#2C6E9B", "#1B9E77", "black", "#D95F02")[seq_along(nomes)], nomes)
    if ("Mundo" %in% nomes) cols[["Mundo"]] <- "black"
    plot_linhas(d |> mutate(regiao = serie), ylab = names(inds_pais)[inds_pais == input$ind], cols = cols)
  })

  output$t <- renderDT({
    dat() |> filter(year %in% c(2000, 2010, 2019, 2020, 2021, 2023)) |>
      mutate(valor = f(valor)) |> pivot_wider(names_from = year, values_from = valor) |>
      rename(Série = serie) |> dt_tab()
  })
})
