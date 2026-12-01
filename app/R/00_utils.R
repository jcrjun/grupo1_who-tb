# =============================================================================
# 00_utils.R - pacotes, dados e funções compartilhadas por todas as abas
# (o Shiny carrega automaticamente os arquivos da pasta R/ em ordem alfabética)
# =============================================================================
library(shiny)
library(bslib)
library(DT)
library(plotly)
library(dplyr)
library(tidyr)
library(tibble)
library(purrr)
library(stringr)
library(readr)

## ---- formatação -------------------------------------------------------------
f  <- function(x, d = 2) ifelse(is.na(x), "—",
        format(round(x, d), nsmall = d, decimal.mark = ",", big.mark = ".", trim = TRUE))
fp <- function(p) ifelse(is.na(p), "—",
        ifelse(p < 0.001, "<0,001", format(round(p, 3), decimal.mark = ",")))
fonte <- "Fonte: OMS (Global TB Programme), via TidyTuesday, 2025-11-11."

## ---- dados (lidos uma única vez) -------------------------------------------
tb <- read_csv("data/who_tb_data.csv", show_col_types = FALSE) |>
  mutate(
    iso2   = str_remove_all(iso2, "'"),      # Namíbia vem como 'NA' (com aspas)
    regiao = recode(g_whoregion,
                    "Africa" = "África", "Americas" = "Américas",
                    "Eastern Mediterranean" = "Mediterrâneo Oriental",
                    "Europe" = "Europa", "South-East Asia" = "Sudeste Asiático",
                    "Western Pacific" = "Pacífico Ocidental"),
    pais     = coalesce(countrycode::countrycode(iso3, "iso3c", "cldr.name.pt", warn = FALSE), country),
    prop_hiv = e_mort_tbhiv_num / e_mort_num * 100)

anos <- range(tb$year)

## taxas agregadas a partir das SOMAS (nunca média das taxas dos países)
agrega <- function(d) {
  d |> summarise(
    cdr = sum(c_cdr * e_inc_num, na.rm = TRUE) / sum(e_inc_num[!is.na(c_cdr)], na.rm = TRUE),
    e_inc_num = sum(e_inc_num, na.rm = TRUE), e_mort_num = sum(e_mort_num, na.rm = TRUE),
    e_mort_tbhiv_num = sum(e_mort_tbhiv_num, na.rm = TRUE), e_pop_num = sum(e_pop_num, na.rm = TRUE),
    .groups = "drop") |>
    mutate(inc = e_inc_num / e_pop_num * 1e5, mort = e_mort_num / e_pop_num * 1e5,
           hiv100k = e_mort_tbhiv_num / e_pop_num * 1e5,
           prop_hiv = e_mort_tbhiv_num / e_mort_num * 100)
}
global <- tb |> group_by(year) |> agrega() |> mutate(regiao = "Mundo")
reg    <- tb |> group_by(regiao, year) |> agrega()
serie  <- bind_rows(reg, global)           # regiões + "Mundo" no mesmo data frame

## regiões ordenadas pela incidência em 2023 (mesma ordem/cores do relatório)
ordem <- reg |> filter(year == 2023) |> arrange(desc(inc)) |> pull(regiao)
pal6  <- c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02")   # Dark2
cores <- c(setNames(pal6, ordem), Mundo = "black")
cols_de <- function(fac) unname(cores[levels(droplevels(fac))])    # cores na ordem dos níveis

## rótulos dos indicadores
ind_lab <- c(inc = "Incidência (por 100 mil)", mort = "Mortalidade (por 100 mil)",
             e_inc_num = "Casos estimados", e_mort_num = "Mortes estimadas",
             cdr = "Taxa de detecção (%)", prop_hiv = "Mortes por TB associadas ao HIV (%)",
             hiv100k = "Mortalidade por TB-HIV (por 100 mil)", e_mort_tbhiv_num = "Mortes por TB-HIV (número)")
col_ind <- c(inc = "cornflowerblue", e_inc_num = "cornflowerblue",
             mort = "tomato", e_mort_num = "tomato")

## ---- componentes visuais ----------------------------------------------------
# faixa cinza de 2020-2021 (pandemia de COVID-19)
faixa <- list(type = "rect", xref = "x", yref = "paper", x0 = 2019.5, x1 = 2021.5, y0 = 0, y1 = 1,
              fillcolor = "rgba(128,128,128,0.15)", line = list(width = 0), layer = "below")

# linhas por grupo (regiões, país...) com hover; "Mundo" tracejado
plot_linhas <- function(d, grupo = "regiao", ylab = "", log = FALSE, cols = cores) {
  p <- plot_ly()
  for (g in unique(as.character(d[[grupo]]))) {
    di  <- d[d[[grupo]] == g, ]
    cor <- if (g %in% names(cols)) cols[[g]] else "grey40"
    p <- add_trace(p, x = di$year, y = di$valor, type = "scatter", mode = "lines+markers", name = g,
                   line = list(color = cor, width = 2, dash = if (g == "Mundo") "dash" else "solid"),
                   marker = list(color = cor, size = 5),
                   text = paste0(g, ", ", di$year, ": ", f(di$valor)), hoverinfo = "text")
  }
  layout(p, shapes = list(faixa), xaxis = list(title = ""),
         yaxis = list(title = ylab, type = if (log) "log" else "linear"),
         legend = list(orientation = "h", y = -0.15))
}

# tabela DT padrão (busca, ordenação e download em CSV)
dt_tab <- function(df, ...) {
  datatable(df, rownames = FALSE, extensions = "Buttons", ...,
            options = list(dom = "Bfrtip", buttons = list("csv"), pageLength = 8, scrollX = TRUE,
                           language = list(search = "Buscar:", info = "_START_ a _END_ de _TOTAL_",
                                           emptyTable = "Sem dados",
                                           paginate = list(`next` = "Próxima", previous = "Anterior"))))
}

# layout padrão de uma aba: pergunta + seletores à esquerda, conteúdo à direita
aba <- function(pergunta, inputs, ..., leitura = NULL) {
  layout_sidebar(
    sidebar = sidebar(title = "Seletores desta aba", width = 310, inputs),
    h4(pergunta, class = "text-primary"),
    ...,
    if (!is.null(leitura)) p(leitura, class = "text-muted small mt-2"))
}
card_plot <- function(ns, id, titulo, h = "430px")
  card(card_header(titulo), full_screen = TRUE, plotlyOutput(ns(id), height = h))
card_tab  <- function(ns, id, titulo) card(card_header(titulo), DTOutput(ns(id)))

## ---- estatística ------------------------------------------------------------
# mediana [Q1-Q3]
resumo <- function(x) paste0(f(median(x, na.rm = TRUE)), " [", f(quantile(x, 0.25, na.rm = TRUE)),
                             "–", f(quantile(x, 0.75, na.rm = TRUE)), "]")

# teste de Dunn com correção de Holm (R base), igual ao do relatório
dunn <- function(x, g) {
  d <- tibble(x = x, g = g) |> filter(!is.na(x), !is.na(g))
  N <- nrow(d)
  d$r <- rank(d$x)                                          # postos (empates = média)
  tc  <- sum(table(d$x)^3 - table(d$x)) / (12 * (N - 1))    # correção de empates
  sigma2 <- N * (N + 1) / 12 - tc
  res <- d |> group_by(g) |> summarise(n = n(), rm = mean(r), .groups = "drop")
  combn(nrow(res), 2, \(i) tibble(
    grupo1 = res$g[i[1]], grupo2 = res$g[i[2]],
    z = (res$rm[i[1]] - res$rm[i[2]]) / sqrt(sigma2 * (1 / res$n[i[1]] + 1 / res$n[i[2]]))),
    simplify = FALSE) |>
    bind_rows() |>
    mutate(p = 2 * pnorm(-abs(z)), p.adj = p.adjust(p, method = "holm"))
}

# tendência log-linear por grupo: variação % média anual com IC 95%
tendencia <- function(d, v, y0, y1) {
  d |> filter(year >= y0, year <= y1, .data[[v]] > 0) |>
    group_by(regiao) |>
    group_modify(\(x, k) {
      x$y <- log(x[[v]])
      m   <- lm(y ~ year, data = x)
      ci  <- confint(m)["year", ]
      tibble(pct = (exp(coef(m)[["year"]]) - 1) * 100,
             lo = (exp(ci[[1]]) - 1) * 100, hi = (exp(ci[[2]]) - 1) * 100,
             p = summary(m)$coefficients["year", 4])
    }) |> ungroup()
}

## ---- modelo misto (todos os anos; ajustado uma vez) --------------------------
dm <- tb |> filter(!is.na(c_cdr), e_mort_100k > 0)
m1 <- nlme::lme(log(e_mort_100k) ~ c_cdr + year, random = ~ 1 | country, data = dm)
est <- nlme::intervals(m1, which = "fixed")$fixed
pv  <- summary(m1)$tTable[, "p-value"]
vc  <- as.numeric(nlme::VarCorr(m1)[, "Variance"])
icc <- vc[1] / sum(vc)
tab_m1 <- as.data.frame(est) |>
  rownames_to_column("termo") |> filter(termo != "(Intercept)") |>
  mutate(Variável = recode(termo, c_cdr = "Taxa de detecção (+1 p.p.)", year = "Ano (+1 ano)"),
         `Variação na mortalidade (%)` = f((exp(est.) - 1) * 100),
         `IC 95%` = paste0("[", f((exp(lower) - 1) * 100), "; ", f((exp(upper) - 1) * 100), "]"),
         `Valor-p` = fp(pv[termo])) |>
  select(Variável, `Variação na mortalidade (%)`, `IC 95%`, `Valor-p`)
