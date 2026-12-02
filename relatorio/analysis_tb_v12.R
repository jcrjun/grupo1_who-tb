# Carga global de tuberculose (OMS, 2000-2023)

# rodar em ordem cada bloco para gerar objetos reutilizáveis no .qmd

## pacotes e dados
library(tidyverse)   # readr, dplyr, tidyr, ggplot2, purrr, stringr
library(broom)       # tidy()
library(plotly)      # graficos interativos (ggplotly), igual a aula 5
library(countrycode) # converte nome do país em código iso3

## leitura do dataset
who_tb_data <- read_csv(if (file.exists("data/who_tb_data.csv")) "data/who_tb_data.csv" else "who_tb_data.csv")
View(who_tb_data)

## limpeza e checagens
tb <- who_tb_data |>
  mutate(
    iso2   = str_remove_all(iso2, "'"),   # Namíbia vem como 'NA' (com aspas)
    regiao = recode(g_whoregion,
                    "Africa" = "África", "Americas" = "Américas",
                    "Eastern Mediterranean" = "Mediterrâneo Oriental",
                    "Europe" = "Europa", "South-East Asia" = "Sudeste Asiático",
                    "Western Pacific" = "Pacífico Ocidental"))

colSums(is.na(tb))                              # NAs por variável
tb |> count(year) |> pull(n) |> range()         # painel desbalanceado?
tb |> summarise(across(c(e_inc_100k, e_mort_100k, c_cdr, cfr),
                       list(med = \(x) median(x, na.rm = TRUE),
                            iqr = \(x) IQR(x, na.rm = TRUE))))

## taxas agregadas a partir das somas (nunca média das taxas dos países)
agrega <- function(d) {
  d |>
    summarise(across(c(e_inc_num, e_mort_num, e_mort_tbhiv_num, e_pop_num),
                     \(x) sum(x, na.rm = TRUE)), .groups = "drop") |>
    mutate(inc      = e_inc_num  / e_pop_num * 1e5,
           mort     = e_mort_num / e_pop_num * 1e5,
           prop_hiv = e_mort_tbhiv_num / e_mort_num)
}
global <- tb |> group_by(year) |> agrega()
reg    <- tb |> group_by(regiao, year) |> agrega()

## tema e função de formatação usados em todo o script
fonte <- "Fonte: OMS (Global TB Programme), via TidyTuesday, 2025-11-11."
tema <- theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold", size = 14),     # estilo da aula 5
        plot.subtitle = element_text(face = "italic", color = "grey30"),
        plot.caption  = element_text(color = "grey40", hjust = 0),
        axis.title    = element_text(face = "bold"))
f <- function(x) format(round(x, 2), nsmall = 2, decimal.mark = ",")

## tabela 1 - características descritivas dos países em 2023, por região (a "tabela 1" do artigo)
d23   <- tb |> filter(year == 2023)
resumo <- function(x) paste0(f(median(x, na.rm = TRUE)), " [",
                             f(quantile(x, 0.25, na.rm = TRUE)), "–",
                             f(quantile(x, 0.75, na.rm = TRUE)), "]")
fp <- function(p) ifelse(p < 0.001, "<0,001", format(round(p, 3), decimal.mark = ","))
ordem_reg <- c("África", "Américas", "Mediterrâneo Oriental", "Europa",
               "Sudeste Asiático", "Pacífico Ocidental")

d_t1 <- d23 |> mutate(pop_mi = e_pop_num / 1e6)
vars_t1 <- c("População (milhões)"                 = "pop_mi",
             "Incidência (por 100 mil)"            = "e_inc_100k",
             "Mortalidade (por 100 mil)"           = "e_mort_100k",
             "Mortalidade com HIV (por 100 mil)"   = "e_mort_tbhiv_100k",
             "Taxa de detecção (%)"                = "c_cdr",
             "Razão de letalidade"                 = "cfr")

linha_n <- d_t1 |> count(regiao) |> pivot_wider(names_from = regiao, values_from = n) |>
  select(all_of(ordem_reg)) |> mutate(across(everything(), as.character)) |>
  mutate(`Característica` = "Países (n)", Total = as.character(nrow(d_t1)),
         `Valor-p` = "", .before = 1)

linhas_t1 <- imap_dfr(vars_t1, \(v, nome) {
  por_reg <- d_t1 |> group_by(regiao) |>
    summarise(valor = resumo(.data[[v]]), .groups = "drop") |>
    pivot_wider(names_from = regiao, values_from = valor) |>
    select(all_of(ordem_reg))
  tibble(`Característica` = nome, Total = resumo(d_t1[[v]])) |>
    bind_cols(por_reg) |>
    mutate(`Valor-p` = fp(kruskal.test(d_t1[[v]] ~ factor(d_t1$regiao))$p.value))
})

tab_desc <- bind_rows(linha_n, linhas_t1) |>
  select(`Característica`, Total, all_of(ordem_reg), `Valor-p`)

knitr::kable(tab_desc, align = "lcccccccc",
             caption = "Características dos países por região da OMS, 2023: mediana [Q1–Q3].")

## objetivo 1 - evolução global e regional
tab1 <- global |> filter(year %in% c(2000, 2010, 2020, 2023)) |>
  select(year, inc, mort, prop_hiv) |> mutate(across(-year, \(x) round(x, 2)))
tab1

 # evolução global

  # figura 1 (#best option#)

    # dados
dados_g1 <- global |>
  pivot_longer(c(inc, mort), names_to = "ind", values_to = "taxa") |>
  mutate(ind = recode(ind, inc = "Incidência", mort = "Mortalidade"))

    # pontos de destaque: primeiro e último ano
extremos <- dados_g1 |> filter(year %in% c(2000, 2023))

g1 <- ggplot(dados_g1, aes(year, taxa, color = ind, fill = ind)) +

    # faixa cinza em 2020-2021 (pandemia)
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
           fill = "grey85", alpha = 0.6) +
  geom_area(alpha = 0.15, color = NA) +
  geom_line(linewidth = 1.1) +
  geom_point(data = extremos, size = 3) +
  geom_text(data = extremos, aes(label = round(taxa, 1)),
            vjust = -1, size = 3.5, show.legend = FALSE) +
  scale_x_continuous(breaks = c(2000, 2005, 2010, 2015, 2020, 2023),
                     expand = expansion(add = c(0.5, 1))) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.15))) +
  scale_color_manual(values = c("Incidência" = "cornflowerblue",
                                "Mortalidade" = "tomato")) +
  scale_fill_manual(values = c("Incidência" = "cornflowerblue",
                               "Mortalidade" = "tomato")) +
  facet_wrap(~ind, scales = "free_y") +
  labs(x = "Ano", y = "Taxa por 100 mil hab.") +
  tema +
  theme(legend.position = "none",
        strip.text = element_text(face = "bold"),
        panel.grid.minor = element_blank())
g1 <- g1 + labs(title = "Incidência e mortalidade globais caíram desde 2000",
  subtitle = "Taxas por 100 mil hab., mundo; faixa cinza = 2020-2021 (pandemia de COVID-19)", caption = fonte)
g1

  # tabela 2 de apoio a figura 1: valores globais em anos selecionados (support)
tab_g1 <- global |>
  filter(year %in% c(2000, 2010, 2020, 2023)) |>
  transmute(Ano = year,
            `Casos (milhões)`        = f(e_inc_num / 1e6),
            `Incidência (por 100 mil)`   = f(inc),
            `Mortes (mil)`           = format(round(e_mort_num / 1e3),
                                              big.mark = ".", decimal.mark = ","),
            `Mortalidade (por 100 mil)`  = f(mort),
            `Mortes com HIV (%)`     = f(prop_hiv * 100))

knitr::kable(tab_g1, align = "cccccc",
             caption = "Estimativas globais de tuberculose em anos selecionados, 2000-2023.")

 # evolução por região

  # figura 2 (#best option#)

    # ordem das regiões na legenda: da maior para a menor incidência em 2023
ordem <- reg |> filter(year == 2023) |> arrange(desc(inc)) |> pull(regiao)

dados_g2 <- reg |>
  pivot_longer(c(inc, mort), names_to = "ind", values_to = "taxa") |>
  mutate(ind    = recode(ind, inc = "Incidência", mort = "Mortalidade"),
         regiao = factor(regiao, levels = ordem))

g2 <- ggplot(dados_g2, aes(year, taxa, color = regiao)) +

    # faixa cinza em 2020-2021 (pandemia)
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
           fill = "grey85", alpha = 0.6) +
  geom_line(linewidth = 1) +

    # ponto no último ano de cada região
  geom_point(data = filter(dados_g2, year == 2023), size = 2.5) +
  scale_x_continuous(breaks = c(2000, 2005, 2010, 2015, 2020, 2023),
                     expand = expansion(add = c(0.5, 1))) +
  scale_y_continuous(limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.05))) +
  scale_color_brewer(palette = "Dark2") +
  facet_wrap(~ind, scales = "free_y") +
  labs(x = "Ano", y = "Taxa por 100 mil hab.", color = "Região OMS") +
  tema +
  theme(legend.position = "top",
        strip.text = element_text(face = "bold"),
        panel.grid.minor = element_blank()) +
  guides(color = guide_legend(nrow = 1, override.aes = list(linewidth = 1.5)))
g2 <- g2 + labs(title = "A carga de TB segue desigual entre as regiões da OMS",
  subtitle = "Incidência e mortalidade por 100 mil hab., 2000-2023", caption = fonte)
g2

  # tabela 3 de apoio a figura 2: taxas por região em anos selecionados
tab_g2 <- dados_g2 |>
  filter(year %in% c(2000, 2010, 2019, 2023)) |>
  select(regiao, ind, year, taxa) |>          # só estas colunas (senão e_inc_num etc. viram colunas da tabela)
  mutate(taxa = f(taxa)) |>
  pivot_wider(names_from = year, values_from = taxa) |>
  arrange(ind, regiao) |>
  select(`Região` = regiao, Indicador = ind, everything())

knitr::kable(tab_g2, align = "llcccc",
             caption = "Incidência e mortalidade por 100 mil hab.,
             por região da OMS, em anos selecionados.")

## objetivo 2 - tendência temporal e ruptura 2020-21

 # (a) variação percentual 2000 -> 2023 por região
varpct <- reg |> filter(year %in% c(2000, 2023)) |>
  select(regiao, year, inc, mort) |>
  pivot_wider(names_from = year, values_from = c(inc, mort)) |>
  mutate(var_inc  = (inc_2023  / inc_2000  - 1) * 100,
         var_mort = (mort_2023 / mort_2000 - 1) * 100)
varpct

  # (a) tabela 4 da variação 2000 -> 2023 (best option)
tab_var <- varpct |>
  transmute(`Região` = regiao,
            `Incid. 2000` = inc_2000, `Incid. 2023` = inc_2023,
            `Var. incid. (%)` = var_inc,
            `Mort. 2000` = mort_2000, `Mort. 2023` = mort_2023,
            `Var. mort. (%)` = var_mort) |>
  arrange(`Var. mort. (%)`)

knitr::kable(tab_var, digits = 1,
             caption = "Incidência e mortalidade por 100 mil hab.,
             por região da OMS, 2000 e 2023.")

 # (b) variação anual média (% ao ano) via regressão log-linear
tend <- reg |>
  pivot_longer(c(inc, mort), names_to = "ind", values_to = "taxa") |>
  group_by(regiao, ind) |>
  group_modify(\(.x, .y) tidy(lm(log(taxa) ~ year, data = .x), conf.int = TRUE) |>
                 filter(term == "year")) |>
  mutate(across(c(estimate, conf.low, conf.high), \(b) (exp(b) - 1) * 100)) |>
  select(regiao, ind, pct_ano = estimate, conf.low, conf.high, p.value) |>
  ungroup()                              # desagrupa antes de mexer nas colunas
tend

    # nomes em português
tend$ind <- ifelse(tend$ind == "inc", "Incidência", "Mortalidade")

  # (b) figura 3 da tendência anual (#best option#)
    # ordem das regiões: maior queda da mortalidade no topo
ordem_tend <- tend |> filter(ind == "Mortalidade") |>
  arrange(desc(pct_ano)) |> pull(regiao)

dados_tend <- tend |> mutate(regiao = factor(regiao, levels = ordem_tend))

g_tend <- ggplot(dados_tend, aes(x = pct_ano, y = regiao, color = ind)) +
    # área sombreada = queda; linha tracejada no zero = sem variação
  annotate("rect", xmin = -Inf, xmax = 0, ymin = -Inf, ymax = Inf,
           fill = "grey93") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high),
                  position = position_dodge(width = 0.6),
                  size = 0.6, linewidth = 0.9) +
    # valor estimado ao lado de cada ponto
  geom_text(aes(label = paste0(f(pct_ano), "%")),
            position = position_dodge(width = 0.6),
            vjust = -1.1, size = 3.2, show.legend = FALSE) +
  scale_x_continuous(expand = expansion(mult = 0.1)) +
  scale_color_manual(values = c("Incidência" = "cornflowerblue",
                                "Mortalidade" = "tomato")) +
  labs(x = "Variação média anual (%)   [← queda | aumento →]",
       y = NULL, color = NULL) +
  tema +
  theme(legend.position = "bottom",
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank())
g_tend <- g_tend + labs(title = "Quedas anuais médias são mais lentas para a incidência que para a mortalidade",
  subtitle = "Variação média anual (%) com IC 95%, regressão log-linear, 2000-2023", caption = fonte)
g_tend

  # (b) tabela 5 de apoio a figura 3: tendência anual com IC 95%
tab_tend <- tend |>
  mutate(Indicador = ind,
         `Variação anual (%)` = f(pct_ano),
         `IC 95%` = paste0("[", f(conf.low), "; ", f(conf.high), "]"),
         `Valor-p` = ifelse(p.value < 0.001, "<0,001",
                            format(round(p.value, 3), decimal.mark = ","))) |>
  arrange(Indicador, pct_ano) |>
  select(`Região` = regiao, Indicador, `Variação anual (%)`, `IC 95%`, `Valor-p`)

knitr::kable(tab_tend, align = "llccc",
             caption = "Variação média anual (%) da incidência e
             da mortalidade por tuberculose,
             por região da OMS, 2000-2023.")

  # (c) ruptura 2020-2021: variação anual global (%), 2015-2023
rup <- global |> arrange(year) |>
  mutate(var_inc  = (inc  / lag(inc)  - 1) * 100,
         var_mort = (mort / lag(mort) - 1) * 100) |>
  filter(year >= 2015) |> select(year, var_inc, var_mort)
rup

rup_long <- rup |>
  pivot_longer(c(var_inc, var_mort), names_to = "ind", values_to = "var") |>
  mutate(ind = ifelse(ind == "var_inc", "Incidência", "Mortalidade"))

  # (c) figura 4 (#both options#)

    # rótulos de 2020 a 2023, com deslocamento manual (dx = lado, dy = altura)
rotulos <- rup_long |> filter(year >= 2020) |>
  mutate(dx = 0,
         dy = case_when(ind == "Incidência"  & year == 2020 ~ -0.9,   # abaixo
                        ind == "Mortalidade" & year == 2021 ~ -0.9,   # abaixo
                        ind == "Mortalidade" & year >= 2022 ~ -0.9,   # abaixo
                        TRUE ~ 0.9),                                  # acima
         dx = ifelse(ind == "Mortalidade" & year == 2021, 0.35, 0))   # 2021: desloca p/ direita

g3 <- ggplot(rup_long, aes(x = year, y = var, color = ind)) +

    # faixa cinza em 2020-2021 (pandemia)
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
           fill = "grey85", alpha = 0.6) +
  annotate("text", x = 2020.5, y = Inf, label = "Pandemia de COVID-19",
           vjust = 1.5, size = 3.5, fontface = "italic") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.8) +
    # rótulos em caixa branca, sem borda
  geom_label(data = rotulos,
             aes(x = year + dx, y = var + dy, label = paste0(f(var), "%")),
             fill = "white", label.size = 0, label.padding = unit(0.12, "lines"),
             size = 3.2, show.legend = FALSE) +
  scale_x_continuous(breaks = 2015:2023) +
  scale_y_continuous(expand = expansion(mult = c(0.12, 0.15))) +
  scale_color_manual(values = c("Incidência" = "cornflowerblue",
                                "Mortalidade" = "tomato")) +
  labs(x = "Ano", y = "Variação em relação ao ano anterior (%)", color = NULL) +
  tema +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank())
g3 <- g3 + labs(title = "Ruptura em 2020-2021 na trajetória global",
  subtitle = "Variação percentual anual global da incidência e da mortalidade, 2015-2023", caption = fonte)
g3

  # tabela 6 de apoio a figura 4: taxas e variação anual global, 2015-2023 (#both options#)
tab_rup <- global |> arrange(year) |>
  mutate(var_inc  = (inc  / lag(inc)  - 1) * 100,
         var_mort = (mort / lag(mort) - 1) * 100) |>
  filter(year >= 2015) |>
  transmute(Ano = year,
            `Incidência (por 100 mil)`  = f(inc),
            `Var. incidência (%)`       = f(var_inc),
            `Mortalidade (por 100 mil)` = f(mort),
            `Var. mortalidade (%)`      = f(var_mort))

knitr::kable(tab_rup, align = "ccccc",
             caption = "Incidência e mortalidade globais por tuberculose e variação anual (%), 2015-2023.")

## objetivo 3 - comparação entre regiões (2023)
d23  <- tb |> filter(year == 2023)
vars <- c("e_inc_100k", "e_mort_100k", "c_cdr")

 # (a) teste global: kruskal-wallis (taxas são assimétricas), com tamanho de efeito (epsilon²)
kw <- map_dfr(vars, \(v) {
  n <- sum(!is.na(d23[[v]]) & !is.na(d23$regiao))      # países com dado
  t <- tidy(kruskal.test(d23[[v]] ~ factor(d23$regiao)))
  tibble(variavel = v, n = n, chi2 = t$statistic, gl = t$parameter,
         p.value = t$p.value, epsilon2 = t$statistic / (n - 1))
})
kw

  # (a) tabela 7 de apoio: kruskal-wallis por variável (#best option#)
tab_kw <- kw |>
  mutate(Variável = recode(variavel,
                           e_inc_100k  = "Incidência (por 100 mil)",
                           e_mort_100k = "Mortalidade (por 100 mil)",
                           c_cdr       = "Taxa de detecção (%)"),
         `H (χ²)`  = f(chi2),
         `Valor-p` = ifelse(p.value < 0.001, "<0,001",
                            format(round(p.value, 3), decimal.mark = ",")),
         `ε²`      = f(epsilon2)) |>
  select(Variável, n, `H (χ²)`, gl, `Valor-p`, `ε²`)

knitr::kable(tab_kw, align = "lcccccc",
             caption = "Teste de Kruskal-Wallis para diferenças entre regiões da OMS, 2023.")

 # (b) comparações par a par: teste de dunn com correção de holm
   # (feito com R base)
dunn <- function(x, g) {
  d <- tibble(x = x, g = g) |> filter(!is.na(x), !is.na(g))
  N <- nrow(d)
  d$r <- rank(d$x)                                          # postos (empates = média)
  tc  <- sum(table(d$x)^3 - table(d$x)) / (12 * (N - 1))    # correção de empates
  sigma2 <- N * (N + 1) / 12 - tc
  res <- d |> group_by(g) |> summarise(n = n(), rm = mean(r), .groups = "drop")

  combn(nrow(res), 2, \(i) tibble(
    grupo1 = res$g[i[1]], grupo2 = res$g[i[2]],
    z = (res$rm[i[1]] - res$rm[i[2]]) /
        sqrt(sigma2 * (1 / res$n[i[1]] + 1 / res$n[i[2]]))),
    simplify = FALSE) |>
    bind_rows() |>
    mutate(p = 2 * pnorm(-abs(z)),                          # bilateral
           p.adj = p.adjust(p, method = "holm"))            # holm
}

dunn_res <- map(vars, \(v) dunn(d23[[v]], d23$regiao)) |> set_names(vars)
dunn_res$e_mort_100k

  # (b) tabelas 8, 9 e 10 de apoio: dunn par a par (#both options#)
    #(vai para o apêndice do relatório)
fp <- function(p) ifelse(p < 0.001, "<0,001", format(round(p, 3), decimal.mark = ","))

tab_dunn <- function(v, nome) {
  dunn_res[[v]] |>
    transmute(`Comparação` = paste(grupo1, "×", grupo2),
              z = f(z),
              `Valor-p ajustado (Holm)` = fp(p.adj)) |>
    arrange(`Comparação`) |>
    knitr::kable(align = "lcc",
                 caption = paste0("Teste de Dunn com correção de Holm: comparações par a par de ",
                                  nome, " entre regiões da OMS, 2023."))
}
tab_dunn("e_mort_100k", "mortalidade")
tab_dunn("e_inc_100k",  "incidência")
tab_dunn("c_cdr",       "taxa de detecção")

 # (c) resumo descritivo por região: mediana [q1-q3]
resumo <- function(x) paste0(f(median(x, na.rm = TRUE)), " [",
                             f(quantile(x, 0.25, na.rm = TRUE)), "–",
                             f(quantile(x, 0.75, na.rm = TRUE)), "]")

  # (c) tabela 11 de apoio: medianas por região (#best option#)
tab3 <- d23 |> group_by(regiao) |>
  summarise(n = n(),
            `Incidência`   = resumo(e_inc_100k),
            `Mortalidade`  = resumo(e_mort_100k),
            `Detecção (%)` = resumo(c_cdr),
            .groups = "drop") |>
  rename(`Região` = regiao)

knitr::kable(tab3, align = "lcccc",
             caption = "Mediana [Q1–Q3] das variáveis por região da OMS, 2023 (n = países).")

 # (d) figura 5a: boxplots com os países como pontos (#best option#)
    # ordem das regiões: pela mediana da incidência em 2023
ordem_reg <- d23 |> group_by(regiao) |>
  summarise(m = median(e_inc_100k, na.rm = TRUE)) |>
  arrange(m) |> pull(regiao)

    # mesmas cores da figura 2 ('ordem' vem do bloco da figura 2)
cores <- setNames(RColorBrewer::brewer.pal(6, "Dark2"), ordem)

dados_g4 <- d23 |>
  pivot_longer(all_of(vars), names_to = "var", values_to = "valor") |>
  mutate(var = factor(recode(var,
                             e_inc_100k  = "Incidência (por 100 mil)",
                             e_mort_100k = "Mortalidade (por 100 mil)",
                             c_cdr       = "Taxa de detecção (%)"),
                      levels = c("Incidência (por 100 mil)",
                                 "Mortalidade (por 100 mil)",
                                 "Taxa de detecção (%)")),
         regiao = factor(regiao, levels = ordem_reg))

g4 <- ggplot(dados_g4, aes(regiao, valor, fill = regiao)) +
  geom_boxplot(alpha = 0.5, outlier.shape = NA, width = 0.6) +   # outliers aparecem nos pontos
  geom_jitter(aes(color = regiao), width = 0.15, size = 1, alpha = 0.6) +
  coord_flip() +
  facet_wrap(~var, scales = "free_x") +
  scale_fill_manual(values = cores) +
  scale_color_manual(values = cores) +
  labs(x = NULL, y = NULL) +
  tema +
  theme(legend.position = "none",
        strip.text = element_text(face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank())
g4 <- g4 + labs(title = "Distribuição dos países dentro de cada região, 2023",
  subtitle = "Boxplot com cada país como ponto; regiões ordenadas pela mediana da incidência", caption = fonte)
g4

  # (d2) figura 5b: distribuição da incidência por região: violino + boxplot (#best option#)
    # justifica o uso de testes não paramétricos: distribuições assimétricas (escala log)
g_viol <- d23 |>
  filter(e_inc_100k > 0) |>
  mutate(regiao = factor(regiao, levels = ordem_reg)) |>
  ggplot(aes(regiao, e_inc_100k, fill = regiao, color = regiao)) +
  geom_violin(alpha = 0.4) +
  geom_boxplot(width = 0.1, fill = "white", outlier.color = "red") +
  coord_flip() +
  scale_y_log10(expand = expansion(mult = c(0.05, 0.12))) +   # folga à direita: evita cortar o último rótulo (1000)
  scale_fill_manual(values = cores) +
  scale_color_manual(values = cores) +
  labs(title = "Distribuição da incidência por região, 2023",
       subtitle = "Violino + boxplot; escala logarítmica (distribuições assimétricas)",
       x = NULL, y = "Incidência por 100 mil hab. (escala log)", caption = fonte) +
  tema + theme(legend.position = "none", panel.grid.minor = element_blank(),
               plot.margin = margin(10, 25, 10, 10))
g_viol

  # (d3) figura 5c: densidade da incidência por região (#both options#)
g_dens <- d23 |>
  filter(e_inc_100k > 0) |>
  ggplot(aes(e_inc_100k, color = regiao, fill = regiao)) +
  geom_density(alpha = 0.2) +
  scale_x_log10(expand = expansion(mult = c(0.05, 0.12))) +   # folga à direita: evita cortar o último rótulo (1000)
  scale_fill_manual(values = cores) +
  scale_color_manual(values = cores) +
  labs(title = "Densidade da incidência por região, 2023",
       x = "Incidência por 100 mil hab. (escala log)", y = "Densidade",
       fill = "Região OMS", color = "Região OMS", caption = fonte) +
  tema + theme(legend.position = "bottom", plot.margin = margin(10, 25, 10, 10))
g_dens

  # (e) figura 6: dunn par a par em mapa de calor (#both options#)
    #figura no texto, tabela no apêndice)
dunn_fig <- map_dfr(vars, \(v) dunn_res[[v]] |> mutate(var = v)) |>
  mutate(var = factor(recode(var,
                             e_inc_100k  = "Incidência (por 100 mil)",
                             e_mort_100k = "Mortalidade (por 100 mil)",
                             c_cdr       = "Taxa de detecção (%)"),
                      levels = c("Incidência (por 100 mil)",
                                 "Mortalidade (por 100 mil)",
                                 "Taxa de detecção (%)")))

    # matriz simétrica: cada par aparece nos dois lados
dunn_sim <- bind_rows(dunn_fig,
                      dunn_fig |> rename(grupo1 = grupo2, grupo2 = grupo1)) |>
  mutate(sig    = cut(p.adj, c(-Inf, 0.001, 0.01, 0.05, Inf),
                      labels = c("p < 0,001", "p < 0,01", "p < 0,05", "n.s.")),
         grupo1 = factor(grupo1, levels = ordem_reg),
         grupo2 = factor(grupo2, levels = ordem_reg))

g_dunn <- ggplot(dunn_sim, aes(grupo1, grupo2, fill = sig)) +
  geom_tile(color = "white", linewidth = 0.8) +
  facet_wrap(~var) +
  scale_fill_manual(values = c("p < 0,001" = "#08519c", "p < 0,01" = "#6baed6",
                               "p < 0,05"  = "#c6dbef", "n.s."     = "grey90")) +
  labs(x = NULL, y = NULL, fill = "Valor-p ajustado (Holm)") +
  tema +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text = element_text(face = "bold"),
        legend.position = "bottom",
        panel.grid = element_blank())
g_dunn <- g_dunn + labs(title = "Quais regiões diferem entre si?",
  subtitle = "Teste de Dunn com correção de Holm, 2023", caption = fonte)
g_dunn

## objetivo 4 - mortalidade associada ao hiv
tab4 <- reg |> filter(year %in% c(2000, 2010, 2023)) |>
  select(regiao, year, prop_hiv) |>
  mutate(prop_hiv = round(prop_hiv * 100, 1)) |>
  pivot_wider(names_from = year, values_from = prop_hiv, names_prefix = "pct_")
tab4

  # figura 7: % das mortes associadas ao hiv por região (#both options#)
    # dados: regiões com a mesma ordem/cores da figura 2 ('ordem' vem do bloco da figura 2)
dados_g5 <- reg |> mutate(regiao = factor(regiao, levels = ordem))

    # valor global em 2023, para o rótulo da linha de referência
mundo_2023 <- global |> filter(year == 2023) |> pull(prop_hiv)

g5 <- ggplot(dados_g5, aes(year, prop_hiv, color = regiao)) +
      # linha de referência: mundo
  geom_line(data = global, aes(year, prop_hiv), inherit.aes = FALSE,
            color = "black", linetype = "dashed", linewidth = 0.9) +
  annotate("text", x = 2023.4, y = mundo_2023, label = "Mundo",
           hjust = 0, size = 3.3, fontface = "italic") +
  geom_line(linewidth = 1) +
      # ponto no último ano de cada região
  geom_point(data = filter(dados_g5, year == 2023), size = 2.5) +
  scale_x_continuous(breaks = c(2000, 2005, 2010, 2015, 2020, 2023),
                     expand = expansion(add = c(0.5, 2))) +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.05))) +
  scale_color_brewer(palette = "Dark2") +
  labs(x = "Ano", y = "% das mortes por TB associadas ao HIV", color = "Região OMS") +
  tema +
  theme(legend.position = "top",
        panel.grid.minor = element_blank()) +
  guides(color = guide_legend(nrow = 1, override.aes = list(linewidth = 1.5)))
g5 <- g5 + labs(title = "Peso do HIV na mortalidade por TB varia muito entre regiões",
  subtitle = "% das mortes por TB associadas ao HIV, 2000-2023", caption = fonte)
g5

    # tabela 12 de apoio a figura 7: % de mortes associadas ao hiv (#both options#)
tab_hiv <- bind_rows(
  reg |> select(regiao, year, prop_hiv),
  global |> transmute(regiao = "Mundo", year, prop_hiv)) |>
  filter(year %in% c(2000, 2010, 2023)) |>
  mutate(prop_hiv = prop_hiv * 100) |>
  pivot_wider(names_from = year, values_from = prop_hiv, names_prefix = "p") |>
  arrange(regiao == "Mundo", desc(p2000)) |>          # mundo por último
  transmute(`Região` = regiao,
            `2000 (%)` = f(p2000), `2010 (%)` = f(p2010), `2023 (%)` = f(p2023),
            `Variação 2000-2023 (p.p.)` = f(p2023 - p2000))

knitr::kable(tab_hiv, align = "lcccc",
             caption = "Percentual das mortes por tuberculose associadas ao HIV,
             por região da OMS, 2000, 2010 e 2023.")

    # checagem 1: o total de mortes (e_mort_num) bate com hiv+ mais hiv-?
    # (diferença mediana por país-ano)
tb |> summarise(dif_mediana = median(abs(e_mort_num - (e_mort_exc_tbhiv_num + e_mort_tbhiv_num)),
                                     na.rm = TRUE))

# checagem 2: diferença percentual agregada por ano (guarda o maior valor e o ano)
dif_hiv <- tb |> group_by(year) |>
  summarise(dif_pct = abs(sum(e_mort_num, na.rm = TRUE) -
                            sum(e_mort_exc_tbhiv_num + e_mort_tbhiv_num, na.rm = TRUE)) /
              sum(e_mort_num, na.rm = TRUE) * 100)
max_dif_pct <- max(dif_hiv$dif_pct)
ano_max_dif <- dif_hiv$year[which.max(dif_hiv$dif_pct)]
max_dif_pct

## objetivo 5 - detecção, letalidade e carga (associações)
vs <- c("c_cdr", "cfr", "e_inc_100k", "e_mort_100k")

  # (a) spearman em 2023 (um registro por país, evita pseudo-replicação)
cor23 <- cor(d23[vs], method = "spearman", use = "pairwise.complete.obs") |> round(2)
cor23

testes <- tibble(par = c("c_cdr ~ e_mort_100k", "c_cdr ~ cfr", "c_cdr ~ e_inc_100k")) |>
  mutate(res = map(par, \(p) {
    v <- str_split(p, " ~ ")[[1]]
    tidy(cor.test(d23[[v[1]]], d23[[v[2]]], method = "spearman", exact = FALSE))
  })) |> unnest(res) |> select(par, rho = estimate, p.value)
testes

    # tabela 13 de apoio: spearman por par de variáveis, 2023 (#both options#)
tab_cor <- testes |>
  mutate(n = map_int(par, \(p) {
    v <- str_split(p, " ~ ")[[1]]
    sum(complete.cases(d23[[v[1]]], d23[[v[2]]]))     # países com os dois valores
  }),
  Par = recode(par,
               "c_cdr ~ e_mort_100k" = "Detecção × Mortalidade",
               "c_cdr ~ cfr"         = "Detecção × Letalidade",
               "c_cdr ~ e_inc_100k"  = "Detecção × Incidência"),
  `ρ de Spearman` = f(rho),
  `Valor-p` = ifelse(p.value < 0.001, "<0,001",
                     format(round(p.value, 3), decimal.mark = ","))) |>
  select(Par, n, `ρ de Spearman`, `Valor-p`)

knitr::kable(tab_cor, align = "lccc",
             caption = "Correlação de Spearman entre a taxa de detecção e
             indicadores de carga, 2023 (n = países).")

    # figura 8: detecção x mortalidade em 2023 (#both options#)
      # rótulo com o rho da relação detecção x mortalidade (vem de 'testes')
rho_m  <- testes |> filter(par == "c_cdr ~ e_mort_100k")
rotulo <- paste0("ρ de Spearman = ", f(rho_m$rho),
                 ifelse(rho_m$p.value < 0.001, " (p < 0,001)",
                        paste0(" (p = ", format(round(rho_m$p.value, 3), decimal.mark = ","), ")")))

      # países para destacar no gráfico
destaques <- c("Brazil", "India", "China", "Nigeria", "South Africa", "Indonesia")

g6 <- d23 |> filter(!is.na(c_cdr), e_mort_100k > 0) |>
  mutate(regiao = factor(regiao, levels = ordem)) |>      # mesma ordem/cores da figura 2
  ggplot(aes(c_cdr, e_mort_100k)) +
      # tendência geral (suavização) em preto
  geom_smooth(aes(group = 1), method = "loess", formula = y ~ x, color = "black",
              fill = "grey70", alpha = 0.25, linewidth = 0.8) +
      # um ponto por país, tamanho = população
  geom_point(aes(color = regiao, size = e_pop_num), alpha = 0.65) +
      # rótulos dos países de destaque
  geom_text(data = ~ filter(.x, country %in% destaques), aes(label = country),
            size = 3, vjust = -1.2, check_overlap = TRUE) +
      # rho de spearman: na área vazia à direita, perto dos pontos
  annotate("text", x = 108, y = 80, label = rotulo,
           hjust = 0, size = 3.5, fontface = "italic") +
  scale_y_log10() +
  scale_color_brewer(palette = "Dark2") +
  scale_size_area(max_size = 9, labels = scales::label_number(scale = 1e-6, suffix = " mi")) +
  labs(x = "Taxa de detecção (%)", y = "Mortalidade por 100 mil (escala log)",
       color = "Região OMS", size = "População") +
  tema +
  theme(legend.position = "bottom",
        legend.box = "horizontal",                  # as duas legendas lado a lado
        legend.box.just = "top",
        legend.spacing.x = unit(0.8, "cm"),
        panel.grid.minor = element_blank()) +
  guides(color = guide_legend(nrow = 1, order = 1, override.aes = list(size = 3)),
         size  = guide_legend(order = 2))
g6 <- g6 + labs(title = "Mais detecção, menos mortalidade (associação, não causalidade)",
  subtitle = "Países em 2023; correlação de Spearman", caption = fonte)
g6

  # (b) modelo misto (todos os anos; intercepto aleatório por país)
   # pacote nlme, lme4 deu conflito com o Matrix
dm <- tb |> filter(!is.na(c_cdr), e_mort_100k > 0)
m1 <- nlme::lme(log(e_mort_100k) ~ c_cdr + year, random = ~ 1 | country, data = dm)
summary(m1)
nlme::intervals(m1, which = "fixed")   # ic 95% (escala log)

    # números para o texto dinâmico do relatório
est   <- nlme::intervals(m1, which = "fixed")$fixed
pct1  <- (exp(est["c_cdr", ]) - 1) * 100        # % por +1 p.p. de detecção (lower, est., upper)
pct10 <- (exp(10 * est["c_cdr", ]) - 1) * 100   # % por +10 p.p.
vc    <- as.numeric(nlme::VarCorr(m1)[, "Variance"])
icc   <- vc[1] / sum(vc)                        # correlação intraclasse

  # tabela 14 de apoio: modelo misto, efeito na mortalidade (#best option#)
pv <- summary(m1)$tTable[, "p-value"]       # valores-p dos efeitos fixos

tab_m1 <- as.data.frame(est) |>
  tibble::rownames_to_column("termo") |>
  filter(termo != "(Intercept)") |>
  mutate(Variável = recode(termo, c_cdr = "Taxa de detecção (+1 p.p.)",
                           year  = "Ano (+1 ano)"),
         `Variação na mortalidade (%)` = f((exp(est.) - 1) * 100),
         `IC 95%` = paste0("[", f((exp(lower) - 1) * 100), "; ",
                           f((exp(upper) - 1) * 100), "]"),
         `Valor-p` = fp(pv[termo])) |>
  select(Variável, `Variação na mortalidade (%)`, `IC 95%`, `Valor-p`)

knitr::kable(tab_m1, align = "lccc",
             caption = paste0("Modelo misto para a mortalidade por TB (log),
                              com intercepto aleatório por país: ",
                              nrow(dm), " observações, ", n_distinct(dm$country),
                              " países; correlação intraclasse = ", f(icc), "."))

  # figura 9 (opcional): mortalidade esperada segundo a detecção (modelo misto, ano = 2023)
nd <- tibble(c_cdr = seq(quantile(dm$c_cdr, 0.01), quantile(dm$c_cdr, 0.99), length.out = 100),
             year  = 2023)
X  <- cbind(1, nd$c_cdr, nd$year)                       # (intercepto, c_cdr, year)
nd$fit <- as.vector(X %*% nlme::fixef(m1))
nd$se  <- sqrt(rowSums((X %*% vcov(m1)) * X))

g_m1 <- ggplot(nd, aes(c_cdr, exp(fit))) +
  geom_ribbon(aes(ymin = exp(fit - 1.96 * se), ymax = exp(fit + 1.96 * se)),
              fill = "cornflowerblue", alpha = 0.25) +
  geom_line(color = "cornflowerblue", linewidth = 1.1) +
  scale_y_log10() +
  labs(x = "Taxa de detecção (%)", y = "Mortalidade esperada por 100 mil (escala log)") +
  tema + theme(panel.grid.minor = element_blank())
g_m1 <- g_m1 + labs(title = "Mortalidade esperada segundo a detecção",
  subtitle = "Modelo misto com intercepto aleatório por país, ano = 2023", caption = fonte)
g_m1

## objetivo 6 - geografia e ranking de países
   # requer install.packages(c("maps", "countrycode")) uma vez
   # >> nao << usar library(maps): ele mascara o map() do purrr

  # (a) polígonos dos países + código iso3 (avisos de países não casados são normais)
mundo <- map_data("world") |>
  mutate(iso3 = suppressWarnings(countrycode(region, "country.name", "iso3c")))
    # checagem
d23 |> anti_join(mundo |> distinct(iso3), by = "iso3") |> select(country, iso3)

    # função: mapa de uma variável de um data frame com coluna iso3
    # (países sem dado ficam cinza; log = TRUE usa escala logarítmica)
mapa <- function(var, titulo, dados = d23, log = FALSE) {
  d <- mundo |> left_join(select(dados, iso3, all_of(var)), by = "iso3")
  ggplot(d, aes(long, lat, group = group, fill = .data[[var]])) +
    geom_polygon(color = "white", linewidth = 0.1) +
    coord_quickmap() +
    scale_fill_viridis_c(trans = ifelse(log, "log10", "identity"),
                         direction = -1, na.value = "grey85") +
    labs(fill = titulo, x = NULL, y = NULL) +
    tema +
    theme(legend.position = "bottom", legend.key.width = unit(1.5, "cm"),
          axis.text = element_blank(), panel.grid = element_blank())
}

    # figuras 10 a 13: mapas de 2023
g_mapa_inc  <- mapa("e_inc_100k", "Incidência por 100 mil hab.", log = TRUE)
g_mapa_mort <- mapa("e_mort_100k", "Mortalidade por 100 mil hab.", log = TRUE)
g_mapa_hiv  <- mapa("e_mort_tbhiv_100k", "Mortalidade TB-HIV por 100 mil hab.", log = TRUE)
g_mapa_cfr  <- mapa("cfr", "Letalidade (razão de letalidade)")
g_mapa_inc <- g_mapa_inc + labs(title = "Incidência de TB por país, 2023",
  subtitle = "Taxa por 100 mil hab. (escala log)", caption = fonte)
g_mapa_inc
g_mapa_mort <- g_mapa_mort + labs(title = "Mortalidade por TB por país, 2023",
  subtitle = "Taxa por 100 mil hab. (escala log)", caption = fonte)
g_mapa_mort
g_mapa_hiv <- g_mapa_hiv + labs(title = "Mortalidade por TB-HIV por país, 2023",
  subtitle = "Taxa por 100 mil hab. (escala log)", caption = fonte)
g_mapa_hiv
g_mapa_cfr <- g_mapa_cfr + labs(title = "Letalidade da TB por país, 2023",
  subtitle = "Razão de letalidade estimada pela OMS", caption = fonte)
g_mapa_cfr

    # figura 14: variação anual da incidência (2022 -> 2023) (#best option#)
var23 <- tb |> filter(year %in% c(2022, 2023)) |>
  select(iso3, year, e_inc_100k) |>
  pivot_wider(names_from = year, values_from = e_inc_100k, names_prefix = "y") |>
  mutate(var_inc = (y2023 / y2022 - 1) * 100)

g_mapa_var <- mundo |> left_join(select(var23, iso3, var_inc), by = "iso3") |>
  ggplot(aes(long, lat, group = group, fill = var_inc)) +
  geom_polygon(color = "white", linewidth = 0.1) +
  coord_quickmap() +
  # escala divergente: azul = queda, vermelho = aumento (limitada a +-20%)
  scale_fill_gradient2(low = "steelblue", mid = "white", high = "tomato",
                       limits = c(-20, 20), oob = scales::squish, na.value = "grey85") +
  labs(fill = "Variação anual (%)", x = NULL, y = NULL) +
  tema + theme(legend.position = "bottom", legend.key.width = unit(1.5, "cm"),
               axis.text = element_blank(), panel.grid = element_blank())
g_mapa_var <- g_mapa_var + labs(title = "Variação da incidência entre 2022 e 2023",
  subtitle = "Azul = queda; vermelho = aumento (limitado a ±20%)", caption = fonte)
g_mapa_var

  # tabela 15 de apoio a figura 14: maiores aumentos e quedas da incidência, 2022 -> 2023
    # (#both options#)
var_pais <- tb |> filter(year %in% c(2022, 2023)) |>
  select(country, regiao, year, e_inc_100k, e_inc_num) |>
  pivot_wider(names_from = year, values_from = c(e_inc_100k, e_inc_num)) |>
  filter(e_inc_num_2023 >= 1000) |>                       # evita variações instáveis de países pequenos
  mutate(var = (e_inc_100k_2023 / e_inc_100k_2022 - 1) * 100)

tab_var23 <- bind_rows(
  var_pais |> slice_max(var, n = 5) |> mutate(grupo = "Maiores aumentos"),
  var_pais |> slice_min(var, n = 5) |> mutate(grupo = "Maiores quedas")) |>
  transmute(Grupo = grupo, `País` = country, `Região` = regiao,
            `Incidência 2022` = f(e_inc_100k_2022), `Incidência 2023` = f(e_inc_100k_2023),
            `Variação (%)` = f(var))

knitr::kable(tab_var23, align = "lllccc",
             caption = "Países com maiores aumentos e quedas da incidência estimada
             de TB entre 2022 e 2023 (países com pelo menos 1.000 casos estimados).")

 # (b) ranking de países por incidência em 2023 (mundial e dentro da região)
ranking <- d23 |>
  mutate(rank_mundo = rank(-e_inc_100k, ties.method = "min")) |>
  group_by(regiao) |>
  mutate(rank_regiao = rank(-e_inc_100k, ties.method = "min")) |>
  ungroup()

    # posição do brasil
ranking |> filter(country == "Brazil") |>
  select(country, regiao, e_inc_100k, rank_mundo, rank_regiao)

  # figuras 15 e 16: países com maior incidência (taxa) e maior número de casos, 2023 (#both options#)
    # posição do brasil nos dois rankings (para as notas de rodapé)
br <- ranking |> filter(country == "Brazil")
rank_casos_br <- d23 |> mutate(r = rank(-e_inc_num, ties.method = "min")) |>
  filter(country == "Brazil") |> pull(r)

    # dados: 10 maiores taxas e 10 maiores números de casos
top_taxa  <- ranking |> slice_max(e_inc_100k, n = 10) |>
  transmute(country, regiao, valor = e_inc_100k)
top_casos <- ranking |> slice_max(e_inc_num, n = 10) |>
  transmute(country, regiao, valor = e_inc_num / 1e6)

    # função: gráfico de pirulito (haste + ponto), mesmas cores da figura 2 ('cores' vem dos boxplots)
pirulito <- function(dados, xlab, acc, nota) {
  dados <- dados |> mutate(country = reorder(country, valor))   # ordena do maior para o menor
  ggplot(dados, aes(valor, country, color = regiao)) +
    # haste do pirulito
    geom_segment(aes(x = 0, xend = valor, yend = country), linewidth = 1) +
    geom_point(size = 4) +
    geom_text(aes(label = scales::number(valor, accuracy = acc, decimal.mark = ",")),
              hjust = -0.5, size = 3.4, color = "grey20") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
    scale_color_manual(values = cores) +
    labs(x = xlab, y = NULL, color = "Região OMS", caption = nota) +
    tema +
    theme(legend.position = "bottom",
          axis.text.y = element_text(size = 10),
          panel.grid.major.y = element_blank(),
          panel.grid.minor = element_blank(),
          plot.caption = element_text(hjust = 0, face = "italic")) +
    guides(color = guide_legend(nrow = 1, override.aes = list(size = 4)))
}

  # figura 15: maiores taxas de incidência
g_top_taxa <- pirulito(top_taxa, "Incidência por 100 mil hab.", acc = 1,
                       nota = paste0("Brasil: ", br$rank_mundo, "º em incidência"))
g_top_taxa <- g_top_taxa + labs(title = "Países com maiores taxas de incidência, 2023",
  subtitle = "Top 10, por 100 mil hab.", caption = fonte)
g_top_taxa

  # figura 16: maiores números de casos estimados
g_top_casos <- pirulito(top_casos, "Casos estimados (milhões)", acc = 0.01,
                        nota = paste0("Brasil: ", rank_casos_br, "º em número de casos estimados"))
g_top_casos <- g_top_casos + labs(title = "Países com mais casos estimados, 2023",
  subtitle = "Top 10, em milhões de casos", caption = fonte)
g_top_casos

  # tabela 16 de apoio a figura 15: 10 países com maior incidência (#both options#)
top10 <- ranking |> arrange(rank_mundo) |> slice_head(n = 10) |>
  transmute(`Posição` = rank_mundo, `País` = country, `Região` = regiao,
            `Incidência (por 100 mil)`  = f(e_inc_100k),
            `Casos estimados`           = format(round(e_inc_num), big.mark = ".", decimal.mark = ","),
            `Mortalidade (por 100 mil)` = f(e_mort_100k))

knitr::kable(top10, align = "clllccc",
             caption = "Dez países com maior incidência estimada de TB por 100 mil hab., 2023.")

  # tabela 17 de apoio a figura 16 (g_top_casos): 10 países com maior número de casos (#both options#)
top10_casos <- ranking |>
  mutate(rank_casos = rank(-e_inc_num, ties.method = "min"),
         pct_mundo  = e_inc_num / sum(e_inc_num, na.rm = TRUE) * 100) |>
  arrange(rank_casos) |> slice_head(n = 10) |>
  transmute(`Posição` = rank_casos, `País` = country, `Região` = regiao,
            `Casos estimados`          = format(round(e_inc_num), big.mark = ".", decimal.mark = ","),
            `% dos casos mundiais`     = f(pct_mundo),
            `Incidência (por 100 mil)` = f(e_inc_100k))

knitr::kable(top10_casos, align = "clllccc",
             caption = "Dez países com maior número de casos estimados de TB, 2023,
             e sua participação no total mundial.")

 # (c) brasil x américas x mundo (incidência ao longo do tempo)
comp <- bind_rows(
  tb |> filter(country == "Brazil") |> transmute(year, local = "Brasil", inc = e_inc_100k),
  reg |> filter(regiao == "Américas") |> transmute(year, local = "Américas", inc),
  global |> transmute(year, local = "Mundo", inc))

  # figura 17: brasil x américas x mundo (#both options#)
comp <- comp |> mutate(local = factor(local, levels = c("Brasil", "Américas", "Mundo")))

    # cores: américas igual à figura 2 ('cores' vem do bloco dos boxplots)
cores_comp <- c("Brasil" = "black", "Américas" = unname(cores["Américas"]), "Mundo" = "grey50")

    # rótulos no último ano (ajuste vertical manual para não se sobreporem)
rotulos_comp <- comp |> filter(year == 2023) |>
  mutate(ajuste = c("Brasil" = 7, "Américas" = -7, "Mundo" = 0)[as.character(local)])

g_brasil <- ggplot(comp, aes(year, inc, color = local, linetype = local, linewidth = local)) +

    # faixa cinza em 2020-2021 (pandemia)
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
           fill = "grey85", alpha = 0.6) +
  geom_line() +
  geom_point(data = rotulos_comp, size = 2.5, show.legend = FALSE) +
  geom_text(data = rotulos_comp,
            aes(y = inc + ajuste, label = paste0(local, ": ", f(inc))),
            hjust = 0, nudge_x = 0.4, size = 3.3, show.legend = FALSE) +
  scale_x_continuous(breaks = c(2000, 2005, 2010, 2015, 2020, 2023),
                     expand = expansion(add = c(0.5, 7))) +    # espaço à direita para os rótulos
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  scale_color_manual(values = cores_comp) +
  scale_linetype_manual(values = c("Brasil" = "solid", "Américas" = "solid", "Mundo" = "dashed")) +
  scale_linewidth_manual(values = c("Brasil" = 1.4, "Américas" = 1, "Mundo" = 0.9)) +
  labs(x = "Ano", y = "Incidência por 100 mil hab.") +
  tema +
  theme(legend.position = "none",
        panel.grid.minor = element_blank())
g_brasil <- g_brasil + labs(title = "Brasil, Américas e mundo",
  subtitle = "Incidência por 100 mil hab., 2000-2023", caption = fonte)
g_brasil

  # tabela 18 de apoio a figura 17: incidência do brasil, américas e mundo (#both options#)
tab_brasil <- comp |>
  filter(year %in% c(2000, 2010, 2019, 2023)) |>
  pivot_wider(names_from = year, values_from = inc, names_prefix = "y") |>
  mutate(var_00_23 = (y2023 / y2000 - 1) * 100,
         var_19_23 = (y2023 / y2019 - 1) * 100) |>
  transmute(Local = local,
            `2000` = f(y2000), `2010` = f(y2010), `2019` = f(y2019), `2023` = f(y2023),
            `Var. 2000-2023 (%)` = f(var_00_23),
            `Var. 2019-2023 (%)` = f(var_19_23))

knitr::kable(tab_brasil, align = "lccccc",
             caption = "Incidência de tuberculose por 100 mil hab. no Brasil,
             nas Américas (inclui o Brasil) e no mundo, anos selecionados.")

####

## interatividade e animação (aula 5: plotly e gganimate)
 # estes objetos alimentam o app shiny (plotlyOutput) e o vídeo
  # versões interativas dos gráficos ggplot2: zoom, hover e seleção
g2_int      <- ggplotly(g2)
g5_int      <- ggplotly(g5)
g_brasil_int <- ggplotly(g_brasil)

  # mapa interativo (plotly, sem precisar do pacote sf)
d_mapa <- d23 |>
  filter(!is.na(iso3), !is.na(e_inc_100k), e_inc_100k > 0) |>   # log10(0) = -Inf quebra a escala de cores
  mutate(log_inc = log10(e_inc_100k),
         texto   = paste0(country, ": ", f(e_inc_100k), " por 100 mil")) |>
  as.data.frame()

mapa_int <- plot_ly(d_mapa, type = "choropleth", locations = ~iso3, z = ~log_inc,
                    text = ~texto, hoverinfo = "text",
                    colorscale = "Viridis", reversescale = TRUE,
                    colorbar = list(title = "log10 incid.")) |>
  layout(title = "Incidência de TB por país, 2023")
mapa_int

  # animação: detecção x mortalidade ao longo dos anos (bolha = população)
d_anim <- tb |>
  filter(!is.na(c_cdr), !is.na(e_mort_100k), e_mort_100k > 0, !is.na(e_pop_num)) |>
  mutate(regiao = factor(regiao, levels = names(cores))) |>
  as.data.frame()

anim_cdr <- plot_ly(d_anim, x = ~c_cdr, y = ~e_mort_100k, size = ~e_pop_num,
                    color = ~regiao, colors = unname(cores[levels(d_anim$regiao)]),
                    frame = ~year, text = ~country, hoverinfo = "text",
                    type = "scatter", mode = "markers", sizes = c(5, 60),
                    marker = list(sizemode = "area", opacity = 0.6)) |>
  layout(title = "Detecção x mortalidade por TB, 2000-2023",
         xaxis = list(title = "Taxa de detecção (%)"),
         yaxis = list(title = "Mortalidade por 100 mil (log)", type = "log"))
anim_cdr

## salvar figuras (como no pdf()/dev.off() da aula, mas com ggsave)
dir.create("figuras", showWarnings = FALSE)
salvar <- function(p, nome, w = 10, h = 6) ggsave(file.path("figuras",
                                                            paste0(nome, ".png")),
                                                  p, width = w, height = h, dpi = 300)
figs <- list(g1 = g1, g2 = g2, g_tend = g_tend, g3 = g3, g4 = g4, g_viol = g_viol, g_dens = g_dens,
             g_dunn = g_dunn, g5 = g5, g6 = g6, g_m1 = g_m1, g_mapa_inc = g_mapa_inc,
             g_mapa_mort = g_mapa_mort, g_mapa_hiv = g_mapa_hiv, g_mapa_cfr = g_mapa_cfr,
             g_mapa_var = g_mapa_var, g_top_taxa = g_top_taxa, g_top_casos = g_top_casos,
             g_brasil = g_brasil)
iwalk(figs, \(p, nome) salvar(p, nome))

####
