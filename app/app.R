# Carga global de tuberculose (OMS, 2000-2023) - aplicativo Shiny
# CE302 - Trabalho final | dados: TidyTuesday 2025-11-11 (OMS)
# Pacotes, dados e funções compartilhadas: R/00_utils.R; uma aba por módulo em R/mod_*.R

texto_sobre <- tagList(
  h5("Dados e métodos"),
  p("Estimativas de carga de tuberculose da OMS (Global TB Programme) para 215 países e territórios, ",
    "2000–2023, distribuídas pelo projeto TidyTuesday (11/11/2025). Incidência e mortalidade são ",
    "estimativas modeladas pela OMS, não contagens observadas. Taxas globais e regionais são calculadas ",
    "a partir das somas de casos e população (nunca pela média das taxas dos países)."),
  p("Métodos: regressão log-linear (variação % anual com IC 95%), Kruskal-Wallis com ε², teste de Dunn ",
    "com correção de Holm, correlação de Spearman e modelo misto com intercepto aleatório por país ",
    "(nlme). Associações são ecológicas e não indicam causalidade. A taxa de detecção pode passar de 100%."),
  p("O aplicativo reproduz as análises do relatório científico que o acompanha."),
  h5("Declaração de uso de IA"),
  p("Ferramentas de IA generativa (Claude, da Anthropic) foram usadas como apoio para tirar dúvidas sobre ",
    "pacotes do R, Git e GitHub, organizar o código e o repositório, montar o script de instalação dos ",
    "pacotes, sugerir formatos de tabelas e figuras e corrigir gramática e ortografia do texto. As análises, ",
    "a escrita do texto, a interpretação e a revisão final são de responsabilidade dos autores, que também ",
    "tomaram todas as decisões e escolhas do trabalho."),
  h5("Autores"),
  p("Amanda Cyntia Lima Fonseca Rodrigues, João Vitor Faria Cardoso, José Carlos Rodrigues Junior e ",
    "Gustavo Spier Fagundes. Docentes: Deisy Morselli Gysi e Wagner Hugo Bonat."))

ui <- page_navbar(
  title = "Tuberculose no mundo (OMS, 2000–2023)",
  id = "nav", fillable = FALSE, window_title = "TB OMS",
  theme = bs_theme(version = 5, bootswatch = "yeti", primary = "#2C6E9B"),
  nav_panel("1. Panorama",            mod_panorama_ui("p1")),
  nav_panel("2. Regiões no tempo",    mod_regioes_ui("p2")),
  nav_panel("3. Tendências",          mod_tendencias_ui("p3")),
  nav_panel("4. Pandemia",            mod_pandemia_ui("p4")),
  nav_panel("5. Comparação",          mod_comparacao_ui("p5")),
  nav_panel("6. TB e HIV",            mod_hiv_ui("p6")),
  nav_panel("7. Detecção",            mod_deteccao_ui("p7")),
  nav_panel("8. Mapa",                mod_mapa_ui("p8")),
  nav_panel("9. Rankings",            mod_rankings_ui("p9")),
  nav_panel("10. Perfil do país",     mod_pais_ui("p10")),
  nav_spacer(),
  nav_item(actionLink("sobre", "Sobre")),
  footer = div(class = "text-center text-muted small p-3", fonte))

server <- function(input, output, session) {
  mod_panorama_server("p1");   mod_regioes_server("p2");  mod_tendencias_server("p3")
  mod_pandemia_server("p4");   mod_comparacao_server("p5"); mod_hiv_server("p6")
  mod_deteccao_server("p7");   mod_mapa_server("p8");     mod_rankings_server("p9")
  mod_pais_server("p10")
  observeEvent(input$sobre, showModal(modalDialog(texto_sobre, title = "Sobre o aplicativo",
                                                  easyClose = TRUE, footer = modalButton("Fechar"))))
}

shinyApp(ui, server)
