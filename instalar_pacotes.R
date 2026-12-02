# Rodar UMA vez em cada computador (botão "Source"), ANTES de abrir qualquer outro arquivo.
# Instala os pacotes usados pelo relatório e pelo app. Pode demorar vários minutos.
pacotes <- c("tidyverse", "plotly", "maps", "countrycode", "broom", "nlme",
             "scales", "RColorBrewer", "knitr", "rmarkdown",
             "shiny", "bslib", "DT", "rsconnect", "remotes")

install.packages(pacotes)

# O relatório foi feito com o ggplot2 3.5.x; a série 4.x quebra alguns gráficos.
if (packageVersion("ggplot2") >= "4.0.0") {
  remotes::install_version("ggplot2", version = "3.5.2", upgrade = "never")
  message("ggplot2 3.5.2 instalado. Reinicie o R (Ctrl+Shift+F10) antes de rodar o relatório ou o app.")
}
