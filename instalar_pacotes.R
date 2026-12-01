# Rodar UMA vez em cada computador (botão "Source").
# Instala os pacotes usados pelo relatório e pelo app. Pode demorar vários minutos.
pacotes <- c("tidyverse", "plotly", "maps", "countrycode", "broom", "nlme",
             "scales", "RColorBrewer", "knitr", "rmarkdown",
             "shiny", "bslib", "DT", "rsconnect")

install.packages(pacotes)
