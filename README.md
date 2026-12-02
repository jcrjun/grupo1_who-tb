<h1 align="center">Evolução da carga global de tuberculose, 2000–2023: desigualdades regionais, mortalidade associada ao HIV e capacidade de detecção</h1>

<p align="center">
<img src="https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white" alt="R">
<img src="https://img.shields.io/badge/Quarto-39729E?logo=quarto&logoColor=white" alt="Quarto">
<img src="https://img.shields.io/badge/Shiny-1F65AC?logo=rstudioide&logoColor=white" alt="Shiny">
<img src="https://img.shields.io/badge/Plotly-3F4F75?logo=plotly&logoColor=white" alt="Plotly">
<img src="https://img.shields.io/badge/Dados-OMS%20%7C%20TidyTuesday-2C6E9B" alt="Dados">
<img src="https://img.shields.io/badge/UFPR-CE302-1E3A5F" alt="UFPR">
</p>

Trabalho final da disciplina **CE302 - Elementos de Programação para Estatística** (UFPR, 2º semestre de 2026), com um **relatório científico em Quarto** e um **aplicativo interativo em Shiny** sobre a carga de tuberculose da OMS, de 2000 a 2023.

**Docentes:** Deisy Morselli Gysi e Wagner Hugo Bonat.

## Discentes

- Amanda Cyntia Lima Fonseca Rodrigues
- Gustavo Spier Fagundes
- João Vitor Faria Cardoso
- José Carlos Rodrigues Junior

## Links

- **Aplicativo Shiny:** [Tuberculose no mundo (OMS, 2000–2023)](https://amandaa8888.shinyapps.io/who-tb/)
- **Relatório (HTML):** [Evolução da carga global de tuberculose, 2000–2023](https://jcrjun.github.io/grupo1_who-tb/)
- **Vídeo no YouTube:** [Apresentação do trabalho (CE302, grupo 1)](https://youtu.be/UbO3ovvhvmU)

## Banco de dados

**WHO TB Burden Data** (TidyTuesday, 11/11/2025), com estimativas de incidência, mortalidade, detecção de casos e população para 215 países e territórios, de 2000 a 2023.

- Fonte original: Organização Mundial da Saúde (Global TB Programme), distribuída pelo projeto TidyTuesday.
- Link para o banco de dados: [TidyTuesday, semana 45 de 2025](https://rfordatascience.github.io/tidytuesday/data/2025/2025-11-11/readme.html). (Acessado pela última vez em: 10/11/2026)

## Como reproduzir

1. Abra o projeto `grupo1_who-tb.Rproj` no RStudio.
2. Rode o arquivo `instalar_pacotes.R` (uma única vez em cada computador), antes de abrir qualquer outro arquivo. Ele também fixa o `ggplot2` na versão 3.5.2 (veja *Solução de problemas*).
3. **Relatório:** abra `relatorio/relatorio_tb_v12.qmd` e clique em **Render**. O relatório gera o `.html` e a pasta `figuras/`. Os arquivos da pasta `relatorio/` devem ficar juntos, sem mover nenhum deles.
4. **Aplicativo:** abra `app/app.R` e clique em **Run App**.

## Estrutura do repositório

| Caminho | Conteúdo |
|------------------------------------|------------------------------------|
| `instalar_pacotes.R` | Instala os pacotes necessários (rodar uma vez) |
| `relatorio/relatorio_tb_v12.qmd` | Texto do relatório em Quarto |
| `relatorio/relatorio_tb_v12.html` | Versão renderizada do relatório |
| `relatorio/analysis_tb_v12.R` | Script de análise usado pelo relatório |
| `relatorio/references.bib`, `apa.csl` | Referências e estilo de citação (APA) |
| `relatorio/who_tb_data.csv` | Banco de dados do relatório |
| `relatorio/figuras/` | Figuras geradas pela análise |
| `app/app.R` | Arquivo principal do aplicativo Shiny |
| `app/R/` | Funções compartilhadas (`00_utils.R`) e uma aba por arquivo (`mod_01` a `mod_10`) |
| `app/data/who_tb_data.csv` | Banco de dados do app |

## Solução de problemas

- **O relatório não renderiza e o erro cita `ggplot2`, `S7` ou `ggplotly`:** o computador está com a série 4.x do `ggplot2`, que não é compatível com este trabalho. Reinicie o R (menu *Session > Restart R*), **sem abrir nenhum arquivo**, rode `instalar_pacotes.R` de novo e confira com `packageVersion("ggplot2")` se a versão é a 3.5.2.
- **Aparece "o pacote `ggplot2` está em uso e não será instalado":** reinicie o R e rode o `instalar_pacotes.R` antes de qualquer outra coisa.
- **O relatório não acha o banco de dados ou o script:** os arquivos da pasta `relatorio/` precisam ficar juntos, sem mover nenhum deles.

## Declaração de uso de IA

Ferramentas de IA generativa (Claude, da Anthropic) foram usadas como apoio para tirar dúvidas sobre pacotes do R, Git e GitHub, organizar o código e o repositório, montar o script de instalação dos pacotes, sugerir formatos de tabelas e figuras, estruturar o README e corrigir gramática e ortografia do texto. As análises, a escrita do texto, a interpretação e a revisão final são de responsabilidade dos autores, que também tomaram todas as decisões e escolhas do trabalho. A declaração também consta no relatório, no botão "Sobre" do aplicativo e no vídeo de apresentação.

## Observação sobre autoria dos commits

Os commits da Parte 2 (abas 2 a 4 do aplicativo), de João Vitor, aparecem no histórico do GitHub com o nome de outro usuário, `GustavoFC10`, que é a conta do irmão dele. João Vitor fez esses commits em um computador em que essa conta estava conectada ao Git. A autoria do trabalho é de João Vitor.
