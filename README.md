# Análise da carga global de tuberculose (OMS)

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![Quarto](https://img.shields.io/badge/Quarto-39729E?logo=quarto&logoColor=white)
![Shiny](https://img.shields.io/badge/Shiny-1F65AC?logo=rstudioide&logoColor=white)
![Plotly](https://img.shields.io/badge/Plotly-3F4F75?logo=plotly&logoColor=white)
![Dados](https://img.shields.io/badge/Dados-OMS%20%7C%20TidyTuesday-2C6E9B)
![UFPR](https://img.shields.io/badge/UFPR-CE302-1E3A5F)

Trabalho final da disciplina **CE302 — Elementos de Programação para Estatística** (UFPR, 2º semestre de 2026).
O projeto reúne um **relatório científico em Quarto** e um **aplicativo interativo em Shiny**, ambos baseados nas estimativas de carga de tuberculose da Organização Mundial da Saúde (OMS), de 2000 a 2023.

**Docentes:** Deisy Morselli Gysi e Wagner Hugo Bonat.

## Integrantes

- Amanda Cyntia Lima Fonseca Rodrigues
- Gustavo Spier Fagundes
- João Vitor Faria Cardoso
- José Carlos Rodrigues Junior

## Banco de dados

**WHO TB Burden Data** (TidyTuesday, 11/11/2025), com estimativas de incidência, mortalidade, detecção de casos e população para 215 países e territórios, de 2000 a 2023.

- Fonte original: Organização Mundial da Saúde (Global TB Programme), distribuída pelo projeto TidyTuesday.
- Link para o banco de dados: [TidyTuesday, semana 45 de 2025](https://rfordatascience.github.io/tidytuesday/data/2025/2025-11-11/readme.html).
- Acessado pela última vez em: 10/11/2026.

## Links

- **Aplicativo Shiny:** (preencher depois)
- **Vídeo no YouTube:** (preencher depois)

## Estrutura do repositório

```
grupo1_who-tb/
├── README.md
├── instalar_pacotes.R            # instala os pacotes necessários (rodar uma vez)
├── relatorio/                    # relatório em Quarto (pasta autocontida)
│   ├── relatorio_tb_v12.qmd      # texto do relatório
│   ├── relatorio_tb_v12.html     # versão renderizada
│   ├── analysis_tb_v12.R         # script de análise usado pelo relatório
│   ├── references.bib            # referências
│   ├── apa.csl                   # estilo de citação (APA)
│   ├── who_tb_data.csv           # banco de dados
│   └── figuras/                  # figuras geradas pela análise
└── app/                          # aplicativo Shiny
    ├── app.R                     # arquivo principal do app
    ├── R/                        # funções compartilhadas e uma aba por arquivo
    │   ├── 00_utils.R
    │   └── mod_01_...R a mod_10_...R
    └── data/who_tb_data.csv      # banco de dados do app
```

## Como reproduzir

1. Abra o projeto `grupo1_who-tb.Rproj` no RStudio.
2. Rode o arquivo `instalar_pacotes.R` (uma única vez em cada computador), antes de abrir qualquer outro arquivo. Ele também fixa o `ggplot2` na versão 3.5.2 (veja *Solução de problemas*).
3. **Relatório:** abra `relatorio/relatorio_tb_v12.qmd` e clique em **Render**. O relatório gera o `.html` e a pasta `figuras/`. Os arquivos da pasta `relatorio/` devem ficar juntos, sem mover nenhum deles.
4. **Aplicativo:** abra `app/app.R` e clique em **Run App**.

## Solução de problemas

- **O relatório não renderiza e o erro cita `ggplot2`, `S7` ou `ggplotly`:** o computador está com a série 4.x do `ggplot2`, que não é compatível com este trabalho. Reinicie o R (menu *Session > Restart R*), **sem abrir nenhum arquivo**, rode `instalar_pacotes.R` de novo e confira com `packageVersion("ggplot2")` se a versão é a 3.5.2.
- **Aparece "o pacote `ggplot2` está em uso e não será instalado":** reinicie o R e rode o `instalar_pacotes.R` antes de qualquer outra coisa.
- **O relatório não acha o banco de dados ou o script:** os arquivos da pasta `relatorio/` precisam ficar juntos, sem mover nenhum deles.

## Declaração de uso de IA

Ferramentas de IA generativa (Claude, da Anthropic) foram usadas como apoio para tirar dúvidas sobre pacotes do R, Git e GitHub, organizar o código e o repositório, montar o script de instalação dos pacotes, sugerir formatos de tabelas e figuras, estruturar o README e corrigir gramática e ortografia do texto. As análises, a escrita do texto, a interpretação e a revisão final são de responsabilidade dos autores, que também tomaram todas as decisões e escolhas do trabalho. A declaração também consta no relatório e no botão "Sobre" do aplicativo.

## Observação sobre autoria dos commits

Os commits da Parte 2 (relatório em Quarto, referências e HTML) foram feitos pelo integrante João Vitor Faria Cardoso (conta `joaovtfc`), mas aparecem na conta `GustavoFC10` porque o computador usado estava configurado com a identidade do Git de outra pessoa. A autoria dessa parte é do João Vitor.
