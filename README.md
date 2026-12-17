# Cotas na UERJ

Painel (Quarto + R) sobre ingresso, conclusão e evasão de estudantes cotistas e da ampla concorrência na UERJ, por ano de ingresso, a partir de relatórios do SAG.

Site publicado pelo GitHub Pages a partir da pasta `docs/`.

## Estrutura

| Arquivo | Conteúdo |
|---|---|
| `index.qmd` | Página inicial |
| `ingresso.qmd`, `conc.qmd`, `evas.qmd` | Ingresso, conclusão e evasão, com explorador por centro, unidade e curso |
| `metodologia.qmd` | Fontes e cálculo dos indicadores |
| `R/dados.R` | Leitura e tratamento das planilhas do SAG |
| `R/graficos.R` | Gráficos e dados do explorador |
| `assets/explorador.js` | Gráfico e quadrinhos de resumo do explorador |
| `dados/` | Planilhas do SAG (EA00122, EA00124, EA00125) |

## Atenção: as planilhas do SAG são cumulativas

A planilha de cada ano traz todos os estudantes com ingresso **a partir** daquele ano. O valor de cada ano é `acumulado(ano) − acumulado(ano + 1)`, calculado em `R/dados.R`. Não some as planilhas diretamente. Detalhes na página Metodologia.

## Como gerar o site

```r
install.packages(c("tidyverse", "readxl", "plotly", "jsonlite", "DT", "htmltools", "scales"))
# para a página Localização (opcional): install.packages(c("sf", "geobr", "geocodebr"))
```

```bash
quarto render
```

Ao incluir planilhas de um novo ano, basta salvá-las nas pastas de `dados/` com o ano no fim do nome do arquivo (ex.: `... 2027.xlsx`).
