# Cotas na UERJ

Painel (Quarto + R) sobre ingresso, conclusão e evasão de estudantes cotistas e da ampla concorrência na UERJ, por ano de ingresso, a partir de relatórios do SAG.

Site publicado pelo GitHub Pages a partir da pasta `docs/`.

## Estrutura

| Arquivo | Conteúdo |
|---|---|
| `index.qmd` | Página inicial, com as 8 dimensões do Manual de Indicadores – Proiniciar |
| `ingresso.qmd`, `conc.qmd`, `evas.qmd` | D1 – Ingresso, conclusão e evasão, com explorador por centro, unidade e curso |
| `perfil.qmd`, `R/perfil.R` | D2 – Aba Proiniciar: perfil dos inscritos (formulário de perfil) e teste de impacto |
| `ipa.qmd`, `inte.qmd`, `cr.qmd`, `geo.qmd` | Menu "Em construção": D3 a D6 – IPA, integralização, CR e localização/deslocamento |
| `cap.qmd`, `pos.qmd` | Menu "Em exploração": D7 e D8 – CAp e pós-graduação (propostas, ainda sem ficha) |
| `metodologia.qmd` | Fontes e cálculo dos indicadores |
| `R/dados.R` | Leitura e tratamento das planilhas do SAG |
| `R/graficos.R` | Gráficos e dados do explorador |
| `R/fichas.R` | Fichas dos indicadores (transcritas do manual) |
| `R/parametros.R` | Metas, limites de pequenos números e semente da simulação |
| `R/simulacao.R` | Dados simulados das dimensões que ainda não têm dados oficiais |
| `R/componentes.R`, `R/bases.R` | Funções comuns (avisos, tabelas, gráficos) e base de estudantes |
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

## Dados simulados

As dimensões 2 a 8 ainda não têm dados oficiais. Cada página procura primeiro o arquivo real em `dados/` (lista na página Metodologia) e, se ele não existir, usa os dados de `R/simulacao.R`. Tudo o que é simulado aparece com a faixa vermelha "DADOS SIMULADOS" e marca d'água nos gráficos. Quando o arquivo real for salvo, basta gerar o site de novo.
