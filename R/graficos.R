# ==================================================================
# Funções de gráficos e componentes do painel
# ==================================================================

suppressPackageStartupMessages({
  library(plotly)
  library(crosstalk)
  library(htmltools)
  library(scales)
})

fonte_sag <- function(relatorio) {
  paste0("Fonte: SAG/UERJ, relatório ", relatorio, " (extração em 09/07/2026).")
}

pct <- function(x, digitos = 1) {
  scales::percent(x, accuracy = 10^-digitos, decimal.mark = ",", big.mark = ".")
}
num <- function(x) scales::number(x, big.mark = ".", decimal.mark = ",")

# Configuração comum a todos os gráficos plotly
estilo <- function(fig, y_titulo = NULL, y_formato = ",d", legenda = TRUE, altura_legenda = -0.15) {
  fig |>
    layout(
      separators = ",.",
      font = list(family = "Inter, system-ui, -apple-system, Segoe UI, Roboto, sans-serif",
                  size = 13, color = "#191919"),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      hovermode = "x unified",
      hoverlabel = list(bgcolor = "white", bordercolor = "#d0d0d0",
                        font = list(color = "#191919")),
      xaxis = list(title = "", showgrid = FALSE, zeroline = FALSE,
                   tickcolor = "#c9c9c9", linecolor = "#c9c9c9",
                   tickfont = list(color = "#666666"), fixedrange = TRUE),
      yaxis = list(title = list(text = y_titulo, font = list(color = "#666666", size = 12)),
                   tickformat = y_formato, gridcolor = "#ececec", zeroline = FALSE,
                   tickfont = list(color = "#666666"), fixedrange = TRUE,
                   rangemode = "tozero"),
      showlegend = legenda,
      legend = list(orientation = "h", x = 0, xanchor = "left",
                    y = altura_legenda, yanchor = "top", title = list(text = ""),
                    traceorder = "normal"),
      margin = list(l = 10, r = 10, t = 10, b = 10)
    ) |>
    config(displaylogo = FALSE, locale = "pt-BR",
           modeBarButtonsToRemove = c("select2d", "lasso2d", "zoom2d", "pan2d",
                                      "zoomIn2d", "zoomOut2d", "autoScale2d",
                                      "resetScale2d", "hoverClosestCartesian",
                                      "hoverCompareCartesian", "toggleSpikelines"))
}

# Faixa sombreada indicando coortes ainda em andamento
faixa_andamento <- function(fig, inicio, fim, texto = "Coortes em andamento") {
  fig |>
    layout(
      shapes = list(list(
        type = "rect", xref = "x", yref = "paper",
        x0 = inicio - 0.5, x1 = fim + 0.5, y0 = 0, y1 = 1,
        fillcolor = "rgba(120,120,120,0.08)", line = list(width = 0), layer = "below"
      )),
      annotations = list(list(
        x = inicio - 0.4, y = 1, xref = "x", yref = "paper",
        text = texto, showarrow = FALSE, xanchor = "left", yanchor = "top",
        font = list(size = 11, color = "#666666")
      ))
    )
}

# ------------------------------------------------------------------
# Cartões de indicadores (KPI)
# ------------------------------------------------------------------
cartao <- function(rotulo, valor, detalhe = NULL, destaque = NULL) {
  div(class = paste("kpi", destaque),
      div(class = "kpi-rotulo", rotulo),
      div(class = "kpi-valor", valor),
      if (!is.null(detalhe)) div(class = "kpi-detalhe", HTML(detalhe)))
}
linha_cartoes <- function(...) div(class = "kpi-linha", ...)

# ------------------------------------------------------------------
# Barras empilhadas Ampla x Cotas por ano
# ------------------------------------------------------------------
barras_grupo <- function(dados, y = ~n, rotulo = "Estudantes") {
  plot_ly(dados, x = ~ano, y = y, color = ~grupo, colors = cores_grupo,
          type = "bar",
          marker = list(line = list(color = "white", width = 1)),
          hovertemplate = paste0("%{fullData.name}: %{y:,.0f}<extra></extra>")) |>
    layout(barmode = "stack", bargap = 0.25) |>
    estilo(y_titulo = rotulo)
}

# ------------------------------------------------------------------
# Linhas de taxa (Ampla x Cotas) por coorte
# ------------------------------------------------------------------
linhas_taxa <- function(dados, taxa, consolidada, ano_max, rotulo = "Taxa") {
  plot_ly(dados, x = ~ano, y = taxa, color = ~grupo, colors = cores_grupo,
          type = "scatter", mode = "lines+markers",
          line = list(width = 2.5), marker = list(size = 7),
          customdata = ~ingressantes,
          hovertemplate = paste0("%{fullData.name}: %{y:.1%} ",
                                 "(de %{customdata:,.0f} ingressantes)<extra></extra>")) |>
    estilo(y_titulo = rotulo, y_formato = ".0%") |>
    layout(yaxis = list(range = c(0, 1), tickformat = ".0%")) |>
    faixa_andamento(consolidada + 1, ano_max)
}

# ------------------------------------------------------------------
# Filtro com valor inicial (crosstalk + JS em assets/painel.js)
# ------------------------------------------------------------------
filtro <- function(id, rotulo, shared, coluna, inicial) {
  div(class = "filtro-painel", `data-inicial` = inicial,
      filter_select(id = id, label = rotulo, sharedData = shared,
                    group = coluna, multiple = FALSE))
}

# Explorador: um filtro e um gráfico ligados por crosstalk
explorador_contagem <- function(dados, coluna, id, rotulo, inicial) {
  sd <- SharedData$new(dados, group = id)
  fig <- plot_ly(sd, x = ~ano, y = ~n, color = ~grupo, colors = cores_grupo,
                 type = "bar",
                 marker = list(line = list(color = "white", width = 1)),
                 hovertemplate = "%{fullData.name}: %{y:,.0f}<extra></extra>") |>
    layout(barmode = "stack", bargap = 0.25) |>
    estilo(y_titulo = "Estudantes")
  tagList(filtro(id, rotulo, sd, coluna, inicial), fig)
}

explorador_taxa <- function(dados, coluna, id, rotulo, inicial, taxa,
                            consolidada, ano_max, rotulo_y) {
  sd <- SharedData$new(dados, group = id)
  fig <- plot_ly(sd, x = ~ano, y = taxa, color = ~grupo, colors = cores_grupo,
                 type = "scatter", mode = "lines+markers",
                 line = list(width = 2.5), marker = list(size = 7),
                 customdata = ~ingressantes,
                 hovertemplate = paste0("%{fullData.name}: %{y:.1%} ",
                                        "(de %{customdata:,.0f})<extra></extra>")) |>
    estilo(y_titulo = rotulo_y, y_formato = ".0%") |>
    layout(yaxis = list(range = c(0, 1.02), tickformat = ".0%")) |>
    faixa_andamento(consolidada + 1, ano_max)
  tagList(filtro(id, rotulo, sd, coluna, inicial), fig)
}

# ------------------------------------------------------------------
# Taxa por modalidade (coortes consolidadas), barras horizontais
# ------------------------------------------------------------------
barras_modalidade <- function(trajetoria, consolidada, col_taxa, rotulo, minimo = 50) {
  d <- resumir_taxas(filter(trajetoria, ano <= consolidada), modalidade) |>
    filter(ingressantes >= minimo) |>
    mutate(taxa = .data[[col_taxa]],
           cor = if_else(modalidade == "Ampla concorrência", cor_ampla, cor_cotas)) |>
    arrange(taxa) |>
    mutate(modalidade = factor(modalidade, levels = modalidade))

  plot_ly(d, y = ~modalidade, x = ~taxa, type = "bar", orientation = "h",
          marker = list(color = ~cor), customdata = ~ingressantes,
          text = ~pct(taxa), textposition = "outside", cliponaxis = FALSE,
          textfont = list(color = "#191919"),
          hovertemplate = paste0("%{y}: %{x:.1%} (de %{customdata:,.0f} ingressantes)",
                                 "<extra></extra>")) |>
    estilo(legenda = FALSE) |>
    layout(hovermode = "closest",
           xaxis = list(tickformat = ".0%", range = c(0, max(d$taxa) * 1.18),
                        showgrid = TRUE, gridcolor = "#ececec",
                        title = list(text = rotulo, font = list(color = "#666666", size = 12))),
           yaxis = list(title = "", tickformat = NULL, rangemode = NULL),
           bargap = 0.35, margin = list(l = 10, r = 40))
}

# ------------------------------------------------------------------
# Tabela por curso (coortes consolidadas)
# ------------------------------------------------------------------
tabela_cursos <- function(trajetoria, consolidada, col_taxa, nome_taxa, minimo = 30) {
  d <- resumir_taxas(filter(trajetoria, ano <= consolidada),
                     centro, unidade, curso, grupo) |>
    select(centro, unidade, curso, grupo, ingressantes, taxa = all_of(col_taxa)) |>
    pivot_wider(names_from = grupo, values_from = c(ingressantes, taxa)) |>
    rename(ing_a = `ingressantes_Ampla concorrência`, ing_c = ingressantes_Cotas,
           tx_a = `taxa_Ampla concorrência`, tx_c = taxa_Cotas) |>
    filter(coalesce(ing_a, 0) >= minimo, coalesce(ing_c, 0) >= minimo) |>
    mutate(dif = (tx_c - tx_a) * 100) |>
    select(centro, unidade, curso, ing_a, tx_a, ing_c, tx_c, dif) |>
    arrange(curso)

  datatable(
    d,
    rownames = FALSE,
    colnames = c("Centro", "Unidade", "Curso",
                 "Ingressantes (ampla)", paste(nome_taxa, "(ampla)"),
                 "Ingressantes (cotas)", paste(nome_taxa, "(cotas)"),
                 "Cotas − ampla (p.p.)"),
    options = list(pageLength = 15, dom = "ftip", scrollX = TRUE,
                   order = list(list(7, "desc")),
                   language = list(url = NULL, search = "Buscar:",
                                   info = "_START_ a _END_ de _TOTAL_ cursos",
                                   paginate = list(previous = "Anterior", `next` = "Próxima"),
                                   zeroRecords = "Nenhum curso encontrado"))
  ) |>
    formatPercentage(c("tx_a", "tx_c"), 1, dec.mark = ",") |>
    formatRound(c("ing_a", "ing_c"), 0, mark = ".") |>
    formatRound("dif", 1, dec.mark = ",") |>
    formatStyle("dif", fontWeight = "bold")
}
