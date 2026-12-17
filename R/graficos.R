# ==================================================================
# Funções de gráficos e componentes do painel
# ==================================================================

suppressPackageStartupMessages({
  library(plotly)
  library(jsonlite)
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
faixa_andamento <- function(fig, inicio, fim, texto = "Turmas em andamento") {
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
# Explorador por centro, unidade e curso (desenhado por
# assets/explorador.js): gráfico com todas as modalidades e
# quadrinhos com a variação do número de cotistas.
# ------------------------------------------------------------------
nomes_centros <- c(
  CBI = "CBI – Centro Biomédico",
  CCS = "CCS – Centro de Ciências Sociais",
  CEH = "CEH – Centro de Educação e Humanidades",
  CTC = "CTC – Centro de Tecnologia e Ciências"
)

explorador <- function(trajetoria, coluna, id, ano_ref, texto_ref,
                       rotulo_y, rotulo_resumo, andamento_inicio = NA,
                       nivel = c("centro", "unidade", "curso"), inicial = NULL) {
  nivel <- match.arg(nivel)
  padrao <- c(centro = "CCS", unidade = "DIR", curso = "Direito (DIR)")
  if (is.null(inicial)) inicial <- unname(padrao[nivel])
  inicial <- list(nivel = nivel, entidade = inicial)
  anos <- sort(unique(trajetoria$ano))
  modalidades <- c("Ampla concorrência", ordem_cotas)

  serie_nivel <- function(var) {
    d <- trajetoria |>
      group_by(entidade = .data[[var]], modalidade, ano) |>
      summarise(n = sum(.data[[coluna]]), .groups = "drop") |>
      complete(entidade, modalidade = modalidades, ano = anos, fill = list(n = 0))
    lapply(split(d, d$entidade), function(e) {
      m <- lapply(split(e, e$modalidade), function(x) x$n[order(x$ano)])
      m[vapply(m, function(v) any(v > 0), logical(1))]
    })
  }

  cursos <- distinct(trajetoria, curso_unidade)$curso_unidade

  cfg <- list(
    anos = anos,
    ano_ref = ano_ref,
    texto_ref = texto_ref,
    rotulo_y = rotulo_y,
    rotulo_resumo = rotulo_resumo,
    andamento_inicio = andamento_inicio,
    modalidades = modalidades,
    cores = as.list(c("Ampla concorrência" = cor_ampla, "Total de cotistas" = cor_cotas, cores_cotas)),
    niveis = list(centro = "Centro setorial", unidade = "Unidade acadêmica",
                  curso = "Curso (unidade)")[nivel],
    rotulos = list(centro = as.list(nomes_centros),
                   unidade = setNames(as.list(sort(unique(trajetoria$unidade))), sort(unique(trajetoria$unidade))),
                   curso = setNames(as.list(cursos), cursos))[nivel],
    inicial = inicial,
    # Grupo da página (liga os blocos de centro, unidade e curso) e o
    # centro/unidade a que cada item pertence, para filtrar em cascata
    grupo = sub("-(centro|unidade|curso)$", "", id),
    pais = switch(
      nivel,
      centro = NULL,
      unidade = {
        u <- distinct(trajetoria, centro, unidade)
        setNames(lapply(u$centro, function(c) list(centro = c)), u$unidade)
      },
      curso = {
        u <- distinct(trajetoria, centro, unidade, curso_unidade)
        setNames(Map(function(c, un) list(centro = c, unidade = un), u$centro, u$unidade),
                 u$curso_unidade)
      }
    ),
    dados = setNames(list(serie_nivel(c(centro = "centro", unidade = "unidade",
                                        curso = "curso_unidade")[[nivel]])), nivel)
  )

  div(
    class = "explorador", id = id,
    div(class = "exp-filtros",
        div(class = "exp-campo",
            tags$label("Ver por", `for` = paste0(id, "-nivel")),
            tags$select(class = "form-select exp-nivel", id = paste0(id, "-nivel"))),
        div(class = "exp-campo exp-campo-largo",
            tags$label(class = "exp-entidade-rotulo", `for` = paste0(id, "-entidade"), "Centro setorial"),
            tags$select(class = "form-select exp-entidade", id = paste0(id, "-entidade")))),
    div(class = "exp-aviso"),
    div(class = "exp-grafico", style = "height: 460px;"),
    div(class = "exp-resumo-titulo"),
    div(class = "exp-resumo"),
    tags$script(type = "application/json",
                HTML(toJSON(cfg, auto_unbox = TRUE, na = "null")))
  )
}
