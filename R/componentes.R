# ==================================================================
# Componentes comuns às páginas das fichas: aviso de dados simulados,
# marca d'água nos gráficos, ficha do indicador e regras de
# pequenos números.
# ==================================================================

suppressPackageStartupMessages({
  library(htmltools)
  library(plotly)
  library(DT)
})

# ------------------------------------------------------------------
# Lê um arquivo de dados reais, se existir; senão, simula.
# Devolve list(dados, simulado, arquivo).
# ------------------------------------------------------------------
obter_dados <- function(arquivo, simular, ler = function(a) readr::read_csv(a, show_col_types = FALSE)) {
  if (file.exists(arquivo)) {
    list(dados = ler(arquivo), simulado = FALSE, arquivo = arquivo)
  } else {
    list(dados = simular(), simulado = TRUE, arquivo = arquivo)
  }
}

# Aviso no topo de uma seção/página
aviso_simulado <- function(simulado, arquivo, fonte_oficial, descricao = NULL) {
  if (!simulado) {
    return(div(class = "aviso-oficial",
               HTML(paste0("<strong>Dados oficiais.</strong> Fonte: ", fonte_oficial,
                           " (arquivo <code>", arquivo, "</code>)."))))
  }
  div(class = "aviso-simulado",
      div(class = "aviso-simulado-selo", "DADOS SIMULADOS"),
      div(HTML(paste0(
        "Os números desta seção são <strong>simulados</strong> e servem apenas para testar a ",
        "metodologia da ficha. Não representam a realidade da UERJ. ",
        if (!is.null(descricao)) paste0(descricao, " ") else "",
        "Fonte oficial prevista: <strong>", fonte_oficial, "</strong>. ",
        "Quando os dados reais chegarem, salve-os em <code>", arquivo,
        "</code> e gere o site de novo: a simulação deixa de ser usada automaticamente."))))
}

# Marca d'água "SIMULADO" em gráficos plotly
marca_simulado <- function(fig, simulado = TRUE) {
  if (!simulado) return(fig)
  fig |>
    layout(annotations = list(list(
      text = "DADOS SIMULADOS", xref = "paper", yref = "paper",
      x = 0.5, y = 0.5, showarrow = FALSE, textangle = -18,
      font = list(size = 44, color = "rgba(200, 40, 40, 0.10)")
    )))
}

# ------------------------------------------------------------------
# Ficha do indicador (tabela recolhível)
# ------------------------------------------------------------------
ficha_html <- function(ficha, titulo = "Ficha do indicador", aberta = FALSE) {
  linhas <- lapply(names(ficha), function(campo) {
    valor <- ficha[[campo]]
    if (is.na(valor) || valor == "") valor <- "<em>a definir</em>"
    tags$tr(tags$th(campo), tags$td(HTML(valor)))
  })
  tags$details(class = "ficha", open = if (aberta) NA else NULL,
               tags$summary(titulo),
               tags$table(class = "table table-sm ficha-tabela", tags$tbody(linhas)))
}

meta_texto <- function(meta, unidade = "") {
  if (is.null(meta) || is.na(meta)) "a definir pela Diretoria" else paste0(meta, unidade)
}

# ------------------------------------------------------------------
# Pequenos números (seção 2.3)
# ------------------------------------------------------------------
situacao_n <- function(n, minimo = parametros$n_minimo_publicar,
                       confiavel = parametros$n_minimo_confiavel) {
  dplyr::case_when(
    n < minimo    ~ "não publicado (n < 10)",
    n < confiavel ~ "baixa quantidade (n < 30)",
    TRUE          ~ "ok"
  )
}

# Esconde valores quando n < 10
suprimir <- function(valor, n, minimo = parametros$n_minimo_publicar) {
  ifelse(n < minimo, NA, valor)
}

# ------------------------------------------------------------------
# Estatística: diferença de médias / proporções com IC 95%
# ------------------------------------------------------------------
dif_medias <- function(y1, y0) {
  y1 <- y1[!is.na(y1)]; y0 <- y0[!is.na(y0)]
  n1 <- length(y1); n0 <- length(y0)
  if (n1 < 2 || n0 < 2) {
    return(tibble::tibble(n1 = n1, n0 = n0, m1 = NA_real_, m0 = NA_real_,
                          dif = NA_real_, li = NA_real_, ls = NA_real_))
  }
  m1 <- mean(y1); m0 <- mean(y0)
  v1 <- var(y1) / n1; v0 <- var(y0) / n0
  se <- sqrt(v1 + v0)
  gl <- (v1 + v0)^2 / (v1^2 / (n1 - 1) + v0^2 / (n0 - 1))   # Welch
  t <- if (is.finite(gl) && gl > 0) qt(0.975, gl) else 1.96
  tibble::tibble(n1 = n1, n0 = n0, m1 = m1, m0 = m0,
                 dif = m1 - m0, li = m1 - m0 - t * se, ls = m1 - m0 + t * se)
}

# Tabela DT padronizada
tabela <- function(d, colnames = names(d), pct = NULL, dec1 = NULL, dec2 = NULL,
                   inteiros = NULL, ordem = NULL, filtro = "top", pagina = 15) {
  dt <- datatable(
    d, rownames = FALSE, colnames = colnames, filter = filtro,
    options = list(pageLength = pagina, dom = "tip", scrollX = TRUE,
                   order = ordem,
                   language = list(info = "_START_ a _END_ de _TOTAL_ linhas",
                                   paginate = list(previous = "Anterior", `next` = "Próxima"),
                                   zeroRecords = "Nada encontrado",
                                   infoFiltered = "(filtrado de _MAX_)"))
  )
  if (!is.null(pct))      dt <- formatPercentage(dt, pct, 1, dec.mark = ",")
  if (!is.null(dec1))     dt <- formatRound(dt, dec1, 1, dec.mark = ",", mark = ".")
  if (!is.null(dec2))     dt <- formatRound(dt, dec2, 2, dec.mark = ",", mark = ".")
  if (!is.null(inteiros)) dt <- formatRound(dt, inteiros, 0, mark = ".")
  dt
}

# Cartão simples para resumo (página inicial e topo das fichas)
cartao_resumo <- function(rotulo, valor, detalhe = NULL, classe = "") {
  div(class = paste("kpi", classe),
      div(class = "kpi-rotulo", rotulo),
      div(class = "kpi-valor", valor),
      if (!is.null(detalhe)) div(class = "kpi-detalhe", HTML(detalhe)))
}
linha_resumo <- function(...) div(class = "kpi-linha", ...)

# ------------------------------------------------------------------
# Gráficos das fichas
# ------------------------------------------------------------------
source("R/graficos.R")   # estilo(), cores e funções de formatação

cores_fichas <- c(
  "Cotistas" = "#f47230", "Não cotistas" = "#257de0",
  "Impactados pelo Proiniciar" = "#00b894", "Não impactados" = "#8a8a8a",
  "Participantes (tratamento)" = "#00b894", "Não participantes (controle)" = "#6a4ce2",
  "Cotistas ou vulneráveis" = "#f47230", "Demais" = "#257de0",
  "Ampla concorrência" = "#257de0",
  "Mestrado" = "#0e3d7e", "Doutorado" = "#6a4ce2",
  "UERJ" = "#0e3d7e"
)

# Linhas por ano (ou semestre) com intervalo de confiança opcional
linhas_grupos <- function(d, x, y, grupo, y_titulo, y_formato = ",.1f",
                          li = NULL, ls = NULL, simulado = TRUE, hover_fmt = ":,.2f") {
  d <- as.data.frame(d)
  fig <- plot_ly()
  for (g in unique(d[[grupo]])) {
    s <- d[d[[grupo]] == g, ]
    cor <- unname(cores_fichas[g]); if (is.na(cor)) cor <- "#0e3d7e"
    if (!is.null(li)) {
      fig <- fig |>
        add_ribbons(x = s[[x]], ymin = s[[li]], ymax = s[[ls]], name = paste(g, "(IC 95%)"),
                    fillcolor = paste0(cor, "22"), line = list(width = 0),
                    hoverinfo = "skip", showlegend = FALSE, legendgroup = g)
    }
    fig <- fig |>
      add_trace(x = s[[x]], y = s[[y]], type = "scatter", mode = "lines+markers", name = g,
                legendgroup = g, line = list(color = cor, width = 2.5),
                marker = list(color = cor, size = 8),
                hovertemplate = paste0(g, ": %{y", hover_fmt, "}<extra></extra>"))
  }
  fig |>
    estilo(y_titulo = y_titulo, y_formato = y_formato) |>
    layout(xaxis = list(type = "category"), yaxis = list(rangemode = "normal")) |>
    marca_simulado(simulado)
}

# Gráfico de pontos com IC (diferenças), horizontal
pontos_ic <- function(d, rotulo, valor, li, ls, x_titulo, simulado = TRUE,
                      referencia = 0, cor = "#0e3d7e", formato = ":.2f") {
  d <- as.data.frame(d)
  d <- d[order(d[[valor]]), ]
  d[[rotulo]] <- factor(d[[rotulo]], levels = d[[rotulo]])
  plot_ly(d, y = d[[rotulo]], x = d[[valor]], type = "scatter", mode = "markers",
          marker = list(color = cor, size = 9),
          error_x = list(type = "data", symmetric = FALSE,
                         array = d[[ls]] - d[[valor]], arrayminus = d[[valor]] - d[[li]],
                         color = "#9c9c9c", thickness = 1.5, width = 0),
          hovertemplate = paste0("%{y}: %{x", formato, "}<extra></extra>")) |>
    estilo(legenda = FALSE) |>
    layout(hovermode = "closest",
           xaxis = list(title = list(text = x_titulo, font = list(color = "#666666", size = 12)),
                        showgrid = TRUE, gridcolor = "#ececec", zeroline = FALSE),
           yaxis = list(title = "", tickformat = NULL, rangemode = NULL),
           shapes = list(list(type = "line", xref = "x", yref = "paper",
                              x0 = referencia, x1 = referencia, y0 = 0, y1 = 1,
                              line = list(color = "#191919", width = 1, dash = "dot")))) |>
    marca_simulado(simulado)
}

# Barras horizontais simples
barras_h <- function(d, rotulo, valor, x_titulo, simulado = TRUE, formato = ":.1f",
                     cor = "#0e3d7e", texto = NULL) {
  d <- as.data.frame(d)
  d <- d[order(d[[valor]]), ]
  d[[rotulo]] <- factor(d[[rotulo]], levels = d[[rotulo]])
  plot_ly(d, y = d[[rotulo]], x = d[[valor]], type = "bar", orientation = "h",
          marker = list(color = cor),
          text = if (is.null(texto)) NULL else d[[texto]], textposition = "outside",
          cliponaxis = FALSE, textfont = list(color = "#191919"),
          hovertemplate = paste0("%{y}: %{x", formato, "}<extra></extra>")) |>
    estilo(legenda = FALSE) |>
    layout(hovermode = "closest", bargap = 0.3,
           xaxis = list(title = list(text = x_titulo, font = list(color = "#666666", size = 12)),
                        showgrid = TRUE, gridcolor = "#ececec",
                        range = c(0, max(d[[valor]], na.rm = TRUE) * 1.18)),
           yaxis = list(title = "", tickformat = NULL, rangemode = NULL)) |>
    marca_simulado(simulado)
}

# Emite um widget (plotly, DT) dentro de um chunk com results: asis,
# registrando as dependências JS na página
emitir <- function(w) {
  r <- htmltools::renderTags(w)
  knitr::knit_meta_add(list(r$dependencies))
  cat("\n\n```{=html}\n", as.character(r$html), "\n```\n\n", sep = "")
}
