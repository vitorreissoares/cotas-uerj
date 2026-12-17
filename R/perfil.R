# Formulário de perfil do Proiniciar (dados/perfil.csv)
#
# Leitura, limpeza e gráficos da aba Proiniciar. Nenhuma informação
# individual é publicada: nome, matrícula, IP e CEP são descartados logo
# após a remoção de respostas duplicadas, e categorias com menos de
# parametros$n_minimo_publicar respostas não são exibidas.

ler_perfil <- function(arquivo = "dados/perfil.csv") {
  perfil <- read.csv(arquivo, check.names = FALSE)
  names(perfil) <- c(
    "id_resposta",
    "data_envio",
    "ultima_pagina",
    "idioma",
    "semente",
    "data_inicio",
    "data_ultima_acao",
    "ip",
    "nome",
    "matricula",
    "raca_cor",
    "genero",
    "idade_faixa", 
    "pcd",
    "pcd_especificacao",
    "curso",
    "ano_ingresso",
    "bolsa_pibic",
    "bolsa_pibid",
    "bolsa_pibiti",
    "bolsa_cetreina",
    "bolsa_monitoria",
    "bolsa_permanencia",
    "bolsa_bavs",
    "sem_bolsa",
    "ocupa_estuda",
    "ocupa_pesquisa",
    "ocupa_representacao",
    "ocupa_extensao",
    "ocupa_residencia",
    "ocupa_voluntariado",
    "ocupa_iniciacao_docencia",
    "ocupa_estagio_obrigatorio",
    "emprego_formal",
    "emprego_informal",
    "coletivo_movimento",
    "estagio_nao_obrigatorio",
    "esporte",
    "atividade_cultural",
    "religiao_matriz_africana",
    "pre_vestibular",
    "tempo_pre_vestibular",
    "filhos_dependentes",
    "mora_com",
    "cep",
    "transporte_pe_bicicleta",
    "transporte_veiculo",
    "transporte_carona",
    "transporte_taxi_app",
    "transporte_publico",
    "tp_trem",
    "tp_metro",
    "tp_brt",
    "tp_onibus",
    "tp_onibus_universitario",
    "usa_integracao",
    "qtd_integracoes",
    "tempo_semana_campus",
    "turno_manha",
    "turno_tarde",
    "turno_noite",
    "ru_cafe",
    "ru_almoco",
    "ru_jantar",
    "auxilio_alimentacao",
    "traz_alimento",
    "alimentacao_outros",
    "formulario_enviado"
  )

  sim <- function(x) trimws(x) == "Sim"
  perfil |>
    mutate(matricula = str_remove_all(as.character(matricula), "[^0-9]")) |>
    filter(nchar(matricula) == 12) |>
    mutate(periodo = substr(data_envio, 1, 4),
           estudante = match(matricula, unique(matricula))) |>   # código anônimo
    # uma resposta por estudante em cada edição (a mais recente do ano)
    arrange(desc(data_envio)) |>
    distinct(estudante, periodo, .keep_all = TRUE) |>
    select(-any_of(c("nome", "ip", "cep", "matricula", "id_resposta", "semente",
                     "pcd_especificacao", "alimentacao_outros"))) |>
    mutate(
      genero_limpo = stringi::stri_trans_general(str_trim(str_to_lower(genero)), "Latin-ASCII"),
      genero_cat = case_when(
        str_detect(genero_limpo, "nao.?bin|^nb$|agenero|queer|fluid|trans") ~ "Trans ou não binária",
        str_detect(genero_limpo, "mulher|femin|femen|^fem|^f$") ~ "Mulher",
        str_detect(genero_limpo, "homem|mascul|marculino|maculino|mascolino") ~ "Homem",
        TRUE ~ "Não especificou (ex.: respondeu só cisgênero ou orientação sexual)"
      ),
      raca_cor = trimws(raca_cor),
      idade_faixa = trimws(idade_faixa),
      ano_ingresso_num = suppressWarnings(as.integer(substr(trimws(ano_ingresso), 1, 4))),
      across(c(starts_with("bolsa_"), sem_bolsa, starts_with("ocupa_"), emprego_formal,
               emprego_informal, coletivo_movimento, estagio_nao_obrigatorio, pre_vestibular,
               filhos_dependentes, pcd, starts_with("transporte_"), starts_with("tp_"),
               starts_with("turno_"), starts_with("ru_"), auxilio_alimentacao, traz_alimento),
             sim),
      bolsa_institucional = bolsa_pibic | bolsa_pibid | bolsa_pibiti | bolsa_cetreina |
        bolsa_monitoria | bolsa_permanencia | bolsa_bavs
    ) |>
    select(-genero_limpo, -genero)
}

# ---------------------------------------------------------------
# Frequências por período (todas as edições e cada ano de envio)
# ---------------------------------------------------------------
periodos_perfil <- function(d) c("Todas as edições", sort(unique(d$periodo)))

por_periodo <- function(d, f) {
  map(periodos_perfil(d), function(p) {
    # todas as edições: cada estudante uma vez, com a resposta mais recente
    dd <- if (p == "Todas as edições") {
      d |> arrange(desc(data_envio)) |> distinct(estudante, .keep_all = TRUE)
    } else filter(d, periodo == p)
    f(dd) |> mutate(periodo = p, total = nrow(dd))
  }) |> list_rbind()
}

# Pergunta de resposta única. Com `manter`, só essas categorias aparecem e
# as demais são somadas em `outras` (usado para cursos).
freq_unica <- function(d, var, ordem = NULL, manter = NULL, outras = "Demais") {
  v <- trimws(as.character(d[[var]]))
  v[is.na(v) | v == ""] <- "Não respondeu"
  if (!is.null(manter)) v <- if_else(v %in% manter, v, outras)
  d$.cat <- v
  f <- por_periodo(d, \(dd) count(dd, categoria = .cat))
  if (!is.null(ordem)) f$ordem <- match(f$categoria, c(ordem, outras, "Não respondeu"))
  finaliza(f)
}

# Perguntas de múltipla escolha (uma coluna lógica por item)
freq_multipla <- function(d, itens) {
  f <- por_periodo(d, function(dd) {
    tibble(categoria = names(itens), n = map_int(itens, \(v) sum(dd[[v]], na.rm = TRUE)))
  })
  finaliza(f)
}

finaliza <- function(f) {
  f |>
    mutate(pct = n / total,
           pct_pub = if_else(n < parametros$n_minimo_publicar, NA_real_, pct),
           rotulo = if_else(is.na(pct_pub), "menos de 10",
                            paste0(format(round(100 * pct, 1), nsmall = 1, decimal.mark = ","), "%")))
}

# ---------------------------------------------------------------
# Barras horizontais com botões de período
# ---------------------------------------------------------------
barras_perfil <- function(f, x_titulo = "% das respostas", cor = "#0e3d7e", ordenar = TRUE) {
  periodos <- unique(f$periodo)
  base <- filter(f, periodo == periodos[1])
  niveis <- if (!ordenar && "ordem" %in% names(base)) {
    base$categoria[order(-base$ordem)]
  } else if (ordenar) {
    base$categoria[order(base$pct)]
  } else rev(base$categoria)
  # categorias de resto ("Demais cursos", "Não respondeu") ficam no fim
  resto <- intersect(niveis, c("Demais cursos", "Demais", "Não respondeu"))
  niveis <- c(resto, setdiff(niveis, resto))
  # categorias com menos de 10 respostas continuam visíveis, sem barra
  f <- f |> mutate(x = coalesce(pct_pub, 0),
                   dica = if_else(is.na(pct_pub), paste0(categoria, ": menos de 10 respostas"),
                                  paste0(categoria, ": ", rotulo, " (", n, " respostas)")))
  f$categoria <- factor(f$categoria, levels = niveis)
  x_max <- min(max(f$pct_pub, na.rm = TRUE) * 1.25, 1.12)
  altura <- 120 + 34 * length(niveis)

  fig <- plot_ly(height = altura)
  for (i in seq_along(periodos)) {
    d <- filter(f, periodo == periodos[i])
    fig <- fig |>
      add_trace(data = d, y = ~categoria, x = ~x, type = "bar", orientation = "h",
                name = periodos[i], visible = i == 1,
                marker = list(color = cor), text = ~rotulo, textposition = "outside",
                cliponaxis = FALSE, textfont = list(color = "#191919", size = 12),
                hovertext = ~dica, hovertemplate = "%{hovertext}<extra></extra>")
  }
  totais <- f |> distinct(periodo, total)
  botoes <- map(seq_along(periodos), function(i) {
    n <- totais$total[totais$periodo == periodos[i]]
    list(method = "restyle", args = list("visible", as.list(seq_along(periodos) == i)),
         label = paste0(periodos[i], " (", format(n, big.mark = "."), ")"))
  })
  if (x_max > 1) fig <- fig |> layout(xaxis = list(tickvals = seq(0, 1, 0.2)))
  fig |>
    estilo(legenda = FALSE) |>
    layout(hovermode = "closest", bargap = 0.3,
           margin = list(l = 10, r = 10, t = 50, b = 10),
           xaxis = list(title = list(text = x_titulo, font = list(color = "#666666", size = 12),
                                     standoff = 8),
                        tickformat = ".0%", showgrid = TRUE, gridcolor = "#ececec",
                        range = c(0, x_max), automargin = TRUE),
           yaxis = list(title = "", tickformat = NULL, rangemode = NULL, automargin = TRUE),
           updatemenus = list(list(
             type = "buttons", direction = "right", x = 0, xanchor = "left", y = 1.02,
             yanchor = "bottom", showactive = TRUE, buttons = botoes,
             bgcolor = "#ffffff", bordercolor = "#d0d0d0", font = list(size = 11, color = "#0e3d7e")
           )))
}

# Barras empilhadas (100%) para perguntas com a mesma escala de respostas
empilhadas_perfil <- function(d, perguntas, niveis, cores) {
  f <- imap(perguntas, function(var, nome) {
    count(d, resposta = trimws(.data[[var]])) |> mutate(pergunta = nome, pct = n / sum(n))
  }) |> list_rbind() |>
    mutate(pergunta = factor(pergunta, levels = rev(names(perguntas))),
           resposta = factor(resposta, levels = niveis),
           pct_pub = if_else(n < parametros$n_minimo_publicar, NA_real_, pct))
  fig <- plot_ly(height = 70 + 60 * length(perguntas))
  for (r in niveis) {
    dd <- filter(f, resposta == r)
    fig <- fig |>
      add_trace(data = dd, y = ~pergunta, x = ~pct_pub, type = "bar", orientation = "h", name = r,
                marker = list(color = cores[[r]]), customdata = ~n,
                text = ~paste0(format(round(100 * pct), decimal.mark = ","), "%"),
                textposition = "inside", insidetextanchor = "middle",
                textfont = list(color = if (r == niveis[length(niveis)]) "#191919" else "#ffffff"),
                hovertemplate = paste0(r, ": %{x:.1%} (%{customdata} respostas)<extra></extra>"))
  }
  fig |>
    estilo(legenda = TRUE, altura_legenda = -0.25) |>
    layout(barmode = "stack", hovermode = "closest", bargap = 0.35,
           xaxis = list(tickformat = ".0%", range = c(0, 1), showgrid = TRUE, gridcolor = "#ececec"),
           yaxis = list(title = "", tickformat = NULL, rangemode = NULL, automargin = TRUE))
}
