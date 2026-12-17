# ==================================================================
# SIMULAÇÃO de dados para as dimensões que ainda não têm dados
# oficiais (D2 a D8 do Manual de Indicadores – Proiniciar).
#
# Tudo o que sai deste arquivo é FICTÍCIO. A estrutura (centros,
# unidades, cursos e número de ingressantes por modalidade de cota)
# vem dos relatórios reais do SAG; os atributos dos estudantes e os
# resultados (bolsas, CR, integralização, deslocamento etc.) são
# sorteados com uma semente fixa (parametros$semente), para que os
# números não mudem a cada render.
#
# Cada simulador devolve uma tabela no MESMO formato esperado dos
# dados reais (ver comentários e páginas de cada dimensão).
# ==================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
})

# Campus de vínculo por unidade (os demais ficam no Maracanã)
campus_unidade <- c(
  FFP = "São Gonçalo", FEBF = "Duque de Caxias", FAT = "Resende", IPRJ = "Nova Friburgo"
)

# Duração regular (semestres) de alguns cursos; os demais = 8
duracao_curso <- function(curso) {
  case_when(
    grepl("Medicina", curso) ~ 12,
    grepl("Direito|Engenharia|Eng\\.|Arquitetura|Odontologia|Psicologia", curso) ~ 10,
    grepl("^Tec", curso) ~ 6,
    TRUE ~ 8
  )
}

# ------------------------------------------------------------------
# Base de estudantes matriculados (formato esperado dos dados reais:
# dados/estudantes/estudantes.csv)
#   matricula, ano, centro, unidade, curso, curso_unidade, modalidade,
#   cotista, vulneravel, impactado, ano_ingresso, turno, genero,
#   negro, indigena, pcd, idade_60, bolsa_institucional, extensao,
#   monitoria, iniciacao_docencia, estagio_obrigatorio, emprego_formal,
#   emprego_informal, estagio_nao_obrigatorio, ru_cafe, ru_almoco,
#   ru_jantar, auxilio_alimentacao
# ------------------------------------------------------------------
simular_estudantes <- function(trajetoria, anos = parametros$anos_base,
                               semente = parametros$semente) {
  set.seed(semente)
  sobrevivencia <- c(1, 0.90, 0.82, 0.75, 0.55, 0.30)  # por anos desde o ingresso

  base <- map(anos, function(a) {
    trajetoria |>
      filter(ano %in% (a - 5):a, ingressantes > 0) |>
      mutate(n = round(ingressantes * sobrevivencia[a - ano + 1]), ano_ingresso = ano) |>
      filter(n > 0) |>
      select(centro, unidade, curso, curso_unidade, modalidade, grupo, ano_ingresso, n) |>
      uncount(n) |>
      mutate(ano = a)
  }) |>
    list_rbind()

  n <- nrow(base)
  r <- function(p) runif(n) < p

  base |>
    mutate(
      matricula = sprintf("SIM%d%06d", ano, row_number()),
      cotista = grupo == "Cotas",
      vulneravel = r(if_else(cotista, 0.65, 0.15)),
      impactado = r(if_else(cotista | vulneravel, 0.18, 0.03)),
      turno = if_else(r(0.25), "Noite", "Dia"),
      genero = sample(c("Mulher", "Homem", "Trans ou não binária"), n, TRUE, c(0.55, 0.42, 0.03)),
      negro = modalidade == "Negros" | r(if_else(cotista, 0.50, 0.35)),
      indigena = modalidade == "Indígenas" | r(0.005),
      pcd = modalidade == "PcD" | r(0.02),
      idade_60 = r(0.01),
      bolsa_institucional = r(if_else(impactado, 0.32, 0.20)),
      extensao = r(0.12), monitoria = r(0.06), iniciacao_docencia = r(0.05),
      estagio_obrigatorio = r(0.15), emprego_formal = r(0.20), emprego_informal = r(0.15),
      estagio_nao_obrigatorio = r(0.20),
      ru_cafe = r(if_else(vulneravel, 0.35, 0.10)), ru_almoco = r(if_else(vulneravel, 0.65, 0.35)),
      ru_jantar = r(if_else(vulneravel, 0.25, 0.08)),
      auxilio_alimentacao = r(if_else(vulneravel, 0.40, 0.03))
    ) |>
    select(matricula, ano, everything(), -grupo)
}

# ------------------------------------------------------------------
# D2 – Resultados acadêmicos por estudante (dados/impacto/resultados.csv)
#   matricula, ano, integralizacao (%), evadiu (0/1), cr (0–10),
#   aprovacao (%)  [participação em projetos vem dos bolsistas da D3]
# ------------------------------------------------------------------
simular_resultados <- function(est, semente = parametros$semente + 2) {
  set.seed(semente)
  n <- nrow(est)
  efeito <- function(...) Reduce(`+`, list(...))
  with(est, {
    tibble(
      matricula = matricula, ano = ano,
      integralizacao = pmin(pmax(rnorm(n, 80, 16) +
        efeito(-3 * cotista, -4 * vulneravel, 5 * impactado, -6 * emprego_formal, -3 * (turno == "Noite")), 0), 120),
      evadiu = as.integer(runif(n) < plogis(-2.5 + 0.35 * vulneravel - 0.45 * impactado +
                                             0.3 * emprego_formal - 0.2 * cotista)),
      cr = pmin(pmax(rnorm(n, 7, 1.4) +
        efeito(-0.35 * cotista, -0.2 * vulneravel, 0.25 * impactado, -0.2 * emprego_formal), 0), 10),
      aprovacao = pmin(pmax(rnorm(n, 84, 12) +
        efeito(-2 * cotista, -3 * vulneravel, 4 * impactado), 0), 100)
    )
  })
}

# ------------------------------------------------------------------
# D3 – Bolsistas de projetos acadêmicos (dados/ipa/bolsistas.csv)
#   matricula, ano, modalidade_bolsa
# ------------------------------------------------------------------
simular_bolsistas <- function(est, semente = parametros$semente + 3) {
  set.seed(semente)
  # Oferta de bolsas varia por curso
  taxa_curso <- est |>
    distinct(curso_unidade) |>
    mutate(taxa = runif(n(), 0.05, 0.25))
  modalidades <- c("Iniciação científica", "Extensão", "Monitoria", "Iniciação à docência", "Estágio interno")
  est |>
    left_join(taxa_curso, by = "curso_unidade") |>
    mutate(p = taxa * if_else(cotista, 0.84, 1.06) * if_else(impactado, 1.3, 1) *
             (1 + 0.05 * (ano - min(ano)) * cotista)) |>
    filter(runif(n()) < p) |>
    transmute(matricula, ano,
              modalidade_bolsa = sample(modalidades, n(), TRUE, c(0.35, 0.25, 0.2, 0.12, 0.08)))
}

# ------------------------------------------------------------------
# D4 – Concluintes com número de semestres (dados/integralizacao/concluintes.csv)
#   matricula, ano_conclusao, centro, unidade, curso, curso_unidade,
#   cotista, impactado, semestres
# e previsões do modelo do DEP para os matriculados
# (dados/integralizacao/previsoes_dep.csv): matricula, ano, prob_conclusao_prazo
# ------------------------------------------------------------------
simular_concluintes <- function(trajetoria, anos = parametros$anos_base,
                                semente = parametros$semente + 4) {
  set.seed(semente)
  # Concluintes por ano: média real das turmas consolidadas 2010–2014 por curso e grupo
  media <- trajetoria |>
    filter(ano %in% 2010:2014) |>
    group_by(centro, unidade, curso, curso_unidade, grupo) |>
    summarise(n = round(sum(concluintes) / 5), .groups = "drop") |>
    filter(n > 0)
  map(anos, function(a) {
    media |>
      mutate(n = rpois(n(), n)) |>
      uncount(n) |>
      mutate(ano_conclusao = a)
  }) |>
    list_rbind() |>
    mutate(
      cotista = grupo == "Cotas",
      impactado = runif(n()) < if_else(cotista, 0.15, 0.03) & ano_conclusao >= 2025,
      duracao = duracao_curso(curso),
      extra = rnbinom(n(), size = 2, mu = 1.6 + 0.4 * cotista - 0.45 * impactado -
                        0.15 * (ano_conclusao - min(anos))),
      semestres = duracao + extra,
      matricula = sprintf("SIMC%d%05d", ano_conclusao, row_number())
    ) |>
    select(matricula, ano_conclusao, centro, unidade, curso, curso_unidade, cotista, impactado,
           duracao, semestres)
}

simular_previsoes_dep <- function(est, res) {
  est |>
    select(matricula, ano, cotista, vulneravel, impactado) |>
    left_join(select(res, matricula, ano, integralizacao, cr), by = c("matricula", "ano")) |>
    transmute(matricula, ano,
              prob_conclusao_prazo = plogis(-6 + 0.05 * integralizacao + 0.35 * cr))
}

# ------------------------------------------------------------------
# D5 – CR acumulado por semestre (dados/cr/cr.csv)
#   matricula, semestre (ex.: 2025.1), centro, unidade, curso,
#   curso_unidade, cotista, cr_acumulado
# ------------------------------------------------------------------
simular_cr <- function(est, semente = parametros$semente + 5) {
  set.seed(semente)
  semestres <- c(paste0(rep(parametros$anos_base, each = 2), c(".1", ".2")))
  base <- est |>
    select(matricula, ano, ano_ingresso, centro, unidade, curso, curso_unidade, cotista,
           vulneravel, impactado, emprego_formal)
  map(c(".1", ".2"), function(s) {
    base |>
      mutate(semestre = paste0(ano, s))
  }) |>
    list_rbind() |>
    # exclui quem está no 1º semestre (ingressou no próprio semestre .1)
    filter(!(ano_ingresso == ano & endsWith(semestre, ".1"))) |>
    mutate(
      ordem = match(semestre, semestres) - 1,
      gap = 0.45 - 0.04 * ordem,                         # diferença diminui ao longo do tempo
      cr_acumulado = pmin(pmax(rnorm(n(), 7.1, 1.35) - gap * cotista - 0.15 * vulneravel +
                                 0.2 * impactado - 0.15 * emprego_formal, 0), 10)
    ) |>
    select(matricula, semestre, centro, unidade, curso, curso_unidade, cotista, impactado, cr_acumulado)
}

# ------------------------------------------------------------------
# D6 – Residência e tempo de deslocamento (dados/geo/deslocamento.csv)
#   matricula, ano, regiao, tipo_regiao (Bairro/Município), campus,
#   cotista, impactado, turno, centro, unidade, curso_unidade, tempo_min
# ------------------------------------------------------------------
regioes_rj <- tribble(
  ~regiao, ~tipo, ~lat, ~lon, ~peso,
  # Bairros do município do Rio de Janeiro
  "Campo Grande", "Bairro", -22.902, -43.561, 5.0,
  "Bangu", "Bairro", -22.875, -43.466, 4.0,
  "Santa Cruz", "Bairro", -22.919, -43.684, 3.0,
  "Realengo", "Bairro", -22.879, -43.428, 3.0,
  "Madureira", "Bairro", -22.873, -43.338, 3.0,
  "Jacarepaguá", "Bairro", -22.949, -43.360, 4.0,
  "Tijuca", "Bairro", -22.925, -43.233, 4.0,
  "Méier", "Bairro", -22.902, -43.278, 3.0,
  "Penha", "Bairro", -22.842, -43.278, 2.5,
  "Irajá", "Bairro", -22.835, -43.325, 2.5,
  "Pavuna", "Bairro", -22.806, -43.364, 2.0,
  "Ilha do Governador", "Bairro", -22.800, -43.200, 2.0,
  "Copacabana", "Bairro", -22.971, -43.186, 2.0,
  "Botafogo", "Bairro", -22.951, -43.184, 1.5,
  "Barra da Tijuca", "Bairro", -23.000, -43.366, 1.5,
  "Centro", "Bairro", -22.903, -43.176, 1.5,
  "Vila Isabel", "Bairro", -22.916, -43.248, 2.0,
  "Maré", "Bairro", -22.856, -43.244, 2.0,
  "Guaratiba", "Bairro", -23.050, -43.580, 1.0,
  "Paciência", "Bairro", -22.902, -43.630, 1.5,
  # Outros municípios do estado
  "Duque de Caxias", "Município", -22.786, -43.312, 6.0,
  "Nova Iguaçu", "Município", -22.759, -43.451, 6.0,
  "São Gonçalo", "Município", -22.827, -43.054, 6.0,
  "Niterói", "Município", -22.883, -43.104, 3.5,
  "São João de Meriti", "Município", -22.804, -43.372, 3.5,
  "Belford Roxo", "Município", -22.764, -43.399, 3.5,
  "Nilópolis", "Município", -22.808, -43.414, 2.0,
  "Mesquita", "Município", -22.783, -43.431, 1.5,
  "Queimados", "Município", -22.716, -43.555, 1.5,
  "Itaboraí", "Município", -22.745, -42.859, 1.5,
  "Maricá", "Município", -22.919, -42.818, 1.5,
  "Magé", "Município", -22.653, -43.040, 1.5,
  "Japeri", "Município", -22.643, -43.653, 1.0,
  "Itaguaí", "Município", -22.852, -43.775, 1.0,
  "Resende", "Município", -22.469, -44.447, 1.0,
  "Nova Friburgo", "Município", -22.282, -42.531, 1.0,
  "Petrópolis", "Município", -22.505, -43.178, 1.0
)

campi <- tribble(
  ~campus, ~lat_c, ~lon_c,
  "Maracanã", -22.911, -43.236,
  "São Gonçalo", -22.827, -43.054,
  "Duque de Caxias", -22.786, -43.312,
  "Resende", -22.469, -44.447,
  "Nova Friburgo", -22.282, -42.531
)

simular_deslocamento <- function(est, semente = parametros$semente + 6) {
  set.seed(semente)
  km <- function(lat1, lon1, lat2, lon2) {
    rad <- pi / 180
    6371 * acos(pmin(1, sin(lat1 * rad) * sin(lat2 * rad) +
                       cos(lat1 * rad) * cos(lat2 * rad) * cos((lon2 - lon1) * rad)))
  }
  est |>
    mutate(campus = coalesce(unname(campus_unidade[unidade]), "Maracanã")) |>
    left_join(campi, by = "campus") |>
    group_by(campus) |>
    mutate(regiao = {
      # Estudantes moram mais perto do próprio campus; cotistas mais na periferia
      d <- km(regioes_rj$lat, regioes_rj$lon, first(lat_c), first(lon_c))
      w <- regioes_rj$peso * exp(-d / 35)
      sample(regioes_rj$regiao, n(), TRUE, w)
    }) |>
    ungroup() |>
    left_join(regioes_rj, by = "regiao") |>
    mutate(
      dist = km(lat, lon, lat_c, lon_c),
      # tempo em transporte público: espera + 2,2 min/km, com variação
      tempo_min = round(pmax(10, 15 + 2.2 * dist * runif(n(), 0.85, 1.25) +
                               8 * cotista + rnorm(n(), 0, 8)))
    ) |>
    select(matricula, ano, regiao, tipo_regiao = tipo, campus, cotista, impactado, turno,
           centro, unidade, curso_unidade, tempo_min)
}

# ------------------------------------------------------------------
# D7 – CAP-UERJ: reprovação (dados/cap/reprovacao.csv)
#   ano, estudante, grupo ("Cotistas ou vulneráveis" / "Demais"),
#   segmento, disciplina, reprovado (0/1)
# ------------------------------------------------------------------
simular_cap <- function(anos = parametros$anos_base, semente = parametros$semente + 7) {
  set.seed(semente)
  disciplinas <- tribble(
    ~disciplina, ~dificuldade,
    "Matemática", 0.13, "Língua Portuguesa", 0.07, "Física", 0.12, "Química", 0.11,
    "Biologia", 0.07, "História", 0.05, "Geografia", 0.05, "Língua Inglesa", 0.06,
    "Filosofia", 0.03, "Sociologia", 0.03, "Artes", 0.02, "Educação Física", 0.01
  )
  map(anos, function(a) {
    tibble(estudante = sprintf("CAP%d%04d", a, 1:900),
           grupo = sample(c("Cotistas ou vulneráveis", "Demais"), 900, TRUE, c(0.45, 0.55)),
           segmento = sample(c("Ensino Fundamental", "Ensino Médio"), 900, TRUE, c(0.6, 0.4))) |>
      crossing(disciplinas) |>
      mutate(ano = a,
             p = 0.35 * dificuldade * if_else(grupo == "Cotistas ou vulneráveis", 1.45 - 0.08 * (a - min(anos)), 1),
             reprovado = as.integer(runif(n()) < p)) |>
      select(ano, estudante, grupo, segmento, disciplina, reprovado)
  }) |>
    list_rbind()
}

# ------------------------------------------------------------------
# D8 – Pós-graduação (dados/pos/discentes.csv)
#   discente, programa, area, nivel (Mestrado/Doutorado), ano_ingresso,
#   cotista, titulado (0/1), meses_titulacao, prazo_meses, bolsa (0/1)
# ------------------------------------------------------------------
simular_pos <- function(anos = 2018:2026, semente = parametros$semente + 8) {
  set.seed(semente)
  programas <- tribble(
    ~programa, ~area,
    "PPG em Educação", "Ciências Humanas", "PPG em Saúde Coletiva", "Ciências da Saúde",
    "PPG em Direito", "Ciências Sociais Aplicadas", "PPG em Engenharia Mecânica", "Engenharias",
    "PPG em Letras", "Linguística, Letras e Artes", "PPG em Ciências Biológicas", "Ciências Biológicas",
    "PPG em História", "Ciências Humanas", "PPG em Economia", "Ciências Sociais Aplicadas",
    "PPG em Física", "Ciências Exatas e da Terra", "PPG em Serviço Social", "Ciências Sociais Aplicadas"
  )
  crossing(programas, ano_ingresso = anos, nivel = c("Mestrado", "Doutorado")) |>
    mutate(n = rpois(n(), if_else(nivel == "Mestrado", 18, 10))) |>
    uncount(n) |>
    mutate(
      discente = sprintf("POS%05d", row_number()),
      cotista = runif(n()) < pmin(0.15 + 0.025 * (ano_ingresso - min(anos)), 0.4),
      prazo_meses = if_else(nivel == "Mestrado", 24L, 48L),
      meses_titulacao = round(prazo_meses + rnorm(n(), 2 + 2 * cotista, 5)),
      tempo_disponivel = (2026 - ano_ingresso) * 12 + 6,
      titulado = as.integer(meses_titulacao <= tempo_disponivel & runif(n()) < 0.88 - 0.06 * cotista),
      meses_titulacao = if_else(titulado == 1L, meses_titulacao, NA_real_),
      bolsa = as.integer(runif(n()) < 0.45 + 0.05 * cotista)
    ) |>
    select(discente, programa, area, nivel, ano_ingresso, cotista, titulado,
           meses_titulacao, prazo_meses, bolsa)
}
