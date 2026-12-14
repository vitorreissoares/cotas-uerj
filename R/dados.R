# ==================================================================
# Leitura e preparação das bases do SAG (ingresso, conclusão, evasão)
# ==================================================================
#
# IMPORTANTE — as planilhas exportadas do SAG são CUMULATIVAS:
# o arquivo "2003" traz todos os estudantes com ano de ingresso
# >= 2003, o arquivo "2004" todos com ingresso >= 2004, e assim
# por diante. Somar os arquivos diretamente conta o mesmo
# estudante várias vezes (o de 2003 aparece em 1 arquivo, o de
# 2026 aparece em 24). Por isso os números ficavam inflados.
#
# O valor de cada ano é obtido pela diferença entre arquivos
# consecutivos:  valor(ano) = acumulado(ano) - acumulado(ano + 1).
#
# Verificação: para as coortes antigas,
#   ingressantes = concluintes + evadidos  (diferença de 0 a 5).
#
# Em conclusão e evasão o "ano" é o ANO DE INGRESSO (coorte), e
# não o ano em que o estudante concluiu ou evadiu.
# ==================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(stringr)
  library(readxl)
})

colunas_modalidade <- c(
  "não_cota", "cota_negro", "cota_rede_pública", "cota_deficiente",
  "cota_filho", "cota_indio", "cota_deficiente_ou_indigena",
  "cota_hipossuficencia", "cota_outras"
)

rotulos_modalidade <- c(
  "não_cota"                    = "Ampla concorrência",
  "cota_negro"                  = "Negros",
  "cota_rede_pública"           = "Rede pública",
  "cota_deficiente"             = "PcD",
  "cota_filho"                  = "Filhos de agentes de segurança",
  "cota_indio"                  = "Indígenas",
  "cota_deficiente_ou_indigena" = "Outras cotas",
  "cota_hipossuficencia"        = "Hipossuficiência",
  "cota_outras"                 = "Outras cotas"
)

ordem_cotas <- c(
  "Negros", "Rede pública", "PcD", "Indígenas",
  "Filhos de agentes de segurança", "Hipossuficiência", "Outras cotas"
)

# Paleta (azul = ampla, laranja = cotas; as demais cores nunca repetem
# esses dois tons, para não confundir a leitura)
cor_ampla <- "#257de0"
cor_cotas <- "#f47230"
cores_grupo <- c("Ampla concorrência" = cor_ampla, "Cotas" = cor_cotas)
cores_cotas <- setNames(
  c("#00b894", "#6a4ce2", "#f2a600", "#ee7fac", "#008a17", "#ec4647", "#8a8a8a"),
  ordem_cotas
)
cores_desfecho <- c(
  "Concluiu"              = "#00b894",
  "Evadiu"                = "#6a4ce2",
  "Sem desfecho (ativo)"  = "#c9c9c9"
)

# ------------------------------------------------------------------
# Lê uma pasta de planilhas cumulativas e devolve valores anuais
# em formato longo: ano, centro, unidade, curso, modalidade, n
# ------------------------------------------------------------------
ler_base_sag <- function(pasta) {
  arquivos <- list.files(pasta, pattern = "\\.xlsx$", full.names = TRUE)

  acumulado <- map(arquivos, function(arq) {
    # O ano vem do NOME do arquivo: a coluna "ano" do arquivo de
    # evasão de 2013 foi preenchida em série no Excel (2013, 2913,
    # 3813, ...), e o antigo filtro `ano <= 2026` descartava linhas.
    ano_arquivo <- as.integer(str_extract(basename(arq), "\\d{4}(?=\\.xlsx$)"))
    read_excel(arq) |>
      mutate(ano = ano_arquivo)
  }) |>
    list_rbind() |>
    mutate(
      curso = str_squish(curso) |> str_remove("\\.$"),
      across(all_of(colunas_modalidade), \(x) coalesce(as.numeric(x), 0))
    ) |>
    pivot_longer(all_of(colunas_modalidade), names_to = "modalidade", values_to = "acum") |>
    group_by(ano, centro, unidade, curso, modalidade) |>
    summarise(acum = sum(acum), .groups = "drop")

  anos <- sort(unique(acumulado$ano))

  # Garante uma linha para toda combinação curso x modalidade x ano
  # (curso ausente num arquivo = 0 acumulado) e faz a diferença.
  anual <- acumulado |>
    complete(nesting(centro, unidade, curso), modalidade, ano = anos,
             fill = list(acum = 0)) |>
    arrange(centro, unidade, curso, modalidade, ano) |>
    group_by(centro, unidade, curso, modalidade) |>
    mutate(n = acum - lead(acum, default = 0)) |>
    ungroup()

  if (any(anual$n < 0)) {
    warning("Diferenças negativas em ", pasta,
            ": verifique se os arquivos são mesmo cumulativos.")
  }

  anual |>
    select(-acum) |>
    mutate(
      curso_unidade = paste0(curso, " (", unidade, ")"),
      grupo = if_else(modalidade == "não_cota", "Ampla concorrência", "Cotas"),
      modalidade = unname(rotulos_modalidade[modalidade])
    ) |>
    group_by(ano, centro, unidade, curso, curso_unidade, grupo, modalidade) |>
    summarise(n = sum(n), .groups = "drop")
}

# ------------------------------------------------------------------
# Base única de trajetória por coorte
# ------------------------------------------------------------------
carregar_trajetoria <- function(raiz = ".") {
  ing  <- ler_base_sag(file.path(raiz, "dados/ingressante")) |> rename(ingressantes = n)
  conc <- ler_base_sag(file.path(raiz, "dados/conclusao"))   |> rename(concluintes = n)
  evas <- ler_base_sag(file.path(raiz, "dados/evasao"))      |> rename(evadidos = n)

  chaves <- c("ano", "centro", "unidade", "curso", "curso_unidade", "grupo", "modalidade")

  ing |>
    full_join(conc, by = chaves, relationship = "one-to-one") |>
    full_join(evas, by = chaves, relationship = "one-to-one") |>
    mutate(across(c(ingressantes, concluintes, evadidos), \(x) coalesce(x, 0))) |>
    filter(ano <= max(ing$ano))
}

# Agrega e calcula taxas para um conjunto de variáveis de agrupamento
resumir_taxas <- function(df, ...) {
  df |>
    group_by(...) |>
    summarise(across(c(ingressantes, concluintes, evadidos), sum), .groups = "drop") |>
    mutate(
      sem_desfecho = pmax(ingressantes - concluintes - evadidos, 0),
      taxa_conclusao = if_else(ingressantes > 0, concluintes / ingressantes, NA_real_),
      taxa_evasao    = if_else(ingressantes > 0, evadidos / ingressantes, NA_real_),
      taxa_ativos    = if_else(ingressantes > 0, sem_desfecho / ingressantes, NA_real_)
    )
}

# Coortes "consolidadas": até o último ano em que, no total da UERJ,
# no máximo 5% dos ingressantes ainda não tem desfecho registrado.
ultima_coorte_consolidada <- function(trajetoria, limite = 0.05) {
  t <- resumir_taxas(trajetoria, ano)
  max(t$ano[cumprod(t$taxa_ativos <= limite) == 1])
}
