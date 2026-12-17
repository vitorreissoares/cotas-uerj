# ==================================================================
# Parâmetros das fichas de indicadores (Manual de Indicadores –
# Proiniciar). Edite aqui as metas quando forem definidas pela
# Diretoria: com meta = NA o painel mostra "a definir".
# ==================================================================

parametros <- list(
  # Semente das simulações: mesma semente = mesmos números a cada render
  semente = 2026,

  # Linha de base comum às fichas de 2024–2026
  anos_base = 2024:2026,

  # Regras de pequenos números (seção 2.3 do manual)
  n_minimo_publicar = 10,   # n < 10: não publicar (agregar ao nível superior)
  n_minimo_confiavel = 30,  # 10 <= n < 30: publicar com sinalização

  # Metas (NA = a definir)
  metas = list(
    ingresso_cotistas   = NA,  # ampliar em X p.p.
    conclusao_cotistas  = NA,
    evasao_cotistas     = NA,
    impacto_proiniciar  = NA,
    tempo_conclusao     = NA,  # reduzir X semestres por ano
    diferenca_cr        = NA,  # reduzir X pontos por ano
    tempo_deslocamento  = NA
  ),

  # IPA: meta = 1 com faixa de tolerância (proposta, a validar)
  ipa_meta = 1,
  ipa_faixa = c(0.9, 1.1),

  # Região "mais ocupada": regiões que somam esta fração dos
  # cotistas e impactados (seção 8.3)
  geo_fracao_concentracao = 0.5
)
