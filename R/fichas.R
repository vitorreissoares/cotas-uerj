# ==================================================================
# Fichas de indicadores, transcritas do "Manual de Indicadores –
# Proiniciar" (PR4/DEPAFIRMA). Campos vazios aparecem como
# "a definir" no painel.
# ==================================================================

fichas <- list(

  # ---------------- Dimensão 1 – Série histórica ----------------
  ingresso = list(
    "Objetivo" = "Monitorar a participação de estudantes ingressantes por cotas",
    "Tipo" = "Resultado",
    "Meta(s)" = "Ampliar em <strong>[A DEFINIR]</strong> a taxa de ingresso",
    "O que mede" = "% de ingressantes por cotas em relação ao total de ingressantes",
    "Periodicidade" = "Anual", "Linha de base" = "2024–2026",
    "Polaridade" = "Maior é melhor",
    "Ações vinculadas" = "Políticas de acesso e permanência",
    "Agenda transversal" = "Equidade e Inclusão", "Série histórica" = "2003–2026",
    "Memória de cálculo" = "(Ingressantes cotistas / Total de ingressantes) × 100",
    "Fonte de dados" = "SAG – Relatório EA00122", "Unidade de medida" = "Percentual",
    "Responsável" = "COOGBA", "Método de coleta" = "Extração dos sistemas institucionais",
    "Observações" = "Análise por modalidade de cota, centro setorial, unidade e curso"
  ),
  conclusao = list(
    "Objetivo" = "Monitorar o êxito acadêmico dos estudantes cotistas",
    "Tipo" = "Resultado",
    "Meta(s)" = "Ampliar em <strong>[A DEFINIR]</strong> a taxa de conclusão",
    "O que mede" = "% de cotistas que concluíram o curso",
    "Periodicidade" = "Anual", "Linha de base" = "2024–2026",
    "Polaridade" = "Maior é melhor", "Ações vinculadas" = "Políticas de permanência",
    "Agenda transversal" = "Equidade e Inclusão", "Série histórica" = "2003–2026",
    "Memória de cálculo" = "(Concluintes cotistas / Ingressantes da coorte) × 100",
    "Fonte de dados" = "SAG – Relatório EA00125", "Unidade de medida" = "Percentual",
    "Responsável" = "COOGBA", "Método de coleta" = "Extração dos sistemas institucionais",
    "Observações" = "Análise por modalidade de cota, centro setorial, unidade e curso"
  ),
  evasao = list(
    "Objetivo" = "Monitorar a evasão entre estudantes cotistas",
    "Tipo" = "Resultado",
    "Meta(s)" = "Reduzir em <strong>[A DEFINIR]</strong> a taxa de evasão",
    "O que mede" = "% de cotistas evadidos",
    "Periodicidade" = "Semestral", "Linha de base" = "2024–2026",
    "Polaridade" = "Menor é melhor", "Ações vinculadas" = "Acompanhamento da permanência",
    "Agenda transversal" = "Equidade e Inclusão", "Série histórica" = "2003–2026",
    "Memória de cálculo" = "(Evadidos cotistas / Total de cotistas matriculados) × 100",
    "Fonte de dados" = "SAG – Relatório EA00124", "Unidade de medida" = "Percentual",
    "Responsável" = "COOGBA", "Método de coleta" = "Extração dos sistemas institucionais",
    "Observações" = "Análise por modalidade de cota, centro setorial, unidade e curso"
  ),

  # ---------------- Dimensão 2 – Formulário de perfil ----------------
  impacto = list(
    "Nome do indicador" = "Taxa de Impacto das Atividades do Proiniciar na Integralização dos Estudantes",
    "Objetivo" = "Avaliar o impacto da participação nas atividades do Proiniciar sobre, por exemplo, a integralização dos estudantes, comparando participantes e não participantes",
    "Tipo" = "Impacto",
    "Meta(s)" = "Melhorar as taxas médias dos participantes em relação a fatores de observação da política: integralização, evasão, participação em projetos, CR, desempenho acadêmico",
    "O que mede" = "Diferença entre as médias dos participantes do Proiniciar e as médias de cotistas e não cotistas em situação de vulnerabilidade socioeconômica verificada pelo DEPACESSO/PR4",
    "Periodicidade" = "Anual", "Linha de base" = "2024–2026",
    "Polaridade" = "A depender do fator de observação (ex.: evasão, menor é melhor; CR, maior é melhor)",
    "Ações vinculadas" = "Atividades de apoio e formativas e acompanhamento da permanência desenvolvidos pelo Proiniciar",
    "Agenda transversal" = "Equidade e Inclusão", "Série histórica" = "2024–2026",
    "Memória de cálculo" = "Taxa média de integralização dos participantes − Taxa média de integralização dos não participantes",
    "Fonte de dados" = "SAG + DEP + COOIACA + COOGBA (demais setores a listar)",
    "Unidade de medida" = "Pontos percentuais", "Responsável" = "COOIACA",
    "Método de coleta" = "Cruzamento dos registros de participação no Proiniciar com os dados acadêmicos de integralização e/ou outros",
    "Observações" = "Análise por centro, unidade, curso e demais recortes. Resultado positivo: maior integralização entre participantes; negativo: maior entre não participantes"
  ),

  # ---------------- Dimensão 3 – IPA ----------------
  ipa = list(
    "Código" = "IR-08",
    "Nome do indicador" = "Índice de Participação em Projetos Acadêmicos (IPA)",
    "Tipo" = "Impacto",
    "Objetivo" = "Inferir a representatividade de estudantes cotistas na participação em projetos acadêmicos",
    "O que mede" = "Taxa de participação de estudantes cotistas em projetos acadêmicos",
    "Memória de cálculo" = "IPA = (Bolsistas cotistas ÷ Total de bolsistas) ÷ (Total de cotistas ÷ Total de estudantes)",
    "Unidade" = "Índice", "Periodicidade" = "Anual", "Linha de base" = "2026",
    "Meta" = "IPA = 1",
    "Polaridade" = "1 = participação proporcional; &lt; 1 = sub-representação; &gt; 1 = sobrerrepresentação",
    "Fonte" = "Cetreina + DCARH + DEPAFIRMA", "Responsável" = "COOGBA",
    "Ações vinculadas" = "Pesquisa", "Agenda" = "Equidade", "Método" = "Integração",
    "Observações" = "Para alcançar o resultado é necessário alinhamento com a PR-1"
  ),

  # ---------------- Dimensão 4 – Integralização ----------------
  integralizacao = list(
    "Nome do indicador" = "Tempo Médio para Conclusão de Estudantes Cotistas",
    "Objetivo" = "Monitorar a eficiência da trajetória", "Tipo" = "Resultado",
    "Meta(s)" = "Reduzir o tempo médio em <strong>[A DEFINIR]</strong> por ano",
    "O que mede" = "Número médio de semestres até a conclusão",
    "Periodicidade" = "Anual", "Linha de base" = "2026", "Polaridade" = "Menor é melhor",
    "Ações vinculadas" = "Gestão acadêmica", "Agenda transversal" = "Equidade",
    "Série histórica" = "Anual",
    "Memória de cálculo" = "Σ semestres dos concluintes / Nº de concluintes",
    "Fonte de dados" = "DEP + COOGBA", "Unidade de medida" = "Semestres",
    "Responsável" = "COOGBA e COOIACA",
    "Método de coleta" = "Extração dos sistemas institucionais",
    "Observações" = "Permite análise por centro setorial, unidade acadêmica e curso"
  ),

  # ---------------- Dimensão 5 – CR ----------------
  cr = list(
    "Nome do indicador" = "Diferença entre o CR Médio de Cotistas e Não Cotistas",
    "Tipo" = "Resultado",
    "Objetivo" = "Avaliar a redução das diferenças de desempenho",
    "O que mede" = "Distância entre os CR médios dos dois grupos",
    "Memória de cálculo" = "Diferença de CR = CR médio dos não cotistas − CR médio dos cotistas",
    "Unidade de medida" = "Pontos de CR", "Periodicidade" = "Semestral",
    "Linha de base" = "2026",
    "Meta" = "Redução de <strong>[A DEFINIR]</strong> da diferença entre CRs por ano",
    "Polaridade" = "Igual é melhor (diferença próxima de zero)",
    "Fonte de dados" = "PR-1 + COOGBA", "Responsável" = "COOGBA",
    "Ações vinculadas" = "Equidade", "Agenda transversal" = "Inclusão",
    "Método de coleta" = "Comparação estatística",
    "Observações" = "Valores próximos de zero indicam maior equidade"
  ),

  # ---------------- Dimensão 6 – Georreferenciamento ----------------
  geo = list(
    "Nome do indicador" = "Tempo Médio Estimado de Deslocamento por Região mais Ocupada por Cotistas e Impactados pelo Proiniciar",
    "Objetivo" = "Estimar o tempo de deslocamento entre a residência e o campus nas regiões de maior concentração de cotistas e impactados pelo Proiniciar, para subsidiar ações de permanência",
    "Tipo" = "Contexto (diagnóstico)",
    "Meta(s)" = "<strong>[A DEFINIR]</strong>. Por ser diagnóstico, pode não ter meta numérica.",
    "O que mede" = "Tempo médio estimado, em transporte público, entre o local de residência e o campus de vínculo do curso, nas regiões que concentram a maior parte dos cotistas e impactados",
    "Periodicidade" = "Anual", "Linha de base" = "2024–2026", "Polaridade" = "Menor é melhor",
    "Ações vinculadas" = "Auxílio transporte, assistência estudantil, alimentação no RU, organização de horários e oferta de atividades do Proiniciar",
    "Agenda transversal" = "Equidade e Inclusão", "Série histórica" = "2024–2026",
    "Memória de cálculo" = "TMD<sub>r</sub> = soma do tempo estimado de deslocamento dos estudantes da região r / Nº de estudantes da região r",
    "Fonte de dados" = "SAG (endereço/CEP e campus do curso) + registros do Proiniciar + dados abertos de transporte público (GTFS)",
    "Unidade de medida" = "Minutos", "Responsável" = "COOIACA",
    "Método de coleta" = "Geocodificação dos endereços e cálculo de rotas em transporte público",
    "Observações" = "Permite análise por campus, turno, centro setorial, unidade e curso. O mapa de densidade é produto de apoio e não indicador. O tempo é estimado, não observado"
  )
)
