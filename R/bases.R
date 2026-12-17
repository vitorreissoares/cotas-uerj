# ==================================================================
# Carrega as bases de cada dimensão: dados reais (se o arquivo
# existir em dados/) ou simulação (R/simulacao.R).
# ==================================================================

source("R/dados.R")
source("R/parametros.R")
source("R/simulacao.R")
source("R/componentes.R")
source("R/fichas.R")

trajetoria <- carregar_trajetoria()

base_estudantes <- obter_dados("dados/estudantes/estudantes.csv",
                               function() simular_estudantes(trajetoria))
estudantes <- base_estudantes$dados
