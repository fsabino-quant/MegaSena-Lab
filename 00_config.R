# Mega-Sena — Efeito aniversário
# ALEA | Applied Research & Analytics

options(stringsAsFactors = FALSE)
dir.create("dados/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("dados/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados", recursive = TRUE, showWarnings = FALSE)

URL_BASE <- "https://servicebus2.caixa.gov.br/portaldeloterias/api/megasena"
PAUSA_SEGUNDOS <- 0.35

# Concursos da Mega da Virada (o 3100 é o de 01/01/2027).
# 02_construir_variaveis.R confere as datas e para se algum número não bater.
CONCURSOS_VIRADA <- c(1035, 1140, 1245, 1350, 1455, 1560, 1665, 1775, 1890,
                      2000, 2110, 2220, 2330, 2440, 2550, 2670, 2810, 2955, 3100)

# Preço da aposta simples (R$) por data de vigência.
# CONFERIR em fonte oficial: datas anteriores a 2009 são aproximadas.
PRECOS <- data.frame(
  inicio = as.Date(c("1996-01-01", "2003-01-01", "2008-01-01", "2009-09-12",
                     "2014-05-11", "2015-05-24", "2019-11-10", "2023-04-30",
                     "2025-07-09")),
  preco  = c(1.00, 1.50, 1.75, 2.00, 2.50, 3.50, 4.50, 5.00, 6.00)
)
