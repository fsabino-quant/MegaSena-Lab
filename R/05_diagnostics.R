# Diagnósticos e robustez do modelo principal (binomial negativa com offset).
# Executar a partir da raiz do projeto: source("R/05_diagnosticos.R")

source("R/04_modelos.R")  # cria d, principal e modelos

if (!requireNamespace("DHARMa", quietly = TRUE)) install.packages("DHARMa")
library(DHARMa)

dir.create("resultados", showWarnings = FALSE)

m <- modelos$binomial_negativa
if (is.null(m)) stop("A binomial negativa principal não convergiu.")

# 1. Resíduos simulados -------------------------------------------------------
set.seed(123)
res <- simulateResiduals(m, n = 1000)

png("resultados/diag_residuos.png", width = 2000, height = 1000, res = 180)
plot(res)
dev.off()

png("resultados/diag_dispersao.png", width = 1400, height = 1000, res = 180)
dispersao <- testDispersion(res)
dev.off()

png("resultados/diag_zeros.png", width = 1400, height = 1000, res = 180)
zeros <- testZeroInflation(res)
dev.off()

testes <- data.frame(
  teste       = c("dispersao", "excesso_de_zeros"),
  estatistica = c(unname(dispersao$statistic), unname(zeros$statistic)),
  p_valor     = c(dispersao$p.value, zeros$p.value)
)

# 2. Offset: coeficiente livre de log_apostas (compatível com 1?) -------------
m_livre <- modelos$binomial_negativa_volume_livre
if (is.null(m_livre)) stop("O modelo com volume livre não convergiu.")
ic_offset <- confint.default(m_livre)["log_apostas", ]

teste_offset <- data.frame(
  coeficiente = unname(coef(m_livre)["log_apostas"]),
  ic_inf      = ic_offset[[1]],
  ic_sup      = ic_offset[[2]]
)

# 3. Robustez do efeito das datas ---------------------------------------------
efeito <- function(amostra, dados, formula = principal) {
  fit <- MASS::glm.nb(formula, data = dados,
                      control = glm.control(maxit = 100))
  b <- coef(summary(fit))["n_aniversario", 1:2]
  data.frame(
    amostra   = amostra,
    razao     = exp(b[[1]]),
    ic_inf    = exp(b[[1]] - 1.96 * b[[2]]),
    ic_sup    = exp(b[[1]] + 1.96 * b[[2]]),
    n         = nobs(fit),
    convergiu = isTRUE(fit$converged)
  )
}

influentes <- order(cooks.distance(m), decreasing = TRUE)[1:10]

robustez <- rbind(
  efeito("completo", d),
  efeito("sem_virada", d[d$mega_virada == 0, ],
         update(principal, . ~ . - mega_virada)),
  efeito("sem_10_influentes", d[-influentes, ]),
  efeito("ate_2017", d[d$ano <= 2017, ]),
  efeito("de_2018", d[d$ano >= 2018, ])
)

# 4. Saídas -------------------------------------------------------------------
write.csv(testes, "resultados/diag_testes.csv", row.names = FALSE)
write.csv(teste_offset, "resultados/diag_offset.csv", row.names = FALSE)
write.csv(robustez, "resultados/diag_robustez.csv", row.names = FALSE)

print(testes)
print(teste_offset)
print(robustez)