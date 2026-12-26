source("00_config.R")
pacotes <- c("dplyr", "readr", "MASS", "broom", "ggplot2")
faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes)) install.packages(faltantes)
invisible(lapply(pacotes, library, character.only = TRUE))

d <- readr::read_csv("dados/processed/megasena_modelo.csv", show_col_types = FALSE) |>
  dplyr::filter(!is.na(ganhadores_sena), !is.na(n_aniversario))

# Modelo inicial associativo. Arrecadação é proxy imperfeita do volume de apostas.
# Não interpretar beta como efeito causal.
n_antes <- nrow(d)
d <- d |> dplyr::filter(!is.na(log_apostas))
message("Concursos sem arrecadação, excluídos: ", n_antes - nrow(d))

# Diagnóstico da amostra por ano.
por_ano <- d |>
  dplyr::group_by(ano) |>
  dplyr::summarise(concursos = dplyr::n(),
                   ganhadores = sum(ganhadores_sena),
                   arrec_min = min(arrecadacao),
                   arrec_mediana = stats::median(arrecadacao),
                   arrec_max = max(arrecadacao))
readr::write_csv(por_ano, "resultados/diagnostico_por_ano.csv")
print(as.data.frame(por_ano))

# Ano sem nenhum ganhador leva o efeito fixo a menos infinito e não informa beta1.
anos_zero <- por_ano$ano[por_ano$ganhadores == 0]
if (length(anos_zero)) {
  message("Anos sem ganhador, excluídos: ", paste(anos_zero, collapse = ", "))
  d <- d |> dplyr::filter(!ano %in% anos_zero)
}

# Principal: offset (ganhadores proporcionais ao nº de apostas equivalentes).
principal <- ganhadores_sena ~ n_aniversario + factor(ano) + mega_virada +
  offset(log_apostas)
# Sensibilidade: coeficiente do volume livre (sob escolhas uniformes, perto de 1).
livre <- ganhadores_sena ~ n_aniversario + log_apostas + factor(ano) + mega_virada

# A binomial negativa parte dos coeficientes do Poisson. Se um modelo falhar,
# os demais ainda são salvos.
ajustar <- function(formula, nome) {
  pois <- glm(formula, family = poisson, data = d,
              control = glm.control(maxit = 100))
  nb <- tryCatch(
    MASS::glm.nb(formula, data = d, start = coef(pois), init.theta = 1,
                 control = glm.control(maxit = 100)),
    error = function(e) {
      message("Binomial negativa (", nome, ") não convergiu: ", conditionMessage(e))
      NULL
    })
  list(poisson = pois, binomial_negativa = nb)
}
a <- ajustar(principal, "offset")
b <- ajustar(livre, "volume livre")
modelos <- Filter(Negate(is.null), list(
  poisson = a$poisson,
  binomial_negativa = a$binomial_negativa,
  poisson_volume_livre = b$poisson,
  binomial_negativa_volume_livre = b$binomial_negativa
))

for (nome in names(modelos)) {
  readr::write_csv(broom::tidy(modelos[[nome]], exponentiate = TRUE) |>
                     dplyr::mutate(
                       ic_inf = estimate * exp(-1.96 * std.error),
                       ic_sup = estimate * exp(1.96 * std.error)),
                   sprintf("resultados/modelo_%s.csv", nome))
}

diag <- tibble::tibble(
  modelo = names(modelos),
  n = vapply(modelos, nobs, numeric(1)),
  AIC = vapply(modelos, AIC, numeric(1)),
  convergiu = vapply(modelos, function(m) isTRUE(m$converged), logical(1)),
  dispersao_pearson = vapply(modelos, function(m)
    sum(residuals(m, type = "pearson")^2) / df.residual(m), numeric(1))
)
readr::write_csv(diag, "resultados/diagnosticos_modelos.csv")
print(as.data.frame(diag))
print(as.data.frame(dplyr::bind_rows(lapply(modelos, function(m) {
  co <- summary(m)$coefficients
  data.frame(beta1 = co["n_aniversario", 1], erro_padrao = co["n_aniversario", 2],
             p_valor = co["n_aniversario", 4])
}), .id = "modelo")))