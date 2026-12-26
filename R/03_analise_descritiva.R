source("00_config.R")
pacotes <- c("dplyr", "readr", "ggplot2", "tidyr")
faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes)) install.packages(faltantes)
invisible(lapply(pacotes, library, character.only = TRUE))

d <- readr::read_csv("dados/processed/megasena_modelo.csv", show_col_types = FALSE)

# Distribuição teórica de K = número de dezenas entre 1 e 31 em 6 dezenas:
# K ~ Hipergeométrica(N=60, M=31, n=6).
teorica <- tibble::tibble(
  n_aniversario = 0:6,
  prob_teorica = dhyper(0:6, m = 31, n = 29, k = 6)
)
observada <- d |>
  dplyr::count(n_aniversario) |>
  dplyr::mutate(freq_obs = n / sum(n),
                freq_esp = teorica$prob_teorica[match(n_aniversario, teorica$n_aniversario)])

readr::write_csv(observada, "resultados/distribuicao_aniversario.csv")

p1 <- ggplot(observada, aes(n_aniversario)) +
  geom_col(aes(y = freq_obs), fill = "#9b1c45", alpha = .8) +
  geom_point(aes(y = freq_esp), color = "#17324d", size = 3) +
  geom_line(aes(y = freq_esp, group = 1), color = "#17324d") +
  labs(x = "Quantidade de dezenas entre 1 e 31",
       y = "Frequência relativa",
       title = "Dezenas de aniversário nos sorteios",
       subtitle = "Barras: frequência observada; linha/pontos: probabilidade teórica") +
  theme_minimal(base_size = 12)
ggsave("resultados/distribuicao_aniversario.png", p1, width = 8, height = 5, dpi = 160)

# Frequências marginais das dezenas: diagnóstico exploratório, não previsão.
freq <- tibble::tibble(dezena = 1:60,
                       frequencia = as.integer(table(factor(as.vector(as.matrix(d[, paste0("d",1:6)])), levels = 1:60))))
readr::write_csv(freq, "resultados/frequencia_dezenas.csv")

# Teste de aderência à hipergeométrica (sorteios, não escolhas dos apostadores).
obs <- as.integer(table(factor(d$n_aniversario, levels = 0:6)))
set.seed(123)
teste <- chisq.test(obs, p = teorica$prob_teorica, simulate.p.value = TRUE, B = 10000)
readr::write_csv(tibble::tibble(qui_quadrado = unname(teste$statistic), p_valor = teste$p.value),
                 "resultados/teste_aderencia.csv")
