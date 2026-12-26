source("00_config.R")
pacotes <- c("dplyr", "readr", "tidyr", "lubridate")
faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes)) install.packages(faltantes)
invisible(lapply(pacotes, library, character.only = TRUE))

base <- readr::read_csv("dados/processed/megasena_historico.csv", show_col_types = FALSE)

dezenas <- as.matrix(base[, paste0("d", 1:6)])
if (any(is.na(dezenas)) || any(dezenas < 1 | dezenas > 60)) {
  stop("Dezenas ausentes ou fora do intervalo 1–60.")
}
if (any(apply(dezenas, 1, function(z) length(unique(z)) != 6))) {
  stop("Há concursos com dezenas repetidas.")
}

base_modelo <- base |>
  dplyr::mutate(
    data = suppressWarnings(lubridate::dmy(data)),
    n_aniversario = rowSums(dezenas >= 1 & dezenas <= 31),
    soma_dezenas = rowSums(dezenas),
    n_consecutivos = apply(dezenas, 1, function(z) sum(diff(sort(z)) == 1)),
    n_pares = rowSums(dezenas %% 2 == 0),
    log_arrecadacao = ifelse(arrecadacao > 0, log(arrecadacao), NA_real_),
    log_premio_sena = ifelse(premio_sena > 0, log(premio_sena), NA_real_),
    mega_virada = concurso %in% CONCURSOS_VIRADA,
    # A Virada sorteada em 1º de janeiro pertence à edição do ano anterior.
    ano = lubridate::year(data - ifelse(mega_virada, 1, 0)),
    mes = lubridate::month(data),
    preco = PRECOS$preco[findInterval(data, PRECOS$inicio)],
    log_apostas = ifelse(arrecadacao > 0, log(arrecadacao / preco), NA_real_)
  ) |>
  dplyr::arrange(concurso)

if (any(is.na(base_modelo$data))) stop("Há datas que não puderam ser lidas.")
virada <- base_modelo[base_modelo$mega_virada, ]
erradas <- virada$concurso[!format(virada$data, "%m-%d") %in% c("12-31", "01-01")]
if (length(erradas)) {
  stop("Revise CONCURSOS_VIRADA: ", paste(erradas, collapse = ", "))
}

readr::write_csv(base_modelo, "dados/processed/megasena_modelo.csv", na = "")
