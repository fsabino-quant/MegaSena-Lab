source("00_config.R")

pacotes <- c("httr2", "jsonlite", "dplyr", "purrr", "tibble", "stringr", "readr")
faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes)) install.packages(faltantes)
invisible(lapply(pacotes, library, character.only = TRUE))

# A rota abaixo é utilizada pelo Portal de Loterias da CAIXA, mas não é
# uma API formalmente documentada. Fazer coleta moderada e preservar JSON bruto.
baixar_texto <- function(url) {
  req <- httr2::request(url) |>
    httr2::req_user_agent("ALEA-MegaSenaLab/0.2 (pesquisa acadêmica)") |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3)
  httr2::resp_body_string(httr2::req_perform(req))
}
ler_json <- function(txt) jsonlite::fromJSON(txt, simplifyVector = FALSE)
salvar_texto <- function(txt, destino) writeLines(enc2utf8(txt), destino, useBytes = TRUE)
numero <- function(v) if (length(v) == 0) NA_real_ else as.numeric(v)

extrair_campo <- function(x, candidatos) {
  for (nm in candidatos) {
    if (!is.null(x[[nm]])) return(x[[nm]])
  }
  NULL
}

# O último concurso informa o número mais recente.
txt_ultimo <- baixar_texto(URL_BASE)
ultimo <- ler_json(txt_ultimo)
n_ultimo <- as.integer(extrair_campo(ultimo, c("numero", "numeroConcurso", "numero_concurso")))
if (length(n_ultimo) != 1 || is.na(n_ultimo)) stop("Não foi possível identificar o último concurso.")
salvar_texto(txt_ultimo, "dados/raw/ultimo_concurso.json")

normalizar_concurso <- function(x) {
  dezenas <- extrair_campo(x, c("listaDezenas", "dezenas", "lista_dezenas"))
  if (is.null(dezenas) || length(dezenas) != 6) {
    stop("Campo de dezenas ausente ou inesperado. JSON não será silenciosamente descartado.")
  }
  dezenas <- as.integer(unlist(dezenas))

  premiacao <- extrair_campo(x, c("listaRateioPremio", "premiacao", "premiacaoFaixas"))
  sena <- purrr::detect(premiacao, ~ identical(.x$descricaoFaixa, "6 acertos"))
  if (is.null(sena)) {
    stop("Faixa da Sena não encontrada no concurso ", x$numero)
  }
  ganhadores <- numero(extrair_campo(sena, c("numeroDeGanhadores", "ganhadores")))
  if (is.na(ganhadores)) stop("Número de ganhadores ausente no concurso ", x$numero)

  tibble::tibble(
    concurso = as.integer(extrair_campo(x, c("numero", "numeroConcurso", "numero_concurso"))),
    data = as.character(extrair_campo(x, c("dataApuracao", "data_concurso", "data"))),
    d1 = dezenas[1], d2 = dezenas[2], d3 = dezenas[3],
    d4 = dezenas[4], d5 = dezenas[5], d6 = dezenas[6],
    ganhadores_sena = ganhadores,
    arrecadacao = numero(extrair_campo(x, c("valorArrecadado", "arrecadacao"))),
    premio_sena = numero(extrair_campo(sena, c("valorPremio", "premio"))),
    acumulou = as.logical(extrair_campo(x, c("acumulado", "acumulou")))
  )
}

# Coleta incremental: preserva um JSON por concurso e permite retomar.
for (k in seq_len(n_ultimo)) {
  destino <- sprintf("dados/raw/concurso_%04d.json", k)
  if (file.exists(destino)) next
  message("Baixando concurso ", k, "/", n_ultimo)
  txt <- tryCatch({ t <- baixar_texto(paste0(URL_BASE, "/", k)); ler_json(t); t },
                  error = function(e) {
                    warning("Falha no concurso ", k, ": ", conditionMessage(e))
                    NULL
                  })
  if (!is.null(txt)) salvar_texto(txt, destino)
  Sys.sleep(PAUSA_SEGUNDOS)
}

arquivos <- list.files("dados/raw", pattern = "^concurso_[0-9]+\\.json$", full.names = TRUE)
objetos <- purrr::map(arquivos, ~ jsonlite::fromJSON(.x, simplifyVector = FALSE))
base <- purrr::map_dfr(objetos, normalizar_concurso) |>
  dplyr::arrange(concurso) |>
  dplyr::distinct(concurso, .keep_all = TRUE)

faltam <- setdiff(seq_len(n_ultimo), base$concurso)
if (length(faltam)) {
  stop("Base incompleta, faltam ", length(faltam), " concursos: ",
       paste(head(faltam, 20), collapse = ", "), ". Rode novamente para retomar.")
}

readr::write_csv(base, "dados/processed/megasena_historico.csv", na = "")
message("Base salva: ", nrow(base), " concursos.")
