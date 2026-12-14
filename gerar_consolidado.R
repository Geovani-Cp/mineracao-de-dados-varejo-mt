# Gera um R único a partir dos módulos e do lançador, sem ajustar modelos.
# Uso na raiz: source("gerar_consolidado.R"); gerar_consolidado().
# O consolidado roda com source() a partir da pasta que contém os CSVs.

gerar_consolidado <- function(destino = "02_Analise_Varejo_MT.R") {
  ambiente <- new.env()
  sys.source("executar_projeto.R", ambiente)
  modulos <- ambiente$arquivos_modulos()
  ler <- function(f) readLines(f, warn = FALSE, encoding = "UTF-8")
  # Inclui somente os leitores e validadores usados pelo módulo 01.
  auxiliares <- ler("R/projeto.R")
  fim <- grep("^# O cache", auxiliares)[1L] - 1L
  stopifnot(!is.na(fim))
  blocos <- lapply(modulos, ler)
  indice <- grep("01_importacao_validacao", modulos)
  linha <- grep('source("R/projeto.R", local = TRUE)', blocos[[indice]], fixed = TRUE)
  stopifnot(length(linha) == 1L)
  blocos[[indice]][linha] <- "  # Os leitores e validadores estão incorporados acima."
  codigo <- c(
    "# Versão consolidada gerada a partir dos módulos. Execute com source() na raiz.",
    "# Os CSVs base_final_v2.csv e dicionario-cnae.csv devem estar na pasta de trabalho.",
    "local({",
    auxiliares[seq_len(fim)], unlist(blocos, use.names = FALSE),
    ler("executar_projeto.R"),
    "  executar_modulos(environment(), complementares = FALSE,",
    '                   pasta = "resultados-modulares", guardar = FALSE, retomar = FALSE)',
    "})"
  )
  # O parse valida a sintaxe sem executar nenhuma etapa.
  invisible(parse(text = codigo, keep.source = FALSE))
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(codigo), destino, useBytes = TRUE)
  invisible(destino)
}
