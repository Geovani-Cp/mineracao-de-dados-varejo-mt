# Ponto de entrada. Abra a raiz no RStudio ou no Positron e use:
# source("executar_projeto.R")
# executar_projeto()
# O fluxo principal usa o CSV e gera as próprias saídas. As etapas 04 e 05
# são opcionais e usam os resultados do módulo 03 da mesma rodada.

arquivos_modulos <- function() {
  nomes <- c("configuracao", "importacao_validacao", "analise_exploratoria",
    "padronizacao_etaria", "logistica_descritiva", "suporte_robustez",
    "preparacao_modelagem", "regressao_logistica", "random_forest",
    "importancia_variaveis", "avaliacao_modelos", "testes_estatisticos",
    "tabelas_figuras")
  file.path("R", sprintf("%02d_%s.R", seq_along(nomes) - 1L, nomes))
}

executar_projeto <- function(complementares = FALSE, pasta = "resultados-modulares",
                            guardar = FALSE, retomar = FALSE) {
  modulos <- new.env(parent = environment(executar_projeto))
  for (arquivo in arquivos_modulos()) sys.source(arquivo, modulos)
  executar_modulos(modulos, complementares, pasta, guardar, retomar)
}

# Recebe o ambiente de funções dos módulos. O consolidado usa a mesma sequência.
executar_modulos <- function(modulos, complementares, pasta, guardar, retomar) {
  config <- modulos$configuracao
  pacotes <- c("readr", "dplyr", "ggplot2", "rsample", "yardstick", "ranger",
               "tibble", "scales", "stringr", "tidyr")
  if (complementares) pacotes <- c(pacotes, "data.table", "Matrix")
  ausentes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(ausentes)) stop("Instale os pacotes: ", paste(ausentes, collapse = ", "))

  etapa <- function(nome, expressao) {
    invisible(gc(reset = TRUE))
    message("Início do módulo ", nome)
    valor <- force(expressao)
    memoria <- gc()
    message("Módulo ", nome, " concluído. Heap R após coleta: ",
            round(sum(memoria[, 2])), " MiB.")
    valor
  }

  exploratoria <- file.path(pasta, "02_exploratoria")
  padronizacao <- file.path(pasta, "03_padronizacao")
  descritiva <- file.path(pasta, "04_logistica_descritiva")
  teste <- file.path(pasta, "10_teste")
  recorte <- etapa("01", modulos$executar_importacao_validacao(config))
  etapa("02", modulos$executar_analise_exploratoria(recorte, exploratoria))
  etapa("03", modulos$executar_padronizacao_etaria(recorte, padronizacao))
  if (complementares) {
    etapa("04", modulos$executar_logistica_descritiva(recorte, padronizacao, descritiva))
    etapa("05", modulos$executar_suporte_robustez(recorte, padronizacao, descritiva,
                                               file.path(pasta, "05_suporte_robustez")))
  }
  rm(recorte)
  invisible(gc())
  dir.create(teste, recursive = TRUE, showWarnings = FALSE)
  relatar_versoes <- data.frame(componente = c("R", pacotes),
    versao = c(as.character(getRversion()), vapply(pacotes, function(p)
      as.character(utils::packageVersion(p)), character(1))))
  modulos$gravar_tabela_teste(relatar_versoes, teste, "versoes")

  # A retomada salta somente os ajustes e as permutações e exige entradas,
  # funções e versões correspondentes. O arquivo contém resultados compactos.
  checkpoint <- file.path(pasta, "checkpoint_modelagem.rds")
  assinatura <- NULL
  if (guardar || retomar) {
    definicoes <- as.list(modulos)
    funcoes <- definicoes[vapply(definicoes, is.function, logical(1))]
    # Usa as funções científicas compartilhadas e ignora funções do lançador.
    nomes <- intersect(c("preparar_modelagem", "alinhar_categorias", "calcular_metricas",
      "metricas_fold", "resumir_validacao", "ajustar_logistica_preditiva",
      "ajustar_floresta_preditiva", "executar_importancia"), names(funcoes))
    assinatura <- list(dados = tools::md5sum(c(config$base, config$cnae)),
      config = config, versoes = relatar_versoes, codigo = lapply(funcoes[nomes], body),
      ambiente = list(plataforma = R.version$platform, BLAS = extSoftVersion()[["BLAS"]],
                      contrastes = getOption("contrasts"), rng = RNGkind()))
  }
  salvo <- if (retomar && file.exists(checkpoint)) readRDS(checkpoint) else NULL
  if (!is.null(salvo) && !identical(salvo$assinatura, assinatura)) {
    stop("Checkpoint incompatível. Execute com retomar = FALSE para recalcular.")
  }
  if (is.null(salvo)) {
    preparacao <- etapa("06", modulos$preparar_modelagem(config))
    logistica <- etapa("07", modulos$ajustar_logistica_preditiva(preparacao))
    floresta <- etapa("08", modulos$ajustar_floresta_preditiva(preparacao, config))
    importancia <- etapa("09", modulos$executar_importancia(preparacao, logistica,
                                                              floresta, config, teste))
    previsoes <- preparacao$chaves
    previsoes$prob_logistica <- logistica$p
    previsoes$prob_floresta <- floresta$p
    comparacao <- dplyr::bind_rows(Baseline = preparacao$referencia,
      Logística = logistica$validacao, Floresta = floresta$validacao, .id = "modelo")
    salvo <- list(assinatura = assinatura, comparacao = comparacao, importancia = importancia,
      avaliacao = list(previsoes = previsoes, limiar = preparacao$limiar,
        prevalencia_treino = preparacao$prevalencia_treino, empresas_treino = preparacao$empresas_treino))
    rm(preparacao, logistica, floresta)
    invisible(gc())
    if (guardar || retomar) {
      temporario <- tempfile(tmpdir = pasta)
      on.exit(unlink(temporario), add = TRUE)
      saveRDS(salvo, temporario)
      if (!file.rename(temporario, checkpoint)) stop("Falha ao gravar checkpoint.")
    }
  } else {
    message("Módulos 06 a 09 retomados do checkpoint.")
    modulos$gravar_tabela_teste(salvo$importancia$permutacoes, teste, "importancia_permutacoes")
    modulos$gravar_tabela_teste(salvo$importancia$resumo, teste, "importancia")
  }
  modulos$gravar_tabela_teste(salvo$comparacao, teste, "validacao_cruzada")
  avaliacao <- etapa("10", modulos$avaliar_modelos(salvo$avaliacao, teste))
  etapa("11", modulos$executar_testes_preditivos(avaliacao, config, teste))
  etapa("12", modulos$exportar_resultados(exploratoria, padronizacao, teste,
                                         file.path(pasta, "12_artigo")))
  invisible(avaliacao$metricas)
}
