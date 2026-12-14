# Objetivo: validar e ajustar a floresta probabilística com os parâmetros originais.
# Dependências: módulo 06 e ranger. Retorno: métricas por fold resumidas,
# probabilidades no teste e floresta final para importância por permutação.

ajustar_floresta_preditiva <- function(preparacao, config = configuracao, progresso = message) {
  formula <- reformulate(preparacao$preditores, response = "situacao")
  ajustar <- function(dados, semente) {
    # probability retorna uma probabilidade por classe. order aplica a ordenação
    # interna original aos fatores. As duas threads limitam o paralelismo.
    ranger::ranger(formula, data = dados, probability = TRUE,
                   num.trees = config$arvores_floresta, respect.unordered.factors = "order",
                   num.threads = config$threads_floresta, seed = semente)
  }
  prever <- function(modelo, dados) {
    predict(modelo, data = dados, num.threads = config$threads_floresta)$predictions[, "BAIXADA"]
  }
  metricas <- lapply(seq_along(preparacao$folds$splits), function(i) {
    particao <- preparacao$folds$splits[[i]]
    dados <- alinhar_categorias(rsample::analysis(particao), rsample::assessment(particao),
                                preparacao$preditores, reordenar = FALSE)
    # Cada fold tem a semente histórica 2026 + índice. O teste fica reservado.
    modelo <- ajustar(dados$ajuste[c("situacao", preparacao$preditores)], config$semente + i)
    p <- prever(modelo, dados$avaliacao[preparacao$preditores])
    rm(modelo, dados)
    invisible(gc())
    progresso("Random Forest: fold ", i, " concluído.")
    metricas_fold(rsample::assessment(particao)$situacao, p, preparacao$limiar)
  })
  # Somente a floresta final permanece em memória para o módulo 09.
  modelo <- ajustar(preparacao$final$ajuste, config$semente)
  p <- prever(modelo, preparacao$final$avaliacao)
  stopifnot(all(is.finite(p)))
  list(modelo = modelo, p = p, validacao = resumir_validacao(dplyr::bind_rows(metricas)))
}
