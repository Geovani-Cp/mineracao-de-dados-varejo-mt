# Objetivo: reproduzir a logística binomial preditiva nos cinco folds e no treino completo.
# Dependências: dados do módulo 06. Retorno: métricas por fold, probabilidades
# do teste e modelo final, usado temporariamente para as permutações.

ajustar_logistica_preditiva <- function(preparacao) {
  # A resposta lógica vale TRUE para BAIXADA. O logito é linear nos preditores.
  formula <- reformulate(preparacao$preditores, response = quote(I(situacao == "BAIXADA")))
  metricas <- lapply(preparacao$folds$splits, function(particao) {
    # A preparação de níveis é aprendida separadamente dentro de cada fold.
    dados <- alinhar_categorias(rsample::analysis(particao), rsample::assessment(particao),
                                preparacao$preditores)
    ajuste <- glm(formula, data = dados$ajuste, family = binomial())
    stopifnot(ajuste$converged)
    p <- predict(ajuste, newdata = dados$avaliacao, type = "response")
    metricas_fold(dados$avaliacao$situacao, p, preparacao$limiar)
  })
  # O ajuste definitivo usa todo o treino e preserva a ordem das linhas de teste.
  modelo <- glm(formula, data = preparacao$final$ajuste, family = binomial())
  stopifnot(modelo$converged)
  p <- predict(modelo, newdata = preparacao$final$avaliacao, type = "response")
  stopifnot(all(is.finite(p)))
  list(modelo = modelo, p = p, validacao = resumir_validacao(dplyr::bind_rows(metricas)))
}
