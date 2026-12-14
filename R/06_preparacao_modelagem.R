# Objetivo: reproduzir a divisão por empresa, os cinco folds e a referência.
# Dependências: CSV validado no módulo 01, readr, dplyr, rsample e yardstick.
# Retorno: partições agrupadas e dados alinhados para os classificadores.

# As três métricas originais medem a curva precisão–revocação, a separação
# entre classes pela ROC e a proporção de acertos no limiar adotado.
calcular_metricas <- function(dados_avaliacao) {
  bind_rows(
    pr_auc(dados_avaliacao, truth = situacao, .pred_BAIXADA),
    roc_auc(dados_avaliacao, truth = situacao, .pred_BAIXADA),
    accuracy(dados_avaliacao, truth = situacao, .pred_classe)
  )
}

# Ajusta níveis usando apenas os dados de ajuste. Níveis inéditos na avaliação
# recebem a moda observada no ajuste. A floresta histórica manteve a ordem dos
# níveis nos folds, enquanto a logística e os ajustes finais usaram a moda como referência.
alinhar_categorias <- function(ajuste, avaliacao, preditores, reordenar = TRUE) {
  categoricas <- preditores[vapply(ajuste[preditores], is.factor, logical(1))]
  for (variavel in categoricas) {
    observadas <- droplevels(ajuste[[variavel]])
    referencia <- names(which.max(table(observadas)))
    valores <- as.character(avaliacao[[variavel]])
    valores[!valores %in% levels(observadas)] <- referencia
    ajuste[[variavel]] <- if (reordenar) relevel(observadas, ref = referencia) else observadas
    avaliacao[[variavel]] <- factor(valores, levels = levels(ajuste[[variavel]]))
  }
  list(ajuste = ajuste, avaliacao = avaliacao)
}

# Mantém BAIXADA como primeiro nível para a convenção de yardstick.
metricas_fold <- function(situacao, probabilidades, limiar) {
  stopifnot(all(is.finite(probabilidades)))
  calcular_metricas(tibble::tibble(
    situacao = situacao, .pred_BAIXADA = probabilidades,
    .pred_classe = factor(ifelse(probabilidades >= limiar, "BAIXADA", "ATIVA"),
                          levels = levels(situacao))
  ))
}

# A média resume os cinco folds. O erro-padrão descritivo é o desvio entre
# folds dividido pela raiz de cinco. A inferência final é agrupada por empresa.
resumir_validacao <- function(metricas) {
  metricas |> dplyr::group_by(.metric) |>
    dplyr::summarise(media = mean(.estimate), erro_padrao = sd(.estimate) / sqrt(dplyr::n()),
                     .groups = "drop")
}

preparar_modelagem <- function(config = configuracao) {
  library(readr)
  library(dplyr)
  library(rsample)
  library(yardstick)

  # Lê só as colunas usadas. O leitor original determina os níveis dos fatores.
  base_modelagem <- read_csv(
    config$base,
    col_types = cols_only(
      cnpj_basico = col_character(),
      situacao = col_factor(levels = c("BAIXADA", "ATIVA")),
      idade_estabelecimento = col_integer(),
      capital_social = col_double(),
      porte = col_factor(),
      tipo_estabelecimento = col_factor(),
      classe_cnae = col_factor(),
      municipio_codigo = col_factor(),
      natureza_juridica = col_factor()
    )
  )

  stopifnot(
    nrow(problems(base_modelagem)) == 0L,
    !anyNA(base_modelagem),
    all(is.finite(base_modelagem$capital_social)),
    all(base_modelagem$capital_social >= 0)
  )
  # log1p reduz a assimetria do capital e preserva os zeros.
  base_modelagem <- base_modelagem |>
    mutate(log_capital = log1p(capital_social)) |>
    select(-capital_social)

  # -------------------
  # Divisão por empresa e validação cruzada no treino

  set.seed(config$semente)
  divisao <- group_initial_split(base_modelagem, group = cnpj_basico, prop = 0.80)
  treino <- training(divisao)

  criar_folds_por_empresa <- function(dados, v = 5L) {
    # Distribui as empresas maiores primeiro e sorteia a ordem entre empates.
    empresas <- count(dados, cnpj_basico, name = "estabelecimentos")
    stopifnot(nrow(empresas) >= v)
    empresas <- empresas |>
      mutate(desempate = runif(n())) |>
      arrange(desc(estabelecimentos), desempate) |>
      mutate(fold = rep_len(seq_len(v), n()))

    fold_por_linha <- empresas$fold[match(dados$cnpj_basico, empresas$cnpj_basico)]
    particoes <- lapply(seq_len(v), function(fold) {
      make_splits(
        list(
          analysis = which(fold_por_linha != fold),
          assessment = which(fold_por_linha == fold)
        ),
        data = dados
      )
    })

    manual_rset(particoes, paste0("Fold", seq_len(v)))
  }

  set.seed(config$semente)
  folds <- criar_folds_por_empresa(treino)

  # A partição de análise de cada fold determina a prevalência da referência.
  metricas_referencia <- lapply(folds$splits, function(particao) {
    prevalencia <- mean(treino$situacao[as.integer(particao)] == "BAIXADA")
    classe_majoritaria <- if (prevalencia >= config$limiar) "BAIXADA" else "ATIVA"

    tibble::tibble(
      situacao = treino$situacao[as.integer(particao, data = "assessment")],
      .pred_BAIXADA = prevalencia,
      .pred_classe = factor(classe_majoritaria, levels = levels(treino$situacao))
    ) |>
      calcular_metricas()
  }) |>
    bind_rows()
  preditores <- c(
    "idade_estabelecimento", "log_capital", "porte", "tipo_estabelecimento",
    "classe_cnae", "municipio_codigo", "natureza_juridica"
  )
  limiar <- config$limiar
  ajuste_dados <- treino[c("situacao", preditores)]
  teste_final <- testing(divisao)
  stopifnot(!any(teste_final$cnpj_basico %in% treino$cnpj_basico))
  avaliacao_dados <- teste_final[preditores]
  stopifnot(nrow(teste_final) == 55925L, nrow(treino) == 223698L,
            length(unique(teste_final$cnpj_basico)) == 53145L)
  for (particao in folds$splits) {
    stopifnot(!any(treino$cnpj_basico[as.integer(particao)] %in%
                    treino$cnpj_basico[as.integer(particao, data = "assessment")]))
  }
  # O teste permanece na ordem original para pareamento e inferência posterior.
  list(folds = folds, preditores = preditores, limiar = limiar,
       chaves = teste_final[c("cnpj_basico", "situacao")],
       final = alinhar_categorias(ajuste_dados, avaliacao_dados, preditores),
       prevalencia_treino = mean(treino$situacao == "BAIXADA"),
       empresas_treino = length(unique(treino$cnpj_basico)),
       referencia = resumir_validacao(metricas_referencia))
}
