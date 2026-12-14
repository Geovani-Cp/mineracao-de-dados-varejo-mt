# Objetivo: reproduzir as três permutações por preditor nos mesmos registros de teste.
# Dependências: preparação e os dois modelos finais dos módulos 06 a 08.
# Saídas: quedas individuais e médias de AUC. Modelos podem ser liberados em seguida.

executar_importancia <- function(preparacao, logistica, floresta, config = configuracao,
                                 pasta = "resultados-modulares/10_teste") {
  situacao <- preparacao$chaves$situacao
  orig <- list(Logística = logistica$p, Floresta = floresta$p)
  auc_original <- vapply(orig, function(p) yardstick::roc_auc_vec(situacao, p), numeric(1))
  # Uma mesma permutação alimenta os dois modelos. Os demais preditores
  # permanecem fixos e não há novo treinamento ou escolha de limiar.
  set.seed(config$semente)
  imp <- do.call(rbind, lapply(preparacao$preditores, function(v) {
    do.call(rbind, lapply(seq_len(3L), function(rep) {
      novo <- preparacao$final$avaliacao
      novo[[v]] <- novo[[v]][sample.int(nrow(novo))]
      p <- list(
        Logística = predict(logistica$modelo, newdata = novo, type = "response"),
        Floresta = predict(floresta$modelo, data = novo,
                           num.threads = config$threads_floresta)$predictions[, "BAIXADA"]
      )
      do.call(rbind, lapply(names(p), function(m) {
        data.frame(modelo = m, variavel = v, repeticao = rep,
                   queda_auc = auc_original[[m]] - yardstick::roc_auc_vec(situacao, p[[m]]))
      }))
    }))
  }))

  # O intervalo mínimo–máximo descreve as três permutações. A média, em
  # unidades de AUC, resume a queda de desempenho após embaralhar o preditor.
  im <- dplyr::summarise(dplyr::group_by(imp, modelo, variavel),
    minimo=min(queda_auc), maximo=max(queda_auc), queda_auc=mean(queda_auc),.groups="drop")
  gravar_tabela_teste(imp, pasta, "importancia_permutacoes")
  gravar_tabela_teste(im, pasta, "importancia")
  invisible(list(resumo = im, permutacoes = imp))
}
