# Objetivo: avaliar os dois modelos e a referência no teste pareado reservado.
# Dependências: probabilidades e chaves produzidas nos módulos 06 a 08, yardstick e readr.
# Saídas: métricas, amostra, matrizes, acertos pareados, curva ROC e insumos do módulo 11.

# Grava tabelas de teste sem arredondamento em um diretório escolhido pelo usuário.
gravar_tabela_teste <- function(x, pasta, nome) {
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(x, file.path(pasta, paste0(nome, ".csv")), na = "")
}


# Ordena os escores uma vez. Grupos consecutivos de valores iguais representam empates.
ordenar_escores <- function(p, y) {
  o <- order(p)
  list(o = o, g = cumsum(c(TRUE, diff(p[o]) != 0)), y = y[o])
}

# A AUC de Mann–Whitney mede a fração de pares positivo–negativo corretamente
# ordenados. O peso representa multiplicidade e cada empate conta meia vitória.
auc_pesada <- function(ordenado, w) {
  yy <- ordenado$y
  ww <- w[ordenado$o]
  contagem <- rowsum(cbind(ww * yy, ww * !yy), ordenado$g, reorder = FALSE)
  pos <- contagem[, 1]
  neg <- contagem[, 2]
  sum(pos * (cumsum(neg) - .5 * neg)) / (sum(pos) * sum(neg))
}

# VP e VN são acertos, FP e FN são erros. O limiar só afeta as métricas de
# classificação. O Brier é o erro quadrático médio das probabilidades.
calcular <- function(y, p, corte, w, ordenado) {
  acima <- p >= corte
  vp <- sum(w[y & acima]); fp <- sum(w[!y & acima])
  fn <- sum(w[y & !acima]); vn <- sum(w[!y & !acima])
  c(acuracia=(vp+vn)/sum(w), precisao=vp/(vp+fp), sensibilidade=vp/(vp+fn),
    especificidade=vn/(vn+fp), F1=2*vp/(2*vp+fp+fn),
    ROC_AUC=auc_pesada(ordenado,w), Brier=sum(w*(p-y)^2)/sum(w))
}

avaliar_modelos <- function(resultado, pasta = "resultados-modulares/10_teste") {
  gravar <- function(x, nome) gravar_tabela_teste(x, pasta, nome)
  # Preserva uma linha por estabelecimento e a mesma ordem para os modelos.
  z <- resultado$previsoes
  y <- z$situacao == "BAIXADA"
  limiar <- resultado$limiar
  probs <- list(Baseline=rep(resultado$prevalencia_treino,nrow(z)),
                Logística=z$prob_logistica, Floresta=z$prob_floresta)
  ordens <- lapply(probs, ordenar_escores, y=y)
  uns <- rep(1,nrow(z))
  metricas <- do.call(rbind,lapply(names(probs), function(m) {
    data.frame(modelo=m, as.list(calcular(y,probs[[m]],limiar,uns,ordens[[m]])))
  }))
  stopifnot(all(abs(metricas$ROC_AUC - vapply(probs, function(p) {
    yardstick::roc_auc_vec(z$situacao,p)
  }, numeric(1))) < 1e-12))
  gravar(metricas,"metricas")
  gravar(data.frame(n_teste=nrow(z),empresas_teste=length(unique(z$cnpj_basico)),
    empresas_treino=resultado$empresas_treino,positivos_teste=sum(y),negativos_teste=sum(!y),
    prob_baseline=resultado$prevalencia_treino,limiar=limiar,classe_positiva="BAIXADA"),"amostra")

  matrizes <- do.call(rbind,lapply(names(probs), function(m) {
    previsao <- factor(ifelse(probs[[m]]>=limiar,"BAIXADA","ATIVA"),levels=levels(z$situacao))
    data.frame(modelo=m,as.data.frame(table(observada=z$situacao,prevista=previsao)))
  }))
  gravar(matrizes,"matrizes")
  par <- table(logistica=(probs$Logística>=limiar)==y,floresta=(probs$Floresta>=limiar)==y)
  gravar(as.data.frame(par),"acertos_pareados")
  # A curva ROC percorre todos os cortes e contrapõe sensibilidade e falsos positivos.
  roc <- do.call(rbind,lapply(names(probs),function(m) {
    a <- yardstick::roc_curve(tibble::tibble(situacao=z$situacao, probabilidade=probs[[m]]),
                             situacao, probabilidade)
    data.frame(modelo=m, a)
  }))
  gravar(roc,"roc")
  list(z = z, y = y, probs = probs, ordens = ordens, uns = uns,
       limiar = limiar, metricas = metricas, par = par)
}
