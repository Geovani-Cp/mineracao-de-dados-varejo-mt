# Objetivo: reproduzir McNemar, DeLong e o bootstrap pareado por empresa.
# Dependências: previsões ordenadas, métricas e matriz pareada do módulo 10.
# Saídas: testes, intervalos percentis e as 2.000 réplicas de cada diferença.

# Compara o desempenho dos dois escores nos mesmos positivos e negativos.
# A diferença das posições pareadas incorpora a covariância de DeLong.
delong <- function(y, prob_a, prob_b) {
  pos <- function(p) {
    todos <- rank(p)
    list(casos = (todos[y] - rank(p[y]))/sum(!y),
         controles = 1 - (todos[!y] - rank(p[!y]))/sum(y))
  }
  a <- pos(prob_a); b <- pos(prob_b)
  d1 <- a$casos-b$casos; d0 <- a$controles-b$controles
  erro <- sqrt(var(d1)/length(d1) + var(d0)/length(d0))
  dif <- mean(d1)
  stopifnot(abs(dif-mean(d0)) < 1e-12)
  c(z = dif/erro, p = 2*pnorm(-abs(dif/erro)), diferenca_auc = dif, erro_padrao = erro)
}

executar_testes_preditivos <- function(avaliacao, config = configuracao,
                                      pasta = "resultados-modulares/10_teste") {
  gravar <- function(x, nome) gravar_tabela_teste(x, pasta, nome)
  z <- avaliacao$z
  y <- avaliacao$y
  probs <- avaliacao$probs
  ordens <- avaliacao$ordens
  uns <- avaliacao$uns
  limiar <- avaliacao$limiar
  metricas <- avaliacao$metricas
  par <- avaliacao$par

  # McNemar usa os acertos discordantes com correção de continuidade.
  # DeLong compara as AUCs na ordem floresta menos logística.
  mc <- mcnemar.test(par, correct=TRUE)
  de <- delong(y,probs$Floresta,probs$Logística)
  stopifnot(abs(de["diferenca_auc"]-(metricas$ROC_AUC[3]-metricas$ROC_AUC[2]))<1e-12)
  gravar(data.frame(teste=c("McNemar corrigido","DeLong pareado"),
    estatistica=c(unname(mc$statistic),de[["z"]]),distribuicao=c("Qui-quadrado (1 gl)","Normal padrão"),
    p_valor=c(mc$p.value,de[["p"]]), gl=c(1,NA_integer_),
    estimativa_floresta_menos_logistica=c(metricas$acuracia[3]-metricas$acuracia[2],de[["diferenca_auc"]]),
    erro_padrao_auc=c(NA_real_,de[["erro_padrao"]])), "testes")

  # Bootstrap em conglomerados: cada sorteio atribui a mesma multiplicidade
  # a todas as linhas de uma empresa e às previsões dos dois modelos.
  grupo <- match(z$cnpj_basico,unique(z$cnpj_basico))
  g <- max(grupo)
  set.seed(config$semente)
  B <- config$replicas_bootstrap
  diferenca <- function(w) {
    calcular(y,probs$Floresta,limiar,w,ordens$Floresta) -
    calcular(y,probs$Logística,limiar,w,ordens$Logística)
  }
  boot <- replicate(B,diferenca(tabulate(sample.int(g,g,replace=TRUE),nbins=g)[grupo]))
  stopifnot(all(is.finite(boot)))
  # Os percentis 2,5% e 97,5% formam o intervalo empírico de 95%.
  ic <- t(apply(boot,1,quantile,c(.025,.975),names=FALSE))
  delta <- diferenca(uns)
  gravar(data.frame(metrica=names(delta),diferenca=unname(delta),
    li=ic[,1],ls=ic[,2],replicacoes=B, seed=config$semente,
    favorece_floresta=ifelse(names(delta)=="Brier",ic[,2]<0,ic[,1]>0)),
    "bootstrap_agrupado")
  gravar(data.frame(replicacao=seq_len(B),t(boot),check.names=FALSE),"replicacoes_bootstrap")
  invisible(delta)
}
