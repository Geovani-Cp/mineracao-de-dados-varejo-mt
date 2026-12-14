# Objetivo: reproduzir a logística descritiva e suas sensibilidades, com ATIVA como desfecho.
# Dependências: recorte validado, CSVs gerados pelo módulo 03, data.table, Matrix,
# ggplot2, readr e scales. Execute separadamente da classificação preditiva.
# Saídas: coeficientes, diagnósticos, rankings, contrastes e figuras na pasta indicada.
# Estimativas transversais descrevem associações no recorte e dependem do suporte.

executar_logistica_descritiva <- function(
    recorte = recorte_validado,
    pasta_padronizacao = "resultados-modulares/03_padronizacao",
    pasta = "resultados-modulares/04_logistica_descritiva") {
  library(data.table)
  library(Matrix)
  library(ggplot2)

  # IRLS binomial com matriz esparsa. A verossimilhança usa log(1+exp(eta))
  # em forma estável; o passo é reduzido se a deviance aumentar.
  # formula descreve as colunas do modelo. robusto ativa o sanduíche por empresa.
  # A matriz esparsa armazena apenas elementos não nulos das variáveis indicadoras.
  ajustar <- function(formula, dados, robusto = FALSE) {
    x <- sparse.model.matrix(formula, dados, drop.unused.levels = TRUE)
    y <- dados$ativa
    # Descarta colunas nulas antes de resolver o sistema e inicia coeficientes em zero.
    manter <- Matrix::colSums(abs(x)) > 0
    x <- x[, manter, drop = FALSE]
    b <- rep(0, ncol(x))
    loglik <- function(eta) sum(y * eta - pmax(eta, 0) - log1p(exp(-abs(eta))))
    eta <- as.numeric(x %*% b)
    ll <- loglik(eta)
    convergiu <- FALSE
    # A cada iteração, o escore mede a direção de melhora e a informação ponderada
    # converte esse escore em um passo de Newton. O piso estabiliza pesos extremos.
    for (iter in seq_len(40L)) {
      p <- plogis(eta)
      w <- pmax(p * (1 - p), 1e-12)
      h <- as.matrix(crossprod(x, Diagonal(x = w) %*% x))
      u <- as.numeric(crossprod(x, y - p))
      delta <- as.numeric(solve(h, u))
      deslocamento <- as.numeric(x %*% delta)
      passo <- 1
      # Reduz o passo pela metade quando a verossimilhança cai.
      while (loglik(eta + passo * deslocamento) < ll - 1e-8 && passo > 2^-20) {
        passo <- passo / 2
      }
      b <- b + passo * delta
      eta <- eta + passo * deslocamento
      ll <- loglik(eta)
      # Exige deslocamento e escore pequenos antes de declarar convergência.
      if (max(abs(passo * delta)) < 1e-7 && max(abs(u)) < 1e-5) {
        convergiu <- TRUE
        break
      }
    }
    names(b) <- colnames(x)
    p <- plogis(eta)
    h <- as.matrix(crossprod(x, Diagonal(x = p * (1 - p)) %*% x))
    v <- NULL
    influencia <- NULL
    if (robusto) {
      bread <- solve(h)
      grupo <- match(dados$cnpj_basico, unique(dados$cnpj_basico))
      g <- max(grupo)
      # Cada coluna representa um estabelecimento e cada linha agrega resíduos de uma empresa.
      agregador <- sparseMatrix(i = grupo, j = seq_along(grupo), x = y - p)
      escores <- agregador %*% x
      n <- length(y)
      # Sanduíche CR1, com escores somados dentro do CNPJ básico.
      v <- bread %*% as.matrix(crossprod(escores)) %*% bread *
        g / (g - 1) * (n - 1) / (n - length(b))
      dimnames(v) <- list(names(b), names(b))
      if (all(c("municipio", "juridica", "tipo") %in% all.vars(formula))) {
        # Diagnóstico em uma iteração por empresa: distância de Cook aproximada.
        # A multiplicação é feita em blocos para limitar a memória.
        cook <- numeric(g)
        for (inicio in seq.int(1L, g, by = 5000L)) {
          i <- inicio:min(g, inicio + 4999L)
          esc <- as.matrix(escores[i, , drop = FALSE])
          cook[i] <- rowSums((esc %*% bread) * esc) / length(b)
        }
        i <- head(order(cook, decreasing = TRUE), 30)
        frequencia <- tabulate(grupo, nbins = g)
        influencia <- data.table(ordem = seq_along(i), estabelecimentos = frequencia[i],
                                cook_1_passo = cook[i])
      }
    }
    # A condição do sistema usa os autovalores da informação reescalada.
    d <- sqrt(diag(h))
    ev <- eigen(h / outer(d, d), symmetric = TRUE, only.values = TRUE)$values
    list(b = b, p = p, v = v, ll = ll, convergiu = convergiu, iter = iter,
         escore = max(abs(crossprod(x, y - p))), condicao = sqrt(max(ev) / min(ev)),
         fronteira = sum(p < 1e-8 | p > 1 - 1e-8), influencia = influencia,
         formula = formula)
  }

  # A edição da classe preserva a referência de todos os fatores. Como o efeito
  # da classe é aditivo no logito, só sua coluna muda entre os cenários.
  matriz_previsao <- function(modelo, dados) {
    sparse.model.matrix(modelo$formula, dados)[, names(modelo$b), drop = FALSE]
  }

  # ref é a população comum de comparação. Para cada CNAE, calcula a média das
  # probabilidades se todos os perfis tivessem o indicador daquela classe.
  padronizar <- function(modelo, ref, classes, cnae_base, incerteza = FALSE) {
    if (!nrow(ref)) {
      return(data.table(cnae = classes, probabilidade = NA_real_, ep = NA_real_,
                        li = NA_real_, ls = NA_real_))
    }
    x <- matriz_previsao(modelo, ref)
    eta <- as.numeric(x %*% modelo$b)
    colunas_cnae <- grepl("^cnae", names(modelo$b))
    base <- eta - as.numeric(x[, colunas_cnae, drop = FALSE] %*% modelo$b[colunas_cnae])
    grad <- matrix(NA_real_, length(classes), length(modelo$b))
    resultados <- rbindlist(lapply(seq_along(classes), function(i) {
      classe <- classes[i]
      col <- match(paste0("cnae", classe), names(modelo$b))
      deslocamento <- if (classe == cnae_base || is.na(col)) 0 else modelo$b[col]
      p <- plogis(base + deslocamento)
      media <- mean(p)
      erro <- NA_real_
      # O método delta propaga a covariância agrupada usando o gradiente da probabilidade média.
      if (incerteza) {
        w <- p * (1 - p)
        gr <- as.numeric(crossprod(x, w)) / length(p)
        gr[colunas_cnae] <- 0
        if (!is.na(col)) gr[col] <- mean(w)
        grad[i, ] <<- gr
        erro <- sqrt(drop(crossprod(gr, modelo$v %*% gr)))
      }
      # Intervalo delta na escala logito, preservando os limites de probabilidade.
      d <- erro / (media * (1 - media))
      data.table(cnae = classe, probabilidade = media, ep = erro,
                 li = plogis(qlogis(media) - 1.96 * d), ls = plogis(qlogis(media) + 1.96 * d))
    }))
    attr(resultados, "gradiente") <- grad
    resultados
  }

  # As chaves discretizam idade e capital para verificar presença conjunta.
  # O ajuste e as previsões ainda usam os valores contínuos de cada estabelecimento.
  # mínimo é o número mínimo de registros por classe em cada combinação de perfil.
  # A cobertura informa quanto da referência atende ao mínimo em cada classe.
  suporte <- function(dados, perfil, classes, minimo = 1L) {
    chave <- do.call(paste, c(unname(as.list(dados[, ..perfil])), sep = "|"))
    totais <- table(chave, factor(dados$cnae, levels = classes))
    manter <- apply(totais, 1, min) >= minimo
    idx <- match(chave, rownames(totais))
    list(linhas = which(manter[idx]), perfis = sum(manter),
         cobertura = colMeans(totais[idx, , drop = FALSE] >= minimo))
  }

  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  # Converte para uma tabela de trabalho antes de criar colunas por referência.
  dados <- as.data.table(recorte$dados)



  des <- as.data.table(readr::read_csv(file.path(pasta_padronizacao, "descritiva.csv"),
    col_types = readr::cols(classe_cnae = readr::col_character()), show_col_types = FALSE))
  idade_direta <- as.data.table(readr::read_csv(file.path(pasta_padronizacao, "ranking.csv"),
    col_types = readr::cols(classe_cnae = readr::col_character()), show_col_types = FALSE))
  # Códigos de referência definem o contraste de cada coeficiente categórico.
  base_cnae <- "47814"
  dados[, `:=`(ativa = as.integer(situacao == "ATIVA"),
    cnae = relevel(factor(classe_cnae), ref = base_cnae), idade = idade_estabelecimento,
    porte = relevel(factor(porte), ref = "01"), municipio = relevel(factor(municipio_codigo), ref = "9067"),
    tipo = relevel(factor(tipo_estabelecimento), ref = "MATRIZ"),
    capital_zero = as.integer(capital_social == 0), log_capital = log1p(capital_social))]
  # Categorias unilaterais do desfecho indicam separação no modelo com dummies
  # originais. A regra de agrupamento é transparente e preserva todos os registros.
  raras <- rbindlist(lapply(c("natureza_juridica", "municipio_codigo", "porte", "tipo", "cnae"),
    function(v) {
      z <- dados[, .(n = .N, ativos = sum(ativa)), by = c(v)]
      setnames(z, v, "nivel")
      z[, .(variavel = v, nivel = as.character(nivel), n, ativos, baixados = n - ativos,
             pequena = n < 30, unilateral = ativos == 0 | ativos == n)]
    }))
  # Agrupa naturezas raras para reduzir problemas de separação conforme a regra original.
  conservar <- raras[variavel == "natureza_juridica" & n >= 30 & ativos >= 5 & baixados >= 5, nivel]
  dados[, juridica := relevel(factor(ifelse(natureza_juridica %in% conservar,
                                           natureza_juridica, "OUTRAS")), ref = "2135")]
  # Splines naturais são calculados uma vez na população do estudo. Para os
  # positivos, as bases são centradas em R$ 5 mil e valem zero no capital zero.
  si <- splines::ns(dados$idade, knots = c(3, 8, 16, 27), Boundary.knots = range(dados$idade))
  positiva <- dados$capital_social > 0
  lc <- log(dados$capital_social[positiva])
  sc <- splines::ns(lc, knots = unique(as.numeric(quantile(lc, c(.25,.5,.75)))),
                    Boundary.knots = range(lc))
  centro <- drop(predict(sc, log(5000)))
  idade_cols <- paste0("id", seq_len(ncol(si)))
  cap_cols <- paste0("cap", seq_len(ncol(sc)))
  dados[, (idade_cols) := as.list(as.data.frame(si))]
  bc <- matrix(0, nrow(dados), ncol(sc))
  bc[positiva, ] <- sweep(sc, 2, centro)
  dados[, (cap_cols) := as.list(as.data.frame(bc))]
  dados[, cap_linear := ifelse(capital_social > 0, log(pmax(capital_social, .Machine$double.xmin) / 5000), 0)]
  dados[, idade_f := cut(idade, c(-1, 2, 5, 10, 20, Inf))]
  dados[, capital_f := cut(capital_social, c(-1, 0, 5000, 30000, Inf))]
  classes <- levels(dados$cnae)
  id <- paste(idade_cols, collapse = " + ")
  cap <- paste(c("capital_zero", cap_cols), collapse = " + ")
  fim <- "municipio + juridica + tipo"
  # M0 é o modelo nulo. M1 a M4 acrescentam blocos de variáveis. As demais fórmulas
  # repetem o ajuste com especificações alternativas já avaliadas.
  texto <- c(M0 = "1", M1 = "cnae", M2 = paste("cnae +", id),
    M3 = paste("cnae +", id, "+ porte +", cap),
    M4 = paste("cnae +", id, "+ porte +", cap, "+", fim),
    M2_idade_linear = "cnae + idade",
    M4_idade_linear = paste("cnae + idade + porte +", cap, "+", fim),
    M4_sem_capital = paste("cnae +", id, "+ porte +", fim),
    M4_sem_porte = paste("cnae +", id, "+", cap, "+", fim),
    M4_sem_capital_porte = paste("cnae +", id, "+", fim),
    M4_log1p = paste("cnae +", id, "+ porte + log_capital +", fim),
    M4_zero_linear = paste("cnae +", id, "+ porte + capital_zero + cap_linear +", fim),
    M4_sem_juridica = paste("cnae +", id, "+ porte +", cap, "+ municipio + tipo"))
  formulas <- lapply(texto, function(x) as.formula(paste("ativa ~", x)))
  principais <- paste0("M", 0:4)
  modelos <- lapply(names(formulas), function(n) {
    modelo <- ajustar(formulas[[n]], dados, n %in% principais)
    # Só o diagnóstico M4 usa o vetor completo de probabilidades ajustadas.
    if (n != "M4") modelo$p <- NULL
    modelo
  })
  names(modelos) <- names(formulas)
  # AIC e BIC penalizam a complexidade. McFadden compara a log-verossimilhança ao modelo nulo.
  ajuste <- rbindlist(lapply(names(modelos), function(n) {
    m <- modelos[[n]]
    k <- length(m$b)
    data.table(modelo = n, n = nrow(dados), parametros = k, logLik = m$ll, deviance = -2*m$ll,
      AIC = -2*m$ll + 2*k, BIC = -2*m$ll + log(nrow(dados))*k,
      McFadden = 1 - m$ll/modelos$M0$ll, convergiu = m$convergiu, iteracoes = m$iter,
      escore_max = m$escore, indice_condicao = m$condicao, probabilidades_limite = m$fronteira)
  }))
  stopifnot(all(ajuste$convergiu))
  # Exp do coeficiente converte diferenças no logito em razões de chances.
  coeficientes <- rbindlist(lapply(principais, function(n) {
    m <- modelos[[n]]
    ep <- sqrt(diag(m$v))
    data.table(modelo = n, termo = names(m$b), coeficiente = unname(m$b),
      ep_cluster = ep, OR = exp(m$b), OR_li = exp(m$b - 1.96*ep), OR_ls = exp(m$b + 1.96*ep))
  }))
  save <- function(x, nome) fwrite(x, file.path(pasta, paste0(nome, ".csv")), na = "")
  save(ajuste, "ajuste")
  save(coeficientes, "coeficientes")
  save(raras, "categorias")
  save(dados[, .(n = .N, ativos = sum(ativa)), by = juridica], "natureza_agrupada")
  save(modelos$M4$influencia, "influencia_empresas")

  # Perfis estritos cruzam todas as covariáveis categóricas e as faixas contínuas.
  amplo <- c("idade_f", "capital_f", "porte", "tipo")
  estrito <- c(amplo, "municipio", "natureza_juridica")
  perfis <- list(estrito = suporte(dados, estrito, classes),
    estrito_5 = suporte(dados, estrito, classes, 5),
    amplo = suporte(dados, amplo, classes),
    amplo_5 = suporte(dados, amplo, classes, 5))
  cobertura <- rbindlist(lapply(names(perfis), function(n) {
    p <- perfis[[n]]
    data.table(criterio = n, perfis = p$perfis, n_referencia = length(p$linhas),
               cnae = classes, cobertura_base = as.numeric(p$cobertura))
  }))
  ref <- dados[perfis$estrito$linhas]
  stopifnot(nrow(ref) > 0)
  # Verifica o alcance de valores contínuos dentro de cada perfil estrito.
  # Fora da faixa observada em qualquer dimensão, a previsão é extrapolação.
  envelopes <- ref[, .(idade_min = min(idade), idade_max = max(idade),
    cap_min = min(capital_social), cap_max = max(capital_social), n = .N), by = c(estrito, "cnae")]
  dentro <- rbindlist(lapply(classes, function(cl) {
    limites <- envelopes[cnae == cl]
    r <- merge(ref[, c(estrito, "idade", "capital_social"), with = FALSE],
               limites[, !"cnae"], by = estrito, all.x = TRUE, sort = FALSE)
    ok <- r$idade >= r$idade_min & r$idade <= r$idade_max &
          r$capital_social >= r$cap_min & r$capital_social <= r$cap_max
    data.table(cnae = cl, n_min_perfil = min(limites$n),
               fracao_fora_envelope = mean(!ok))
  }))
  # A interseção usa o maior mínimo e o menor máximo disponíveis entre classes.
  comum <- envelopes[, .(idade_min = max(idade_min), idade_max = min(idade_max),
    cap_min = max(cap_min), cap_max = min(cap_max)), by = estrito]
  ref[, linha_ref := .I]
  cruzado <- merge(ref[, c(estrito, "linha_ref", "idade", "capital_social"), with = FALSE],
                   comum, by = estrito)
  idx_continuo <- cruzado[idade >= idade_min & idade <= idade_max &
    capital_social >= cap_min & capital_social <= cap_max, linha_ref]
  save(data.table(criterio = c("perfil_discreto", "envelope_continuo"),
    n = c(nrow(ref), length(idx_continuo))), "referencia_continua")
  save(cobertura, "suporte")
  save(dentro, "suporte_continuo")
  save(envelopes, "perfis_referencia")
  # Usa os mesmos perfis em cada classe para comparar probabilidades ajustadas.
  pred <- lapply(paste0("M", 2:4), function(n) padronizar(modelos[[n]], ref, classes, base_cnae, TRUE))
  names(pred) <- paste0("M", 2:4)
  ranking <- merge(des[, .(cnae = classe_cnae, descricao_classe, estabelecimentos, empresas, proporcao_bruta)],
    idade_direta[, .(cnae = classe_cnae, direta = proporcao_padronizada)], by = "cnae")
  for (n in names(pred)) {
    pr <- copy(pred[[n]])
    setnames(pr, c("probabilidade", "ep", "li", "ls"), paste0(n, c("", "_ep", "_li", "_ls")))
    ranking <- merge(ranking, pr, by = "cnae")
  }
  ranking <- merge(ranking, dentro, by = "cnae")
  # Posição 1 representa a maior proporção. Diferenças multiplicadas por 100 são em p.p.
  for (n in c("proporcao_bruta", "direta", "M2", "M3", "M4")) {
    ranking[, (paste0("pos_", n)) := frank(-get(n), ties.method = "min", na.last = "keep")]
  }
  for (n in c("direta", "M2", "M3", "M4")) {
    ranking[, (paste0("dif_", n, "_bruta_pp")) := 100 * (get(n) - proporcao_bruta)]
  }
  ranking[, `:=`(dif_M4_direta_pp = 100*(M4 - direta), dif_M4_M2_pp = 100*(M4 - M2),
                 dif_M4_M3_pp = 100*(M4 - M3), ganho_M4 = pos_proporcao_bruta - pos_M4)]
  save(ranking[order(pos_M4)], "ranking")
  bruta <- sum(dados$ativa)
  stopifnot(bruta == 102395, nrow(ranking) == 35, all(ranking$M4 > 0 & ranking$M4 < 1))
  # Contrastes de probabilidade entre segmentos na mesma referência.
  m <- modelos$M4
  pr <- pred$M4
  gr <- attr(pr, "gradiente")
  foco <- c("47423", "47431", "47326", "47318")
  # Os gradientes são subtraídos antes de calcular o erro-padrão da diferença.
  contrastes <- rbindlist(lapply(combn(foco, 2, simplify = FALSE), function(par) {
    ij <- match(par, pr$cnae)
    d <- diff(rev(pr$probabilidade[ij]))
    g <- gr[ij[1], ] - gr[ij[2], ]
    ep <- sqrt(drop(crossprod(g, m$v %*% g)))
    data.table(a = par[1], b = par[2], diferenca_pp = 100*d,
               li = 100*(d - 1.96*ep), ls = 100*(d + 1.96*ep))
  }))
  contrastes[, `:=`(referencia = "Perfil comum das 35 classes", n_referencia = nrow(ref))]
  # A verificação por par exige correspondência exata de idade, capital e
  # categorias originais. Cada par tem sua própria população de referência.
  exatas <- c("idade", "capital_social", "porte", "tipo", "municipio", "natureza_juridica")
  pares_exatos <- rbindlist(lapply(combn(foco, 2, simplify = FALSE), function(par) {
    par_dados <- dados[cnae %in% par]
    p <- suporte(par_dados, exatas, par)
    r <- par_dados[p$linhas]
    z <- padronizar(m, r, par, base_cnae, TRUE)
    dif <- z$probabilidade[1] - z$probabilidade[2]
    ep <- NA_real_
    if (nrow(r)) {
      g <- attr(z, "gradiente")
      dg <- g[1, ] - g[2, ]
      ep <- sqrt(drop(crossprod(dg, m$v %*% dg)))
    }
    data.table(a = par[1], b = par[2], diferenca_pp = 100*dif,
      li = 100*(dif - 1.96*ep), ls = 100*(dif + 1.96*ep),
      referencia = "Perfis exatos de cada par", n_referencia = nrow(r))
  }))
  contrastes <- rbindlist(list(contrastes, pares_exatos))
  save(contrastes, "contrastes")

  # As referências amplas são explicitamente rotuladas como extrapolação
  # em relação ao perfil conjunto completo. A versão estrita >=5 pode ser vazia.
  sens_mod <- rbindlist(lapply(names(modelos)[-c(1:3)], function(n) {
    padronizar(modelos[[n]], ref, classes, base_cnae)[, cenario := n]
  }))
  sens_ref <- rbindlist(lapply(names(perfis), function(n) {
    padronizar(m, dados[perfis[[n]]$linhas], classes, base_cnae)[, cenario := n]
  }))
  sens_idade_base <- padronizar(modelos$M2, dados, classes, base_cnae)[,
    cenario := "M2_base_inteira_extrapolacao"]
  sens_tipo <- rbindlist(lapply(levels(dados$tipo), function(tp) {
    sub <- droplevels(dados[tipo == tp])
    cls <- levels(sub$cnae)
    p <- suporte(sub, setdiff(amplo, "tipo"), cls)
    if (!length(p$linhas)) {
      return(data.table(cnae = classes, probabilidade = NA_real_,
                        cenario = tp, n_referencia_subgrupo = 0L))
    }
    # O ajuste separado evita impor um efeito CNAE idêntico em matrizes e filiais.
    f <- as.formula(paste("ativa ~ cnae +", id, "+ porte +", cap))
    z <- ajustar(f, sub)
    stopifnot(z$convergiu)
    res <- padronizar(z, sub[p$linhas], cls, levels(sub$cnae)[1])
    res[, `:=`(cenario = tp, n_referencia_subgrupo = length(p$linhas))]
  }), fill = TRUE)
  sens_continua <- padronizar(m, ref[idx_continuo], classes, base_cnae)[,
    cenario := "envelope_continuo"]
  sens <- rbindlist(list(sens_mod, sens_ref, sens_tipo, sens_idade_base, sens_continua), fill = TRUE)
  sens[, posicao := frank(-probabilidade, ties.method = "min", na.last = "keep"), by = cenario]
  save(sens, "sensibilidade")
  estatistica <- sens[cenario %in% c("M4_idade_linear", "M4_sem_capital", "M4_sem_porte",
                                    "M4_sem_capital_porte", "M4_log1p", "M4_zero_linear", "M4_sem_juridica"),
                      .(melhor_pos_M4_sens = min(posicao), pior_pos_M4_sens = max(posicao)), by = cnae]
  ranking <- merge(ranking, estatistica, by = "cnae")
  save(ranking[order(pos_M4)], "ranking")

  # Quando os perfis idênticos que contêm ambos os desfechos têm posto
  # completo, uma direção separadora teria de ser ortogonal a todo o desenho.
  variaveis_m4 <- unique(c("cnae", "idade", "capital_social", "porte", "municipio", "juridica", "tipo"))
  mistos <- dados[, .(n = .N, ativos = sum(ativa), linha = .I[1]), by = variaveis_m4][
    ativos > 0 & ativos < n, linha]
  xm <- matriz_previsao(m, dados[mistos])
  posto_misto <- as.integer(rankMatrix(as.matrix(crossprod(xm)), tol = 1e-8))
  save(data.table(perfis_mistos = length(mistos), posto_misto = posto_misto,
    parametros = length(m$b), certificado_sem_separacao = posto_misto == length(m$b)),
    "separacao")
  # A distância de Cook aproxima a influência de excluir cada estabelecimento.
  # Influência individual aproximada, incluindo a alavancagem de cada linha.
  xi <- matriz_previsao(m, dados)
  wi <- m$p * (1 - m$p)
  inv_info <- solve(as.matrix(crossprod(xi, Diagonal(x = wi) %*% xi)))
  alavanca <- numeric(nrow(dados))
  for (inicio in seq.int(1L, nrow(dados), by = 5000L)) {
    i <- inicio:min(nrow(dados), inicio + 4999L)
    bloco <- xi[i, , drop = FALSE]
    alavanca[i] <- wi[i] * Matrix::rowSums((bloco %*% inv_info) * bloco)
  }
  pearson <- (dados$ativa - m$p) / sqrt(wi)
  cook <- pearson^2 * alavanca / ((1 - alavanca)^2 * length(m$b))
  top <- head(order(cook, decreasing = TRUE), 30)
  save(data.table(ordem = seq_along(top), cnae = dados$cnae[top],
    residuo_pearson = pearson[top], alavanca = alavanca[top], cook = cook[top]),
    "influencia_estabelecimentos")

  # As curvas mostram o componente ajustado em um perfil cadastral fixo real
  # de material elétrico, com valores observados naquele mesmo perfil.
  grupo <- dados[cnae == foco[1] & municipio == "9067" & juridica == "2135" & tipo == "MATRIZ" & porte == "01"]
  perfil <- copy(grupo[which.min(abs(idade - median(idade)))])
  fixa <- grupo[capital_f == perfil$capital_f]
  idade_grid <- data.table(idade = sort(unique(fixa$idade)))
  ia <- perfil[rep(1L, nrow(idade_grid))]
  ia[, (idade_cols) := as.list(as.data.frame(predict(si, idade_grid$idade)))]
  ia[, idade := idade_grid$idade]
  ia[, probabilidade := plogis(as.numeric(matriz_previsao(m, ia) %*% m$b))]
  idade_curva <- ia[, .(idade, probabilidade)]
  fixa_cap <- grupo[idade_f == perfil$idade_f]
  cg <- sort(unique(fixa_cap$capital_social))
  ic <- perfil[rep(1L, length(cg))]
  bf <- matrix(0, nrow(ic), length(cap_cols))
  bf[cg > 0, ] <- sweep(predict(sc, log(cg[cg > 0])), 2, centro)
  ic[, (cap_cols) := as.list(as.data.frame(bf))]
  ic[, `:=`(capital_social = cg, capital_zero = as.integer(cg == 0))]
  capital_curva <- ic[, .(capital_social, probabilidade = plogis(as.numeric(matriz_previsao(m, ic) %*% m$b)))]
  save(idade_curva, "curva_idade")
  save(capital_curva, "curva_capital")
  save(perfil[, .(idade, capital_social, municipio, juridica, tipo, porte, cnae)], "perfil_curvas")
  # Os decis comparam probabilidade média ajustada e proporção observada no próprio recorte.
  diag <- data.table(estimada = m$p, observada = dados$ativa)
  diag[, decil := pmin(10L, ceiling(frank(estimada, ties.method = "first") / .N * 10))]
  diag <- diag[, .(estimada = mean(estimada), observada = mean(observada), n = .N), by = decil][order(decil)]
  save(diag, "diagnostico_calibracao")

  pct <- scales::label_percent(accuracy = 1, decimal.mark = ",")
  ordem <- rev(ranking[order(pos_M4), cnae])
  eixo <- scale_y_discrete(limits = ordem)
  tema <- theme_minimal(base_size = 11)
  long <- melt(ranking, id.vars = "cnae", measure.vars = c("proporcao_bruta","direta","M4"))
  long[, variable := factor(variable, levels = c("proporcao_bruta","direta","M4"),
                             labels = c("Bruta","Direta por idade","Logística M4"))]
  contra <- copy(contrastes)[, par := paste(a, b, sep = " − ")]
  alcance <- merge(dentro, cobertura[criterio == "amplo", .(cnae, cobertura_base)], by = "cnae")
  figuras <- list(
    rankings = ggplot(long, aes(value, cnae, colour = variable)) + geom_point() + eixo +
      scale_x_continuous(labels = pct) + labs(y = "Classe CNAE", x = "Atividade cadastral", colour = NULL),
    variacao = ggplot(ranking, aes(ganho_M4, cnae)) + geom_col(fill = "#266966") + eixo +
      labs(y = "Classe CNAE", x = "Posições ganhas após M4"),
    idade = ggplot(idade_curva, aes(idade, probabilidade)) + geom_line(colour = "#266966") + geom_point(size=1) +
      scale_y_continuous(labels = pct) + labs(y = "Probabilidade ajustada", x = "Idade cadastral"),
    capital = ggplot(capital_curva, aes(log1p(capital_social), probabilidade)) +
      geom_line(data = capital_curva[capital_social > 0], colour = "#266966") + geom_point(size = 1) +
      scale_y_continuous(labels = pct) + labs(y = "Probabilidade ajustada", x = "log(1 + capital em R$)"),
    contrastes = ggplot(contra, aes(diferenca_pp, par, colour = referencia)) +
      geom_vline(xintercept = 0, linetype = 2) +
      geom_errorbar(aes(xmin = li, xmax = ls), orientation = "y", width = .2,
                    position = position_dodge(width = .5)) +
      geom_point(position = position_dodge(width = .5)) +
      labs(y = NULL, x = "Diferença de atividade em p.p. (IC agrupado de 95%)", colour = NULL) +
      theme(legend.position = "bottom"),
    ajuste = ggplot(diag, aes(estimada, observada)) + geom_abline(slope = 1, intercept = 0, linetype = 2) +
      geom_point(colour = "#266966") + scale_x_continuous(labels=pct) + scale_y_continuous(labels=pct) +
      labs(x = "Probabilidade média no decil", y = "Frequência observada"),
    suporte = ggplot(alcance, aes(fracao_fora_envelope, cnae)) + geom_col(fill = "#99602B") + eixo +
      scale_x_continuous(labels = pct) + labs(x = "Referência estrita fora do alcance contínuo por classe", y = "Classe CNAE"),
    influencia = ggplot(m$influencia, aes(ordem, cook_1_passo)) + geom_point(colour = "#266966") +
      labs(x = "Ordem entre as empresas mais influentes", y = "Distância aproximada de Cook")
  )
  # PDF padrão mantém a geração disponível quando Cairo e ragg estão ausentes.
  extensao <- if (capabilities("cairo") || requireNamespace("ragg", quietly = TRUE)) ".png" else ".pdf"
  for (n in names(figuras)) {
    ggsave(file.path(pasta, paste0(n, extensao)), figuras[[n]] + tema, width = 8,
           height = if (n %in% c("rankings","variacao","suporte")) 10 else 4.5, dpi=150)
  }
  invisible(ajuste)
}
