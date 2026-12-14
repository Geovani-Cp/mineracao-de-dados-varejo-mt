# Objetivo: reproduzir o diagnóstico de suporte comum e as sensibilidades originais.
# Dependências: recorte do módulo 01, CSVs recém-gerados pelos módulos 03 e 04,
# data.table e ggplot2. Pode ser executado à parte do fluxo principal.
# Saídas: tabelas de cobertura, rankings, contrastes e figuras na pasta indicada.

executar_suporte_robustez <- function(
    recorte = recorte_validado,
    pasta_padronizacao = "resultados-modulares/03_padronizacao",
    pasta_logistica = "resultados-modulares/04_logistica_descritiva",
    pasta = "resultados-modulares/05_suporte_robustez") {
  library(data.table)
  library(ggplot2)

  # A retenção usa perfis conjuntos observados em cada uma das 35 classes.
  # O limiar se refere a estabelecimentos por classe dentro do perfil.
  # variaveis identifica as colunas do perfil. minimo é exigido em cada classe.
  # O retorno indica quantos perfis passam o filtro e quais linhas pertencem a eles.
  perfil_comum <- function(d, variaveis, minimo, n_classes) {
    contagens <- d[, .N, by = c(variaveis, "cnae")]
    perfis <- contagens[, .(classes = .N, n_min = min(N)), by = variaveis]
    # Retém o perfil apenas quando todas as classes estão presentes com o mínimo exigido.
    aceitos <- perfis[classes == n_classes & n_min >= minimo, ..variaveis]
    linhas <- d[aceitos, on = variaveis, which = TRUE]
    list(linhas = linhas, n_perfis = nrow(aceitos))
  }

  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  d <- as.data.table(recorte$dados)


  # ATIVA vale 1. Compara suporte por faixas e por valores exatos de idade e capital.
  d[, `:=`(cnae = classe_cnae, ativa = as.integer(situacao == "ATIVA"),
    idade = idade_estabelecimento, faixa_idade = cut(idade_estabelecimento, c(-1,2,5,10,20,Inf)),
    faixa_capital = cut(capital_social, c(-1,0,5000,30000,Inf)))]
  anterior <- fread(file.path(pasta_logistica, "ranking.csv"), colClasses = c(cnae = "character"))
  direta <- fread(file.path(pasta_padronizacao, "ranking.csv"), colClasses = c(classe_cnae = "character"))
  classes <- sort(unique(d$cnae))
  n_classes <- length(classes)
  stopifnot(n_classes == 35L, nrow(d) == 279623L)

  # Adiciona blocos de variáveis progressivamente para localizar perdas de suporte comum.
  conjuntos <- list(
    idade = character(), idade_porte = "porte",
    idade_porte_capital = c("porte", "capital"),
    idade_porte_capital_tipo = c("porte", "capital", "tipo_estabelecimento"),
    M4 = c("porte", "capital", "tipo_estabelecimento", "municipio_codigo", "natureza_juridica")
  )

  por_classe <- list()
  # Para cada resolução, combinação de variáveis e tamanho mínimo, mede cobertura em
  # relação ao denominador completo. Conta empresas pelo CNPJ básico.
  suporte <- rbindlist(lapply(c("faixas", "exato"), function(resolucao) {
    rbindlist(lapply(names(conjuntos), function(conjunto) {
      vars <- conjuntos[[conjunto]]
      vars[vars == "capital"] <- if (resolucao == "faixas") "faixa_capital" else "capital_social"
      vars <- c(if (resolucao == "faixas") "faixa_idade" else "idade", vars)
      rbindlist(lapply(c(1L, 5L), function(minimo) {
        p <- perfil_comum(d, vars, minimo, n_classes)
        selecao <- d[p$linhas]


        cts <- selecao[, .(estabelecimentos = .N, empresas = uniqueN(cnpj_basico)), by = cnae]
        cts <- merge(data.table(cnae = classes), cts, by = "cnae", all.x = TRUE)
        cts[is.na(estabelecimentos), `:=`(estabelecimentos = 0L, empresas = 0L)]
        chave <- paste(resolucao, conjunto, minimo, sep = "_")
        por_classe[[chave]] <<- cts[, `:=`(resolucao = resolucao, conjunto = conjunto, minimo = minimo)]
        data.table(resolucao, conjunto, minimo, perfis = p$n_perfis,
          estabelecimentos = nrow(selecao), empresas = uniqueN(selecao$cnpj_basico),
          frac_estabelecimentos = nrow(selecao)/nrow(d),
          frac_empresas = uniqueN(selecao$cnpj_basico)/uniqueN(d$cnpj_basico))
      }))
    }))
  }))
  suporte_classe <- rbindlist(por_classe)

  # Reproduz a spline e a função logística do M2 sem novo ajuste.
  # A idade é a diferença de anos, tratada como quantitativa no modelo.
  co <- fread(file.path(pasta_logistica, "coeficientes.csv"))[modelo == "M2"]
  ids <- paste0("id", 1:5)
  idades <- sort(unique(d$idade))
  bx <- splines::ns(idades, knots = c(3,8,16,27), Boundary.knots = range(d$idade))
  efeito_base <- co[termo == "(Intercept)", coeficiente] +
    drop(bx %*% co$coeficiente[match(ids, co$termo)])
  # Combina cada classe com cada idade. O deslocamento da classe de referência é zero.
  grade <- CJ(cnae = classes, idade = idades)
  deslocamento <- co$coeficiente[match(paste0("cnae", grade$cnae), co$termo)]
  stopifnot(all(grade$cnae[is.na(deslocamento)] == "47814"))
  deslocamento[is.na(deslocamento)] <- 0
  grade[, prob_m2 := plogis(efeito_base[match(idade, idades)] + deslocamento)]
  observado <- d[, .(n = .N, ativos = sum(ativa)), by = .(cnae, idade)]
  grade <- merge(grade, observado, all.x = TRUE, by = c("cnae","idade"), sort = FALSE)
  grade[is.na(n), n := 0L]
  grade[, `:=`(p_ativa = fifelse(n > 0, ativos/n, NA_real_),
    faixa_idade = cut(idade,c(-1,2,5,10,20,Inf)))]
  limites <- observado[, .(idade_min = min(idade), idade_max = max(idade)), by = cnae]
  grade <- merge(grade, limites, by = "cnae")
  # Separa faixas fora do intervalo observado de lacunas entre idades observadas.
  grade[, estado := fcase(n > 0L, "observada", idade < idade_min | idade > idade_max,
                         "fora_do_intervalo", default = "lacuna_interna")]
  dist <- d[, .(n_ref = .N), by = idade]
  comum <- grade[, .(min_n = min(n)), by = idade]
  dist <- merge(dist, comum, by = "idade")
  # Renormaliza os pesos nas idades observadas em todas as classes. As demais têm peso zero.
  dist[, `:=`(peso_base = n_ref/sum(n_ref),
    peso_comum = fifelse(min_n >= 1, n_ref/sum(n_ref[min_n >= 1]), 0),
    peso_5 = fifelse(min_n >= 5, n_ref/sum(n_ref[min_n >= 5]), 0))]
  grade <- merge(grade, dist, by = "idade")
  # Estima proporções na população inteira e em referências de suporte comum.
  res <- grade[, .(
    m2_base = sum(peso_base*prob_m2),
    m2_comum = sum(peso_comum*prob_m2),
    direta_comum = sum(peso_comum[peso_comum>0]*p_ativa[peso_comum>0]),
    m2_comum_5 = sum(peso_5*prob_m2),
    direta_comum_5 = sum(peso_5[peso_5>0]*p_ativa[peso_5>0]),
    peso_fora_intervalo = sum(peso_base[estado == "fora_do_intervalo"]),
    peso_lacuna_interna = sum(peso_base[estado == "lacuna_interna"]),
    idades_observadas = sum(n>0), idade_min = min(idade_min), idade_max = max(idade_max)
  ), by = cnae]
  # Ponte A: prever por idade e recompor a distribuição observada dentro de
  # cada faixa de cada classe, mantendo os pesos globais entre as faixas.
  cinco <- d[, .(peso_faixa = .N/nrow(d)), by = faixa_idade]
  por_faixa <- grade[n>0, .(p = weighted.mean(prob_m2,n)), by = .(cnae,faixa_idade)]
  ponte <- merge(por_faixa, cinco, by = "faixa_idade")[, .(m2_ponte = sum(p*peso_faixa)), by = cnae]
  res <- merge(res, ponte, by = "cnae")
  res <- merge(res, direta[, .(cnae = classe_cnae, descricao_classe, direta_faixas = proporcao_padronizada)], by = "cnae")
  res <- merge(res, anterior[, .(cnae, m2_ref_antiga = M2)], by = "cnae")
  res[, `:=`(
    forma_mesmas_faixas_pp = 100*(m2_ponte-direta_faixas),
    idade_dentro_faixas_pp = 100*(m2_base-m2_ponte),
    referencia_antiga_para_base_pp = 100*(m2_base-m2_ref_antiga),
    forma_mesma_idade_exata_pp = 100*(m2_comum-direta_comum),
    restringir_ref_pp = 100*(m2_comum-m2_base),
    peso_sem_observacao_exata = peso_fora_intervalo+peso_lacuna_interna)]
  conf <- fread(file.path(pasta_logistica, "sensibilidade.csv"), colClasses = c(cnae = "character"))[
    cenario == "M2_base_inteira_extrapolacao", .(cnae, antigo = probabilidade)]
  stopifnot(max(abs(merge(res,conf,by="cnae")[,m2_base-antigo]))<1e-10,
    max(abs(res$forma_mesmas_faixas_pp + res$idade_dentro_faixas_pp -
      100*(res$m2_base-res$direta_faixas)))<1e-10)

  # Rankings são preservados separadamente por referência. Correlações entre
  # referências distintas são identificadas como estabilidade descritiva.
  selecao <- merge(res, anterior[, .(cnae, bruta = proporcao_bruta,
    M2_perfil = M2, M3_perfil = M3, M4_perfil = M4)], by = "cnae")
  grupos <- list(base_completa = c("direta_faixas","m2_ponte","m2_base"),
    idade_exata_comum = c("direta_comum","m2_comum"),
    idade_exata_comum_5 = c("direta_comum_5","m2_comum_5"),
    perfil_1202 = c("M2_perfil","M3_perfil","M4_perfil"))
  # Transforma estimativas em rankings comparáveis dentro de cada população de referência.
  rankings <- rbindlist(lapply(names(grupos), function(g) {
    melt(selecao, id.vars=c("cnae","descricao_classe"), measure.vars=grupos[[g]],
         variable.name="metodo", value.name="probabilidade", variable.factor=FALSE)[,
      `:=`(referencia=g, posicao=frank(-probabilidade,ties.method="min")), by=metodo]
  }))
  # A proporção bruta tem uma composição etária própria em cada classe.
  bruto <- selecao[, .(cnae, descricao_classe, metodo="bruta", probabilidade=bruta,
    referencia="composicao_propria", posicao=frank(-bruta,ties.method="min"))]
  rankings <- rbindlist(list(rankings, bruto), use.names=TRUE)
  perfis <- unique(rankings[, .(metodo,referencia)])
  # Spearman e Kendall medem a concordância ordinal entre métodos.
  comparacoes <- rbindlist(lapply(combn(perfis$metodo,2,simplify=FALSE), function(p) {
    a <- rankings[metodo==p[1]]
    b <- rankings[metodo==p[2]]
    b <- b[match(a$cnae,b$cnae)]
    data.table(metodo_a=p[1],metodo_b=p[2],referencia_a=a$referencia[1],
      referencia_b=b$referencia[1], mesma_referencia=a$referencia[1]==b$referencia[1],
      spearman=cor(a$posicao,b$posicao,method="spearman"),
      kendall=cor(a$posicao,b$posicao,method="kendall"),
      maior_mudanca=max(abs(a$posicao-b$posicao)))
  }))
  estabilidade <- rankings[referencia!="composicao_propria",
    .(melhor=min(posicao), pior=max(posicao), amplitude=max(posicao)-min(posicao),
      sempre_top5=all(posicao<=5)), by=.(referencia,cnae,descricao_classe)]

  # Os seis contrastes M4 em perfis exatos são a família prioritária.
  # Recupera-se o EP do intervalo Wald original e ajustam-se p-valores por
  # Holm e intervalos simultâneos por Bonferroni, sem assumir independência.
  m4 <- fread(file.path(pasta_logistica, "contrastes.csv"), colClasses=c(a="character",b="character"))[
    referencia=="Perfis exatos de cada par"]
  # Divide a meia largura pelo quantil usado no IC original para recuperar o erro-padrão.
  m4[, `:=`(ep_pp=(ls-li)/(2*1.96), metodo="M4_perfil_exato")]
  m4[, p_bruto := 2*pnorm(-abs(diferenca_pp/ep_pp))]
  m4[, `:=`(p_holm=p.adjust(p_bruto,"holm"),
    li_simultaneo=diferenca_pp-qnorm(1-.05/(2*.N))*ep_pp,
    ls_simultaneo=diferenca_pp+qnorm(1-.05/(2*.N))*ep_pp)]
  # Recupera empresas e perfis, sem reestimar o M4.
  ids_m4 <- rbindlist(lapply(seq_len(nrow(m4)), function(i) {
    par <- c(m4$a[i],m4$b[i])
    sub <- d[cnae %chin% par]
    vars <- c("idade","capital_social","porte","tipo_estabelecimento","municipio_codigo","natureza_juridica")
    sup <- perfil_comum(sub,vars,1L,2L)
    r <- sub[sup$linhas]
    stopifnot(nrow(r)==m4$n_referencia[i])
    data.table(a=par[1],b=par[2],empresas=uniqueN(r$cnpj_basico),
      n_a=r[cnae==par[1],.N],n_b=r[cnae==par[2],.N],perfis=sup$n_perfis)
  }))
  m4 <- merge(m4,ids_m4,by=c("a","b"),sort=FALSE)

  # Contraste complementar por idade exata. Pesos são as frequências no
  # recorte combinado do par em idades presentes em ambos. A derivada da
  # taxa em cada célula é peso*(y-p)/n, agregada por empresa nos dois lados.
  par_idade <- function(a,b) {
    sub <- d[cnae %chin% c(a,b)]
    p <- perfil_comum(sub,"idade",1L,2L)
    r <- sub[p$linhas]
    pesos <- r[, .(peso=.N/nrow(r)),by=idade]
    celulas <- r[, .(n=.N, p=mean(ativa)),by=.(cnae,idade)]
    celulas <- merge(celulas,pesos,by="idade")
    por <- celulas[, .(estimativa=sum(p*peso)),by=cnae]
    dif <- por[cnae==a,estimativa]-por[cnae==b,estimativa]
    u <- merge(r[,.(cnpj_basico,cnae,idade,ativa)],celulas,by=c("cnae","idade"))
    # O sinal atribui as contribuições dos dois CNAEs a lados opostos do contraste.
    u[, escore := fifelse(cnae==a,1,-1)*peso*(ativa-p)/n]
    total <- u[,.(u=sum(escore)),by=cnpj_basico]
    ep <- sqrt(sum(total$u^2)*nrow(total)/(nrow(total)-1L))
    data.table(a,b,metodo="direta_idade_exata_par",diferenca_pp=100*dif,ep_pp=100*ep,
      li=100*(dif-qnorm(.975)*ep),ls=100*(dif+qnorm(.975)*ep),
      n_referencia=nrow(r),empresas=uniqueN(r$cnpj_basico),perfis=p$n_perfis,
      n_a=r[cnae==a,.N],n_b=r[cnae==b,.N],p_bruto=2*pnorm(-abs(dif/ep)))
  }
  idade <- rbindlist(lapply(seq_len(nrow(m4)), function(i) par_idade(m4$a[i],m4$b[i])))
  idade[, `:=`(p_holm=p.adjust(p_bruto,"holm"),
    li_simultaneo=diferenca_pp-qnorm(1-.05/(2*.N))*ep_pp,
    ls_simultaneo=diferenca_pp+qnorm(1-.05/(2*.N))*ep_pp)]
  pares <- rbindlist(list(m4,idade),fill=TRUE)

  # Grava tabelas compactas para auditoria, sem serializar a base ou os modelos.
  tabelas <- list(suporte_progressivo=suporte,suporte_por_classe=suporte_classe,
    suporte_idade=grade, pesos_idade=dist,decomposicao_M2=res,
    rankings=rankings, concordancia=comparacoes, estabilidade=estabilidade,contrastes=pares)
  for (nome in names(tabelas)) fwrite(tabelas[[nome]],file.path(pasta,paste0(nome,".csv")),na="")

  rotulos <- c(idade="Idade",idade_porte="+ Porte",idade_porte_capital="+ Capital",
               idade_porte_capital_tipo="+ Tipo",M4="+ Município e natureza")
  suporte[, etapa := factor(conjunto,levels=names(rotulos),labels=rotulos)]
  foco <- c("47423","47431","47318","47326")
  cr <- copy(pares)[, par := paste(a,b,sep=" − ")]
  bloco <- rankings[referencia!="composicao_propria" & cnae %chin% foco]
  ordem_metodos <- unlist(grupos,use.names=FALSE)
  bloco[, metodo := factor(metodo,levels=ordem_metodos)]
  metodo_rotulo <- setNames(c("Direta por faixas","M2 intermediário","M2 na base","Direta","M2",
                            "Direta","M2","M2","M3","M4"),ordem_metodos)
  referencia_rotulo <- c(base_completa="Base completa",idade_exata_comum="Idades comuns",
    idade_exata_comum_5="Idades comuns, mínimo 5",perfil_1202="Perfil comum de 1.202 registros")
  contraste_rotulo <- c(M4_perfil_exato="M4 em perfis exatos",
                       direta_idade_exata_par="Direta por idade exata")
  nomes_foco <- c("47318"="Combustíveis","47326"="Lubrificantes","47423"="Material elétrico","47431"="Vidros")
  ex <- res[order(peso_sem_observacao_exata)]
  ex[, classe := factor(cnae,levels=cnae)]
  figuras <- list(
    suporte = ggplot(suporte,aes(etapa,frac_estabelecimentos,colour=resolucao,group=resolucao))+
      geom_line()+geom_point()+facet_wrap(~minimo,labeller=label_both)+
      scale_y_continuous(labels=scales::label_percent())+
      labs(x=NULL,y="Percentual da base retido",colour="Definição do perfil")+
      theme(axis.text.x=element_text(angle=25,hjust=1)),
    idade_sem_suporte = ggplot(ex,aes(peso_sem_observacao_exata,classe))+
      geom_col(fill="#276A65")+scale_x_continuous(labels=scales::label_percent())+
      labs(x="Peso das idades sem observação na classe",y="CNAE"),
    contrastes = ggplot(cr,aes(diferenca_pp,par)) + geom_vline(xintercept=0,linetype=2)+
      geom_errorbar(aes(xmin=li_simultaneo,xmax=ls_simultaneo),orientation="y",width=.22)+
      geom_point(colour="#276A65")+facet_wrap(~metodo,labeller=as_labeller(contraste_rotulo))+
      labs(x="Diferença em pontos percentuais e IC simultâneo de 95%",y=NULL),
    rankings = ggplot(bloco,aes(metodo,posicao,colour=cnae,group=cnae))+
      geom_point()+geom_line()+facet_wrap(~referencia,scales="free_x",labeller=as_labeller(referencia_rotulo))+
      scale_colour_discrete(labels=nomes_foco)+
      scale_x_discrete(labels=metodo_rotulo)+scale_y_reverse()+labs(x=NULL,y="Posição entre 35 classes",colour=NULL)+
      theme(axis.text.x=element_text(angle=25,hjust=1))
  )
  # PDF padrão preserva a exportação na ausência de dispositivo PNG compatível.
  extensao <- if (capabilities("cairo") || requireNamespace("ragg", quietly = TRUE)) ".png" else ".pdf"
  for (nome in names(figuras)) ggsave(file.path(pasta, paste0(nome, extensao)),
    figuras[[nome]]+theme_minimal(),width=if(nome=="rankings") 11 else 9,
    height=if(nome=="idade_sem_suporte") 9 else 5,dpi=150,bg="white")
  invisible(tabelas)
}
