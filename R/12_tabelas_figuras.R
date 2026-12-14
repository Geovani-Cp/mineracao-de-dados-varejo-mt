# Objetivo: reunir as tabelas principais e as 11 figuras usadas no artigo.
# Dependências: saídas da exploração, padronização, permutação, avaliação e testes.
# Saídas: tabelas CSV e figuras em PDF, com PNG quando o dispositivo estiver disponível.

exportar_resultados <- function(pasta_exploratoria = "resultados-modulares/02_exploratoria",
                                pasta_padronizacao = "resultados-modulares/03_padronizacao",
                                teste = "resultados-modulares/10_teste",
                                saida = "resultados-modulares/12_artigo") {
  library(ggplot2)
  library(dplyr)
  pasta <- file.path(saida, "figuras")
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)

  # Aproveita as seis figuras exploratórias da mesma rodada, já exportadas no módulo 02.
  nomes_exploratorios <- c("01-situacao-cadastral", "02-aberturas-por-ano",
    "03-segmentos-mais-frequentes", "06-idade-por-situacao",
    "07-capital-logaritmico", "08-municipios")
  pdf_exploratorios <- paste0(nomes_exploratorios, ".pdf")
  png_exploratorios <- paste0(nomes_exploratorios, ".png")
  png_exploratorios <- png_exploratorios[file.exists(file.path(pasta_exploratoria, png_exploratorios))]
  stopifnot(all(file.copy(file.path(pasta_exploratoria, c(pdf_exploratorios, png_exploratorios)),
                          pasta, overwrite = TRUE)))

  # Lê apenas tabelas agregadas. Códigos CNAE são rótulos categóricos.
  ler <- function(pasta, arquivo, ...) {
    readr::read_csv(file.path(pasta, arquivo), show_col_types = FALSE, ...)
  }
  rank <- ler(pasta_padronizacao, "ranking.csv",
              col_types = readr::cols(classe_cnae = readr::col_character()))
  roc <- ler(teste, "roc.csv")
  mat <- ler(teste, "matrizes.csv")
  imp <- ler(teste, "importancia.csv")
  met <- ler(teste, "metricas.csv")
  amostra <- ler(teste, "amostra.csv")
  ativo <- "#127568"
  neutro <- "#476681"
  cinza <- "#67737B"
  cores_modelo <- c(Baseline = cinza, Logística = neutro, Floresta = ativo)
  num <- scales::label_number(big.mark = ".", decimal.mark = ",", accuracy = 1)
  pct <- scales::label_percent(accuracy = 1, decimal.mark = ",")
  pct1 <- scales::label_percent(accuracy = .1, decimal.mark = ",")
  fonte_cnpj <- "Fonte: Dados Abertos do CNPJ (novembro de 2026), recorte do varejo de MT."
  tema <- theme_minimal(base_size = 11, base_family = "sans") +
    theme(plot.title = element_text(face = "bold", size = 14),
          plot.subtitle = element_text(colour = "#414851", size = 10),
          plot.caption = element_text(hjust = 0, size = 8, colour = "#414851"),
          panel.grid.minor = element_blank(), legend.position = "bottom",
          panel.grid.major.y = element_blank())
  situacao <- function(x) factor(x, levels = c("ATIVA","BAIXADA"), labels = c("Ativa","Baixada"))
  modelo <- function(x) factor(x, levels = names(cores_modelo))
  rotular_cnae <- function(codigo, descricao, largura = 42) {
    curto <- sub("^COMÉRCIO VAREJISTA (ESPECIALIZADO )?DE ", "", descricao)
    stringr::str_wrap(paste(codigo, stringr::str_to_sentence(curto)), width = largura)
  }
  barra <- function(dados, x, x_rotulo, rotulo, cor, formato) {
    ggplot(dados, aes(x = {{ x }}, y = item)) +
      geom_col(fill = cor, width = .72) +
      geom_text(aes(label = {{ rotulo }}), hjust = -.12, size = 3.2) +
      scale_x_continuous(labels = formato, expand = expansion(mult = c(0, .19))) +
      labs(x = x_rotulo, y = NULL)
  }
  # A ordem bruta resolve empates por volume. O segmento conecta as duas taxas
  # da mesma classe e o segundo painel ordena pela taxa padronizada.
  top_ativos <- rank |> arrange(pos_bruta,desc(estabelecimentos),classe_cnae) |> slice_head(n=10) |>
    mutate(item=factor(rotular_cnae(classe_cnae,descricao_classe),
                       levels=rev(rotular_cnae(classe_cnae,descricao_classe))))
  p4 <- barra(top_ativos,proporcao_bruta,"Proporção de ativos na classe",
              paste0(pct1(proporcao_bruta)," · n = ",num(estabelecimentos)),ativo,pct) +
    labs(title="Dez classes CNAE com maior proporção de ativos",
         subtitle="Proporções brutas entre ativos e baixados no recorte")
  
  r <- rank |> arrange(pos_padronizada,classe_cnae) |>
    mutate(item=factor(rotular_cnae(classe_cnae,descricao_classe,40),
                       levels=rev(rotular_cnae(classe_cnae,descricao_classe,40))))
  p5 <- ggplot(r,aes(y=item)) +
    geom_segment(aes(yend=item,x=proporcao_bruta,xend=proporcao_padronizada),colour="#A1AAB0") +
    geom_point(aes(proporcao_bruta,colour="Bruta"),size=2) +
    geom_point(aes(proporcao_padronizada,colour="Padronizada"),size=2) +
    scale_colour_manual(values=c(Bruta=neutro,Padronizada=ativo)) +
    scale_x_continuous(labels=pct) +
    labs(title="Proporções brutas e padronizadas por idade",
      subtitle="Ordenação pela proporção padronizada",x="Proporção de ativos",y=NULL,colour=NULL,
      caption=paste(fonte_cnpj,"Padronização direta nas cinco faixas etárias da base.",sep="\n"))

  # A ROC mostra o compromisso entre sensibilidade e falsos positivos em cada corte.
  roc$modelo <- modelo(roc$modelo)
  rot_roc <- setNames(paste0(met$modelo, " (AUC ", formatC(met$ROC_AUC,format="f",digits=3,
                                                       decimal.mark=","),")"),met$modelo)
  fonte_teste <- paste0("Fonte: teste final agrupado por empresa (n = ",num(amostra$n_teste),").")
  p9 <- ggplot(roc,aes(1-specificity,sensitivity,colour=modelo)) +
    geom_path(linewidth=.8) + coord_equal() +
    scale_colour_manual(values=cores_modelo,labels=rot_roc) +
    scale_x_continuous(labels=pct) + scale_y_continuous(labels=pct) +
    labs(title="Curvas ROC no conjunto de teste",subtitle="BAIXADA como classe positiva",
         x="1 − especificidade",y="Sensibilidade",colour=NULL,caption=fonte_teste)
  # A cor expressa proporções dentro da classe observada e o texto indica contagens.
  mat <- mat |> mutate(modelo=modelo(modelo), observada=situacao(observada),
      prevista=situacao(prevista)) |> group_by(modelo,observada) |>
    mutate(p=Freq/sum(Freq)) |> ungroup()
  p10 <- ggplot(mat,aes(prevista,observada,fill=p)) +
    geom_tile(colour="white",linewidth=.6) +
    geom_text(aes(label=num(Freq),colour=p>.6),size=4) +
    scale_colour_manual(values=c("FALSE"="#172837","TRUE"="white"),guide="none") +
    scale_fill_gradient(low="#EFF5F4",high=ativo,labels=pct,limits=c(0,1),
                        guide=guide_colourbar(display="rectangles")) +
    facet_wrap(~modelo) +
    labs(title="Matrizes de confusão no conjunto de teste",subtitle="Limiar de classificação de 0,5",
         x="Classe prevista",y="Classe observada",fill="Dentro da classe\nobservada",caption=fonte_teste)
  # A queda de AUC resume a perda de discriminação ao embaralhar um preditor.
  # As barras são mínimo e máximo das três repetições originais.
  variaveis <- c(idade_estabelecimento="Idade cadastral",log_capital="Capital social (log)",
    natureza_juridica="Natureza jurídica",porte="Porte",tipo_estabelecimento="Matriz ou filial",
    classe_cnae="Classe CNAE",municipio_codigo="Município")
  imp <- imp |> filter(modelo %in% c("Logística","Floresta")) |>
    mutate(modelo=modelo(modelo), variavel=factor(variavel,levels=rev(names(variaveis))))
  p11 <- ggplot(imp,aes(queda_auc,variavel,colour=modelo)) +
    geom_vline(xintercept=0,colour="grey70") +
    geom_errorbar(aes(xmin=minimo,xmax=maximo),orientation="y",width=.23) +
    geom_point(size=2.5) + facet_wrap(~modelo) +
    scale_colour_manual(values=cores_modelo,guide="none") +
    scale_y_discrete(labels=variaveis) +
    scale_x_continuous(labels=scales::label_number(decimal.mark=",")) +
    labs(title="Importância por permutação no conjunto de teste",
      x="Queda média de ROC-AUC",y=NULL,
      caption=paste(fonte_teste,"Barras mostram o intervalo observado em três permutações.",sep="\n"))

  figuras <- list("04-segmentos-maior-proporcao-ativa" = p4,
    "05-bruta-e-padronizada" = p5, "09-curvas-roc" = p9,
    "10-matrizes-confusao" = p10, "11-importancia-variaveis" = p11)
  larguras <- c(9, 9, 7, 9, 9)
  alturas <- c(5.5, 13, 5.5, 4.5, 4.8)
  for (i in seq_along(figuras)) {
    fig <- figuras[[i]] + tema
    if (is.null(fig$labels$caption)) fig <- fig + labs(caption = fonte_cnpj)
    if (i == 2L) fig <- fig + theme(axis.text.y = element_text(size = 8))
    destino <- file.path(pasta, names(figuras)[i])
    # Sem Cairo, PDF padrão mantém as figuras disponíveis. ragg é opcional.
    dispositivo <- if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
    ggsave(paste0(destino, ".pdf"), fig, width = larguras[i], height = alturas[i],
           device = dispositivo, bg = "white")
    if (capabilities("cairo")) {
      ggsave(paste0(destino, ".png"), fig, width = larguras[i], height = alturas[i],
             dpi = 300, bg = "white", device = grDevices::png, type = "cairo")
    } else if (requireNamespace("ragg", quietly = TRUE)) {
      ggsave(paste0(destino, ".png"), fig, width = larguras[i], height = alturas[i],
             dpi = 300, bg = "white", device = ragg::agg_png)
    }
  }
  tabelas <- c(file.path(pasta_padronizacao, "ranking.csv"),
    file.path(teste, paste0(c("metricas", "matrizes", "bootstrap_agrupado", "testes", "importancia"), ".csv")))
  stopifnot(all(file.copy(tabelas, saida, overwrite = TRUE)))
  invisible(list.files(saida, recursive = TRUE))
}
