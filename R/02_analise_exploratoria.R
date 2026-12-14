# Objetivo: reproduzir as frequências e figuras exploratórias do recorte publicado.
# Dependências: recorte do módulo 01 e pacotes ggplot2, dplyr, scales e stringr.
# Saídas: tabelas CSV e figuras PNG/PDF na pasta indicada. A função devolve as
# tabelas agregadas para inspeção. Cada unidade contada é um estabelecimento.

executar_analise_exploratoria <- function(recorte = recorte_validado,
                                         pasta = "resultados-modulares/02_exploratoria") {
  library(ggplot2)
  library(dplyr)
  base <- recorte$dados
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)

  # Cores identificam a situação atual nos diferentes gráficos. Os formatadores
  # usam a convenção brasileira e o tema controla apenas a apresentação.
  ativo <- "#127568"
  baixado <- "#A8512B"
  neutro <- "#476681"
  cores_situacao <- c(Ativa = ativo, Baixada = baixado)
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
  # Retira o prefixo comum do rótulo e quebra linhas para acomodar nomes longos.
  rotular_cnae <- function(codigo, descricao, largura = 42) {
    curto <- sub("^COMÉRCIO VAREJISTA (ESPECIALIZADO )?DE ", "", descricao)
    stringr::str_wrap(paste(codigo, stringr::str_to_sentence(curto)), width = largura)
  }
  # As barras horizontais deixam espaço à direita para a frequência anotada.
  # x recebe a coluna numérica, item define a ordem e formato controla o eixo.
  barra <- function(dados, x, x_rotulo, rotulo, cor, formato) {
    ggplot(dados, aes(x = {{ x }}, y = item)) +
      geom_col(fill = cor, width = .72) +
      geom_text(aes(label = {{ rotulo }}), hjust = -.12, size = 3.2) +
      scale_x_continuous(labels = formato, expand = expansion(mult = c(0, .19))) +
      labs(x = x_rotulo, y = NULL)
  }

  # As proporções usam o total de ativos e baixados como denominador.
  geral <- tibble::tibble(
    situacao = factor(names(cores_situacao), levels = names(cores_situacao)),
    n = as.integer(recorte$resumo$situacao[c("ATIVA", "BAIXADA")])
  ) |>
    mutate(p = n / sum(n), etiqueta = paste0(pct1(p), " (", num(n), ")"))
  stopifnot(sum(geral$n) == nrow(base))
  p1 <- ggplot(geral, aes(p,situacao,fill=situacao)) +
    geom_col(width=.58, show.legend=FALSE) +
    geom_text(aes(label=etiqueta), hjust=-.12, size=3.4) +
    scale_fill_manual(values=cores_situacao) +
    scale_x_continuous(labels=pct, expand=expansion(mult=c(0,.27))) +
    labs(title="Situação cadastral dos estabelecimentos", x="Proporção no recorte", y=NULL)

  # Extrai o ano civil e conta as aberturas por situação observada no recorte.
  # As barras empilham as duas situações para cada ano. O último ano é parcial.
  ano <- base |>
    transmute(ano=as.integer(format(data_abertura,"%Y")), situacao=situacao(situacao)) |>
    count(ano,situacao)
  stopifnot(sum(ano$n)==nrow(base))
  p2 <- ggplot(ano,aes(ano,n,fill=situacao)) +
    geom_col(width=.83) + scale_fill_manual(values=cores_situacao) +
    scale_x_continuous(breaks=c(seq(1970,2020,10),2026)) +
    scale_y_continuous(labels=num,expand=expansion(mult=c(0,.05))) +
    labs(title="Aberturas por ano e situação cadastral no recorte",
      subtitle="Estabelecimentos incluídos na base de novembro de 2026",
      x="Ano de abertura",y="Estabelecimentos",fill=NULL,
      caption=paste(fonte_cnpj,"2026 é parcial; as barras agrupam aberturas, não eventos de baixa.",sep="\n"))

  # Conta todos os estabelecimentos por CNAE e adiciona a descrição do dicionário.
  # O código resolve empates de frequência e o fator invertido coloca o maior no topo.
  des <- base |> count(classe_cnae, name = "estabelecimentos") |>
    left_join(distinct(recorte$dicionario, classe_cnae, descricao_classe), by = "classe_cnae")
  top_n <- des |> arrange(desc(estabelecimentos),classe_cnae) |> slice_head(n=10) |>
    mutate(item=factor(rotular_cnae(classe_cnae,descricao_classe),
                       levels=rev(rotular_cnae(classe_cnae,descricao_classe))))
  p3 <- barra(top_n,estabelecimentos,"Estabelecimentos",num(estabelecimentos),neutro,num) +
    labs(title="Dez classes CNAE com mais estabelecimentos")

  # As linhas comparam a forma das distribuições. Cada situação soma 100%,
  # permitindo comparar perfis etários mesmo com totais de registros distintos.
  idade <- base |> transmute(idade=idade_estabelecimento,situacao=situacao(situacao)) |>
    count(situacao,idade) |> group_by(situacao) |> mutate(p=n/sum(n)) |> ungroup()
  p6 <- ggplot(idade,aes(idade,p,colour=situacao)) +
    geom_line(linewidth=.85) + scale_colour_manual(values=cores_situacao) +
    scale_y_continuous(labels=pct) +
    labs(title="Distribuição da idade por situação cadastral",
         subtitle="Percentuais calculados dentro de cada situação",x="2026 menos ano de abertura",
         y="Proporção na situação",colour=NULL)

  # O histograma tem 50 intervalos na escala log10 e usa somente capital positivo.
  # A legenda quantifica os zeros. Selecionar só capital evita copiar outras colunas.
  capital <- base |> select(capital_social) |> filter(capital_social > 0)
  p7 <- ggplot(capital,aes(capital_social)) +
    geom_histogram(bins=50,fill=neutro,colour="white",linewidth=.12) +
    scale_x_log10(breaks=10^seq(0,12,2),labels=num) +
    scale_y_continuous(labels=num) +
    labs(title="Distribuição do capital social positivo",
      subtitle=paste0("Capital zero em ",num(sum(base$capital_social==0))," registros (",
                      pct1(mean(base$capital_social==0)),")"),
      x="Capital social (R$, escala logarítmica)",y="Estabelecimentos")

  # O ranking municipal usa frequências absolutas. Os nomes vêm do Eda.R histórico.
  nomes <- c("9067"="Cuiabá","9167"="Várzea Grande","9151"="Rondonópolis",
             "8985"="Sinop","9185"="Tangará da Serra","9035"="Barra do Garças",
             "9047"="Cáceres","9907"="Sorriso","9871"="Primavera do Leste",
             "8987"="Alta Floresta")
  municipios <- base |> count(municipio_codigo, sort = TRUE)
  mun <- municipios |> slice_head(n = 10)
  stopifnot(all(mun$municipio_codigo %in% names(nomes)))
  mun$item <- factor(unname(nomes[mun$municipio_codigo]),
                     levels=rev(unname(nomes[mun$municipio_codigo])))
  p8 <- barra(mun,n,"Estabelecimentos",num(n),neutro,num) +
    labs(title="Dez municípios com mais estabelecimentos",
         subtitle="Ativos e baixados no recorte")

  # Reproduz a distribuição de porte registrada na análise inicial. Cada código
  # tem uma contagem e uma fração do total de estabelecimentos do recorte.
  porte <- base |> count(porte) |> mutate(proporcao = n / sum(n))
  tabelas <- list(situacao = select(geral, -etiqueta), aberturas = ano,
                  cnae = des, idade = idade,
                  capital_zero = as.data.frame(recorte$resumo$por_situacao),
                  municipios = municipios, porte = porte)
  for (nome in names(tabelas)) {
    readr::write_csv(tabelas[[nome]], file.path(pasta, paste0(nome, ".csv")))
  }

  # Preserva as dimensões dos gráficos da entrega. Usa Cairo quando disponível,
  # ragg para PNG quando instalado, e PDF padrão em ambientes sem Cairo.
  figuras <- list(
    "01-situacao-cadastral" = p1, "02-aberturas-por-ano" = p2,
    "03-segmentos-mais-frequentes" = p3, "06-idade-por-situacao" = p6,
    "07-capital-logaritmico" = p7, "08-municipios" = p8
  )
  larguras <- c(7, 8, 9, 7, 9, 9)
  alturas <- c(3.3, 4.5, 5.5, 4.5, 4.5, 5)
  for (i in seq_along(figuras)) {
    caminho <- file.path(pasta, names(figuras)[i])
    figura <- figuras[[i]] + tema
    if (is.null(figura$labels$caption)) figura <- figura + labs(caption = fonte_cnpj)
    if (capabilities("cairo")) {
      ggsave(paste0(caminho, ".png"), figura, width = larguras[i], height = alturas[i],
             dpi = 300, bg = "white", device = grDevices::png, type = "cairo")
      ggsave(paste0(caminho, ".pdf"), figura, width = larguras[i], height = alturas[i],
             device = grDevices::cairo_pdf, bg = "white", fallback_resolution = 300)
    } else {
      ggsave(paste0(caminho, ".pdf"), figura, width = larguras[i], height = alturas[i],
             device = grDevices::pdf, bg = "white")
      if (requireNamespace("ragg", quietly = TRUE)) {
        ggsave(paste0(caminho, ".png"), figura, width = larguras[i], height = alturas[i],
               dpi = 300, bg = "white", device = ragg::agg_png)
      }
    }
  }
  invisible(tabelas)
}
