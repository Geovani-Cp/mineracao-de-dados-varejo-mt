# Objetivo: reproduzir a padronização direta por idade e os contrastes publicados.
# Dependências: recorte validado do módulo 01, dplyr, ggplot2, tidyr, readr,
# scales e stringr. A população de referência é o recorte inteiro.
# Saídas: CSVs de estimativas e suporte, pares de classes e gráficos diagnósticos.
# A função devolve as tabelas, permitindo comparar a rodada à referência.

executar_padronizacao_etaria <- function(recorte = recorte_validado,
                                         pasta = "resultados-modulares/03_padronizacao") {
  library(dplyr)
  library(ggplot2)
  dados <- recorte$dados
  dicionario <- recorte$dicionario
  stopifnot(all(dados$idade_estabelecimento >= 0))
  referencia <- as.Date("2026-11-30")
  stopifnot(all(dados$data_abertura <= referencia))
  # A data de referência é a do recorte. Comparar aniversários reproduz a sensibilidade publicada.
  # A idade original usa diferença de anos. O cenário alternativo usa aniversários.
  dados <- dados |> select(cnpj_basico, classe_cnae, situacao, capital_social,
                           idade_estabelecimento, data_abertura) |>
    mutate(ativa = situacao == "ATIVA",
    idade_completa = as.integer(format(referencia, "%Y")) -
      as.integer(format(data_abertura, "%Y")) -
      as.integer(format(data_abertura, "%m%d") > format(referencia, "%m%d"))
  )
  # Uma descrição por classe garante que a junção não multiplique os registros.
  classes <- dicionario |> distinct(classe_cnae, descricao_classe)
  stopifnot(!anyDuplicated(classes$classe_cnae))
  # O agrupamento define o denominador de cada classe. A média de ativa é a fração
  # de estabelecimentos ativos e os quartis descrevem a dispersão etária.
  descritiva <- dados |> group_by(classe_cnae) |> summarise(
    estabelecimentos = n(), empresas = n_distinct(cnpj_basico),
    ativos = sum(ativa), baixados = sum(!ativa), proporcao_bruta = mean(ativa),
    idade_media = mean(idade_estabelecimento),
    idade_q1 = quantile(idade_estabelecimento, .25),
    idade_mediana = median(idade_estabelecimento),
    idade_q3 = quantile(idade_estabelecimento, .75),
    capital_mediano = median(capital_social),
    proporcao_capital_zero = mean(capital_social == 0), .groups = "drop"
  ) |> left_join(classes, by = "classe_cnae") |>
    relocate(descricao_classe, .after = classe_cnae)

  # idade contém um valor por estabelecimento. limites são os extremos superiores
  # de cada intervalo fechado à direita. rotulos identifica as faixas em ordem.
  estratificar <- function(idade, limites, rotulos) {
    faixa <- cut(idade, c(-1, limites, Inf), labels = rotulos, ordered_result = TRUE)
    stopifnot(!anyNA(faixa))
    # Cada peso é a fração de todos os estabelecimentos na faixa, independentemente do CNAE.
    pesos <- tibble(faixa_idade = faixa) |> count(faixa_idade, .drop = FALSE, name = "referencia_n") |>
      mutate(peso = referencia_n / sum(referencia_n))
    # Estima a proporção de ativos em cada combinação de classe e faixa.
    observadas <- dados |> mutate(faixa_idade = faixa) |> group_by(classe_cnae, faixa_idade) |>
      summarise(estabelecimentos = n(), empresas = n_distinct(cnpj_basico),
                ativos = sum(ativa), .groups = "drop")
    # A grade enumera todas as combinações para distinguir ausência de observação de zero ativo.
    celulas <- tidyr::expand_grid(classe_cnae = descritiva$classe_cnae,
                                 faixa_idade = levels(faixa)) |>
      mutate(faixa_idade = factor(faixa_idade, levels = levels(faixa), ordered = TRUE)) |>
      left_join(observadas, by = c("classe_cnae", "faixa_idade")) |>
      left_join(pesos, by = "faixa_idade") |> left_join(classes, by = "classe_cnae") |>
      # Contagens ausentes viram zero. A proporção fica indefinida em uma célula vazia.
      mutate(across(c(estabelecimentos, empresas, ativos), ~ coalesce(.x, 0L)),
             proporcao_ativa = if_else(estabelecimentos > 0, ativos / estabelecimentos, NA_real_),
             suporte = case_when(estabelecimentos == 0 ~ "vazia",
                                 estabelecimentos < 30 ~ "1 a 29",
                                 TRUE ~ "30 ou mais"))
    # Se uma faixa de peso positivo não tiver observações, a soma retorna NA.
    ajustadas <- celulas |> filter(peso > 0) |> group_by(classe_cnae) |>
      summarise(proporcao_padronizada = sum(peso * proporcao_ativa),
                celulas_vazias = sum(suporte == "vazia"),
                celulas_pequenas = sum(suporte == "1 a 29"),
                min_celula = min(estabelecimentos), .groups = "drop")
    # As margens devem recuperar o total do recorte e os pesos devem somar um.
    stopifnot(abs(sum(pesos$peso) - 1) < 1e-12,
              sum(celulas$estabelecimentos) == nrow(dados),
              sum(celulas$ativos) == sum(dados$ativa))
    list(celulas = celulas, pesos = pesos, ajustadas = ajustadas)
  }

  # Ordena em ordem decrescente. Empates recebem a menor posição compartilhada.
  # Uma variação positiva significa ganho de posições com o ajuste.
  ranquear <- function(tabela) {
    tabela |> mutate(pos_bruta = min_rank(desc(proporcao_bruta)),
      pos_padronizada = min_rank(desc(proporcao_padronizada)),
      diferenca_pp = 100 * (proporcao_padronizada - proporcao_bruta),
      variacao_posicao = pos_bruta - pos_padronizada) |>
      arrange(pos_padronizada, classe_cnae)
  }

  # Usa as cinco faixas publicadas. Os cenários adicionais reproduzem a análise de
  # sensibilidade já existente e ficam em tabela própria.
  idade <- dados$idade_estabelecimento
  limites <- c(2, 5, 10, 20)
  faixas <- c("0–2", "3–5", "6–10", "11–20", "21+")
  cenarios <- list(
    principal = estratificar(idade, limites, faixas),
    faixas_alternativas = estratificar(idade, c(1, 4, 9, 19, 29),
                                      c("0–1", "2–4", "5–9", "10–19", "20–29", "30+")),
    faixas_amplas = estratificar(idade, c(4, 9, 19), c("0–4", "5–9", "10–19", "20+")),
    anos_completos = estratificar(dados$idade_completa, limites, faixas)
  )
  # Associa a taxa bruta à taxa ponderada da mesma classe antes de ordenar.
  rankings <- lapply(cenarios, function(cenario) {
    descritiva |> select(classe_cnae, descricao_classe, estabelecimentos, proporcao_bruta) |>
      left_join(cenario$ajustadas, by = "classe_cnae") |> ranquear()
  })
  ranking <- rankings$principal
  sensibilidade <- bind_rows(rankings, .id = "cenario") |>
    left_join(select(ranking, classe_cnae, base_padronizada = proporcao_padronizada,
                     pos_base = pos_padronizada), by = "classe_cnae") |>
    mutate(diferenca_base_pp = 100 * (proporcao_padronizada - base_padronizada),
           ganho_posicao_vs_principal = pos_base - pos_padronizada)
  # Os cortes de tamanho restringem a elegibilidade para o ranking.
  # Pesos e estimativas continuam sendo os da população inteira.
  tamanho <- bind_rows(lapply(c(0, 500, 1000, 5000), function(corte) {
    ranking |> filter(estabelecimentos >= corte) |> ranquear() |>
      mutate(min_estabelecimentos = corte, .before = 1)
  }))
  por_porte <- ranking |> mutate(faixa_tamanho = cut(estabelecimentos,
    c(0, 500, 1000, 5000, Inf), right = FALSE,
    labels = c("<500", "500–999", "1.000–4.999", "5.000+"))) |>
    group_by(faixa_tamanho) |>
    summarise(classes = n(), com_celula_pequena = sum(celulas_pequenas > 0),
      mediana_diferenca_absoluta_pp = median(abs(diferenca_pp)),
      max_diferenca_absoluta_pp = max(abs(diferenca_pp)), .groups = "drop")

  # Um par reverte estritamente quando toda diferença estratificada tem
  # sinal oposto à diferença bruta. Empates são tratados separadamente.
  # Compara apenas pares distintos. O arredondamento a 12 casas estabiliza empates numéricos.
  pares <- utils::combn(sort(ranking$classe_cnae), 2, simplify = FALSE)
  diferenca <- function(x) sign(round(x, 12))
  comparar_par <- function(par) {
    a <- ranking[match(par, ranking$classe_cnae), ]
    estratos <- cenarios$principal$celulas |>
      filter(classe_cnae %in% par) |> arrange(classe_cnae, faixa_idade)
    p1 <- estratos$proporcao_ativa[estratos$classe_cnae == par[1]]
    p2 <- estratos$proporcao_ativa[estratos$classe_cnae == par[2]]
    # Calcula diferenças A menos B na mesma ordem para as duas taxas e para cada faixa.
    bruto <- diff(rev(a$proporcao_bruta))
    padronizado <- diff(rev(a$proporcao_padronizada))
    sinal <- diferenca(bruto)
    sinais_faixas <- diferenca(p1 - p2)
    comparavel <- sinal != 0 && !anyNA(sinais_faixas)
    tibble(classe_a = par[1], classe_b = par[2], bruto_a_menos_b_pp = bruto * 100,
      padronizado_a_menos_b_pp = padronizado * 100,
      faixas_a_maior = sum(sinais_faixas > 0, na.rm = TRUE),
      faixas_b_maior = sum(sinais_faixas < 0, na.rm = TRUE),
      faixas_empatadas = sum(sinais_faixas == 0, na.rm = TRUE),
      faixas_sem_suporte = sum(is.na(sinais_faixas)),
      # Uma inversão troca o sinal entre as taxas bruta e ajustada. Simpson estrito
      # exige sinal contrário ao bruto em todas as faixas, sem empate nem ausência.
      inversao_ranking = sinal * diferenca(padronizado) < 0,
      simpson_estrito = if (comparavel) all(sinais_faixas == -sinal) else NA,
      reversao_com_empate = if (comparavel) {
        any(sinais_faixas == 0) && any(sinais_faixas == -sinal) &&
          all(sinais_faixas %in% c(0, -sinal))
      } else NA)
  }
  comparacoes <- bind_rows(lapply(pares, comparar_par))

  # Grava resultados desta rodada em diretório próprio. CSVs preservam as estimativas completas.
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  combinar_cenarios <- function(campo) {
    bind_rows(lapply(cenarios, function(cenario) {
      mutate(cenario[[campo]], faixa_idade = as.character(faixa_idade))
    }), .id = "cenario")
  }
  tabelas <- list(descritiva = descritiva, ranking = ranking,
    estratos = combinar_cenarios("celulas"),
    pesos = combinar_cenarios("pesos"),
    pares = comparacoes, sensibilidade = sensibilidade,
    sensibilidade_tamanho = tamanho, resumo_tamanho = por_porte)
  for (nome in names(tabelas)) {
    readr::write_csv(tabelas[[nome]], file.path(pasta, paste0(nome, ".csv")), na = "")
  }

  pct <- scales::label_percent(accuracy = 1, decimal.mark = ",")
  # As descrições completas continuam disponíveis nos CSVs.
  ordem <- rev(arrange(ranking, pos_bruta, classe_cnae)$classe_cnae)
  rotulos <- classes |>
    mutate(rotulo = paste(classe_cnae, sub("^COMÉRCIO VAREJISTA (ESPECIALIZADO )?DE ", "",
                                          descricao_classe))) |>
    mutate(rotulo = stringr::str_wrap(rotulo, width = 46))
  nomes <- setNames(rotulos$rotulo, rotulos$classe_cnae)
  eixo <- function() scale_y_discrete(limits = ordem, labels = nomes)
  tema <- theme_minimal(base_size = 10) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7))
  disponiveis <- filter(ranking, !is.na(proporcao_padronizada))
  pesos_principais <- cenarios$principal$pesos
  # Reaproveita os gráficos originais. Barras ordenam taxas e posições, boxplots
  # mostram a idade, e o mapa marca células pequenas para dar contexto ao ajuste.
  figuras <- list(
    ranking_bruto = ggplot(ranking, aes(proporcao_bruta, classe_cnae)) +
      geom_col(fill = "#246967") + eixo() + scale_x_continuous(labels = pct) +
      labs(x = "Proporção bruta de ativos", y = NULL) + tema,
    idade = ggplot(dados, aes(idade_estabelecimento, classe_cnae)) +
      geom_boxplot(outlier.alpha = .18, outlier.size = .5, fill = "#A7D2CA") + eixo() +
      labs(x = "Idade cadastral em diferença de anos", y = NULL) + tema,
    mapa_ativo = ggplot(cenarios$principal$celulas, aes(faixa_idade, classe_cnae)) +
      geom_tile(aes(fill = proporcao_ativa), colour = "white") +
      geom_point(data = filter(cenarios$principal$celulas, suporte == "1 a 29"),
                 shape = 4, size = 1.5) + eixo() +
      scale_fill_gradient(low = "#EDFAF2", high = "#115754", labels = pct,
                          limits = c(0, 1), na.value = "#DDDDDD") +
      labs(x = "Faixa de idade", y = NULL, fill = "Ativos",
           caption = "× indica de 1 a 29 estabelecimentos.") + tema,
    bruto_padronizado = ggplot(disponiveis, aes(y = classe_cnae)) +
      geom_segment(aes(x = proporcao_bruta, xend = proporcao_padronizada,
                       yend = classe_cnae), colour = "grey60") +
      geom_point(aes(proporcao_bruta, colour = "Bruta")) +
      geom_point(aes(proporcao_padronizada, colour = "Padronizada")) +
      eixo() + scale_x_continuous(labels = pct) +
      scale_colour_manual(values = c(Bruta = "#99602B", Padronizada = "#176765")) +
      labs(x = "Proporção de ativos", y = NULL, colour = NULL) + tema,
    mudanca_posicao = ggplot(disponiveis, aes(variacao_posicao, classe_cnae)) +
      geom_vline(xintercept = 0, colour = "grey70") +
      geom_col(aes(fill = variacao_posicao > 0), show.legend = FALSE) + eixo() +
      scale_fill_manual(values = c("#99602B", "#176765")) +
      labs(x = "Posições ganhas (positivo) ou perdidas (negativo)", y = NULL) + tema,
    pesos_etarios = ggplot(pesos_principais, aes(faixa_idade, peso)) +
      geom_col(fill = "#246967", width = .65) + scale_y_continuous(labels = pct) +
      labs(x = "Faixa de idade", y = "Peso na população de referência") + tema
  )
  for (nome in names(figuras)) {
    altura <- if (nome == "pesos_etarios") 4 else 13
    # Prefere PNG. PDF padrão mantém a geração disponível sem Cairo e sem ragg.
    png_disponivel <- capabilities("cairo") || requireNamespace("ragg", quietly = TRUE)
    extensao <- if (png_disponivel) ".png" else ".pdf"
    ggsave(file.path(pasta, paste0(nome, extensao)), figuras[[nome]], width = 10,
           height = altura, dpi = 160, bg = "white")
  }
  invisible(tabelas)
}
