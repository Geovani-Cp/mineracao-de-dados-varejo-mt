# Caminhos e protocolo validados. Scripts R são executados na raiz.
projeto <- list(base = "base_final_v2.csv", cnae = "dicionario-cnae.csv",
  teste = "resultados-teste-artigo", classe_positiva = "BAIXADA", limiar = 0.5,
  semente = 2026L, replicas_bootstrap = 2000L,
  originais_teste = c("comparacao-final.R", "modelo-referencia.R", "base_final_v2.csv"))

ler_base <- function(arquivo = projeto$base) {
  dados <- readr::read_csv(
    arquivo, show_col_types = FALSE,
    col_types = readr::cols(
      .default = readr::col_character(),
      capital_social = readr::col_double(),
      idade_estabelecimento = readr::col_integer(),
      data_abertura = readr::col_date()
    )
  )
  stopifnot(!nrow(readr::problems(dados)), !anyNA(dados),
            !anyDuplicated(dados[c("cnpj_basico", "ordem", "digito")]),
            setequal(dados$situacao, c("ATIVA", "BAIXADA")))
  dados
}

ler_cnae <- function(arquivo = projeto$cnae) {
  readr::read_csv(arquivo, col_types = readr::cols(.default = readr::col_character()))
}

validar_cnae <- function(dados, dicionario) {
  usadas <- unique(dados[c("classe_cnae", "cnae_principal")])
  posicao <- match(usadas$cnae_principal, dicionario$cnae_principal)
  stopifnot(!anyNA(dicionario), !anyDuplicated(dicionario$cnae_principal),
            all(dicionario$divisao_cnae == "47"),
            all(nzchar(dicionario$descricao_classe)),
            all(nzchar(dicionario$descricao_subclasse)),
            !anyNA(posicao),
            all(usadas$classe_cnae == dicionario$classe_cnae[posicao]))
  c(classes = length(unique(usadas$classe_cnae)),
    subclasses = nrow(usadas), subclasses_no_dicionario = nrow(dicionario))
}

resumir_recorte <- function(dados) {
  referencia <- as.Date("2026-11-30")
  diferenca <- as.integer(format(referencia, "%Y")) -
    as.integer(format(dados$data_abertura, "%Y"))
  # Anos completos usam o aniversário civil na referência registrada no SQL.
  completos <- diferenca -
    as.integer(format(dados$data_abertura, "%m%d") > format(referencia, "%m%d"))
  stopifnot(all(dados$data_abertura <= referencia),
            all(diferenca == dados$idade_estabelecimento))
  list(
    estabelecimentos = nrow(dados),
    empresas = length(unique(dados$cnpj_basico)),
    situacao = table(dados$situacao),
    por_situacao = table(dados$situacao, capital_zero = dados$capital_social == 0),
    empresas_capital_zero = length(unique(dados$cnpj_basico[dados$capital_social == 0])),
    referencia_idade = referencia,
    abertura = range(dados$data_abertura),
    diferencas_anos_completos = sum(completos != dados$idade_estabelecimento)
  )
}

# O cache preserva o pareamento por linha e dispensa novos ajustes.
ler_cache_teste <- function() {
  caminho <- file.path(projeto$teste, "previsoes-e-importancia.rds")
  if (!file.exists(caminho)) stop("Cache ausente. Restaure a cópia validada.")
  entrada <- readRDS(caminho)
  if (!identical(entrada$assinatura$arquivos, tools::md5sum(projeto$originais_teste))) {
    stop("As fontes do teste diferem da assinatura registrada no cache.")
  }
  z <- entrada$previsoes
  stopifnot(nrow(z) == 55925L, length(unique(z$cnpj_basico)) == 53145L,
    !anyNA(z), identical(levels(z$situacao), c(projeto$classe_positiva, "ATIVA")),
    identical(entrada$limiar, projeto$limiar), is.finite(entrada$prevalencia_treino),
    all(is.finite(z$prob_logistica)), all(is.finite(z$prob_floresta)))
  entrada
}
