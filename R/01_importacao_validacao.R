# Objetivo: ler o CSV entregue e conferir identidade, cobertura CNAE e recorte.
# Dependências: configuração do módulo 00, readr e as funções de R/projeto.R.
# Resultado: executar_importacao_validacao() devolve os dados e os totais agregados.
# Para estudar as rotinas originais, veja ler_base(), ler_cnae(), validar_cnae()
# e resumir_recorte() em R/projeto.R. Elas continuam compartilhadas pelos scripts.

executar_importacao_validacao <- function(config = configuracao) {
  # local = TRUE carrega as funções históricas no ambiente desta execução.
  # Os caminhos são passados explicitamente para usar as entradas do módulo 00.
  source("R/projeto.R", local = TRUE)

  # ler_base mantém identificadores como texto para preservar zeros à esquerda.
  # Capital é numérico, idade é inteira e a data de abertura é do tipo Date.
  # A leitura exige ausência de erros de conversão, de valores faltantes e
  # de duplicatas da chave CNPJ básico + ordem + dígito. Cada linha é um estabelecimento.
  # ATIVA e BAIXADA são as duas situações do denominador do estudo.
  dados <- ler_base(config$base)

  # O dicionário mantém os códigos como texto. A checagem exige uma linha por
  # subclasse, descrições preenchidas e correspondência com a classe da divisão 47.
  # O resultado conta classes e subclasses observadas e a cobertura do dicionário.
  dicionario <- ler_cnae(config$cnae)
  cobertura_cnae <- validar_cnae(dados, dicionario)

  # A idade original é a diferença entre os anos de referência e de abertura.
  # O resumo confere a regra e conta divergências em relação à idade por
  # aniversário civil. Essa comparação documenta a medida sem recodificar a idade.
  # Capital igual a zero é contado separadamente por situação e por empresa.
  resumo <- resumir_recorte(dados)

  # Rejeitar um recorte diferente evita atribuir os resultados do artigo a outra base.
  stopifnot(
    "Total de estabelecimentos diferente do recorte publicado" =
      resumo$estabelecimentos == config$estabelecimentos,
    "Total de empresas diferente do recorte publicado" =
      resumo$empresas == config$empresas,
    "Total de classes CNAE diferente do recorte publicado" =
      cobertura_cnae[["classes"]] == config$classes_cnae
  )

  # A lista conserva a base para a próxima etapa e os agregados para conferência.
  # A atribuição armazena referências. Nenhuma transformação cria uma segunda base.
  list(dados = dados, dicionario = dicionario, cobertura_cnae = cobertura_cnae,
       resumo = resumo)
}
