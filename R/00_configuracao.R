# Objetivo: conferir as entradas locais e reunir os parâmetros de reprodução.
# Dependências: R e os dois CSVs na raiz do projeto. readr será usado no módulo 01.
# Resultado: configuração compartilhada e diagnóstico do ambiente, sem ler a base.
# No console, abra a pasta raiz e use source("R/00_configuracao.R").
# O renv.lock registra o ambiente de referência. A restauração é opcional.

configurar_projeto <- function() {
  # A raiz é a pasta de trabalho. Os nomes relativos valem em qualquer computador.
  entradas <- c(base = "base_final_v2.csv", cnae = "dicionario-cnae.csv")
  faltantes <- entradas[!file.exists(entradas)]
  if (length(faltantes)) {
    stop("Abra a raiz do projeto. Arquivos ausentes: ", paste(faltantes, collapse = ", "))
  }

  # requireNamespace verifica a instalação sem anexar o pacote ao caminho de busca.
  if (!requireNamespace("readr", quietly = TRUE)) {
    stop('Instale readr com install.packages("readr") e execute novamente.')
  }

  list(
    base = entradas[["base"]],
    cnae = entradas[["cnae"]],
    # A validação compara as contagens com o recorte transversal de novembro de 2026.
    estabelecimentos = 279623L,
    empresas = 264923L,
    classes_cnae = 35L,
    # As sementes preservam os sorteios do fluxo original. As duas threads
    # limitam o paralelismo inicial da floresta, mantendo as 500 árvores.
    semente = 2026L,
    arvores_floresta = 500L,
    threads_floresta = 2L,
    # O limiar converte a probabilidade de BAIXADA em classe prevista.
    classe_positiva = "BAIXADA",
    limiar = 0.5,
    # Cada réplica do bootstrap sorteia empresas com reposição, em pares de previsões.
    replicas_bootstrap = 2000L,
    versoes = c(R = as.character(getRversion()),
                readr = as.character(utils::packageVersion("readr"))),
    # Registrar a capacidade gráfica permite escolher o dispositivo nos módulos de figuras.
    cairo = isTRUE(capabilities("cairo"))
  )
}

configuracao <- configurar_projeto()
