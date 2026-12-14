# Varejo de Mato Grosso

Análise transversal do CNPJ de novembro de 2026. O recorte contém 279.623 estabelecimentos ativos ou baixados, 264.923 empresas e 35 classes CNAE.

O código de análise está em [R/](R/), o ponto de entrada é [executar_projeto.R](executar_projeto.R) e os resultados agregados de referência estão em [resultados-referencia/](resultados-referencia/). [consultas-etapa1.sql](consultas-etapa1.sql) documenta a procedência dos dados.

## Análise descritiva

A unidade de análise é o estabelecimento. Os percentuais usam como denominador os **279.623 estabelecimentos ativos ou baixados** observados no recorte do varejo de Mato Grosso. Quando o denominador muda para uma situação cadastral ou classe CNAE, isso é indicado no texto. A idade cadastral é calculada pela diferença entre 2026 e o ano de abertura.

### Situação cadastral e idade

![Barras da situação cadastral. Ativos representam 36,62% e baixados 63,38%.](resultados-referencia/figuras/01-situacao-cadastral.png)

O recorte reúne **102.395 ativos (36,62%)** e **177.228 baixados (63,38%)**. Esses percentuais descrevem a composição cadastral observada em novembro de 2026.

![Distribuições de idade por situação cadastral, normalizadas dentro de cada grupo.](resultados-referencia/figuras/06-idade-por-situacao.png)

A idade mediana é de **4 anos entre os ativos** e **16 anos entre os baixados**. A distribuição dos ativos se concentra nas idades menores, enquanto a dos baixados se estende por idades mais altas. Como cada linha mostra proporções dentro da própria situação, a comparação indica diferenças de perfil etário. Essa diferença motiva o ajuste por idade na comparação entre classes CNAE.

### Aberturas por ano

![Barras empilhadas de aberturas por ano, agrupadas pela situação observada em novembro de 2026.](resultados-referencia/figuras/02-aberturas-por-ano.png)

Entre os estabelecimentos presentes no recorte, **11.064** abriram em 2019, **14.248** em 2021 e **15.931** em 2025. A coluna de 2026 soma **15.900** aberturas e corresponde a um ano parcial. O eixo horizontal representa o ano de abertura, e a cor indica a situação cadastral em novembro de 2026. A série descreve a composição por ano de abertura do recorte atual.

### Capital social e porte

![Histograma do capital social positivo em escala logarítmica.](resultados-referencia/figuras/07-capital-logaritmico.png)

O capital social declarado varia por várias ordens de grandeza. O histograma usa escala logarítmica para mostrar a dispersão dos valores positivos. Há **74.095 registros com capital zero (26,50%)**, sendo **2.596 ativos (2,54% dos ativos)** e **71.499 baixados (40,34% dos baixados)**. Esses zeros foram contados separadamente porque o logaritmo de zero é indefinido. Capital social é um valor cadastral declarado.

O porte é registrado pelos códigos da base. O código **01** concentra quase três quartos dos estabelecimentos.

| Código de porte | Estabelecimentos | Proporção no recorte |
|---|---:|---:|
| 01 | 205.305 | 73,42% |
| 03 | 16.422 | 5,87% |
| 05 | 57.896 | 20,71% |

### Distribuição por município

![Barras horizontais dos dez municípios com mais estabelecimentos no recorte.](resultados-referencia/figuras/08-municipios.png)

**Cuiabá** lidera com **65.064 estabelecimentos**, seguida por **Várzea Grande (22.720)** e **Rondonópolis (19.339)**. Os três municípios somam **107.123 registros**, cerca de **38,3%** da base. O gráfico mede volume cadastral absoluto e o ranking reflete a escala do varejo observado em cada município.

### Distribuição por CNAE

![Barras horizontais das dez classes CNAE com mais estabelecimentos.](resultados-referencia/figuras/03-segmentos-mais-frequentes.png)

Entre as 35 classes, **vestuário e acessórios** tem o maior volume, com **66.954 estabelecimentos (23,94% do recorte)**. **Minimercados, mercearias e armazéns** aparecem em seguida, com **24.189 (8,65%)**. Juntas, essas duas classes representam cerca de um terço dos registros.

![Dez classes CNAE com as maiores proporções brutas de ativos e seus respectivos totais.](resultados-referencia/figuras/04-segmentos-maior-proporcao-ativa.png)

A proporção bruta divide os ativos pelo total de ativos e baixados dentro de cada classe. **Material elétrico** lidera com **70,21%** entre **3.055 estabelecimentos**, seguido por **vidros**, com **62,28%** entre **1.763**. O total ao lado de cada barra mostra a base de comparação de cada percentual.

### Classes CNAE com mais estabelecimentos baixados

A **contagem de baixados** mostra onde se concentra o maior volume de registros nessa situação. A **proporção de baixados** divide essa contagem pelo total de estabelecimentos ativos e baixados da própria classe. Ambas se referem à situação cadastral observada em novembro de 2026.

**Cinco classes com mais baixados em números absolutos**

![Cinco classes CNAE com mais estabelecimentos baixados, em números absolutos.](resultados-referencia/figuras/cnae-baixados-volume.png)

| Classe CNAE | Baixados | Total da classe | Proporção de baixados |
|---|---:|---:|---:|
| 47814 — Vestuário e acessórios | 45.794 | 66.954 | 68,40% |
| 47121 — Minimercados, mercearias e armazéns | 15.696 | 24.189 | 64,89% |
| 47890 — Outros produtos novos não especificados anteriormente | 10.373 | 17.733 | 58,50% |
| 47296 — Produtos alimentícios em geral ou especializados e produtos do fumo | 8.991 | 14.612 | 61,53% |
| 47113 — Hipermercados e supermercados | 8.760 | 10.663 | 82,15% |

Vestuário e acessórios responde por **25,84% dos 177.228 baixados do recorte**. A classe também é a mais numerosa da base. Já outros produtos novos ocupa o terceiro lugar em volume de baixados, com **58,50% dentro da classe**, abaixo dos **63,38%** do recorte.

**Cinco classes com maior proporção de baixados**

![Cinco classes CNAE com maior proporção de baixados, com o numerador e o total de cada classe.](resultados-referencia/figuras/cnae-baixados-proporcao.png)

| Classe CNAE | Proporção de baixados | Baixados | Total da classe |
|---|---:|---:|---:|
| 47741 — Artigos de óptica | 85,75% | 7.892 | 9.204 |
| 47628 — Discos, CDs, DVDs e fitas | 85,56% | 160 | 187 |
| 47113 — Hipermercados e supermercados | 82,15% | 8.760 | 10.663 |
| 47229 — Carnes e pescados, açougues e peixarias | 71,32% | 4.321 | 6.059 |
| 47610 — Livros, jornais, revistas e papelaria | 70,84% | 2.723 | 3.844 |

Artigos de óptica e discos, CDs, DVDs e fitas têm proporções próximas, calculadas sobre **9.204** e **187** estabelecimentos, respectivamente. Hipermercados e supermercados aparece nos dois rankings. As proporções são brutas e cada classe tem sua própria composição etária. A seção seguinte mostra como o ranking muda quando se aplica a mesma estrutura etária a todas as classes.

### Comparação após padronização etária

![Proporções brutas e padronizadas ligadas por classe CNAE, com ordenação pela proporção padronizada.](resultados-referencia/figuras/05-bruta-e-padronizada.png)

A padronização aplica a distribuição etária do recorte inteiro às proporções específicas de cada classe nas faixas **0–2, 3–5, 6–10, 11–20 e 21+ anos**. Cada segmento da figura liga as duas estimativas para a mesma classe.

| Classe CNAE | Proporção bruta | Padronizada | Posição bruta → padronizada |
|---|---:|---:|---:|
| Material elétrico | 70,21% | 61,66% | 1ª → 1ª |
| Vidros | 62,28% | 53,92% | 2ª → 6ª |
| Lubrificantes | 59,57% | 57,90% | 3ª → 2ª |
| Combustíveis para veículos | 32,06% | 57,78% | 28ª → 3ª |

Houve **198 inversões em 595 comparações** entre pares de classes, incluindo **46 reversões estritas de Simpson**, nas quais a ordem observada dentro de cada faixa etária é oposta à ordem bruta. Todas as combinações de classe e faixa tinham observações. Algumas tinham poucos registros, como lubrificantes na faixa de 21 anos ou mais, com **29 estabelecimentos**. O [ranking completo](resultados-referencia/ranking.csv) inclui os indicadores de suporte.

O recorte transversal permite descrever a composição cadastral e comparar proporções sob uma estrutura etária comum. As estimativas se referem aos estabelecimentos observados e ao denominador de ativos e baixados do estudo.

## Executar no RStudio ou no Positron

Coloque a cópia entregue de `base_final_v2.csv` na raiz antes de executar. O CSV individualizado fica local e está excluído do versionamento. O dicionário CNAE acompanha o repositório.

Abra a pasta que contém `executar_projeto.R`, `base_final_v2.csv`, `dicionario-cnae.csv` e `R/` como diretório de trabalho. Use uma sessão R interativa. O projeto foi reproduzido com R 4.6.2.

```r
install.packages(c("readr", "dplyr", "ggplot2", "rsample", "yardstick",
                   "ranger", "tibble", "scales", "stringr", "tidyr"))
```

Para executar também a logística descritiva e o diagnóstico de suporte, disponibilize `data.table` e `Matrix`. O PDF padrão do R permite gerar figuras sem Cairo. O pacote `ragg` é opcional para exportar PNG nesse ambiente.

O [renv.lock](renv.lock) registra as versões de referência. Quem quiser restaurar esse ambiente pode instalar `renv` e executar `renv::restore(lockfile = "renv.lock")`. A execução comum usa os pacotes instalados e grava suas versões em `resultados-modulares/10_teste/versoes.csv`.

### Execução integral

```r
source("executar_projeto.R")
executar_projeto()
```

Os módulos são executados em sequência. A floresta usa duas threads e 500 árvores, e os ajustes de validação cruzada são descartados depois de cada fold. A execução gera as saídas em `resultados-modulares/`. O relatório de validação cruzada está em `10_teste/validacao_cruzada.csv` e as tabelas e figuras do artigo em `12_artigo/`.

- `executar_projeto(complementares = TRUE)` inclui os módulos 04 e 05.
- `executar_projeto(guardar = TRUE)` guarda um checkpoint ao terminar as permutações. `executar_projeto(retomar = TRUE)` reaproveita esse checkpoint se entradas, versões e código conferirem. A execução normal começa no CSV.
- Para redirecionar a saída, informe `pasta = "minha-execucao"`.

### Execução por etapas

```r
source("executar_projeto.R")
for (arquivo in arquivos_modulos()) source(arquivo)
recorte <- executar_importacao_validacao()
executar_analise_exploratoria(recorte)
executar_padronizacao_etaria(recorte)

# Complementares, se desejado
# executar_logistica_descritiva(recorte)
# executar_suporte_robustez(recorte)

rm(recorte)
gc()
preparacao <- preparar_modelagem()
logistica <- ajustar_logistica_preditiva(preparacao)
floresta <- ajustar_floresta_preditiva(preparacao)
executar_importancia(preparacao, logistica, floresta)
previsoes <- preparacao$chaves
previsoes$prob_logistica <- logistica$p
previsoes$prob_floresta <- floresta$p
resultado <- list(previsoes = previsoes, limiar = preparacao$limiar,
                  prevalencia_treino = preparacao$prevalencia_treino,
                  empresas_treino = preparacao$empresas_treino)
rm(preparacao, logistica, floresta)
gc()
avaliacao <- avaliar_modelos(resultado)
executar_testes_preditivos(avaliacao)
exportar_resultados()
```

### Arquivo R único

```r
source("gerar_consolidado.R")
gerar_consolidado()
```

O arquivo `02_Analise_Varejo_MT.R` é gerado a partir dos módulos. Abra a pasta com os dois CSVs e execute `source("02_Analise_Varejo_MT.R", encoding = "UTF-8")` para rodar o fluxo principal com esse arquivo.

## Resultados de referência

- No teste de **55.925 estabelecimentos**, com BAIXADA positiva e limiar **0,5**, a floresta obteve **78,49% de acurácia, AUC 0,8634 e Brier 0,1448**. A logística obteve **76,74%, 0,8400 e 0,1579**. O IC de 95% agrupado por empresa para o ganho de acurácia foi **1,48 a 2,01 p.p.**
- O denominador contém ativos e baixados observados no recorte. O ajuste conjunto tem suporte limitado e envolve extrapolação fora dos perfis observados. Trata-se de associações transversais, sem estimativa causal, de sobrevivência ou de rentabilidade.

A reprodução da AUC logística variou 2,1 × 10⁻⁹ em relação ao valor publicado. A maior diferença nas probabilidades foi 1,61 × 10⁻¹⁵. Na comparação por postos, três baixadas ganharam meia unidade líquida cada, sem mudar nenhuma classe prevista no limiar 0,5.

## Arquivos locais

A pasta `arquivo/` é local e reúne o histórico, o artigo, as saídas anteriores, o enunciado e os pacotes de entrega. A cópia completa para o professor está em `arquivo/entregas/exercicio-final/`. Os diretórios de saída, caches e bibliotecas locais também são ignorados pelo Git.

