-- Consultas de preparação recuperadas e conferência somente leitura.
-- As três primeiras instruções são transcrições documentais, comentadas
-- para permitir executar o arquivo sem alterar o banco. Substitua o caminho
-- do CSV na última consulta se executar o DuckDB fora do projeto.

/*
-- Script-2.sql, linhas 40–71
CREATE OR REPLACE TABLE base_analitica AS
SELECT
    e.column00 AS cnpj_basico,
    e.column01 AS ordem,
    e.column02 AS digito,
    e.column03 AS identificacao_matriz_filial,
    e.column05 AS situacao_cadastral,
    e.column10 AS data_abertura,
    e.column11 AS cnae_principal,
    e.column19 AS uf,
    e.column20 AS municipio_codigo,
    emp.column1 AS razao_social,
    emp.column2 AS natureza_juridica,
    emp.column4 AS capital_social,
    emp.column5 AS porte,
    s.column1 AS optante_simples,
    s.column4 AS optante_mei
FROM estabelecimentos_mt e
LEFT JOIN empresas_mt emp ON e.column00 = emp.column0
LEFT JOIN simples_mt s ON e.column00 = s.column0;

-- Script-3.sql, linhas 328–370
CREATE OR REPLACE TABLE base_modelagem AS
SELECT
    cnpj_basico, ordem, digito,
    CASE
        WHEN situacao_cadastral = '02' THEN 'ATIVA'
        WHEN situacao_cadastral = '08' THEN 'BAIXADA'
    END AS situacao,
    CASE
        WHEN identificacao_matriz_filial = '1' THEN 'MATRIZ'
        WHEN identificacao_matriz_filial = '2' THEN 'FILIAL'
    END AS tipo_estabelecimento,
    CAST(STRPTIME(data_abertura, '%Y%m%d') AS DATE) AS data_abertura,
    DATE_DIFF('year', CAST(STRPTIME(data_abertura, '%Y%m%d') AS DATE),
              DATE '2026-11-30') AS idade_estabelecimento,
    TRY_CAST(REPLACE(capital_social, ',', '.') AS DECIMAL(18,2)) AS capital_social,
    porte, natureza_juridica, cnae_principal, municipio_codigo,
    COALESCE(optante_simples, 'SEM_REGISTRO') AS optante_simples,
    COALESCE(optante_mei, 'SEM_REGISTRO') AS optante_mei
FROM base_analitica_v2;

-- Script-4.sql, linhas 1–5
CREATE OR REPLACE TABLE base_modelagem AS
SELECT *, SUBSTRING(cnae_principal, 1, 5) AS classe_cnae FROM base_modelagem;

-- Script-5.sql, linhas 21–38. A instrução COPY seguinte exporta o CSV.
CREATE TABLE base_final_v2 AS
SELECT cnpj_basico, ordem, digito, situacao, tipo_estabelecimento,
       data_abertura, idade_estabelecimento, capital_social, porte,
       natureza_juridica, cnae_principal, municipio_codigo, optante_simples,
       optante_mei, classe_cnae
FROM base_modelagem;
*/

-- Consultas novas de conferência. Executar com DuckDB -readonly.
SELECT uf, LEFT(cnae_principal, 2) AS divisao, situacao_cadastral,
       COUNT(*) AS n, MIN(data_abertura) AS primeira_abertura,
       MAX(data_abertura) AS ultima_abertura
FROM base_analitica
GROUP BY ALL
ORDER BY ALL;

SELECT 'estabelecimentos_mt' AS etapa, COUNT(*) AS n FROM estabelecimentos_mt
UNION ALL SELECT 'base_analitica', COUNT(*) FROM base_analitica
UNION ALL SELECT 'base_analitica_v2', COUNT(*) FROM base_analitica_v2
UNION ALL SELECT 'base_final_v2', COUNT(*) FROM base_final_v2;

-- EXCEPT ALL em ambos os sentidos verifica valores e multiplicidades.
WITH exportacao AS (
    SELECT * REPLACE (
        CAST(data_abertura AS DATE) AS data_abertura,
        CAST(capital_social AS DECIMAL(18,2)) AS capital_social,
        CAST(idade_estabelecimento AS BIGINT) AS idade_estabelecimento
    )
    FROM read_csv('base_final_v2.csv', header=true, all_varchar=true, encoding='utf-8')
)
SELECT COUNT(*) AS divergencias
FROM (
    (SELECT * FROM base_final_v2 EXCEPT ALL SELECT * FROM exportacao)
    UNION ALL
    (SELECT * FROM exportacao EXCEPT ALL SELECT * FROM base_final_v2)
);
