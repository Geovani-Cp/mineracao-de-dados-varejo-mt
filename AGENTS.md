# Instruções do projeto

- Use [README.md](README.md) como referência para estrutura, execução e resultados validados.
- Preserve dados, scripts históricos, cache e saídas científicas. Trabalhe em R e evite carregar a base completa no contexto da conversa.
- Use os resultados existentes para a redação. Execute análises ou ajuste modelos somente quando o usuário autorizar e a tarefa exigir.
- Preserve a partição por CNPJ básico, o pareamento no teste, BAIXADA como classe positiva e o limiar 0,5 na avaliação preditiva. Use bootstrap agrupado por empresa como inferência principal.
- Para mudanças de infraestrutura, confira caminhos e equivalência de artefatos antes de substituir cópias validadas. Use o `renv.lock` para as versões de R e pacotes.
- Descreva o recorte transversal e o denominador de ativos e baixados. Explicite suporte comum e extrapolação. Evite interpretações causais, de sobrevivência ou de rentabilidade.
- Aguarde autorização antes da redação do artigo ou de nova etapa científica.
