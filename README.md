# mifebpc: Modelo Atuarial e Projeção do BPC 📊🏛️

[![R-CMD-check](https://github.com/hernanycastro/mifebpc/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/hernanycastro/mifebpc/actions/workflows/R-CMD-check.yaml)
[![License: GPL v3](https://img.shields.io/badge/License-GPL%20v3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)

O **`mifebpc`** é um pacote em R para o cálculo atuarial, a projeção da fila de
espera, a análise macroeconômica e a decomposição do impacto financeiro do
**Benefício de Prestação Continuada (BPC)**. Inclui também um módulo de consulta
aos dados históricos e aos parâmetros usados nas projeções.

## 🚀 Principais funcionalidades

O pacote está organizado em um pipeline modular:

- **Consulta e auditoria:** inspeção dos metadados, do histórico da fila, dos
  quadrantes de estoque, das expectativas de revisão, da tábua biométrica e dos
  valores executados (`consultar_*()` e `listar_metadados_pacote()`).
- **Macro:** coleta do IPCA e da taxa de desocupação no Banco Central do Brasil
  (`obter_dados_macro()`).
- **Fila:** projeção das concessões administrativas e judiciais, com florestas
  aleatórias, e do tempo médio de concessão (`projetar_fila_bpc()`).
- **Atuarial:** projeção mensal de entradas, saídas e estoque ativo por espécie
  (`executar_motor_atuarial()`).
- **Financeira:** custo anual e decomposição entre efeito físico e efeito do
  salário mínimo (`calcular_impactos_financeiros()`).
- **Relatório:** tabelas físico-financeiras e exportação para Excel
  (`gerar_relatorio_atuarial()`).

## 📦 Instalação

A versão em desenvolvimento pode ser instalada a partir do GitHub:

```r
# Instalar o pacote remotes, se necessário
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes")
}

remotes::install_github("hernanycastro/mifebpc")
```

## 💡 Exemplo rápido

```r
library(mifebpc)

# 1. Consultar metadados e dados históricos incluídos no pacote
listar_metadados_pacote()
df_hist_fila <- consultar_historico_fila(especie = "87", data_inicio = "2024-01-01")

# 2. Obter os indicadores macroeconômicos (requer internet).
#    Se o Banco Central estiver indisponível, a função devolve NULL.
dt_macro <- obter_dados_macro()

if (!is.null(dt_macro)) {
  # 3. Projetar a fila para os próximos 12 meses
  df_fila <- projetar_fila_bpc(dt_macro = dt_macro, horizonte_meses = 12L)

  # 4. Executar o motor atuarial
  df_atuarial <- executar_motor_atuarial(df_final_engine = df_fila)

  # 5. Calcular os impactos financeiros
  tabela_sm <- tibble::tibble(Ano = 2026:2027, SM = c(1621, 1741))
  impactos <- calcular_impactos_financeiros(df_atuarial, tabela_sm = tabela_sm)
  impactos$impactos_var

  # 6. Gerar o relatório em Excel
  rel <- gerar_relatorio_atuarial(
    df_atuarial,
    tabela_sm = tabela_sm,
    caminho_xlsx = file.path(tempdir(), "relatorio.xlsx")
  )
  rel$resumo_fisico_financeiro
}
```

Para uma introdução a todas as fases, consulte a vignette do pacote:

```r
vignette("mifebpc-introducao", package = "mifebpc")
```

## 🧪 Qualidade

- Testes automatizados com `testthat`, executáveis sem conexão com a internet.
- Documentação de todas as funções exportadas, com exemplos, via `roxygen2`.

## 📚 Referência

James, G., Witten, D., Hastie, T. e Tibshirani, R. (2021). *An Introduction to
Statistical Learning: With Applications in R* (2ª ed.). Springer.
<https://doi.org/10.1007/978-1-0716-1418-1>

## 👥 Autoria e colaboração

- **Autor e desenvolvedor:** Hernany Gomes de Castro
- Sugestões e relatos de problemas são bem-vindos nas
  [*issues* do repositório](https://github.com/hernanycastro/mifebpc/issues).

## 📄 Licença

GPL (>= 3).
