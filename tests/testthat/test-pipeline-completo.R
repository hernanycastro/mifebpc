# =====================================================================
# TESTES UNITARIOS E DE INTEGRACAO - MIFEBPC
# =====================================================================
# Os testes do pipeline usam uma base macro sintetica, para rodarem sem
# internet (inclusive no CRAN). Apenas o ultimo teste acessa a API do
# Banco Central, e e ignorado no CRAN ou sem conexao.
#
# O cenario principal reproduz o uso real da v0.2.0: horizonte de 3 meses,
# janela de TMC de 6 meses e tabela de salario minimo apenas para 2026.
#
# Os testes de cenario "um unico ano" fixam data_inicio_projecao em uma
# data dentro de 2026 (em vez de deixar a projecao comecar dinamicamente
# no mes seguinte ao fim do historico). Isso evita que o teste quebre
# conforme o historico bundled (bpc_historico_fila_processado.xlsx) for
# avancando com o tempo e o horizonte padrao passar a cruzar a virada do
# ano. Os testes que querem testar explicitamente a virada do ano usam
# um horizonte maior (6 meses) a partir do fim dinamico do historico.

# ---------------------------------------------------------------------
# Funcoes auxiliares
# ---------------------------------------------------------------------

# Base macro sintetica, cobrindo o periodo do historico da fila
# (jan/2023 a set/2026).
macro_sintetica <- function() {
  datas <- seq(as.Date("2023-01-01"), as.Date("2026-09-01"), by = "month")
  n <- length(datas)
  data.frame(
    Data = datas,
    ipca = rep(c(0.3, 0.5, 0.4), length.out = n),
    taxa_desemprego = rep(c(7.5, 7.0, 6.5), length.out = n),
    pop_idosa = 32e6,
    taxa_informalidade = 38
  )
}

HORIZONTE <- 3L
JANELA_TMC <- 6L
TABELA_SM_2026 <- tibble::tibble(Ano = 2026L, SM = 1621)

# Data de inicio fixa, usada pelos cenarios que precisam ficar dentro de
# um unico ano civil (2026), independente de ate onde o historico
# bundled no pacote avancou.
INICIO_UM_ANO <- "2026-07-01"

fila_teste <- function(horizonte = HORIZONTE, janela = JANELA_TMC, ...) {
  suppressMessages(
    projetar_fila_bpc(
      dt_macro = macro_sintetica(),
      horizonte_meses = horizonte,
      janela_historica_tmc = janela,
      ...
    )
  )
}

atuarial_teste <- function(horizonte = HORIZONTE, data_inicio_projecao = NULL) {
  suppressMessages(
    executar_motor_atuarial(
      df_final_engine = fila_teste(
        horizonte,
        data_inicio_projecao = data_inicio_projecao
      )
    )
  )
}

colunas_fila <- c(
  "Data", "Con_Adm_PCD", "Con_Adm_IDOSO", "Con_Jud_PCD", "Con_Jud_IDOSO",
  "Proj_Con_Adm", "Proj_Con_Jud", "TMC_Adm_PCD", "TMC_Adm_IDOSO",
  "TMC_Jud_PCD", "TMC_Jud_IDOSO"
)

# ---------------------------------------------------------------------
# Projecao da fila
# ---------------------------------------------------------------------

test_that("A projecao da fila respeita o horizonte e retorna formato valido", {
  df_fila <- fila_teste()

  expect_true(is.data.frame(df_fila))
  expect_equal(nrow(df_fila), HORIZONTE)
  expect_false(anyNA(df_fila))
  expect_true(all(colunas_fila %in% names(df_fila)))

  # Os totais sao a soma das especies
  expect_equal(df_fila$Proj_Con_Adm,
               df_fila$Con_Adm_PCD + df_fila$Con_Adm_IDOSO)
  expect_equal(df_fila$Proj_Con_Jud,
               df_fila$Con_Jud_PCD + df_fila$Con_Jud_IDOSO)

  # TMC truncado em zero
  expect_true(all(df_fila$TMC_Adm_PCD >= 0))
  expect_true(all(df_fila$TMC_Jud_IDOSO >= 0))

  # A projecao comeca no mes seguinte ao ultimo mes do historico
  ultimo_mes <- max(consultar_historico_fila()$mes_index)
  esperado <- seq(ultimo_mes, by = "month", length.out = 2L)[2L]
  expect_equal(as.Date(df_fila$Data[1]), esperado)
})

test_that("dt_macro pode ser passado como primeiro argumento posicional", {
  df_fila <- suppressMessages(
    projetar_fila_bpc(macro_sintetica(), horizonte_meses = HORIZONTE)
  )
  expect_equal(nrow(df_fila), HORIZONTE)
})

test_that("A projecao da fila e reprodutivel e nao altera o RNG da sessao", {
  set.seed(123)
  antes <- stats::runif(1)

  set.seed(123)
  a <- fila_teste()
  depois <- stats::runif(1)
  b <- fila_teste()

  expect_equal(a, b)
  expect_equal(antes, depois)
})

test_that("A janela historica do TMC altera a projecao do TMC", {
  curta <- fila_teste(janela = 3L)
  longa <- fila_teste(janela = 12L)

  expect_false(isTRUE(all.equal(curta$TMC_Adm_PCD, longa$TMC_Adm_PCD)))
  # As concessoes nao dependem da janela do TMC
  expect_equal(curta$Con_Adm_PCD, longa$Con_Adm_PCD)
})

test_that("data_inicio_projecao define o primeiro mes projetado", {
  df_fila <- fila_teste(data_inicio_projecao = "2026-07-01")

  expect_equal(nrow(df_fila), HORIZONTE)
  expect_equal(as.Date(df_fila$Data[1]), as.Date("2026-07-01"))
  expect_false(anyNA(df_fila))
})

test_that("projetar_fila_bpc valida os argumentos", {
  expect_error(suppressMessages(projetar_fila_bpc(dt_macro = NULL)),
               "dt_macro")
  expect_error(fila_teste(horizonte = 0L), "horizonte_meses")
  expect_error(fila_teste(janela = 0L), "janela_historica_tmc")
  expect_error(
    suppressMessages(
      projetar_fila_bpc(dt_macro = macro_sintetica()[, c("Data", "ipca")])
    ),
    "Colunas ausentes"
  )
  # Corte anterior ao historico: erro claro, sem avisos de max() vazio
  expect_error(fila_teste(data_inicio_projecao = "2020-01-01"),
               "Historico insuficiente")
})

# ---------------------------------------------------------------------
# Motor atuarial
# ---------------------------------------------------------------------

test_that("O motor atuarial processa a evolucao do estoque e das saidas", {
  df_atuarial <- atuarial_teste()

  expect_true(is.data.frame(df_atuarial))
  expect_equal(nrow(df_atuarial), 2L * HORIZONTE)
  expect_setequal(unique(df_atuarial$especie), c("PCD", "IDOSO"))

  colunas <- c("Data", "especie", "Entrada_Adm", "Entrada_Jud",
               "TMC_Adm_Meses", "TMC_Jud_Meses", "Saida_Obito",
               "Saida_Revisao", "Saida_Residual", "Estoque_Ativo")
  expect_true(all(colunas %in% names(df_atuarial)))
  expect_false(anyNA(df_atuarial[, colunas]))

  expect_true(all(df_atuarial$Estoque_Ativo > 0))
  expect_true(all(df_atuarial$Saida_Obito >= 0))
  expect_true(all(df_atuarial$Saida_Residual >= 0))
})

test_that("executar_motor_atuarial valida os argumentos", {
  df_fila <- fila_teste()

  expect_error(suppressMessages(executar_motor_atuarial("nao e data frame")),
               "df_final_engine")
  expect_error(
    suppressMessages(executar_motor_atuarial(df_fila, peso_pcd = 1.5)),
    "peso_pcd"
  )
  expect_error(
    suppressMessages(
      executar_motor_atuarial(df_fila, estoques_ancora = c(a = 1, b = 2))
    ),
    "estoques_ancora"
  )
})

# ---------------------------------------------------------------------
# Impactos financeiros
# ---------------------------------------------------------------------

test_that("Os impactos financeiros com um unico ano tem variacoes NA", {
  resultado <- suppressMessages(
    calcular_impactos_financeiros(
      df_fluxo_detalhado = atuarial_teste(data_inicio_projecao = INICIO_UM_ANO),
      tabela_sm = TABELA_SM_2026
    )
  )

  expect_type(resultado, "list")
  expect_named(resultado, c("resumo_mensal", "impactos_var"))
  expect_equal(nrow(resultado$resumo_mensal), HORIZONTE)

  df_imp <- resultado$impactos_var
  expect_true(is.data.frame(df_imp))
  expect_equal(nrow(df_imp), 1L)
  expect_equal(df_imp$Ano, 2026L)
  expect_true(is.na(df_imp$Impacto_Variacao_Fisico[1]))
  expect_true(is.na(df_imp$Impacto_Variacao_SM[1]))
  expect_true(df_imp$Custo_Total[1] >= 0)
})

test_that("A decomposicao e calculada a partir do segundo ano", {
  # Horizonte de 6 meses a partir do fim dinamico do historico: cruza a
  # virada do ano (parte em um ano civil, parte no seguinte).
  df_atuarial <- atuarial_teste(horizonte = 6L)
  tabela_sm <- tibble::tibble(Ano = 2026:2027, SM = c(1621, 1741))

  df_imp <- suppressMessages(
    calcular_impactos_financeiros(df_atuarial, tabela_sm = tabela_sm)
  )$impactos_var

  expect_equal(nrow(df_imp), 2L)
  expect_true(is.na(df_imp$Impacto_Variacao_Fisico[1]))
  expect_false(is.na(df_imp$Impacto_Variacao_Fisico[2]))
  expect_false(is.na(df_imp$Impacto_Variacao_SM[2]))
})

test_that("Anos sem salario minimo geram aviso e sao excluidos", {
  df_atuarial <- atuarial_teste(horizonte = 6L)

  expect_warning(
    resultado <- suppressMessages(
      calcular_impactos_financeiros(df_atuarial, tabela_sm = TABELA_SM_2026)
    ),
    "Sem salario minimo"
  )
  expect_equal(resultado$impactos_var$Ano, 2026L)
})

# ---------------------------------------------------------------------
# Relatorio atuarial
# ---------------------------------------------------------------------

test_that("O relatorio atuarial devolve as cinco tabelas e grava o Excel", {
  caminho <- tempfile(fileext = ".xlsx")
  on.exit(unlink(caminho), add = TRUE)

  rel <- suppressMessages(
    gerar_relatorio_atuarial(
      atuarial_teste(data_inicio_projecao = INICIO_UM_ANO),
      tabela_sm = TABELA_SM_2026,
      caminho_xlsx = caminho
    )
  )

  expect_named(rel, c("estoque_mensal_detalhado", "planilha1",
                      "resumo_detalhes", "resumo_fisico_financeiro",
                      "resumo_entradas_saidas"))
  expect_equal(nrow(rel$planilha1), HORIZONTE)
  expect_equal(nrow(rel$estoque_mensal_detalhado), HORIZONTE)
  expect_equal(nrow(rel$resumo_detalhes), 1L)
  expect_equal(rel$resumo_detalhes$Meses, HORIZONTE)
  expect_false(anyNA(rel$resumo_fisico_financeiro))

  # Intervalo de confianca em torno do total
  rff <- rel$resumo_fisico_financeiro
  expect_true(all(rff$IC_inferior_BPC <= rff$Total_BPC))
  expect_true(all(rff$IC_Superior_BPC >= rff$Total_BPC))

  expect_true(file.exists(caminho))
  expect_setequal(
    openxlsx::getSheetNames(caminho),
    c("resumo", "resumo_detalhes", "Planilha1", "Estoque_Mensal_Detalhado")
  )
})

test_that("gerar_relatorio_atuarial valida os argumentos", {
  df_atuarial <- atuarial_teste(data_inicio_projecao = INICIO_UM_ANO)

  expect_error(
    suppressMessages(gerar_relatorio_atuarial(df_atuarial, ic = 2)),
    "'ic'"
  )
  expect_error(
    suppressMessages(gerar_relatorio_atuarial(df_atuarial, taxa_juros = -1)),
    "taxa_juros"
  )
  expect_error(
    suppressMessages(
      gerar_relatorio_atuarial(
        df_atuarial,
        tabela_sm = TABELA_SM_2026,
        caminho_xlsx = tempfile(fileext = ".csv")
      )
    ),
    "xlsx"
  )
})

# ---------------------------------------------------------------------
# Modulo de consulta
# ---------------------------------------------------------------------

test_that("As funcoes de consulta retornam dados estruturados", {
  df_hf <- consultar_historico_fila()
  expect_true(is.data.frame(df_hf))
  expect_gt(nrow(df_hf), 0L)
  expect_true("mes_index" %in% names(df_hf))

  df_q <- consultar_historico_quadrantes()
  expect_true(is.data.frame(df_q))
  expect_gt(nrow(df_q), 0L)

  df_rev <- consultar_parametros_revisao()
  expect_true(is.data.frame(df_rev))
  expect_gt(nrow(df_rev), 0L)

  df_tab <- consultar_parametros_tabua()
  expect_true(is.data.frame(df_tab))
  expect_gt(nrow(df_tab), 0L)

  df_tab_2025 <- consultar_parametros_tabua(ano_filtro = 2025)
  expect_gt(nrow(df_tab_2025), 0L)
  expect_true(all(df_tab_2025$Ano == 2025))

  df_exec <- consultar_valores_executados()
  expect_true(is.data.frame(df_exec))
  expect_gt(nrow(df_exec), 0L)
  expect_false(anyNA(df_exec$Ano))

  meta <- listar_metadados_pacote()
  expect_type(meta, "list")
  expect_named(meta, c("versao_pacote", "bases_disponiveis", "descricao"))
})

test_that("consultar_historico_fila filtra por especie e por data", {
  completo <- consultar_historico_fila()

  pcd <- consultar_historico_fila(especie = "87", data_inicio = "2024-01-01")
  expect_false(any(grepl("IDOSO", names(pcd))))
  expect_true(any(grepl("PCD", names(pcd))))
  expect_true("mes_index" %in% names(pcd))
  expect_true(all(pcd$mes_index >= as.Date("2024-01-01")))
  expect_lt(nrow(pcd), nrow(completo))

  idoso <- consultar_historico_fila(especie = "88", data_fim = "2024-12-01")
  expect_false(any(grepl("PCD", names(idoso))))
  expect_true(all(idoso$mes_index <= as.Date("2024-12-01")))

  expect_error(consultar_historico_fila(especie = "99"), "especie")
})

test_that("consultar_valores_executados filtra por data", {
  df_exec <- consultar_valores_executados(data_inicio = "2026-01-01")
  expect_gt(nrow(df_exec), 0L)
  expect_true(all(df_exec$Ano >= as.Date("2026-01-01")))
})

# ---------------------------------------------------------------------
# API do Banco Central (ignorado no CRAN e sem internet)
# ---------------------------------------------------------------------

test_that("obter_dados_macro devolve a base macro ou NULL sem gerar erro", {
  skip_on_cran()
  skip_if_offline()

  dt_macro <- suppressMessages(obter_dados_macro())
  skip_if(is.null(dt_macro), "API do Banco Central indisponivel.")

  expect_true(is.data.frame(dt_macro))
  expect_true(all(c("Data", "ipca", "taxa_desemprego", "pop_idosa",
                    "taxa_informalidade") %in% names(dt_macro)))
  expect_gt(nrow(dt_macro), 0L)
})
