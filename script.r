# BIBLIOTECAS =========
library(tidyverse)
library(vroom)
library(duckdb)

# CONEXÃO (Para Censo Escolar) =======
con <- dbConnect(
  duckdb(),
  "Z:/SUPGEAR/GEAPPE/BASES DE DADOS/Projeto Joao/censo.duckdb"
)
# Função Para Extrair
consultar_raw <- function(
  con,
  prefixo,
  colunas,
  anos = NULL,
  where = NULL,
  order_by = NULL,
  limit = NULL
) {
  tabelas <- dbListTables(con)
  tabelas <- tabelas[grepl(paste0("^", prefixo, "_"), tabelas)]

  anos_tabelas <- as.integer(sub(".*_(\\d{4})$", "\\1", tabelas))

  if (!is.null(anos)) {
    idx <- anos_tabelas %in% anos
    tabelas <- tabelas[idx]
    anos_tabelas <- anos_tabelas[idx]
  }

  ord <- order(anos_tabelas)
  tabelas <- tabelas[ord]

  selects <- sprintf(
    "SELECT %s FROM %s",
    paste(colunas, collapse = ", "),
    tabelas
  )

  sql <- paste(selects, collapse = "\nUNION ALL\n")

  if (!is.null(where)) {
    sql <- sprintf(
      "SELECT * FROM (%s) t WHERE %s",
      sql,
      where
    )
  }

  if (!is.null(order_by)) {
    sql <- paste(sql, "\nORDER BY", order_by)
  }

  if (!is.null(limit)) {
    sql <- paste(sql, "\nLIMIT", limit)
  }

  dbGetQuery(con, sql)
}


# Número de Escolas =======

# Número de escolas que trabalham com a modalidade de ensino fundamental II de 2020 a 2025 total Goiano

tabela1 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_FUND_AF"
  ),
  anos = 2020:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  filter(QT_MAT_FUND_AF > 0) %>%
  group_by(ANO) %>%
  summarise(TOTAL_ESCOLAS = n())

# Número de escolas que trabalham com a modalidade de ensino fundamental II de 2020 a 2025 por macrorregião (Noroeste Goiano, Norte Goiano, Centro Goiano, Leste Goiano, Sul Goiano)

tabela2 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_FUND_AF"
  ),
  anos = 2020:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  filter(QT_MAT_FUND_AF > 0) %>%
  group_by(ANO, NO_MESORREGIAO) %>%
  summarise(TOTAL_ESCOLAS = n())

# Número de escolas que trabalham com a modalidade de ensino médio 2020 a 2025 total Goiano

tabela3 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_MED"
  ),
  anos = 2020:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  filter(QT_MAT_MED > 0) %>%
  group_by(ANO) %>%
  summarise(TOTAL_ESCOLAS = n())

# Número de escolas que trabalham com a modalidade de ensino médio 2020 a 2025 por macrorregião (Noroeste Goiano, Norte Goiano, Centro Goiano, Leste Goiano, Sul Goiano)

tabela4 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_MED"
  ),
  anos = 2020:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  filter(QT_MAT_MED > 0) %>%
  group_by(ANO, NO_MESORREGIAO) %>%
  summarise(TOTAL_ESCOLAS = n())

# Quantidade de unidades escolares com laboratório móvel no período de 2020 a 2025 (o que é laboratorio movel? nao sei como verificar isso)

# Quantidade de unidades escolares com sala de laboratório (que laboratório? laboratorio de ciências? de informática? coloquei os dois)

tabela6 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "IN_LABORATORIO_CIENCIAS",
    "IN_LABORATORIO_INFORMATICA"
  ),
  anos = 2020:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  filter(IN_LABORATORIO_CIENCIAS == 1, IN_LABORATORIO_INFORMATICA == 1) %>%
  group_by(ANO) %>%
  summarise(TOTAL_ESCOLAS = n())

# Número de Estudantes ======

# Número de estudantes nas séries iniciais do ensino fundamental II 2020 a 2025 total Goiano

tabela7 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_FUND_AF_6",
    "QT_MAT_FUND_AF_7"
  ),
  anos = 2023:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  group_by(ANO) %>%
  summarise(
    TOTAL_ESTUDANTES = sum(QT_MAT_FUND_AF_6, na.rm = TRUE) + sum(QT_MAT_FUND_AF_7, na.rm = TRUE)
)

# Número de estudantes nas séries iniciais do ensino fundamental II 2020 a 2025 por macrorregião (Noroeste Goiano, Norte Goiano, Centro Goiano, Leste Goiano, Sul Goiano)

tabela8 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_FUND_AF_6",
    "QT_MAT_FUND_AF_7"
  ),
  anos = 2023:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  group_by(ANO, NO_MESORREGIAO) %>%
  summarise(
    TOTAL_ESTUDANTES = sum(QT_MAT_FUND_AF_6, na.rm = TRUE) + sum(QT_MAT_FUND_AF_7, na.rm = TRUE)
  )

# Número de estudantes nas séries finais do ensino fundamental II 2020 a 2025 total Goiano
tabela9 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_FUND_AF_8",
    "QT_MAT_FUND_AF_9"
  ),
  anos = 2023:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  group_by(ANO) %>%
  summarise(
    TOTAL_ESTUDANTES = sum(QT_MAT_FUND_AF_8, na.rm = TRUE) + sum(QT_MAT_FUND_AF_9, na.rm = TRUE)
  )

# Número de estudantes nas séries finais do ensino fundamental II 2020 a 2025 por macrorregião (Noroeste Goiano, Norte Goiano, Centro Goiano, Leste Goiano, Sul Goiano)

tabela10 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_FUND_AF_8",
    "QT_MAT_FUND_AF_9"
  ),
  anos = 2023:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  group_by(ANO, NO_MESORREGIAO) %>%
  summarise(
    TOTAL_ESTUDANTES = sum(QT_MAT_FUND_AF_8, na.rm = TRUE) +
      sum(QT_MAT_FUND_AF_9, na.rm = TRUE)
  )

# Número de estudantes nas séries iniciais do ensino médio 2020 a 2025 total Goiano

tabela11 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_MED_PROP_1",
    "QT_MAT_MED_PROP_2",
    "QT_MAT_MED_NM_1",
    "QT_MAT_MED_NM_2"
  ),
  anos = 2023:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  group_by(ANO) %>%
  summarise(
    TOTAL_ESTUDANTES = sum(QT_MAT_MED_PROP_1, na.rm = TRUE) +
      sum(QT_MAT_MED_PROP_2, na.rm = TRUE) +
      sum(QT_MAT_MED_NM_1, na.rm = TRUE) +
      sum(QT_MAT_MED_NM_2, na.rm = TRUE)
  )

# Número de estudantes nas séries iniciais do ensino médio 2020 a 2025 por macrorregião (Noroeste Goiano, Norte Goiano, Centro Goiano, Leste Goiano, Sul Goiano)

tabela11 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_MED_PROP_1",
    "QT_MAT_MED_PROP_2",
    "QT_MAT_MED_NM_1",
    "QT_MAT_MED_NM_2"
  ),
  anos = 2023:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  group_by(ANO, NO_MESORREGIAO) %>%
  summarise(
    TOTAL_ESTUDANTES = sum(QT_MAT_MED_PROP_1, na.rm = TRUE) +
      sum(QT_MAT_MED_PROP_2, na.rm = TRUE) +
      sum(QT_MAT_MED_NM_1, na.rm = TRUE) +
      sum(QT_MAT_MED_NM_2, na.rm = TRUE)
  )


# Número de estudantes nas séries finais do ensino médio 2020 a 2025 total Goiano


tabela12 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_MED_PROP_3",
    "QT_MAT_MED_PROP_4",
    "QT_MAT_MED_NM_3",
    "QT_MAT_MED_NM_4"
  ),
  anos = 2023:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  group_by(ANO) %>%
  summarise(
    TOTAL_ESTUDANTES = sum(QT_MAT_MED_PROP_3, na.rm = TRUE) +
      sum(QT_MAT_MED_PROP_4, na.rm = TRUE) +
      sum(QT_MAT_MED_NM_3, na.rm = TRUE) +
      sum(QT_MAT_MED_NM_4, na.rm = TRUE)
  )


# Número de estudantes nas séries finais do ensino médio 2020 a 2025 por macrorregião (Noroeste Goiano, Norte Goiano, Centro Goiano, Leste Goiano, Sul Goiano)

tabela13 <- consultar_raw(
  con,
  prefixo = "raw_escolas",
  colunas = c(
    "SG_UF",
    "ANO",
    "CO_MUNICIPIO",
    "NO_MESORREGIAO",
    "NO_MUNICIPIO",
    "CO_ENTIDADE",
    "NO_ENTIDADE",
    "QT_MAT_MED_PROP_3",
    "QT_MAT_MED_PROP_4",
    "QT_MAT_MED_NM_3",
    "QT_MAT_MED_NM_4"
  ),
  anos = 2023:2025,
  where = "
    SG_UF = 'GO'
  "
) %>%
  group_by(ANO, NO_MESORREGIAO) %>%
  summarise(
    TOTAL_ESTUDANTES = sum(QT_MAT_MED_PROP_3, na.rm = TRUE) +
      sum(QT_MAT_MED_PROP_4, na.rm = TRUE) +
      sum(QT_MAT_MED_NM_3, na.rm = TRUE) +
      sum(QT_MAT_MED_NM_4, na.rm = TRUE)
  )

# Número absoluto e proporcional de estudantes concluintes do ensino médio que fizeram as provas do Enem no período de 2020 a 2025

# nao sei

# Quantidade de estudantes do ensino fundamental II com cautela de Chromebook no período de 2020 a 2025

# nao sei

# Quantidade de estudantes do ensino médio com cautela de Chromebook no período de 2020 a 2025

# nao sei

# Resultado das Avaliações ====

# Fluxo ====

# fluxo dos estudantes do ensino fundamental II total Goiano

  tabela_fluxo_af <- readxl::read_excel(
    "Z:\\SUPGEAR\\GEAPPE\\BASES DE DADOS\\01 - Demandas\\05 - Outros Departamentos\\Demanda Waldivino\\tx_rend_brasil_regioes_ufs_2025.xlsx",
    skip = 8
  ) %>%
    filter(
      UNIDGEO == "Goiás",
      NO_CATEGORIA == "Total",
      NO_DEPENDENCIA == "Total"
    ) %>%
  select(NU_ANO_CENSO, UNIDGEO, `1_CAT_FUN_AF`, `2_CAT_FUN_AF`, `3_CAT_FUN_AF`) %>%
  rename(
    "APROVACAO_ANOS_FINAIS" = `1_CAT_FUN_AF`,
    "REPROVACAO_ANOS_FINAIS" = `2_CAT_FUN_AF`,
    "ABANDONO_ANOS_FINAIS" = `3_CAT_FUN_AF`
  )

# fluxo dos estudantes do ensino fundamental II por macrorregião (Noroeste Goiano, Norte Goiano, Centro Goiano, Leste Goiano, Sul Goiano)


  tabela_fluxo_af_regioes <- readxl::read_excel(
    "Z:\\SUPGEAR\\GEAPPE\\BASES DE DADOS\\01 - Demandas\\05 - Outros Departamentos\\Demanda Waldivino\\tx_rend_municipios_2025.xlsx",
    skip = 8
  ) %>%
    filter(
      SG_UF == "GO",
      NO_CATEGORIA == "Total",
      NO_DEPENDENCIA == "Total"
    ) %>%
  select(NU_ANO_CENSO, SG_UF, CO_MUNICIPIO, NO_MUNICIPIO, `1_CAT_FUN_AF`, `2_CAT_FUN_AF`, `3_CAT_FUN_AF`) %>%
  rename(
    "APROVACAO_ANOS_FINAIS" = `1_CAT_FUN_AF`,
    "REPROVACAO_ANOS_FINAIS" = `2_CAT_FUN_AF`,
    "ABANDONO_ANOS_FINAIS" = `3_CAT_FUN_AF`
  )


# fluxo dos estudantes do ensino médio total Goiano

tabela_fluxo_em <- readxl::read_excel(
  "Z:\\SUPGEAR\\GEAPPE\\BASES DE DADOS\\01 - Demandas\\05 - Outros Departamentos\\Demanda Waldivino\\tx_rend_brasil_regioes_ufs_2025.xlsx",
  skip = 8
) %>%
  filter(
    UNIDGEO == "Goiás",
    NO_CATEGORIA == "Total",
    NO_DEPENDENCIA == "Total"
  ) %>%
  select(NU_ANO_CENSO, UNIDGEO, `1_CAT_MED`, `2_CAT_MED`, `3_CAT_MED`) %>%
  rename(
    "APROVACAO_ENSINO_MEDIO" = `1_CAT_MED`,
    "REPROVACAO_ENSINO_MEDIO" = `2_CAT_MED`,
    "ABANDONO_ENSINO_MEDIO" = `3_CAT_MED`
  )

# fluxo dos estudantes do ensino médio por macrorregião (Noroeste Goiano, Norte Goiano, Centro Goiano, Leste Goiano, Sul Goiano)

  tabela_fluxo_em_regioes <- readxl::read_excel(
    "Z:\\SUPGEAR\\GEAPPE\\BASES DE DADOS\\01 - Demandas\\05 - Outros Departamentos\\Demanda Waldivino\\tx_rend_municipios_2025.xlsx",
    skip = 8
  ) %>%
    filter(
      SG_UF == "GO",
      NO_CATEGORIA == "Total",
      NO_DEPENDENCIA == "Total"
    ) %>%
    select(
      NU_ANO_CENSO,
      SG_UF,
      CO_MUNICIPIO,
      NO_MUNICIPIO,
      `1_CAT_MED`,
      `2_CAT_MED`,
      `3_CAT_MED`
    ) %>%
    rename(
      "APROVACAO_ANOS_FINAIS" = `1_CAT_MED`,
      "REPROVACAO_ANOS_FINAIS" = `2_CAT_MED`,
      "ABANDONO_ANOS_FINAIS" = `3_CAT_MED`
    )

# Frequência Escolar ====

# Desigualdade ====

# CRES ====

# Indicadores ====

# Percentual de jovens que concluem a etapa na idade adequada.

# Taxa de permanência escolar.

# Proficiência do Ideb

# Taxa de Aprovação

# Abandono e Evasão Escolar

# Distorção Idade-Série

tabela_distorcao_idade_serie <- readxl::read_excel(
  "Z:\\SUPGEAR\\GEAPPE\\BASES DE DADOS\\02 - Inep\\Taxa de Distorção Idade Série\\BD Taxa Distorção Idade Série - Completo.xlsx", sheet = 1, skip=3) %>%
  filter(
    UNIDGEO  == "Goiás",
    NO_DEPENDENCIA == "Total",
    NO_CATEGORIA == "Total"
  ) %>%
  select(
    "ANO" = NU_ANO_CENSO,
    "UNIDADE_GEOGRÁFICA" = UNIDGEO,
    "TAXA_ANOS_INICIAIS" = FUN_AI_CAT_0,
    "TAXA_ANOS_FINAIS" = FUN_AF_CAT_0,
    "TAXA_ENSINO_MEDIO" = MED_CAT_0
  )


# Equidade da Aprendizagem ====

# Participação e Desempenho no ENEM ====

# 1. Proficiencia média

tabela_prof_media_enem <- tibble(data.frame(
ANO = seq(2020,2025,1),
UF = rep("GO",6),
PROFICIENCIA_MEDIA = c(543,528,539,547,534,530)))

# 2. Taxa de participação

# 3. Desempenho por área do conhecimento.

tabela_prof_areas_enem <- tibble(data.frame(
  ANO = seq(2020, 2025, 1),
  UF = rep("GO", 6),
  PROFICIENCIA_CH = c(523, 512, 523, 524, 502, 506),
  PROFICIENCIA_CN = c(501, 484, 492, 500, 485, 493),
  PROFICIENCIA_LC = c(534, 497, 511, 518, 516, 525),
  PROFICIENCIA_MT = c(536, 529, 538, 544, 519, 513),
  PROFICIENCIA_RED = c(623, 618, 629, 651, 649, 615)
))


save.image("imagem.rdata")
