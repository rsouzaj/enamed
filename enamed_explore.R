library(tidyverse)
library(readr)
library(here)

# data1 <- read.delim(
#   here::here("data", "MICRODADOS_ENADE_2026_ARQ1.txt"),
#   sep = ";"
# )

# data2 <- read.delim(
#   here::here("data", "MICRODADOS_ENADE_2026_ARQ2.txt"),
#   sep = ";"
# )

data3 <- read.delim(
  here::here("data", "MICRODADOS_ENADE_2026_ARQ3.txt"),
  sep = ";"
) |>
  mutate(
    periodo_aluno = case_when(
      NU_ANO_CURSO == 2028 ~ "Quartanista",
      NU_ANO_CURSO == 2029 ~ "Quartanista",
      NU_ANO_CURSO == 2027 ~ "Concluinte",
      NU_ANO_CURSO == 2026 ~ "Concluinte",
    )
  )


# microdados_enade_2026_arq3
# Edição, código de curso, código do modelo de prova,
# nº de itens válidos, vetores, tipo de presença, proficiência,
# nota geral, número de acertos por área,
# respostas do Questionário de Percepção de Prova,
# opção por utilizar os resultados no Enamed para fins do Enare e
# ano e semestre de conclusão do curso

# CO_CURSO

# UNIGRANRIO Caxias - 18605
data_unigranrio_c <- data3 |>
  filter(CO_CURSO == 18605)

# UNIGRANRIO BARRA - 75821
data_unigranrio_b <- data3 |>
  filter(CO_CURSO == 75821)

# Demais Afyas
# 1199575
# 1184432
# 107666
# 1390309
# 1185025
# 85652
# 1200578
# 72669
# 99476
# 72667
# 1487391
# 1408509
# 71859
# 1399616
# 1408505
# 1050663
# 5000812
# 1487290
# 1179189
# 6711
# 1180318
# 72767
# 1421013

# UERJ - 11316
data_uerj <- data3 |>
  filter(CO_CURSO == 11316)


data_unigranrio_c |>
  summarise(
    N = n(),
    MEDIA = mean(NT_GER, na.rm = T),
    MIN = min(NT_GER, na.rm = T),
    MAX = max(NT_GER, na.rm = T),
    .by = (periodo_aluno)
  )

data_unigranrio_b |>
  summarise(
    N = n(),
    MEDIA = mean(NT_GER, na.rm = T),
    MIN = min(NT_GER, na.rm = T),
    MAX = max(NT_GER, na.rm = T),
    .by = (periodo_aluno)
  )

data_uerj |>
  summarise(
    N = n(),
    MEDIA = mean(NT_GER, na.rm = T),
    MIN = min(NT_GER, na.rm = T),
    MAX = max(NT_GER, na.rm = T),
    .by = (periodo_aluno)
  )


data3 |>
  filter(CO_CURSO %in% c(18605, 11316, 75821)) |>
  summarise(
    N = n(),
    MEDIA = mean(NT_GER, na.rm = T),
    MIN = min(NT_GER, na.rm = T),
    MAX = max(NT_GER, na.rm = T),
    .by = c(CO_CURSO, periodo_aluno)
  )


data3 |>
  filter(CO_CURSO %in% c(18605, 11316, 75821), NT_GER >= 0) |>
  summarise(
    N = n(),
    n_proficiente = sum(NT_GER >= 60),
    perc_proficiente = mean(NT_GER >= 60) * 100, # If the student is proficient, them is TRUE == 1,
    # else, FALSE == 0. So, the mean is the percentage of proficient students.
    .by = c(CO_CURSO, periodo_aluno)
  ) |>
  arrange(CO_CURSO, periodo_aluno)


# Somente Afya

cursos_afya <- c(
  18605,
  75821, # UNIGRANRIO Caxias e Barra
  1199575,
  1184432,
  107666,
  1390309,
  1185025,
  85652,
  1200578,
  72669,
  99476,
  72667,
  1487391,
  1408509,
  71859,
  1399616,
  1408505,
  1050663,
  5000812,
  1487290,
  1179189,
  6711,
  1180318,
  72767,
  1421013
) # faltam algumas que ainda não têm o nome Afya na frente.

data_afya <- data3 |>
  filter(CO_CURSO %in% cursos_afya & NT_GER >= 0) |>
  mutate(
    instituicao = case_when(
      CO_CURSO == 18605 ~ "UNIGRANRIO Caxias",
      CO_CURSO == 75821 ~ "UNIGRANRIO Barra",
      .default = "Demais Afya"
    ),
    PROFICIENCIA = case_when(
      NT_GER >= 60 ~ "Proficiente",
      NT_GER < 60 ~ "Não Proficiente"
    )
  ) |>
  select(
    CO_CURSO,
    instituicao,
    PROFICIENCIA,
    periodo_aluno,
    NT_GER,
    IN_USO_ENARE
  )


table_data_afya <- data_afya |>
  # filter(CO_CURSO != 107666) |>  # Retira Montes Claros -> não muda quase nada
  summarise(
    N = n(),
    n_proficiente = sum(NT_GER >= 60),
    perc_proficiente = mean(NT_GER >= 60) * 100, # If the student is proficient, them is TRUE == 1,
    # else, FALSE == 0. So, the mean is the percentage of proficient students.
    Media_geral = mean(NT_GER, na.rm = T),
    Min_geral = min(NT_GER, na.rm = T),
    Max_geral = max(NT_GER, na.rm = T),
    .by = c(instituicao, periodo_aluno)
  ) |>
  arrange(instituicao, periodo_aluno)

table_data_afya |>
  flextable::flextable()

# Visualização dos dados

data_afya |>
  ggplot(aes(x = periodo_aluno, y = NT_GER, fill = instituicao)) +
  geom_boxplot() +
  labs(
    title = "Distribuição das notas gerais por período do aluno e instituição",
    x = "Período do aluno",
    y = "Nota geral"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set3")

data_afya |>
  # filter(CO_CURSO != 107666) |>  # Retira Montes Claros
  ggplot(aes(x = periodo_aluno, y = NT_GER, fill = instituicao)) +
  geom_boxplot() +
  labs(
    title = "Distribuição das notas gerais por período do aluno e instituição",
    x = "Período do aluno",
    y = "Nota geral"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set3")


# distribuição de notas

data_afya |>
  # filter(CO_CURSO != 107666) |>  # Retira Montes Claros
  ggplot(aes(x = NT_GER, fill = instituicao)) +
  geom_density(alpha = 0.7) +
  labs(
    title = "Distribuição das notas gerais por instituição",
    x = "Nota geral",
    y = "Contagem"
  ) +
  facet_wrap(~periodo_aluno) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set3")


# Comparação com Rio de Janeiro --------------------------------------

cursos_rio <- c(
  1184432,
  18605,
  75821,
  9772,
  9996,
  9988,
  1166567,
  9805,
  1408504,
  10289,
  5345,
  4503,
  11316,
  18594,
  1399482,
  5001183,
  15783,
  14359,
  121850,
  12692,
  7414,
  19294
)


data_rio <- data3 |>
  filter(CO_CURSO %in% cursos_rio & NT_GER >= 0) |>
  mutate(
    instituicao = case_when(
      CO_CURSO == 18605 ~ "UNIGRANRIO Caxias",
      CO_CURSO == 75821 ~ "UNIGRANRIO Barra",
      .default = "Demais Rio"
    ),
    PROFICIENCIA = case_when(
      NT_GER >= 60 ~ "Proficiente",
      NT_GER < 60 ~ "Não Proficiente"
    )
  ) |>
  select(
    CO_CURSO,
    instituicao,
    PROFICIENCIA,
    periodo_aluno,
    NT_GER,
    IN_USO_ENARE
  )


table_data_rio <- data_rio |>
  # filter(CO_CURSO != 107666) |>  # Retira Montes Claros -> não muda quase nada
  summarise(
    N = n(),
    n_proficiente = sum(NT_GER >= 60),
    perc_proficiente = mean(NT_GER >= 60) * 100, # If the student is proficient, them is TRUE == 1,
    # else, FALSE == 0. So, the mean is the percentage of proficient students.
    Media_geral = mean(NT_GER, na.rm = T),
    Min_geral = min(NT_GER, na.rm = T),
    Max_geral = max(NT_GER, na.rm = T),
    .by = c(instituicao, periodo_aluno)
  ) |>
  arrange(instituicao, periodo_aluno)

table_data_rio |>
  flextable::flextable()

# Visualização dos dados

data_rio |>
  ggplot(aes(x = periodo_aluno, y = NT_GER, fill = instituicao)) +
  geom_boxplot() +
  labs(
    title = "Distribuição das notas gerais por período do aluno e instituição",
    x = "Período do aluno",
    y = "Nota geral"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set3")

data_rio |>
  # filter(CO_CURSO != 107666) |>  # Retira Montes Claros
  ggplot(aes(x = periodo_aluno, y = NT_GER, fill = instituicao)) +
  geom_boxplot() +
  labs(
    title = "Distribuição das notas gerais por período do aluno e instituição",
    x = "Período do aluno",
    y = "Nota geral"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set3")


# distribuição de notas

data_rio |>
  # filter(CO_CURSO != 107666) |>  # Retira Montes Claros
  ggplot(aes(x = NT_GER, fill = instituicao)) +
  geom_density(alpha = 0.7) +
  labs(
    title = "Distribuição das notas gerais por instituição",
    x = "Nota geral",
    y = "Contagem"
  ) +
  facet_wrap(~periodo_aluno) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set3")


# Comparação com Rio de Janeiro - apenas privadas ------------------------------------------------

cursos_rio_privadas <- c(
  1184432,
  18605,
  75821,
  9772,
  9996,
  9988,
  1166567,
  9805,
  1408504,
  10289,
  5345,
  4503,
  11316,
  18594,
  1399482,
  5001183,
  7414,
  19294,
  1192047
)

data_rio_privadas <- data3 |>
  filter(CO_CURSO %in% cursos_rio_privadas & NT_GER >= 0) |>
  mutate(
    instituicao = case_when(
      CO_CURSO == 18605 ~ "UNIGRANRIO Caxias",
      CO_CURSO == 75821 ~ "UNIGRANRIO Barra",
      .default = "Demais Rio_privadas"
    ),
    PROFICIENCIA = case_when(
      NT_GER >= 60 ~ "Proficiente",
      NT_GER < 60 ~ "Não Proficiente"
    )
  ) |>
  select(
    CO_CURSO,
    instituicao,
    PROFICIENCIA,
    periodo_aluno,
    NT_GER,
    IN_USO_ENARE
  )


table_data_rio_privadas <- data_rio_privadas |>
  # filter(CO_CURSO != 107666) |>  # Retira Montes Claros -> não muda quase nada
  summarise(
    N = n(),
    n_proficiente = sum(NT_GER >= 60),
    perc_proficiente = mean(NT_GER >= 60) * 100, # If the student is proficient, them is TRUE == 1,
    # else, FALSE == 0. So, the mean is the percentage of proficient students.
    Media_geral = mean(NT_GER, na.rm = T),
    Min_geral = min(NT_GER, na.rm = T),
    Max_geral = max(NT_GER, na.rm = T),
    .by = c(instituicao, periodo_aluno)
  ) |>
  arrange(instituicao, periodo_aluno)

table_data_rio_privadas |>
  flextable::flextable()

# Visualização dos dados

data_rio_privadas |>
  ggplot(aes(x = periodo_aluno, y = NT_GER, fill = instituicao)) +
  geom_boxplot() +
  labs(
    title = "Distribuição das notas gerais por período do aluno e instituição",
    x = "Período do aluno",
    y = "Nota geral"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set3")

data_rio_privadas |>
  # filter(CO_CURSO != 107666) |>  # Retira Montes Claros
  ggplot(aes(x = periodo_aluno, y = NT_GER, fill = instituicao)) +
  geom_boxplot() +
  labs(
    title = "Distribuição das notas gerais por período do aluno e instituição",
    x = "Período do aluno",
    y = "Nota geral"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set3")


# distribuição de notas

data_rio_privadas |>
  # filter(CO_CURSO != 107666) |>  # Retira Montes Claros
  ggplot(aes(x = NT_GER, fill = instituicao)) +
  geom_density(alpha = 0.7) +
  labs(
    title = "Distribuição das notas gerais por instituição",
    x = "Nota geral",
    y = "Contagem"
  ) +
  facet_wrap(~periodo_aluno) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set3")
