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


fp <- data_unigranrio_c |>
  filter((NT_GER >= 60) != (PROFICIENCIA >= -0.40))

fp |> count(NT_GER, PROFICIENCIA, sort = TRUE) # notas arredondadas para 60

# UNIGRANRIO BARRA - 75821
data_unigranrio_b <- data3 |>
  filter(CO_CURSO == 75821)

fp <- data_unigranrio_b |>
  filter((NT_GER >= 60) != (PROFICIENCIA >= -0.40))

fp |> count(NT_GER, PROFICIENCIA, sort = TRUE)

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

fp <- data_uerj |>
  filter((NT_GER >= 60) != (PROFICIENCIA >= -0.40))

fp |> count(NT_GER, PROFICIENCIA, sort = TRUE)  # notas arredondadas para 60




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


# Arquivo 4 NPS e questionário ----------------------------------------------------------------------------------------------

# Edição, código de curso e avaliação dos estudantes sobre seu processo formativo (Organização didático-pedagógica, Infraestrutura e Oportunidades de ampliação da formação acadêmica e profissional).

### Para avaliar o uso no final

library(dplyr)

df <- df |>
  mutate(
    ies_rj = case_when(
      # Capital
      CO_CURSO == 11316   ~ "UERJ",
      CO_CURSO == 14359   ~ "UFRJ - Rio de Janeiro",
      CO_CURSO == 15783   ~ "UNIRIO",
      CO_CURSO == 5345    ~ "FSM",
      CO_CURSO == 75821   ~ "UNIGRANRIO - Rio de Janeiro",
      CO_CURSO == 18594   ~ "UNESA - Rio de Janeiro",
      CO_CURSO == 5001183 ~ "UNESA - Rio de Janeiro",
      # Demais municípios
      CO_CURSO == 121850  ~ "UFRJ - Macaé",
      CO_CURSO == 12692   ~ "UFF",
      CO_CURSO == 18605   ~ "UNIGRANRIO - Duque de Caxias",
      CO_CURSO == 1399482 ~ "UNESA - Angra dos Reis",
      CO_CURSO == 7414    ~ "UNIG - Nova Iguaçu",
      CO_CURSO == 19294   ~ "UNIG - Itaperuna",
      CO_CURSO == 1184432 ~ "Afya Itaperuna",
      CO_CURSO == 9772    ~ "UNIFASE",
      CO_CURSO == 9996    ~ "UNIFAA",
      CO_CURSO == 9988    ~ "UNIFOA",
      CO_CURSO == 1166567 ~ "UniFAMESC",
      CO_CURSO == 9805    ~ "UNIFESO",
      CO_CURSO == 1408504 ~ "FCM/TR",
      CO_CURSO == 10289   ~ "FMC",
      CO_CURSO == 4503    ~ "UNIVASSOURAS",
      .default = NA_character_
    )
  )




data4 <- read.delim(
  here::here("data", "MICRODADOS_ENADE_2026_ARQ4.txt"),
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


data_afya_4 <- data4 |>
  filter(CO_CURSO %in% cursos_afya) |>
  mutate(
    instituicao = case_when(
      CO_CURSO == 18605 ~ "UNIGRANRIO Caxias",
      CO_CURSO == 75821 ~ "UNIGRANRIO Barra",
      .default = "Demais Afya"
    )
  ) 


# oferecidas oportunidades para os estudantes participarem de projetos de iniciação científica e/ou de atividades que estimularam a investigação acadêmica
data_afya_4 |> 
  filter(instituicao != "Demais Afya") |>
  ggplot(aes(QE_I19, fill = instituicao)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Avaliação da organização didático-pedagógica por instituição",
    x = "Avaliação",
    y = "Contagem"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") 

# As relações professor-aluno ao longo do curso foram positivas, estimulando os estudantes a estudar e aprender.
data_afya_4 |> 
  filter(instituicao != "Demais Afya") |>
  ggplot(aes(QE_I21, fill = instituicao)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Avaliação da organização didático-pedagógica por instituição",
    x = "Avaliação",
    y = "Contagem"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") 


# O curso disponibilizou quantidade suficiente de professores e preceptores para auxiliar os estudantes.
data_afya_4 |> 
  filter(instituicao != "Demais Afya") |>
  ggplot(aes(QE_I29, fill = instituicao)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Avaliação da organização didático-pedagógica por instituição",
    x = "Avaliação",
    y = "Contagem"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") 


# A coordenação do curso esteve disponível para orientação acadêmica dos estudantes.
data_afya_4 |> 
  filter(instituicao != "Demais Afya") |>
  ggplot(aes(QE_I32, fill = instituicao)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Avaliação da organização didático-pedagógica por instituição",
    x = "Avaliação",
    y = "Contagem"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") 

# As salas de aula apresentaram tamanho, mobiliário e recursos tecnológicos adequados.
data_afya_4 |> 
  filter(instituicao != "Demais Afya") |>
  ggplot(aes(QE_I39, fill = instituicao)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Avaliação da organização didático-pedagógica por instituição",
    x = "Avaliação",
    y = "Contagem"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") 

# Foram realizadas simulações de alta fidelidade em diferentes etapas do curso.

data_afya_4 |> 
  filter(instituicao != "Demais Afya") |>
  ggplot(aes(QE_I42, fill = instituicao)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Avaliação da organização didático-pedagógica por instituição",
    x = "Avaliação",
    y = "Contagem"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") 

# A integração do curso com o sistema de saúde viabilizou a formação do estudante em serviço, conforme necessidades locais e regionais.

data_afya_4 |> 
  filter(instituicao != "Demais Afya") |>
  ggplot(aes(QE_I43, fill = instituicao)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Avaliação da organização didático-pedagógica por instituição",
    x = "Avaliação",
    y = "Contagem"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") 

# Vivenciar a formação a partir de metodologias ativas, como aprendizagem baseada em problemas (PBL) e simulação.
data_afya_4 |> 
  filter(instituicao != "Demais Afya") |>
  ggplot(aes(QE_I47, fill = instituicao)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Avaliação da organização didático-pedagógica por instituição",
    x = "Avaliação",
    y = "Contagem"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") 

#Praticar medicina por meio de estágios supervisionados em diferentes níveis de atenção à saúde (primária, secundária e terciária), articulados às redes públicas de saúde.
data_afya_4 |> 
  filter(instituicao != "Demais Afya") |>
  ggplot(aes(QE_I48, fill = instituicao)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Avaliação da organização didático-pedagógica por instituição",
    x = "Avaliação",
    y = "Contagem"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") 

# Em uma escala de 0 a 10, o quanto você recomendaria o seu curso para um amigo ou colega?
data_afya_4 |> 
  filter(instituicao != "Demais Afya") |>
  ggplot(aes(as.numeric(QE_I57), fill = instituicao)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Avaliação da organização didático-pedagógica por instituição",
    x = "Avaliação",
    y = "Contagem"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") 

# Verify mean, median and mode of QE_I57 by instituicao
data_afya_4 |>
  filter(instituicao != "Demais Afya") |>
  summarise(
    mean = mean(as.numeric(QE_I57), na.rm = TRUE),
    median = median(as.numeric(QE_I57), na.rm = TRUE),
    mode = as.numeric(names(sort(table(QE_I57), decreasing = TRUE)[1])),
    .by = instituicao
  )

# Avaliação NPS dos cursos do Rio de Janeiro.
# Correlação entre a proporção de promotores (NPS >= 9) e a nota média do curso (NT_GER) por instituição.

data_rio_nps <- data4 |> 
  filter(CO_CURSO %in% cursos_rio) |> # não dá para filtrar entre concluíntes e quartanistas
  mutate(
    NPS = case_when(
      as.numeric(QE_I57) >= 9 ~ "Promotor",
      as.numeric(QE_I57) <= 6 ~ "Detrator",
      TRUE ~ "Neutro"
    )
  ) |> 
  select(CO_CURSO, NPS)


data_rio_nps |> 
  ggplot(aes(as.factor(CO_CURSO) , fill = NPS )) +
  geom_bar(position = "dodge") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

### Use after joining the tables data3 and data4 by CO_CURSO.

data_rio_nps <- data_rio_nps|>
  mutate(
    ies_rj = case_when(
      # Capital
      CO_CURSO == 11316   ~ "UERJ",
      CO_CURSO == 14359   ~ "UFRJ - Rio de Janeiro",
      CO_CURSO == 15783   ~ "UNIRIO",
      CO_CURSO == 5345    ~ "FSM",
      CO_CURSO == 75821   ~ "UNIGRANRIO - Rio de Janeiro",
      CO_CURSO == 18594   ~ "UNESA - Rio de Janeiro",
      CO_CURSO == 5001183 ~ "UNESA - Rio de Janeiro",
      # Demais municípios
      CO_CURSO == 121850  ~ "UFRJ - Macaé",
      CO_CURSO == 12692   ~ "UFF",
      CO_CURSO == 18605   ~ "UNIGRANRIO - Duque de Caxias",
      CO_CURSO == 1399482 ~ "UNESA - Angra dos Reis",
      CO_CURSO == 7414    ~ "UNIG - Nova Iguaçu",
      CO_CURSO == 19294   ~ "UNIG - Itaperuna",
      CO_CURSO == 1184432 ~ "Afya Itaperuna",
      CO_CURSO == 9772    ~ "UNIFASE",
      CO_CURSO == 9996    ~ "UNIFAA",
      CO_CURSO == 9988    ~ "UNIFOA",
      CO_CURSO == 1166567 ~ "UniFAMESC",
      CO_CURSO == 9805    ~ "UNIFESO",
      CO_CURSO == 1408504 ~ "FCM/TR",
      CO_CURSO == 10289   ~ "FMC",
      CO_CURSO == 4503    ~ "UNIVASSOURAS",
      .default = NA_character_
    )
  )


data_rio_nps |> 
  ggplot(aes(ies_rj , fill = NPS )) +
  geom_bar(position = "dodge") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


table_NPS_rio <- data_rio_nps |> 
  filter(!is.na(ies_rj), !is.na(NPS)) |>
  mutate(NPS = fct_relevel(NPS, c("Detrator", "Neutro", "Promotor")))|>
  count(ies_rj, NPS, .drop = FALSE) |>
  group_by(ies_rj) |>
  mutate(n_total = sum(n), prop = n / n_total) |>
  ungroup()

# Tabela larga, com o escore NPS (-100 a 100)
tabela <- table_NPS_rio |>
  select(ies_rj, n_total, NPS, prop) |>
  pivot_wider(names_from = NPS, values_from = prop) |>
  mutate(escore_nps = round(100 * (Promotor - Detrator))) |>
  arrange(desc(escore_nps))

tabela |> 
  flextable::as_flextable(max_row = Inf, show_coltype = FALSE)

# Gráfico de barras empilhadas, ordenado pelo escore
ggplot(table_NPS_rio, aes(factor(ies_rj, levels = tabela$ies_rj), prop, fill = NPS)) +
  geom_col() +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c(Detrator = "#d7301f", Neutro = "#bdbdbd", Promotor = "#238443")) +
  labs(x = NULL, y = "Proporção de respondentes", fill = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Inserir os conceitos do ENAMED na tabela NPS e verificar a correlação.--------------------------------------------------------------------------

conceito_IES <- read.csv2(file = "microdados_enamed_2026/DADOS/codigos_instituicoes_conceito.csv",
  fileEncoding = "latin1") |>
  select(CO_CURSO = 10, pct_prof = 18, conceito = 19) |>   # por posição
  filter(!is.na(CO_CURSO))                     


# Correlacionar nota geral, proficiência com uso da nota para o ENARE.--------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)
library(forcats)
library(flextable)

# Correlacionar nota geral e proficiência com o uso da nota para o ENARE ----

conceito_vs_NPS <- data_rio_nps |> 
  left_join(conceito_IES, by = "CO_CURSO", relationship = "many-to-one") |> 
  relocate(CO_CURSO, conceito, pct_prof, .after = ies_rj) |> 
  mutate(Proficiencia = round(pct_prof * 100, 1))

tabela_2 <- conceito_vs_NPS |> 
  filter(!is.na(ies_rj), !is.na(NPS)) |>
  mutate(NPS = fct_relevel(NPS, "Detrator", "Neutro", "Promotor")) |>
  count(CO_CURSO, ies_rj, conceito, Proficiencia, NPS, .drop = FALSE) |>
  filter(!is.na(Proficiencia) | n > 0) |>
  group_by(CO_CURSO) |>
  mutate(n_total = sum(n), prop = n / n_total) |>
  ungroup()

tabela_final <- tabela_2 |>
  select(CO_CURSO, ies_rj, conceito, Proficiencia, n_total, NPS, prop) |>
  pivot_wider(names_from = NPS, values_from = prop) |>
  mutate(escore_nps = round(100 * (Promotor - Detrator))) |>
  arrange(desc(escore_nps))

tabela_final |> 
  mutate(across(c(Detrator, Neutro, Promotor), \(x) round(100 * x, 1))) |>
  flextable::as_flextable(max_row = Inf, show_coltype = FALSE)

# Correlação no nível do curso

cor.test(~ escore_nps + Proficiencia, data = tabela_final,
         method = "spearman", exact = FALSE)


# Across 22 medical courses in Rio de Janeiro state, 
# the proportion of proficient students was moderately correlated with the NPS score 
# (Spearman ρ = 0.47; 95% CI 0.03 to 0.75; p = 0.029).

ggplot(tabela_final, aes(Proficiencia, escore_nps)) +
  geom_point(aes(size = n_total)) +
  geom_text(aes(label = ies_rj), size = 3, vjust = -1, check_overlap = TRUE) +
  labs(x = "Proficient students (%)", y = "NPS score", size = "Respondents")


# Razão entre participantes e respondentes do questionário.

participantes <- read.csv2("microdados_enamed_2026/DADOS/codigos_instituicoes_conceito.csv",
  fileEncoding = "latin1") |>
  select(CO_CURSO = 10, n_concl = 16) |>
  filter(!is.na(CO_CURSO))

d <- tabela_final |>
  left_join(participantes, by = "CO_CURSO") |>
  mutate(razao = n_total / n_concl)

summary(d$razao)
cor.test(~ razao + escore_nps, data = d, method = "spearman", exact = FALSE)


library(ggrepel)
# install.packages("ggrepel")
library(scales)

ct <- cor.test(~ escore_nps + Proficiencia, data = tabela_final,
               method = "spearman", exact = FALSE)

rotulo <- sprintf("Spearman \u03c1 = %s; p = %s; n = %d cursos",
  format(round(ct$estimate, 2), nsmall = 2, decimal.mark = ","),
  format(round(ct$p.value, 3), nsmall = 3, decimal.mark = ","),
  sum(complete.cases(tabela_final[c("escore_nps", "Proficiencia")])))

g <- ggplot(tabela_final, aes(Proficiencia, escore_nps)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_point(aes(size = n_total), shape = 21, fill = "#2c7fb8",
             colour = "white", alpha = 0.85) +
  geom_text_repel(aes(label = ies_rj), size = 2.8, colour = "grey15",
                  max.overlaps = Inf, box.padding = 0.4,
                  min.segment.length = 0.2, segment.colour = "grey60",
                  seed = 123) +
  scale_size_area(max_size = 9, name = "Respondentes do NPS") +
  scale_x_continuous(labels = label_percent(scale = 1, accuracy = 1),
                     expand = expansion(mult = 0.08)) +
  scale_y_continuous(expand = expansion(mult = 0.1)) +
  labs(x = "Concluintes proficientes no Enamed",
       y = "Índice de recomendação da instituição (NPS)",
       subtitle = rotulo) +
  theme_classic(base_size = 11) +
  theme(legend.position = "bottom",
        plot.subtitle = element_text(colour = "grey30"))

g

ggsave("nps_proficiencia.png", g, width = 18, height = 13,
       units = "cm", dpi = 300, bg = "white")