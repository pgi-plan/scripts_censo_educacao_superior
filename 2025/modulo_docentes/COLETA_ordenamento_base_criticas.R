# =========================================================
# 0) PACOTES
# =========================================================
# Instalar (rodar 1x se necessário)
# install.packages(c("readxl","dplyr","stringr","stringi","writexl"))

library(readxl)
library(dplyr)
library(stringr)
library(stringi)
library(writexl)

# =========================================================
# 1) IMPORTAR
# =========================================================
# Ajuste o caminho/arquivo se necessário
dados <- read_excel("/home/pedro/Desktop/arquivos/pessoas/pgi/censo/modulo_docentes/dadosdocentescederj/resultado_teste_22_04_2026/tabela_censo_final_pedro2.xlsx")

# =========================================================
# 2) FILTRO INICIAL (regra Desconsiderar + UFF)
# =========================================================
dados_filtrados <- dados[
  !(dados$`1a Crítica` == "Desconsiderar" & dados$Ies_Destino != "UFF"),
]

# =========================================================
# 3) ID DO DOCENTE + PADRONIZAÇÃO DE NOME
# =========================================================
dados_preparados <- dados_filtrados %>%
  mutate(
    id_docente = ifelse(!is.na(CPF),
                        CPF,
                        paste(`Nome do Docente`, sigla_curso)),
    nome_padronizado = stringi::stri_trans_general(`Nome do Docente`, "Latin-ASCII") %>%
      stringr::str_to_upper() %>%
      stringr::str_squish()
  )

# =========================================================
# 4) COLUNAS PARA VALIDAÇÃO
# =========================================================
colunas_validar <- c(
  "nome_padronizado",
  "Data de Nascimento",
  "Cor/Raça",
  "Nacionalidade",
  "País de origem",
  "UF de nascimento",
  "Município de Nascimento",
  "Deficiência, Transtorno do espectro autista (TEA), altas habilidades ou superdotação",
  "Tipo de deficiência - Cegueira",
  "Tipo de deficiência - Baixa visão",
  "Tipo de deficiência - Visão monocular",
  "Tipo de deficiência - Surdez",
  "Tipo de deficiência - auditiva",
  "Tipo de deficiência - Física",
  "Tipo de deficiência - Surdocegueira",
  "Tipo de deficiência - Intelectual",
  "Tipo de deficiência - Transtorno do espectro autista (TEA)",
  "Tipo de deficiência - Altas habilidades ou superdotação"
)

# =========================================================
# 5) VALIDAÇÃO DE INCONSISTÊNCIAS
# =========================================================
dados_check <- dados_preparados %>%
  group_by(id_docente, sigla_curso) %>%
  summarise(
    across(all_of(colunas_validar),
           ~n_distinct(.x, na.rm = TRUE),
           .names = "n_{.col}"),
    .groups = "drop"
  ) %>%
  mutate(
    tem_erro = if_any(starts_with("n_"), ~ .x > 1)
  )

# =========================================================
# 6) SEPARAR BASES
# =========================================================
dados_flag <- dados_preparados %>%
  left_join(dados_check, by = c("id_docente","sigla_curso"))

dados_ok <- dados_flag %>% filter(tem_erro == FALSE)
dados_problema <- dados_flag %>% filter(tem_erro == TRUE)

# =========================================================
# 7) AGRUPAMENTO (DOCENTE + CURSO)
# =========================================================
colunas_manter <- setdiff(
  names(dados_ok),
  c(
    "id_docente",
    "sigla_curso",
    "tem_erro",
    "nome_padronizado",
    grep("^n_", names(dados_ok), value = TRUE),
    grep("^Atuação", names(dados_ok), value = TRUE),
    grep("^Docente", names(dados_ok), value = TRUE)
  )
)

dados_agrupados <- dados_ok %>%
  group_by(id_docente, sigla_curso) %>%
  summarise(
    across(starts_with("Atuação"),
           ~ifelse(all(is.na(.x)), 0, max(.x, na.rm = TRUE))),
    across(starts_with("Docente"),
           ~ifelse(all(is.na(.x)), 0, max(.x, na.rm = TRUE))),
    CPF = first(CPF),
    `Nome do Docente` = first(`Nome do Docente`),
    across(all_of(colunas_manter), ~first(.x)),
    .groups = "drop"
  )

# =========================================================
# 8) LIMPEZA DE TEXTOS INDEVIDOS
# =========================================================
colunas_limpar <- names(dados_agrupados)[
  which(names(dados_agrupados) == "Nome do Docente") : ncol(dados_agrupados)
]

dados_agrupados <- dados_agrupados %>%
  mutate(
    across(all_of(colunas_limpar),
           ~ifelse(
             str_detect(.x, regex("deposit|sti-uff|cederj", ignore_case = TRUE)),
             "",
             .x
           ))
  ) %>%
  mutate(
    across(all_of(colunas_limpar),
           ~ifelse(is.na(.x), "", .x))
  )

# =========================================================
# 9) AJUSTE DO CÓDIGO INEP
# =========================================================
dados_agrupados <- dados_agrupados %>%
  mutate(
    `Código do curso no INEP` = case_when(
      sigla_curso == "APU" ~ "1151651",
      sigla_curso == "BIB" ~ "1542799",
      sigla_curso == "CCO" ~ "90651",
      sigla_curso == "COM" ~ "1525976",
      sigla_curso == "EME" ~ "Não é curso da UFF",
      sigla_curso == "EPR" ~ "1305021",
      sigla_curso == "LET" ~ "1204816",
      sigla_curso == "MAT2" ~ "1703593",
      sigla_curso == "SPU" ~ "1261907",
      TRUE ~ `Código do curso no INEP`
    )
  )

# =========================================================
# 10) ORDEM FINAL DAS COLUNAS
# =========================================================
ordem_colunas <- c(
  "1a Crítica","2a Crítica","3a Crítica","IES_Origem","Tipo_Ies_Origem",
  "Ies_Destino","sigla_curso","ID do docente na IES","Nome do Docente","CPF",
  "Documento estrangeiro","Data de Nascimento","Cor/Raça","Nacionalidade",
  "País de origem","UF de nascimento","Município de Nascimento",
  "Deficiência, Transtorno do espectro autista (TEA), altas habilidades ou superdotação",
  "Tipo de deficiência - Cegueira","Tipo de deficiência - Baixa visão",
  "Tipo de deficiência - Visão monocular","Tipo de deficiência - Surdez",
  "Tipo de deficiência - auditiva","Tipo de deficiência - Física",
  "Tipo de deficiência - Surdocegueira","Tipo de deficiência - Intelectual",
  "Tipo de deficiência - Transtorno do espectro autista (TEA)",
  "Tipo de deficiência - Altas habilidades ou superdotação",
  "Atuação do Docente - Ensino","Atuação do Docente - Pesquisa",
  "Atuação do Docente - Extensão",
  "Atuação do Docente - Gestão, planejamento e avaliação",
  "Bolsa Pesquisa","Bolsa Extensão","Escolaridade","Tipo de vínculo",
  "Tipo de consórcio, acordo ou programa de cooperação do docente sem vínculo contratual com a IES",
  "A função de conteudista é exercida em contrato específico (distinto do contrato de regência e/ou função de gestão)?",
  "Tipo de consórcio, acordo ou programa de cooperação do docente sem vínculo contratual com a IES - Exclusivo conteudista",
  "Regime de trabalho","Carga horária semanal do docente",
  "Docente foi admitido ou iniciou suas atividades no ano de referência do Censo?",
  "Docente foi desligado ou encerrou suas atividades no ano de referência do Censo?",
  "O docente esteve afastado durante o ano de referência do Censo?",
  "Docente substituto","Docente Visitante",
  "Docente em exercício em 31/12 do ano do censo",
  "Código do curso no INEP","Docente Regente","Docente Conteudista",
  "Docente Coordenador","Data admissão","Data desligamento",
  "Início afastamento","Fim afastamento"
)

dados_final <- dados_agrupados %>%
  select(all_of(ordem_colunas)) %>%
  arrange(`Nome do Docente`, sigla_curso)

# =========================================================
# 11) EXPORTAR
# =========================================================
write_xlsx(dados_final, "base_censo_final_ordenada.xlsx")


