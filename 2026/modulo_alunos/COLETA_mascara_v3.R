inicio <- Sys.time()

library(dplyr)

setwd("/home/pedro/Desktop/arquivos/pessoas/pgi/censo/modulo_alunos/")

df <- read.csv(
  "relatorio_detalhado_aluno_ies_572_20260505_083713.csv",
  sep = ";",
  header = TRUE,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = c("", "NA"),
  fileEncoding = "latin1"
)

names(df)[1] <- "CODIGO_IES"

# limpeza geral: qualquer "NA" texto vira vazio
df[df == "NA"] <- ""

# transforma NA e "NA" em "" e remove espaços
txt <- function(x) {
  x <- as.character(x)
  x[is.na(x) | x == "NA"] <- ""
  trimws(x)
}

# concatena com hífen, ignorando "" e NA
join_dash <- function(...) {
  dados <- as.data.frame(list(...), stringsAsFactors = FALSE)
  dados[] <- lapply(dados, txt)
  
  apply(dados, 1, function(v) {
    v <- v[v != ""]
    if (length(v) == 0) "" else paste(v, collapse = "-")
  })
}

# monta AS_Tipo só com os itens "Sim", na ordem desejada
as_tipo <- function(alimentacao, permanencia, trabalho, materialdidatico, moradia, transporte) {
  dados <- data.frame(
    alimentacao = txt(alimentacao),
    permanencia = txt(permanencia),
    trabalho = txt(trabalho),
    materialdidatico = txt(materialdidatico),
    moradia = txt(moradia),
    transporte = txt(transporte),
    stringsAsFactors = FALSE
  )
  
  apply(dados, 1, function(v) {
    rotulos <- c(
      if (v["alimentacao"] == "Sim") "Alimentacao" else NULL,
      if (v["permanencia"] == "Sim") "Permanencia" else NULL,
      if (v["trabalho"] == "Sim") "Trabalho" else NULL,
      if (v["materialdidatico"] == "Sim") "MaterialDidatico" else NULL,
      if (v["moradia"] == "Sim") "Moradia" else NULL,
      if (v["transporte"] == "Sim") "Transporte" else NULL
    )
    
    if (length(rotulos) == 0) "" else paste(rotulos, collapse = "_")
  })
}

# monta AE_Tipos só com os itens "Sim", na ordem desejada
ae_tipo <- function(estagio, estagio_rem, extensao, extensao_rem, monitoria, monitoria_rem, pesquisa, pesquisa_rem) {
  dados <- data.frame(
    estagio = txt(estagio),
    estagio_rem = txt(estagio_rem),
    extensao = txt(extensao),
    extensao_rem = txt(extensao_rem),
    monitoria = txt(monitoria),
    monitoria_rem = txt(monitoria_rem),
    pesquisa = txt(pesquisa),
    pesquisa_rem = txt(pesquisa_rem),
    stringsAsFactors = FALSE
  )
  
  apply(dados, 1, function(v) {
    rotulos <- c(
      if (v["estagio"] == "Sim") "Estagio" else NULL,
      if (v["estagio_rem"] == "Sim") "EstagioRemunerado" else NULL,
      if (v["extensao"] == "Sim") "Extensao" else NULL,
      if (v["extensao_rem"] == "Sim") "ExtensaoRemunerada" else NULL,
      if (v["monitoria"] == "Sim") "Monitoria" else NULL,
      if (v["monitoria_rem"] == "Sim") "MonitoriaRemunerada" else NULL,
      if (v["pesquisa"] == "Sim") "Pesquisa" else NULL,
      if (v["pesquisa_rem"] == "Sim") "PesquisaRemunerada" else NULL
    )
    
    if (length(rotulos) == 0) "" else paste(rotulos, collapse = "_")
  })
}

# calcula Dif_CH sem devolver NA
calc_dif_ch <- function(cod, total, integralizada) {
  cod <- txt(cod)
  total <- suppressWarnings(as.numeric(txt(total)))
  integralizada <- suppressWarnings(as.numeric(txt(integralizada)))
  
  out <- rep("", length(cod))
  
  ok <- cod != "" & !is.na(total) & !is.na(integralizada)
  diff <- total - integralizada
  
  out[ok & diff <= 0] <- as.character(diff[ok & diff <= 0])
  out
}

df2 <- df %>%
  mutate(
    `emec-cpf` = ifelse(
      txt(CODIGO_CURSO) == "" | txt(NU_CPF) == "",
      "",
      join_dash(CODIGO_CURSO, NU_CPF)
    ),
    
    Dif_CH = calc_dif_ch(CODIGO_CURSO, CARGA_HORARIA_TOTAL, CARGA_HORARIA_INTEGRALIZADA),
    
    Corrigir_CH = ifelse(
      Dif_CH == "",
      "",
      join_dash(SITUACAO_VINCULO, Dif_CH)
    ),
    
    AS_Tipo = ifelse(
      txt(CODIGO_CURSO) == "",
      "",
      as_tipo(
        APOIOSOCIAL_ALIMENTACAO,
        APOIOSOCIAL_BOLSAPERMANEN,
        APOIOSOCIAL_BOLSATRABALHO,
        APOIOSOCIAL_MATLDIDATICO,
        APOIOSOCIAL_MORADIA,
        APOIOSOCIAL_TRANSPORTE
      )
    ),
    
    AE_Tipos = ifelse(
      txt(CODIGO_CURSO) == "",
      "",
      ae_tipo(
        ATIVEXTRA_ESTAGIO,
        BOLSAREMUN_ESTAGIO,
        ATIVEXTRA_EXTENSAO,
        BOLSAREMUN_EXTENSAO,
        ATIVEXTRA_MONITORIA,
        BOLSAREMUN_MONITORIA,
        ATIVEXTRA_PESQUISA,
        BOLSAREMUN_PESQUISA
      )
    ),
    
    OUTRAS_RESERVAS_OUTROS = ifelse(
      txt(OUTRAS_RESERVAS_OUTROS) == "Sim",
      "OR-Outros",
      ""
    ),
    
    ResvagaTipo = ifelse(
      txt(CODIGO_CURSO) == "",
      "",
      join_dash(
        LEI_COTAS_OPCAO,
        OUTRAS_RESERVAS_OUTROS
      )
    ),
    
    ResvagaTipo = case_when(
      ResvagaTipo == "1" ~ "LC_EscolaPublica_PPI_Renda",
      ResvagaTipo == "2" ~ "LC_EscolaPublica_Quilombola_Renda",
      ResvagaTipo == "3" ~ "LC_EscolaPublica_PcD_Renda",
      ResvagaTipo == "4" ~ "LC_EscolaPublica_Renda",
      ResvagaTipo == "5" ~ "LC_EscolaPublica_PPI",
      ResvagaTipo == "6" ~ "LC_EscolaPublica_Quilombola",
      ResvagaTipo == "7" ~ "LC_EscolaPublica_PcD",
      ResvagaTipo == "8" ~ "LC_EscolaPublica",
      ResvagaTipo == "1-OR-Outros" ~ "LC_EscolaPublica_PPI_Renda-OR-Outros",
      ResvagaTipo == "2-OR-Outros" ~ "LC_EscolaPublica_Quilombola_Renda-OR-Outros",
      ResvagaTipo == "3-OR-Outros" ~ "LC_EscolaPublica_PcD_Renda-OR-Outros",
      ResvagaTipo == "4-OR-Outros" ~ "LC_EscolaPublica_Renda-OR-Outros",
      ResvagaTipo == "5-OR-Outros" ~ "LC_EscolaPublica_PPI-OR-Outros",
      ResvagaTipo == "6-OR-Outros" ~ "LC_EscolaPublica_Quilombola-OR-Outros",
      ResvagaTipo == "7-OR-Outros" ~ "LC_EscolaPublica_PcD-OR-Outros",
      ResvagaTipo == "8-OR-Outros" ~ "LC_EscolaPublica-OR-Outros",
      TRUE ~ ResvagaTipo
    ),
    
    `Ppi+Cor` = ifelse(
      txt(CODIGO_CURSO) == "" | txt(OUTRAS_RESERVAS_PPI) == "",
      "",
      join_dash(OUTRAS_RESERVAS_PPI, COR_RACA)
    ),
    
    `Def+Def` = ifelse(
      txt(CODIGO_CURSO) == "" | txt(OUTRAS_RESERVAS_DEFICIENCIA) == "",
      "",
      join_dash(OUTRAS_RESERVAS_DEFICIENCIA, NO_NECESSIDADE_ESPECIAL)
    ),
    
    `Mob+país` = ifelse(
      txt(CODIGO_CURSO) == "" | txt(MOB_ACAD_INTERNACIONAL) == "",
      "",
      join_dash(MOB_ACAD_INTERNACIONAL, MOB_ACAD_PAISDESTINO)
    )
  )

fim <- Sys.time()


fim - inicio

write.csv(df2, "saida_05_05_2026.csv", row.names = FALSE, na = "")

