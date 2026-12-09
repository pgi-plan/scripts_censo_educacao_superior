setwd("/home/pedro/Desktop/arquivos/pessoas/pgi/arquivos_pedro_mascara_coleta_2_mediadores/")

df <- read.csv(
  "relatorio_detalhado_aluno_ies_572_2026.csv",
  sep = ";",
  header = TRUE,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

library(dplyr)

# transforma NA em "" e remove espaços
txt <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  trimws(x)
}

# concatena com hífen, ignorando "" e NA
join_dash <- function(...) {
  cols <- lapply(list(...), txt)
  
  mapply(function(...) {
    vals <- c(...)
    vals <- vals[vals != ""]
    if (length(vals) == 0) "" else paste(vals, collapse = "-")
  }, ..., SIMPLIFY = TRUE, USE.NAMES = FALSE)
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
      paste0(txt(CODIGO_CURSO), "-", txt(NU_CPF))
    ),
    
    Dif_CH = calc_dif_ch(CODIGO_CURSO, CARGA_HORARIA_TOTAL, CARGA_HORARIA_INTEGRALIZADA),
    
    Corrigir_CH = ifelse(
      Dif_CH == "",
      "",
      paste0(txt(SITUACAO_VINCULO), "-", Dif_CH)
    ),
    
    AS_Tipo = ifelse(
      txt(CODIGO_CURSO) == "",
      "",
      join_dash(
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
      join_dash(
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
    
    ResvagaTipo = ifelse(
      txt(CODIGO_CURSO) == "",
      "",
      join_dash(
        OUTRAS_RESERVAS_ESCOLA_PUB,
        OUTRAS_RESERVAS_PPI,
        OUTRAS_RESERVAS_DEFICIENCIA,
        OUTRAS_RESERVAS_RENDA,
        OUTRAS_RESERVAS_OUTROS
      )
    ),
    
    `Ppi+Cor` = ifelse(
      txt(CODIGO_CURSO) == "" | txt(OUTRAS_RESERVAS_PPI) == "",
      "",
      paste0(txt(OUTRAS_RESERVAS_PPI), "-", txt(COR_RACA))
    ),
    
    `Def+Def` = ifelse(
      txt(CODIGO_CURSO) == "" | txt(OUTRAS_RESERVAS_DEFICIENCIA) == "",
      "",
      paste0(txt(OUTRAS_RESERVAS_DEFICIENCIA), "-", txt(NO_NECESSIDADE_ESPECIAL))
    ),
    
    `Mob+país` = ifelse(
      txt(CODIGO_CURSO) == "" | txt(MOB_ACAD_INTERNACIONAL) == "",
      "",
      paste0(txt(MOB_ACAD_INTERNACIONAL), "-", txt(MOB_ACAD_PAISDESTINO))
    )
  )

write.csv(df2, "saida.csv", sep = ";", row.names = FALSE, na = "")
