arquivo <- "/home/uff-lagef/Desktop/arquivos/dados_censo/dados_censo.csv"
saida1  <- "/home/uff-lagef/Desktop/arquivos/dados_censo/df_expandido.csv"

df <- read.csv(
  arquivo,
  header = TRUE,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  quote = "",
  comment.char = "",
  na.strings = "",
  fill = TRUE,
  strip.white = TRUE,
  sep="\t"
)

lista_linhas <- list()
k <- 1

for (i in 1:nrow(df)) {
  valor <- df[i, "Ofertam a disciplina"]
 
  if (is.na(valor) || trimws(valor) == "") {
    nova_linha <- df[i, ]
    nova_linha[, "Ofertam a disciplina"] <- "Oferta não informada pelo CEDERJ"
    lista_linhas[[k]] <- nova_linha
    k <- k + 1
  } else {
    valor <- gsub("\\s*;\\s*", ";", valor)
    partes <- unlist(strsplit(valor, ";"))
    partes <- trimws(partes)
    partes <- partes[partes != ""]
   
    for (p in partes) {
      nova_linha <- df[i, ]
      nova_linha[, "Ofertam a disciplina"] <- p
      lista_linhas[[k]] <- nova_linha
      k <- k + 1
    }
  }
}

df_final <- do.call(rbind, lista_linhas)
rownames(df_final) <- NULL

write.csv(df_final, saida1, row.names = FALSE, fileEncoding = "UTF-8", na = "")

###################################
# =========================================================
# SCRIPT COMPLETO - DO ARQUIVO ORIGINAL ATÉ A TABELA FINAL
# =========================================================

arquivo <- "/home/uff-lagef/Desktop/arquivos/dados_censo/dados_censo.csv"

saida_expandido <- "/home/uff-lagef/Desktop/arquivos/dados_censo/df_expandido.csv"
saida_tipo      <- "/home/uff-lagef/Desktop/arquivos/dados_censo/df_expandido_com_tipo.csv"
saida_final     <- "/home/uff-lagef/Desktop/arquivos/dados_censo/tabela_censo_final.csv"

# -------------------------
# LEITURA
# -------------------------
df <- read.csv(
  arquivo,
  header = TRUE,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  sep = "\t",
  quote = "\"",
  fill = TRUE,
  strip.white = TRUE,
  comment.char = ""
)

# Limpa nomes das colunas caso venham com aspas
names(df) <- gsub('"', '', names(df))
names(df) <- trimws(names(df))

# -------------------------
# FUNÇÕES AUXILIARES
# -------------------------
norm_txt <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("\\s+", " ", x)
  toupper(x)
}

extrai_ies_destino <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  ifelse(
    is.na(x) | x == "" | x == "Oferta não informada pelo CEDERJ",
    "",
    sub("^.*\\s", "", x)
  )
}

preenche_por_tipo <- function(tipo) {
  tipo <- norm_txt(tipo)
  ifelse(
    tipo == "UFF", "STI-UFF",
    ifelse(
      tipo == "IES_CONSÓRCIO", "Depositório",
      ifelse(
        tipo %in% c("IES_FORA_CONSÓRCIO", "IES_PRIVADA", "NÃO_IES"), "Cederj",
        ""
      )
    )
  )
}

critica_1 <- function(ies_origem, tipo_origem, ies_destino) {
  B <- norm_txt(ies_origem)
  C <- norm_txt(tipo_origem)
  D <- norm_txt(ies_destino)
 
  ifelse(
    B == "UFF" & D == "UFF",
    "Reservar STI - UFF",
    ifelse(
      B == D,
      "Desconsiderar",
      ifelse(
        B == "UFF",
        paste0("Env. Dep.- ", D),
        ifelse(
          D == "UFF",
          ifelse(
            C == "IES_CONSÓRCIO",
            paste0("Baix. Dep.- ", B),
            ifelse(
              C %in% c("IES_FORA_CONSÓRCIO", "IES_PRIVADA", "NÃO_IES"),
              paste0("Cederj - ", B),
              "Desconsiderar"
            )
          ),
          "Desconsiderar"
        )
      )
    )
  )
}

critica_2 <- function(c1) {
  ifelse(
    grepl("Desconsiderar", c1), "Apagar linha",
    ifelse(
      grepl("Reservar", c1), "Reservar STI - UFF",
      ifelse(
        grepl("Env", c1), "Solicitar - STI",
        ifelse(
          grepl("Cederj", c1), "Solicitar - Cederj",
          ifelse(
            grepl("Baix", c1), "STI - mesclar com presencial",
            ""
          )
        )
      )
    )
  )
}

critica_3 <- function(c2) {
  ifelse(
    grepl("Apagar linha", c2), "Apagar linha",
    ifelse(
      grepl("Reservar", c2), "STI - Mesclar com presencial",
      ifelse(
        grepl("Solicitar - STI", c2), "PGI - Depositório",
        ifelse(
          grepl("Solicitar - Cederj", c2), "STI - enviar só EaD",
          ""
        )
      )
    )
  )
}

# =========================================================
# ETAPA 1 - EXPANSÃO DA COLUNA "Ofertam a disciplina"
# =========================================================
lista_linhas <- list()
k <- 1

for (i in 1:nrow(df)) {
  valor <- as.character(df[i, "Ofertam a disciplina", drop = TRUE])
 
  if (is.na(valor) || trimws(valor) == "") {
    nova_linha <- df[i, ]
    nova_linha[, "Ofertam a disciplina"] <- "Oferta não informada pelo CEDERJ"
    lista_linhas[[k]] <- nova_linha
    k <- k + 1
  } else {
    valor <- gsub("\\s*;\\s*", ";", valor)
    partes <- unlist(strsplit(valor, ";"))
    partes <- trimws(partes)
    partes <- partes[partes != ""]
   
    for (p in partes) {
      nova_linha <- df[i, ]
      nova_linha[, "Ofertam a disciplina"] <- p
      lista_linhas[[k]] <- nova_linha
      k <- k + 1
    }
  }
}

df_final <- do.call(rbind, lista_linhas)
rownames(df_final) <- NULL

write.csv(df_final, saida_expandido, row.names = FALSE, fileEncoding = "UTF-8", na = "")

# =========================================================
# ETAPA 2 - TIPO_IES_ORIGEM + sigla_curso
# =========================================================

df <- read.csv(
  saida_expandido,
  header = TRUE,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  sep = ",",
  quote = "\"",
  fill = TRUE,
  strip.white = TRUE,
  comment.char = ""
)

names(df) <- gsub('"', '', names(df))
names(df) <- trimws(names(df))

mapa_tipo <- c(
  "APOSENTADA" = "Cederj - Definir",
  "CEFET" = "IES_Consórcio",
  "COLÉGIO BRIGADEIRO NEWTON BRAGA" = "Não_IES",
  "COLÉGIO PEDRO II" = "Não_IES",
  "ESTÁCIO DE SÁ" = "IES_Privada",
  "EXTERNO" = "IES_Fora_Consórcio",
  "FAETEC" = "IES_Fora_Consórcio",
  "IFES" = "Cederj - Definir",
  "IFF" = "Cederj - Definir",
  "IFG" = "Cederj - Definir",
  "IFRJ" = "Cederj - Definir",
  "IME" = "Cederj - Definir",
  "INATIVA - FEBF" = "Cederj - Definir",
  "INATIVA-UERJ" = "Cederj - Definir",
  "INATIVO" = "Cederj - Definir",
  "NAI" = "Cederj - Definir",
  "NÃO POSSUI VÍNCULO COM IES" = "Não_IES",
  "NÃO POSSUI VÍNCULO COM UNIVERSIDADE (COLÉGIO MILITAR)" = "Não_IES",
  "NÃO POSSUI VÍNCULO COM UNIVERSIDADE  (COLÉGIO MILITAR)" = "Não_IES",
  "NÃO TEM VÍNCULO COM A UERJ" = "Não_IES",
  "NÃO TEM VÍNCULO UERJ" = "Não_IES",
  "PMRJ" = "Não_IES",
  "PREFEIITURA MUNICIPAL DE ITAPERUNA" = "Não_IES",
  "PREFEITURA MUNICIPAL DE CAMPOS DOS GOYTACAZES" = "Não_IES",
  "PREFEITURA MUNICIPAL DE JUIZ DE FORA/MG" = "Não_IES",
  "PREFETURA MUNICIPAL DE CAMPOS DOS GOYTACAZES" = "Não_IES",
  "SEEDEC/RJ" = "Não_IES",
  "SEEDUC" = "Não_IES",
  "SENAC/PM TERESOPOLIS" = "Não_IES",
  "UCAM" = "IES_Privada",
  "UENF" = "IES_Consórcio",
  "UENF;IFF" = "IES_Consórcio",
  "UENF;SEEDUC" = "Cederj - Definir",
  "UENF;UFF" = "UFF",
  "UENF;UFRJ" = "IES_Consórcio",
  "UENF;UFRRJ" = "IES_Consórcio",
  "UENF;UNIFSJ" = "Cederj - Definir",
  "UERJ" = "IES_Consórcio",
  "UFF" = "UFF",
  "UFFRJ" = "IES_Consórcio",
  "UFJF" = "IES_Consórcio",
  "UFRJ" = "IES_Consórcio",
  "UFRRJ" = "IES_Consórcio",
  "UFSC" = "IES_Fora_Consórcio",
  "UFSJ" = "IES_Fora_Consórcio",
  "UNIFAL" = "IES_Fora_Consórcio",
  "UNIRIO" = "IES_Consórcio",
  "UNIVERSITÉ LUMIERE LYON 2, LYON II, FRANÇA." = "Não_IES",
  "USP" = "IES_Fora_Consórcio",
  "UVA" = "IES_Privada"
)

names(mapa_tipo) <- norm_txt(names(mapa_tipo))

tipo_norm <- norm_txt(df$IES_Origem)
df$TIPO_IES_ORIGEM <- unname(mapa_tipo[tipo_norm])
df$TIPO_IES_ORIGEM[is.na(df$TIPO_IES_ORIGEM) & trimws(df$IES_Origem) != ""] <- "IES_Fora_Consórcio"
df$TIPO_IES_ORIGEM[is.na(df$IES_Origem) | trimws(df$IES_Origem) == ""] <- "IES de origem não informada pelo CEDERJ"

sigla_curso <- rep("", nrow(df))
oferta <- norm_txt(df$`Ofertam a disciplina`)
curso  <- norm_txt(df$Curso)

for (i in 1:nrow(df)) {
  if (!is.na(oferta[i]) && oferta[i] != "" && oferta[i] != "OFERTA NÃO INFORMADA PELO CEDERJ") {
    sigla_curso[i] <- substr(oferta[i], 1, 3)
  } else {
    sigla_curso[i] <- ifelse(curso[i] == "PEDAGOGIA", "PLI",
                             ifelse(curso[i] == "SEGURANÇA PÚBLICA", "SPU",
                                    ifelse(curso[i] == "ENGENHARIA DE PRODUÇÃO", "EPR",
                                           ifelse(curso[i] == "ENGENHARIA METEOROLÓGICA", "EME",
                                                  ifelse(curso[i] == "ADMINISTRAÇÃO PÚBLICA", "APU",
                                                         ifelse(curso[i] == "ADMINISTRAÇÃO", "ADM",
                                                                ifelse(curso[i] == "CIÊNCIAS CONTÁBEIS", "CCO",
                                                                       ifelse(curso[i] == "QUÍMICA", "QUIM",
                                                                              ifelse(curso[i] == "TURISMO", "TGT",
                                                                                     ifelse(curso[i] == "SISTEMAS DE COMPUTAÇÃO", "COM",
                                                                                            substr(curso[i], 1, 3)))))))))))
  }
}

df$sigla_curso <- sigla_curso

write.csv(df, saida_tipo, row.names = FALSE, fileEncoding = "UTF-8", na = "")

# =========================================================
# ETAPA 3 - TABELA FINAL COM CRÍTICAS
# =========================================================

df <- read.csv(
  saida_tipo,
  header = TRUE,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  sep = ",",
  quote = "\"",
  fill = TRUE,
  strip.white = TRUE,
  comment.char = ""
)

names(df) <- gsub('"', '', names(df))
names(df) <- trimws(names(df))

col_nome <- intersect(c("Nome do Docente", "Nome"), names(df))
if (length(col_nome) == 0) stop("Não encontrei a coluna de nome do docente.")
col_nome <- col_nome[1]

col_curso <- intersect(c("Curso"), names(df))
if (length(col_curso) == 0) stop("Não encontrei a coluna Curso.")
col_curso <- col_curso[1]

B <- norm_txt(df$IES_Origem)
C <- norm_txt(df$TIPO_IES_ORIGEM)
D <- norm_txt(extrai_ies_destino(df$`Ofertam a disciplina`))

c1 <- critica_1(df$IES_Origem, df$TIPO_IES_ORIGEM, extrai_ies_destino(df$`Ofertam a disciplina`))
c2 <- critica_2(c1)
c3 <- critica_3(c2)

fun <- ifelse(df$Função == "CONTEUDISTA", "CONTEUDISTA",
              ifelse(df$Função == "COORDENADOR DE DISCIPLINA", "COORDENADOR DE DISCIPLINA",
                     ifelse(df$Função == "COORDENADOR DE CURSO", "COORDENADOR DE CURSO",
                            ifelse(df$Função == "COORDENADOR DE TUTORIA", "COORDENADOR DE TUTORIA", ""))))

atuacao_ensino <- ifelse(fun %in% c("COORDENADOR DE DISCIPLINA", "CONTEUDISTA"), 1, 0)
atuacao_pesq   <- rep(0, nrow(df))
atuacao_ext    <- rep(0, nrow(df))
atuacao_gestao <- ifelse(fun %in% c("COORDENADOR DE CURSO", "COORDENADOR DE TUTORIA"), 1, 0)
conteudista    <- ifelse(fun == "CONTEUDISTA", 1, 0)

preenche <- preenche_por_tipo(df$TIPO_IES_ORIGEM)

curso <- norm_txt(df[[col_curso]])
codigo_curso <- rep("IES:cadastrar emec", nrow(df))
codigo_curso[curso == "ADMINISTRAÇÃO PÚBLICA"]  <- "1151651"
codigo_curso[curso == "BIBLIOTECONOMIA"]        <- "1542799"
codigo_curso[curso == "CIÊNCIAS CONTÁBEIS"]     <- "1525976"
codigo_curso[curso == "ENGENHARIA DE PRODUÇÃO"] <- "1305021"
codigo_curso[curso == "LETRAS"]                 <- "1204816"
codigo_curso[curso == "MATEMÁTICA"]             <- "49324"
codigo_curso[curso == "SEGURANÇA PÚBLICA"]      <- "1261907"
codigo_curso[curso == "SISTEMAS DE COMPUTAÇÃO"] <- "90651"

ies_destino <- extrai_ies_destino(df$`Ofertam a disciplina`)

out2 <- data.frame(
  `1a Crítica` = c1,
  `2a Crítica` = c2,
  `3a Crítica` = c3,
  `IES_Origem` = df$IES_Origem,
  `Tipo_Ies_Origem` = df$TIPO_IES_ORIGEM,
  `Ies_Destino` = ies_destino,
  `sigla_curso` = df$sigla_curso,
  `ID do docente na IES` = "",
  `Nome do Docente` = df[[col_nome]],
  `CPF` = df$CPF,
  `Documento estrangeiro` = preenche,
  `Data de Nascimento` = preenche,
  `Cor/Raça` = preenche,
  `Nacionalidade` = preenche,
  `País de origem` = preenche,
  `UF de nascimento` = preenche,
  `Município de Nascimento` = preenche,
  `Deficiência, Transtorno do espectro autista (TEA), altas habilidades ou superdotação` = preenche,
  `Tipo de deficiência - Cegueira` = preenche,
  `Tipo de deficiência - Baixa visão` = preenche,
  `Tipo de deficiência - Visão monocular` = preenche,
  `Tipo de deficiência - Surdez` = preenche,
  `Tipo de deficiência - auditiva` = preenche,
  `Tipo de deficiência - Física` = preenche,
  `Tipo de deficiência - Surdocegueira` = preenche,
  `Tipo de deficiência - Intelectual` = preenche,
  `Tipo de deficiência - Transtorno do espectro autista (TEA)` = preenche,
  `Tipo de deficiência - Altas habilidades ou superdotação` = preenche,
  `Atuação do Docente - Ensino ` = atuacao_ensino,
  `Atuação do Docente - Pesquisa` = atuacao_pesq,
  `Atuação do Docente - Extensão` = atuacao_ext,
  `Atuação do Docente - Gestão, planejamento e avaliação` = atuacao_gestao,
  `Bolsa Pesquisa` = preenche,
  `Bolsa Extensão` = preenche,
  `Escolaridade` = preenche,
  `Tipo de vínculo` = preenche,
  `Tipo de consórcio, acordo ou programa de cooperação do docente sem vínculo contratual com a IES ` = preenche,
  `A função de conteudista é exercida em contrato específico (distinto do contrato de regência e/ou função de gestão)?` = conteudista,
  `Tipo de consórcio, acordo ou programa de cooperação do docente sem vínculo contratual com a IES - Exclusivo conteudista ` = ifelse(conteudista == 1, 1, ""),
  `Regime de trabalho` = preenche,
  `Carga horária semanal do docente` = preenche,
  `Docente foi admitido ou iniciou suas atividades no ano de referência do Censo?` = 0,
  `Docente foi desligado ou encerrou suas atividades no ano de referência do Censo?` = 0,
  `O docente esteve afastado durante o ano de referência do Censo?` = 0,
  `Docente substituto` = 0,
  `Docente Visitante` = "",
  `Docente em exercício em 31/12 do ano do censo` = 1,
  `Código do curso no INEP` = codigo_curso,
  `Docente Regente` = ifelse(fun == "COORDENADOR DE DISCIPLINA", 1, 0),
  `Docente Conteudista` = ifelse(fun == "CONTEUDISTA", 1, 0),
  `Docente Coordenador` = ifelse(fun %in% c("COORDENADOR DE CURSO", "COORDENADOR DE TUTORIA"), 1, 0),
  `Data admissão` = preenche,
  `Data desligamento` = preenche,
  `Início afastamento` = preenche,
  `Fim afastamento` = preenche,
  check.names = FALSE,
  stringsAsFactors = FALSE
)

write.csv(
  out2,
  saida_final,
  row.names = FALSE,
  fileEncoding = "UTF-8",
  na = ""
)
