arquivo_entrada <- "/home/uff-lagef/Downloads/dados.csv"
arquivo_saida   <- "/home/uff-lagef/Desktop/dados_convertidos.txt"

df <- read.delim(
  arquivo_entrada,
  sep = "\t",
  header = TRUE,
  quote = "",
  fill = TRUE,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA"),
  check.names = FALSE,
  fileEncoding = "UTF-8"
)

limpa <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x) | x == "" | x == "NA" | x == "não possui"] <- ""
  x
}

df[] <- lapply(df, limpa)

collapse_nonempty <- function(x) {
  x <- x[!is.na(x) & x != ""]
  if (length(x) == 0) "" else x[1]
}

make_line <- function(tipo, valores) {
  paste(c(tipo, valores, "*"), collapse = "|")
}

# Posições das colunas no arquivo original
col_nome    <- 5
col_cpf     <- 6
col_doc_ext <- 7
col_dnasc   <- 8

cols_91 <- 4:40
col_92  <- 42
col_93  <- 44
col_94  <- 46

# Chave da pessoa: CPF; se estiver vazio, usa nome + data de nascimento + documento estrangeiro
person_key <- ifelse(
  df[[col_cpf]] != "",
  paste0("CPF:", df[[col_cpf]]),
  paste0("N:", df[[col_nome]], "|DN:", df[[col_dnasc]], "|DOC:", df[[col_doc_ext]])
)

# Monta a linha 91 com o primeiro valor não vazio de cada coluna do bloco 91
build_91 <- function(idx) {
  vapply(df[idx, cols_91, drop = FALSE], collapse_nonempty, character(1))
}

linhas_saida <- character(0)

# Mantém a ordem original das pessoas no arquivo
grupos <- split(seq_len(nrow(df)), factor(person_key, levels = unique(person_key)))

for (idx in grupos) {
  # Apenas uma linha 91 por pessoa
  linhas_saida <- c(linhas_saida, make_line("91", build_91(idx)))
  
  # Depois, as linhas 92/93/94 para cada curso associado
  for (i in idx) {
    linhas_saida <- c(linhas_saida, make_line("92", df[i, col_92]))
    linhas_saida <- c(linhas_saida, make_line("93", df[i, col_93]))
    linhas_saida <- c(linhas_saida, make_line("94", df[i, col_94]))
  }
}

writeLines(linhas_saida, arquivo_saida, sep = "\n", useBytes = TRUE)