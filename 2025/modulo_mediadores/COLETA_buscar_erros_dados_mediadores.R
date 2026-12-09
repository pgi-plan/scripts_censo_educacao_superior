arquivo_entrada <- "/home/uff-lagef/Downloads/dados.csv"
arquivo_saida   <- "/home/uff-lagef/Desktop/dados_convertidos_pra_valer.txt"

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
  x <- as.character(x)
  x[is.na(x)] <- ""
  x[trimws(x) == "NA"] <- ""
  x[trimws(x) == "não possui"] <- ""
  x
}

df[] <- lapply(df, limpa)

cols_91 <- 4:40
col_92  <- 42
col_93  <- 44
col_94  <- 46

make_line <- function(tipo, valores) {
  paste(c(tipo, valores, "*"), collapse = "|")
}

person_key <- apply(df[, cols_91, drop = FALSE], 1, paste, collapse = "\r")
ordem_chaves <- unique(person_key)

linhas_saida <- character(0)

for (k in ordem_chaves) {
  idx <- which(person_key == k)
  r0 <- idx[1]
  
  linhas_saida <- c(linhas_saida, make_line("91", df[r0, cols_91, drop = TRUE]))
  
  for (i in idx) {
    linhas_saida <- c(linhas_saida, make_line("92", df[i, col_92, drop = TRUE]))
    linhas_saida <- c(linhas_saida, make_line("93", df[i, col_93, drop = TRUE]))
    linhas_saida <- c(linhas_saida, make_line("94", df[i, col_94, drop = TRUE]))
  }
}

writeLines(linhas_saida, arquivo_saida, sep = "\n", useBytes = TRUE)