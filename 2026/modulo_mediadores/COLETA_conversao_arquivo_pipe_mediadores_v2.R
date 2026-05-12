arquivo_entrada <- "/home/pedro/Desktop/arquivos/pessoas/pgi/censo/modulo_mediadores/dados.csv"
arquivo_saida   <- "/home/pedro/Desktop/arquivos/pessoas/pgi/censo/modulo_mediadores/dados_convertidos_pra_valer3.txt"

df <- read.delim(
  arquivo_entrada,
  sep = ";",
  header = TRUE,
  quote = "\"",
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

formatar_data <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  
  i <- nzchar(x)
  x_i <- x[i]
  
  x[i] <- ifelse(
    grepl("/", x_i, fixed = TRUE),
    vapply(strsplit(x_i, "/", fixed = TRUE), function(p) {
      if (length(p) == 3) {
        sprintf("%02d%02d%04d", as.integer(p[1]), as.integer(p[2]), as.integer(p[3]))
      } else {
        ""
      }
    }, character(1)),
    x_i
  )
  
  x
}

df[] <- lapply(df, limpa)

# Colunas de data:
# 8  -> Data de Nascimento
# 44 -> Data início atividades
# 46 -> Data desligamento
cols_data <- c(8, 44, 46)
df[cols_data] <- lapply(df[cols_data], formatar_data)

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