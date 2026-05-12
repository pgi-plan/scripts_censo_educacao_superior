# scripts_censo_educacao_superior

Scripts em R para preparar dados da UFF para o **Censo da Educação Superior (INEP)**.

## Módulos

- **Docentes** — `COLETA_conversao_arquivo_pipe.R`, `COLETA_ordenamento_base_criticas.R`
- **Mediadores** — `COLETA_conversao_arquivo_pipe_mediadores_v2.R` (+ versões anteriores)
- **Alunos** — `COLETA_mascara_v3.R` (+ versões anteriores)

## Dependências

```r
install.packages(c("readxl", "dplyr", "stringr", "stringi", "writexl"))
```

## Uso

Caminhos de entrada/saída estão hardcoded no início de cada script. Ajuste antes de executar:

```bash
Rscript <script>.R
```