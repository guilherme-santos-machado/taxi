# Pipeline: data/raw (parquet) -> data/taxi.duckdb
#
# Roda todos os .sql de cada camada, em ordem alfabética dentro da camada:
#   1. sql/staging       views sobre os parquets, nomes e tipos padronizados
#   2. sql/intermediate  yellow + green unidos, zonas, regras de qualidade
#   3. sql/marts         tabelas agregadas para as análises
#
# Uso: source("run_pipeline.R")   ou   Rscript run_pipeline.R
# Feche conexões de escrita abertas no RStudio antes: o DuckDB só aceita
# uma sessão gravando no arquivo por vez.

source(here::here("R/db.R"))

camadas <- c("staging", "intermediate", "marts")

con <- db_connect()
on.exit(db_disconnect(con), add = TRUE)

inicio <- Sys.time()
for (camada in camadas) {
  arquivos <- sort(list.files(here::here("sql", camada), pattern = "\\.sql$"))
  if (!length(arquivos)) next
  message("\n== ", camada)
  for (arquivo in arquivos) run_sql(con, file.path(camada, arquivo))
}

message(sprintf("\nPipeline concluído em %.1fs -> %s",
                as.numeric(difftime(Sys.time(), inicio, units = "secs")), db_path()))
