# Conexão com o DuckDB e execução dos arquivos SQL do projeto.
#
# Uso:
#   source(here::here("R/db.R"))
#   con <- db_connect()
#   run_sql(con, "staging/stg_yellow.sql")
#   db_table(con, "stg_yellow") |> count(service)
#   db_disconnect(con)
#
# Os arquivos .sql usam marcadores no lugar de caminhos fixos:
#   {raw_dir}        -> data/raw
#   {reference_dir}  -> reference
# Ex.: SELECT * FROM read_parquet('{raw_dir}/yellow/*.parquet')


# Caminho do banco gerado pelo pipeline (fora do git).
db_path <- function() {
  here::here("data", "taxi.duckdb")
}


# Valores que substituem os marcadores {nome} nos arquivos .sql.
sql_params <- function() {
  list(
    raw_dir       = here::here("data", "raw"),
    reference_dir = here::here("reference")
  )
}


# Abre a conexão com data/taxi.duckdb (cria o arquivo se não existir).
# read_only = TRUE permite várias sessões lendo ao mesmo tempo; só uma
# sessão pode escrever no arquivo por vez.
db_connect <- function(read_only = FALSE) {
  if (!read_only) {
    dir.create(dirname(db_path()), showWarnings = FALSE, recursive = TRUE)
  } else if (!file.exists(db_path())) {
    stop("Banco não encontrado em ", db_path(), ". Rode run_pipeline.R primeiro.",
         call. = FALSE)
  }

  DBI::dbConnect(
    duckdb::duckdb(
      dbdir       = db_path(),
      read_only   = read_only,
      shared_home = TRUE   # guarda extensões em ~/.duckdb em vez de baixar a cada sessão
    )
  )
}


# Fecha a conexão e libera o arquivo do banco.
db_disconnect <- function(con) {
  DBI::dbDisconnect(con, shutdown = TRUE)
}


# Substitui os marcadores {nome} no texto SQL.
# Dá erro se sobrar algum marcador sem valor, em vez de mandar SQL quebrado ao DuckDB.
render_sql <- function(sql, params = sql_params()) {
  for (nome in names(params)) {
    sql <- gsub(paste0("{", nome, "}"), params[[nome]], sql, fixed = TRUE)
  }

  sobra <- regmatches(sql, gregexpr("\\{[a-z_]+\\}", sql))[[1]]
  if (length(sobra)) {
    stop("Marcador sem valor no SQL: ", paste(unique(sobra), collapse = ", "),
         call. = FALSE)
  }
  sql
}


# Executa um arquivo .sql (pode ter vários comandos separados por ;).
# `arquivo` é relativo à pasta sql/ (ex.: "staging/stg_yellow.sql");
# um caminho que já existe é usado como está.
run_sql <- function(con, arquivo, params = sql_params()) {
  caminho <- if (file.exists(arquivo)) arquivo else here::here("sql", arquivo)
  if (!file.exists(caminho)) {
    stop("Arquivo SQL não encontrado: ", caminho, call. = FALSE)
  }

  sql <- render_sql(paste(readLines(caminho, encoding = "UTF-8", warn = FALSE),
                          collapse = "\n"), params)

  inicio <- Sys.time()
  DBI::dbExecute(con, sql)
  segundos <- round(as.numeric(difftime(Sys.time(), inicio, units = "secs")), 1)
  message(sprintf("ok  %-45s %6.1fs", basename(caminho), segundos))

  invisible(segundos)
}


# Tabela ou view do banco como objeto dplyr "preguiçoso": filtros e
# agregações rodam no DuckDB; use collect() só no resultado final.
db_table <- function(con, nome) {
  dplyr::tbl(con, nome)
}
