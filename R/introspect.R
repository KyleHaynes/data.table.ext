#' List the tables and views in a database
#'
#' Queries the portable `information_schema.tables` view, so this works
#' against both DuckDB and MS SQL Server connections. DuckDB's/Postgres's
#' internal `information_schema`/`pg_catalog` compatibility schemas are
#' excluded.
#'
#' @param conn A `DBI` connection, or a `"duckdt"` object (its `$conn` is
#'   used).
#'
#' @return A `data.table` with one row per table/view: `schema`, `name`,
#'   `type` (`"BASE TABLE"` or `"VIEW"`), and `catalog` -- the database the
#'   object belongs to, which tells two same-named tables in attached DuckDB
#'   databases apart (`NA` on SQL Server). This session's DuckDB temporary
#'   tables are left out: they are scratch space, not part of the database.
#' @examples
#' con <- dbdt_example()
#' dbdt_tables(con)
#' dbdt_disconnect(con)
#' @export
duckdt_tables <- function(conn) {
  conn <- duckdt_unwrap_conn(conn)
  if (duckdt_dialect(conn) == "mssql") {
    # The same objects as INFORMATION_SCHEMA.TABLES, less the ones SQL Server
    # ships itself (so that, like duckdt_schema(), this skips sysdiagrams).
    out <- tryCatch(duckdt_get_query(conn, "
      SELECT s.name AS table_schema, o.name AS table_name,
        CASE o.type WHEN 'V' THEN 'VIEW' ELSE 'BASE TABLE' END AS table_type
      FROM sys.objects o JOIN sys.schemas s ON s.schema_id = o.schema_id
      WHERE o.type IN ('U', 'V') AND o.is_ms_shipped = 0
      ORDER BY s.name, o.name
    "), error = function(e) NULL)
    if (is.data.frame(out)) {
      out <- data.table::setDT(out)
      data.table::setnames(out, c("schema", "name", "type"))
      out$catalog <- NA_character_
      return(out[])
    }
  }
  out <- data.table::setDT(duckdt_get_query(conn, paste0("
    SELECT table_schema, table_name, table_type, table_catalog
    FROM information_schema.tables
    WHERE table_schema NOT IN ('information_schema', 'pg_catalog')",
    duckdt_not_temp_filter(conn), "
    ORDER BY table_catalog, table_schema, table_name
  ")))
  # Rename in R: SCHEMA is a reserved word on SQL Server.
  # Rename by position: drivers may return uppercase catalogue field names.
  data.table::setnames(out, c("schema", "name", "type", "catalog"))
  out[]
}

# DuckDB's information_schema spans every attached database, this session's
# `temp` among them. A temporary table is scratch space -- dbdt_temp() makes
# them -- so it has no place in a diagram or a data model, and leaving it in
# was worse than noise: it shares the schema name `main` with the database's
# own tables, so a temporary table named after a real one gave two rows with
# the same identity. Their columns were then merged into one entity and
# dbdt_erd() failed outright with "factor level [2] is duplicated".
duckdt_not_temp_filter <- function(conn) {
  if (duckdt_dialect(conn) == "mssql") "" else " AND table_catalog <> 'temp'"
}

#' List the columns of a database's tables
#'
#' Queries the portable `information_schema.columns`/`table_constraints`
#' views (works against both DuckDB and MS SQL Server connections) for every
#' table's columns, their SQL data type, and whether each is part of a
#' primary key.
#'
#' @param conn A `DBI` connection, or a `"duckdt"` object (its `$conn` is
#'   used).
#' @param table Optionally, restrict to a single table name (matched against
#'   `table_name` in any schema). `NULL` (the default) returns every table.
#'
#' @return A `data.table` with one row per column: `schema`, `table`,
#'   `column`, `type`, `ordinal_position`, `primary_key` (logical), `key_pos`
#'   (its position in the primary key, in the order the key declares them, or
#'   `NA`) and `catalog` (as in [dbdt_tables()]).
#' @examples
#' con <- dbdt_example()
#' dbdt_schema(con, table = "orders")
#' dbdt_disconnect(con)
#' @export
duckdt_schema <- function(conn, table = NULL) {
  conn <- duckdt_unwrap_conn(conn)
  if (!is.null(table) && (!is.character(table) || length(table) != 1L || is.na(table))) {
    stop("`table` must be NULL or a single table name.", call. = FALSE)
  }
  if (duckdt_dialect(conn) == "mssql") {
    out <- duckdt_schema_mssql(conn, table)
    if (!is.null(out)) return(out)
  }
  table_filter <- if (is.null(table)) "" else paste0(
    " AND table_name = ", DBI::dbQuoteString(conn, table)
  )

  cols <- data.table::setDT(duckdt_get_query(conn, paste0("
    SELECT
      table_schema, table_name, column_name, data_type, ordinal_position, table_catalog
    FROM information_schema.columns
    WHERE table_schema NOT IN ('information_schema', 'pg_catalog')", table_filter,
    duckdt_not_temp_filter(conn), "
    ORDER BY table_catalog, table_schema, table_name, ordinal_position
  ")))
  data.table::setnames(cols,
    c("schema", "table", "column", "type", "ordinal_position", "catalog"))

  pks <- duckdt_primary_keys(conn, table)
  pos <- match(
    duckdt_row_key(cols$catalog, cols$schema, cols$table, cols$column),
    duckdt_row_key(pks$catalog, pks$schema, pks$table, pks$column)
  )
  cols$primary_key <- !is.na(pos)
  cols$key_pos <- pks$key_pos[pos]

  cols[]
}

# Every primary key's columns, in the order the key declares them.
#
# DuckDB's duckdb_constraints() gives one row per constraint with its columns
# already in key order. The portable information_schema route dropped
# key_column_usage.ordinal_position, and the model then numbered key columns
# by their position in the table instead -- so `PRIMARY KEY (b, a)` was
# reported, and drawn, as `a+b`. That is not only cosmetic: an inferred
# compound reference pairs its columns against the key in that order, so the
# join it generated matched the wrong pairs.
duckdt_primary_keys <- function(conn, table = NULL) {
  none <- data.frame(
    catalog = character(0), schema = character(0), table = character(0),
    column = character(0), key_pos = integer(0), stringsAsFactors = FALSE
  )
  if (duckdt_dialect(conn) != "mssql") {
    res <- tryCatch(
      duckdt_get_query(conn, paste0(
        "SELECT database_name, schema_name, table_name, constraint_column_names",
        " FROM duckdb_constraints() WHERE constraint_type = 'PRIMARY KEY'",
        if (!is.null(table)) paste0(" AND table_name = ", DBI::dbQuoteString(conn, table))
      )),
      error = function(e) NULL
    )
    if (is.data.frame(res)) return(duckdt_unnest_key_columns(res))
  }
  res <- tryCatch(
    duckdt_get_query(conn, paste0("
      SELECT tc.table_catalog, tc.table_schema, tc.table_name, kcu.column_name,
             kcu.ordinal_position
      FROM information_schema.table_constraints tc
      JOIN information_schema.key_column_usage kcu
        ON tc.constraint_name = kcu.constraint_name
       AND tc.table_schema = kcu.table_schema
       AND tc.table_catalog = kcu.table_catalog
       AND tc.table_name = kcu.table_name
      WHERE tc.constraint_type = 'PRIMARY KEY'",
      if (!is.null(table)) paste0(" AND tc.table_name = ", DBI::dbQuoteString(conn, table))
    )),
    error = function(e) NULL
  )
  if (!is.data.frame(res) || !nrow(res)) return(none)
  data.frame(
    catalog = as.character(res[[1]]), schema = as.character(res[[2]]),
    table = as.character(res[[3]]), column = as.character(res[[4]]),
    key_pos = as.integer(res[[5]]), stringsAsFactors = FALSE
  )
}

# duckdb_constraints() reports a constraint's columns as one list per row;
# spread them into a row each, numbered in key order.
duckdt_unnest_key_columns <- function(res) {
  if (!nrow(res)) {
    return(data.frame(
      catalog = character(0), schema = character(0), table = character(0),
      column = character(0), key_pos = integer(0), stringsAsFactors = FALSE
    ))
  }
  cols <- lapply(res[[4]], as.character)
  n <- lengths(cols)
  data.frame(
    catalog = rep(as.character(res[[1]]), n),
    schema = rep(as.character(res[[2]]), n),
    table = rep(as.character(res[[3]]), n),
    column = unlist(cols, use.names = FALSE),
    key_pos = unlist(lapply(n, seq_len), use.names = FALSE),
    stringsAsFactors = FALSE
  )
}

# SQL Server's INFORMATION_SCHEMA.COLUMNS evaluates OBJECT_DEFINITION() and
# COLUMNPROPERTY() for every column, and KEY_COLUMN_USAGE is slower still, so
# on a database with thousands of tables the portable queries above take a
# long time to say what sys.columns says in one join. The type is reported
# the way INFORMATION_SCHEMA does: the base system type, or the user type's
# own name for a CLR type. NULL (so the portable queries run instead) if the
# catalogue views can't be read.
duckdt_schema_mssql <- function(conn, table = NULL) {
  res <- tryCatch(duckdt_get_query(conn, paste0("
    SELECT
      s.name AS table_schema, o.name AS table_name, c.name AS column_name,
      ISNULL(TYPE_NAME(c.system_type_id), TYPE_NAME(c.user_type_id)) AS data_type,
      c.column_id AS ordinal_position,
      CASE WHEN pk.key_ordinal IS NULL THEN 0 ELSE 1 END AS primary_key,
      pk.key_ordinal AS key_pos
    FROM sys.columns c
    JOIN sys.objects o ON o.object_id = c.object_id
    JOIN sys.schemas s ON s.schema_id = o.schema_id
    LEFT JOIN (
      SELECT ic.object_id, ic.column_id, ic.key_ordinal
      FROM sys.indexes i
      JOIN sys.index_columns ic ON ic.object_id = i.object_id AND ic.index_id = i.index_id
      WHERE i.is_primary_key = 1 AND ic.key_ordinal > 0
    ) pk ON pk.object_id = c.object_id AND pk.column_id = c.column_id
    WHERE o.type IN ('U', 'V') AND o.is_ms_shipped = 0",
    if (!is.null(table)) paste0(" AND o.name = ", DBI::dbQuoteString(conn, table)), "
    ORDER BY s.name, o.name, c.column_id
  ")), error = function(e) NULL)
  if (!is.data.frame(res)) return(NULL)
  out <- data.table::setDT(res)
  data.table::setnames(out,
    c("schema", "table", "column", "type", "ordinal_position", "primary_key", "key_pos"))
  data.table::set(out, j = "primary_key", value = as.logical(out$primary_key))
  data.table::set(out, j = "key_pos", value = as.integer(out$key_pos))
  data.table::set(out, j = "catalog", value = NA_character_)
  out[]
}

#' List foreign-key relationships between tables in a database
#'
#' Queries `information_schema` on DuckDB and `sys.foreign_key_columns`
#' on MS SQL Server, pairing each referencing column with its target.
#' Only relationships the database actually declares as
#' constraints are returned — this does not guess relationships from
#' column-naming conventions. If the connected database/version doesn't
#' expose these views, returns a zero-row `data.table` rather than erroring.
#'
#' @param conn A `DBI` connection, or a `"duckdt"` object (its `$conn` is
#'   used).
#'
#' @return A `data.table` with one row per foreign-key column: `fk_schema`,
#'   `fk_table`, `fk_column` (the referencing side), `pk_schema`, `pk_table`,
#'   `pk_column` (the referenced side), `fk_catalog`/`pk_catalog` (as in
#'   [dbdt_tables()]), and `constraint` -- an identifier for the constraint
#'   the row belongs to, so the columns of a compound key can be told from
#'   those of another key on the same pair of tables.
#' @examples
#' con <- dbdt_example()
#' dbdt_relationships(con)
#' dbdt_disconnect(con)
#' @export
duckdt_relationships <- function(conn) {
  conn <- duckdt_unwrap_conn(conn)
  if (duckdt_dialect(conn) != "mssql") {
    out <- duckdt_relationships_duckdb(conn)
    if (!is.null(out)) return(out)
  }
  sql <- if (duckdt_dialect(conn) == "mssql") {
    # SQL Server's information_schema omits the referenced-column position.
    # Its catalog records exact column pairs, including compound keys.
    "
      SELECT
        fs.name AS fk_schema, ft.name AS fk_table, fc.name AS fk_column,
        ps.name AS pk_schema, pt.name AS pk_table, pc.name AS pk_column
      FROM sys.foreign_key_columns fkc
      JOIN sys.tables ft ON ft.object_id = fkc.parent_object_id
      JOIN sys.schemas fs ON fs.schema_id = ft.schema_id
      JOIN sys.columns fc ON fc.object_id = fkc.parent_object_id
                         AND fc.column_id = fkc.parent_column_id
      JOIN sys.tables pt ON pt.object_id = fkc.referenced_object_id
      JOIN sys.schemas ps ON ps.schema_id = pt.schema_id
      JOIN sys.columns pc ON pc.object_id = fkc.referenced_object_id
                         AND pc.column_id = fkc.referenced_column_id
      ORDER BY fs.name, ft.name, fkc.constraint_object_id, fkc.constraint_column_id
    "
  } else {
    "
      SELECT
        kcu1.table_schema AS fk_schema, kcu1.table_name AS fk_table, kcu1.column_name AS fk_column,
        kcu2.table_schema AS pk_schema, kcu2.table_name AS pk_table, kcu2.column_name AS pk_column
      FROM information_schema.referential_constraints rc
      JOIN information_schema.key_column_usage kcu1
        ON rc.constraint_name = kcu1.constraint_name
       AND rc.constraint_schema = kcu1.table_schema
       AND rc.constraint_catalog = kcu1.constraint_catalog
      JOIN information_schema.key_column_usage kcu2
        ON rc.unique_constraint_name = kcu2.constraint_name
       AND rc.unique_constraint_schema = kcu2.table_schema
       AND rc.unique_constraint_catalog = kcu2.constraint_catalog
       AND kcu1.position_in_unique_constraint = kcu2.ordinal_position
      ORDER BY kcu1.table_schema, kcu1.table_name, rc.constraint_name, kcu1.ordinal_position
    "
  }
  fks <- tryCatch(
    duckdt_get_query(conn, sql),
    error = function(e) data.frame(
      fk_schema = character(), fk_table = character(), fk_column = character(),
      pk_schema = character(), pk_table = character(), pk_column = character()
    )
  )
  fks <- data.table::setDT(fks)
  if (!"constraint" %in% names(fks)) {
    # No constraint identity from this route: one per table pair, which is
    # what the caller assumed before.
    fks$constraint <- if (nrow(fks)) {
      duckdt_row_key(fks$fk_schema, fks$fk_table, fks$pk_schema, fks$pk_table)
    } else {
      character(0)
    }
  }
  if (!"fk_catalog" %in% names(fks)) fks$fk_catalog <- NA_character_
  if (!"pk_catalog" %in% names(fks)) fks$pk_catalog <- NA_character_
  fks[]
}

# Foreign keys from DuckDB's own catalogue: one row per constraint, with the
# referencing and referenced columns already paired and in key order.
#
# The information_schema route below needs a three-way join to recover the
# pairing, carries no constraint identity, and loses the referenced side's
# order. Without the identity the model had to guess which columns belonged
# to which key from how they sat next to each other, so two compound foreign
# keys between the same pair of tables with interleaved columns were
# regrouped into one wrong key -- and dbdt_dm_query() then joined a child's
# two different columns to the same parent column. NULL if the catalogue
# can't be read, so the portable query still runs.
duckdt_relationships_duckdb <- function(conn) {
  res <- tryCatch(
    duckdt_get_query(conn, paste0(
      "SELECT database_name, schema_name, table_name, constraint_column_names,",
      " referenced_table, referenced_column_names, constraint_index",
      " FROM duckdb_constraints() WHERE constraint_type = 'FOREIGN KEY'",
      " AND database_name <> 'temp'",
      " ORDER BY database_name, schema_name, table_name, constraint_index"
    )),
    error = function(e) NULL
  )
  if (!is.data.frame(res)) return(NULL)
  empty <- data.table::data.table(
    fk_schema = character(0), fk_table = character(0), fk_column = character(0),
    pk_schema = character(0), pk_table = character(0), pk_column = character(0),
    fk_catalog = character(0), pk_catalog = character(0), constraint = character(0)
  )
  if (!nrow(res)) return(empty[])
  fk_cols <- lapply(res[[4]], as.character)
  pk_cols <- lapply(res[[6]], as.character)
  n <- lengths(fk_cols)
  # A key whose two sides disagree on width can't be paired up; the portable
  # query would have dropped it too.
  usable <- n > 0 & n == lengths(pk_cols)
  if (!any(usable)) return(empty[])
  i <- rep(which(usable), n[usable])
  out <- data.table::data.table(
    fk_schema = as.character(res[[2]])[i],
    fk_table = as.character(res[[3]])[i],
    fk_column = unlist(fk_cols[usable], use.names = FALSE),
    # DuckDB records a foreign key's target within the same schema and
    # database as the referencing table.
    pk_schema = as.character(res[[2]])[i],
    pk_table = as.character(res[[5]])[i],
    pk_column = unlist(pk_cols[usable], use.names = FALSE),
    fk_catalog = as.character(res[[1]])[i],
    pk_catalog = as.character(res[[1]])[i],
    constraint = duckdt_row_key(
      as.character(res[[1]])[i], as.character(res[[2]])[i],
      as.character(res[[3]])[i], as.character(res[[7]])[i]
    )
  )
  out[]
}

duckdt_unwrap_conn <- function(conn) if (inherits(conn, "duckdt")) conn$conn else conn

duckdt_row_key <- function(...) do.call(paste, c(list(...), sep = ""))
