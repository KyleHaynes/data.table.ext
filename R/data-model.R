#' Build a data model from a database, or from data frames
#'
#' A "data model" is a portable description of a set of tables, their
#' columns, and the references between them -- the same idea (and largely the
#' same shape) as the object used by the
#' [datamodelr](https://github.com/bergant/datamodelr) package, which this is
#' a port of. It is the thing [dbdt_erd()], [dbdt_dm_mermaid()],
#' [dbdt_dm_dot()] and [dbdt_explorer()] all draw.
#'
#' Reverse-engineering a live connection uses [dbdt_tables()],
#' [dbdt_schema()] and [dbdt_relationships()], so it works against both
#' DuckDB and MS SQL Server. Only foreign keys the database actually declares
#' as constraints are picked up; DuckDB databases built from CSV/Parquet
#' loads usually declare none, so see [dbdt_dm_infer_references()] (or
#' `infer_references = TRUE`) to guess them from column names, and
#' [dbdt_dm_add_references()] to state them by hand.
#'
#' @param x A `DBI` connection, a `"duckdt"` object, a named list of data
#'   frames, or a column-info `data.frame` (with at least `table` and
#'   `column` columns, optionally `type`, `key`, `ref`, `ref_col`).
#' @param tables Optionally, a character vector restricting the model to
#'   these tables. Matched against the bare table name or `"schema.name"`.
#' @param infer_references Also guess references from column naming
#'   conventions, via [dbdt_dm_infer_references()]. Default `FALSE`.
#' @param row_counts Record each table's row count on the model. Default
#'   `FALSE`. On DuckDB this runs a `SELECT count(*)` per table and view; a
#'   failure on any single one records `NA` rather than failing the whole
#'   call. On SQL Server every table's count comes from partition metadata in
#'   one query, and views, whose count would mean running each view's query
#'   on the server, are left `NA`.
#' @param ... Passed on to methods.
#'
#' @return An object of class `"duckdt_data_model"`: a list of three
#'   `data.table`s.
#'   \describe{
#'     \item{`tables`}{One row per table: `table` (the identity used
#'       everywhere else -- the bare name, or `"schema.name"` if that name
#'       occurs in more than one schema), `schema`, `name`, `type`,
#'       `n_rows`, `segment` (cluster to draw it in) and `display` (colour
#'       palette to draw it with).}
#'     \item{`columns`}{One row per column: `table`, `column`, `type`,
#'       `key` (0 = not a key, otherwise its position in the primary key),
#'       `ref` (referenced table, or `NA`), `ref_col` (referenced column).}
#'     \item{`references`}{One row per referencing column: `table`,
#'       `column`, `ref`, `ref_col`, `ref_id` (rows sharing an id form one
#'       compound reference) and `ref_col_num`.}
#'   }
#' @seealso [dbdt_erd()] to explore one in the browser,
#'   [dbdt_explorer()] for the Shiny version.
#' @examples
#' con <- dbdt_connect(quiet = TRUE)
#' DBI::dbExecute(con, "CREATE TABLE customers (id INTEGER PRIMARY KEY, name VARCHAR)")
#' DBI::dbExecute(con, "CREATE TABLE orders (
#'   id INTEGER PRIMARY KEY, customer_id INTEGER REFERENCES customers(id), total DOUBLE)")
#'
#' dm <- dbdt_data_model(con)
#' dm
#' dm$references
#' DBI::dbDisconnect(con, shutdown = TRUE)
#' @export
duckdt_data_model <- function(x, ...) UseMethod("duckdt_data_model")

#' @rdname duckdt_data_model
#' @export
duckdt_data_model.duckdt <- function(x, ...) duckdt_data_model(x$conn, ...)

#' @rdname duckdt_data_model
#' @export
duckdt_data_model.default <- function(x, tables = NULL, infer_references = FALSE,
                                      row_counts = FALSE, ...) {
  conn <- duckdt_unwrap_conn(x)
  if (!duckdt_is_connection(conn)) {
    stop(
      "duckdt: don't know how to build a data model from an object of class ",
      paste(class(x), collapse = "/"),
      ". Pass a DBI connection, a duckdt handle, or a named list of data frames.",
      call. = FALSE
    )
  }

  tbl <- as.data.frame(duckdt_tables(conn), stringsAsFactors = FALSE)
  if (nrow(tbl) == 0) {
    stop("duckdt: no tables/views found on this connection.", call. = FALSE)
  }
  if (is.null(tbl$catalog)) tbl$catalog <- NA_character_
  tbl$table <- duckdt_dm_table_ids(tbl$schema, tbl$name, catalog = tbl$catalog)

  if (!is.null(tables)) {
    keep <- tbl$table %in% tables | tbl$name %in% tables |
      paste0(tbl$schema, ".", tbl$name) %in% tables
    if (!any(keep)) {
      stop("duckdt: none of `tables` were found on this connection.", call. = FALSE)
    }
    tbl <- tbl[keep, , drop = FALSE]
  }

  tbl$n_rows <- NA_real_
  if (isTRUE(row_counts) && duckdt_dialect(conn) == "mssql") {
    # SQL Server keeps every table's row count in its partition metadata:
    # one catalogue query instead of a full count(*) of each table. Views
    # have none and stay NA: counting one runs its query on the server,
    # which for a view over a large table can take minutes, once per view.
    tbl$n_rows <- duckdt_mssql_row_counts(conn, tbl)
  } else if (isTRUE(row_counts)) {
    for (i in seq_len(nrow(tbl))) {
      qname <- paste0(
        DBI::dbQuoteIdentifier(conn, tbl$schema[i]), ".",
        DBI::dbQuoteIdentifier(conn, tbl$name[i])
      )
      tbl$n_rows[i] <- tryCatch(
        as.numeric(duckdt_get_query(conn, paste0("SELECT count(*) AS n FROM ", qname))$n[1]),
        error = function(e) NA_real_
      )
    }
  }

  cols <- as.data.frame(duckdt_schema(conn), stringsAsFactors = FALSE)
  if (is.null(cols$catalog)) cols$catalog <- NA_character_
  cols$table_id <- duckdt_dm_table_ids(cols$schema, cols$table, ids = tbl,
    catalog = cols$catalog)
  cols <- cols[!is.na(cols$table_id) & cols$table_id %in% tbl$table, , drop = FALSE]
  cols <- cols[order(match(cols$table_id, tbl$table), cols$ordinal_position), , drop = FALSE]

  columns <- data.frame(
    table = cols$table_id,
    column = cols$column,
    type = cols$type,
    key = 0L,
    ref = NA_character_,
    ref_col = NA_character_,
    ref_group = NA_character_,
    stringsAsFactors = FALSE
  )
  # Each primary key column's position in its key, as the key declares it --
  # see duckdt_primary_keys(). Numbering them by their position in the table
  # instead reported `PRIMARY KEY (b, a)` as `a+b`, and an inferred compound
  # reference then paired its columns against that wrong order.
  pk <- which(cols$primary_key)
  if (length(pk)) {
    pos <- cols$key_pos[pk]
    # A catalogue that doesn't report the position: fall back to table order,
    # which is what this did before.
    if (is.null(pos) || anyNA(pos)) pos <- stats::ave(pk, columns$table[pk], FUN = seq_along)
    columns$key[pk] <- as.integer(pos)
  }

  fks <- as.data.frame(duckdt_relationships(conn), stringsAsFactors = FALSE)
  if (nrow(fks) > 0) {
    if (is.null(fks$fk_catalog)) fks$fk_catalog <- NA_character_
    if (is.null(fks$pk_catalog)) fks$pk_catalog <- NA_character_
    fk_id <- duckdt_dm_table_ids(fks$fk_schema, fks$fk_table, ids = tbl,
      catalog = fks$fk_catalog)
    pk_id <- duckdt_dm_table_ids(fks$pk_schema, fks$pk_table, ids = tbl,
      catalog = fks$pk_catalog)
    known <- !is.na(fk_id) & !is.na(pk_id) & fk_id %in% tbl$table & pk_id %in% tbl$table
    row <- match(
      duckdt_row_key(fk_id[known], fks$fk_column[known]),
      duckdt_row_key(columns$table, columns$column)
    )
    hit <- !is.na(row)
    columns$ref[row[hit]] <- pk_id[known][hit]
    columns$ref_col[row[hit]] <- fks$pk_column[known][hit]
    # Which constraint each column came from, so the columns of one compound
    # key are grouped by what the database says rather than by how they
    # happen to sit next to each other.
    if (!is.null(fks$constraint)) {
      columns$ref_group[row[hit]] <- as.character(fks$constraint)[known][hit]
    }
  }

  dm <- duckdt_dm_new(
    tables = data.frame(
      table = tbl$table, schema = tbl$schema, name = tbl$name, type = tbl$type,
      n_rows = tbl$n_rows, segment = NA_character_, display = NA_character_,
      catalog = tbl$catalog,
      stringsAsFactors = FALSE
    ),
    columns = columns
  )
  if (isTRUE(infer_references)) dm <- duckdt_dm_infer_references(dm)
  dm
}

#' @rdname duckdt_data_model
#' @export
duckdt_data_model.list <- function(x, ...) {
  if (!length(x)) stop("duckdt: empty list -- nothing to model.", call. = FALSE)
  if (!all(vapply(x, is.data.frame, logical(1)))) {
    stop("duckdt: every element of the list must be a data frame.", call. = FALSE)
  }
  if (is.null(names(x)) || any(!nzchar(names(x)))) {
    stop(
      "duckdt: the list of data frames must be named -- names become table names.",
      call. = FALSE
    )
  }
  columns <- do.call(rbind, lapply(names(x), function(nm) {
    df <- x[[nm]]
    data.frame(
      table = nm,
      column = names(df),
      type = vapply(df, function(col) paste(class(col), collapse = ", "), character(1)),
      stringsAsFactors = FALSE
    )
  }))
  rownames(columns) <- NULL
  duckdt_data_model(columns, ...)
}

#' @rdname duckdt_data_model
#' @export
duckdt_data_model.data.frame <- function(x, ...) {
  if (!all(c("table", "column") %in% names(x))) {
    stop(
      "duckdt: a column-info data frame needs at least `table` and `column` columns. ",
      "To model a set of data frames instead, pass them as a named list.",
      call. = FALSE
    )
  }
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  if (is.null(x$type)) x$type <- NA_character_
  if (is.null(x$key)) x$key <- 0L
  if (is.null(x$ref)) x$ref <- NA_character_
  if (is.null(x$ref_col)) x$ref_col <- NA_character_
  if (is.logical(x$key)) x$key <- as.integer(x$key)
  x$key[is.na(x$key)] <- 0L

  tabs <- unique(x$table)
  duckdt_dm_new(
    tables = data.frame(
      table = tabs, schema = NA_character_, name = tabs, type = "BASE TABLE",
      n_rows = NA_real_, segment = NA_character_, display = NA_character_,
      stringsAsFactors = FALSE
    ),
    columns = x[, c("table", "column", "type", "key", "ref", "ref_col")]
  )
}

#' Is this a duckdt data model?
#'
#' @param x Object to test.
#' @return `TRUE` or `FALSE`.
#' @examples
#' dm <- dbdt_data_model(list(customers = data.frame(customer_id = 1L, name = "a")))
#' is_dbdt_data_model(dm)
#' is_dbdt_data_model(dm$tables)
#' @export
is_duckdt_data_model <- function(x) inherits(x, "duckdt_data_model")

#' @export
print.duckdt_data_model <- function(x, n = 10L, ...) {
  cat(sprintf(
    "<duckdt data model> %d tables, %d columns, %d references\n",
    nrow(x$tables), nrow(x$columns),
    if (is.null(x$references)) 0L else length(unique(x$references$ref_id))
  ))
  tabs <- utils::head(as.data.frame(x$tables), n)
  cols <- as.data.frame(x$columns)
  for (i in seq_len(nrow(tabs))) {
    tab_cols <- cols[cols$table == tabs$table[i], , drop = FALSE]
    keys <- tab_cols$column[tab_cols$key > 0]
    n_ref <- sum(!is.na(tab_cols$ref))
    cat(sprintf(
      "  %-28s %3d cols%s%s%s\n",
      tabs$table[i], nrow(tab_cols),
      if (length(keys)) paste0(", PK: ", paste(keys, collapse = "+")) else "",
      if (n_ref) sprintf(", %d FK", n_ref) else "",
      if (is.na(tabs$n_rows[i])) "" else sprintf(", %s rows", format(tabs$n_rows[i], big.mark = ","))
    ))
  }
  if (nrow(x$tables) > n) cat(sprintf("  ... and %d more\n", nrow(x$tables) - n))
  invisible(x)
}

# ---- internals -------------------------------------------------------------

# Row counts of `tbl`'s tables (columns `schema`, `name`) from SQL Server's
# partition metadata, in one query; NA where there is none (views) or the
# catalogue can't be read.
duckdt_mssql_row_counts <- function(conn, tbl) {
  res <- tryCatch(duckdt_get_query(conn, "
    SELECT s.name AS table_schema, o.name AS table_name, SUM(p.rows) AS n
    FROM sys.objects o
    JOIN sys.schemas s ON s.schema_id = o.schema_id
    JOIN sys.partitions p ON p.object_id = o.object_id AND p.index_id IN (0, 1)
    WHERE o.type = 'U'
    GROUP BY s.name, o.name
  "), error = function(e) NULL)
  if (!is.data.frame(res) || !nrow(res)) return(rep(NA_real_, nrow(tbl)))
  as.numeric(res[[3]])[match(
    duckdt_row_key(tbl$schema, tbl$name),
    duckdt_row_key(res[[1]], res[[2]])
  )]
}

# A table's identity in the model: its bare name, escalating to
# "schema.name" and then "catalog.schema.name" only as far as it takes to be
# unambiguous. `ids` re-uses the mapping already computed for a model's
# `tables`, so columns and foreign keys agree with it.
#
# The catalogue has to be part of this. Without it, two tables that shared a
# schema and a name -- one in each of two attached DuckDB databases -- got the
# same identity, so their columns were merged into a single entity and
# dbdt_erd() failed with "factor level [2] is duplicated".
duckdt_dm_table_ids <- function(schema, name, ids = NULL, catalog = NULL) {
  if (is.null(catalog)) catalog <- rep(NA_character_, length(name))
  if (!is.null(ids)) {
    id_catalog <- if (is.null(ids$catalog)) rep(NA_character_, length(ids$name)) else ids$catalog
    lookup <- stats::setNames(
      ids$table, duckdt_row_key(id_catalog, ids$schema, ids$name)
    )
    return(unname(lookup[duckdt_row_key(catalog, schema, name)]))
  }
  out <- name
  dup <- duplicated(out) | duplicated(out, fromLast = TRUE)
  qualified <- ifelse(!is.na(schema), paste0(schema, ".", name), name)
  out[dup] <- qualified[dup]
  dup <- duplicated(out) | duplicated(out, fromLast = TRUE)
  out[dup] <- ifelse(
    !is.na(catalog[dup]), paste0(catalog[dup], ".", qualified[dup]), qualified[dup]
  )
  # Nothing downstream can cope with two tables under one identity, so make
  # certain of it even when the catalogue reports the same object twice.
  make.unique(out, sep = "#")
}

duckdt_dm_new <- function(tables, columns) {
  columns$key[is.na(columns$key)] <- 0L
  # Optional columns, so a model built from data frames or edited by hand has
  # the same shape as one read from a database.
  if (is.null(tables$catalog)) tables$catalog <- NA_character_
  if (is.null(columns$ref_group)) columns$ref_group <- NA_character_
  structure(
    list(
      tables = data.table::setDT(as.data.frame(tables))[],
      columns = data.table::setDT(as.data.frame(columns))[],
      references = duckdt_dm_build_references(columns)
    ),
    class = "duckdt_data_model"
  )
}

# Rebuild $references from $columns' ref/ref_col -- called after any edit.
duckdt_dm_build_references <- function(columns) {
  empty <- data.frame(
    table = character(), column = character(), ref = character(),
    ref_col = character(), ref_id = integer(), ref_col_num = integer(),
    stringsAsFactors = FALSE
  )
  columns <- as.data.frame(columns, stringsAsFactors = FALSE)
  has_ref <- !is.na(columns$ref) & nzchar(columns$ref)
  if (!any(has_ref)) return(data.table::setDT(empty)[])

  keep <- intersect(c("table", "column", "ref", "ref_col", "ref_group"), names(columns))
  refs <- columns[has_ref, keep, drop = FALSE]
  rownames(refs) <- NULL
  if (is.null(refs$ref_group)) refs$ref_group <- NA_character_

  # Primary key columns of every table, in key order -- used both to group
  # compound references and to fill in an omitted `ref_col`.
  keyed <- columns[columns$key > 0, , drop = FALSE]
  keyed <- keyed[order(keyed$key), , drop = FALSE]
  key_cols <- split(keyed$column, keyed$table)

  refs$ref_id <- NA_integer_
  refs$ref_col_num <- NA_integer_
  known <- !is.na(refs$ref_group)
  if (any(known)) {
    # The database said which constraint each column belongs to, so use that.
    g <- refs$ref_group[known]
    refs$ref_id[known] <- match(g, unique(g))
    refs$ref_col_num[known] <- stats::ave(seq_len(sum(known)), g, FUN = seq_along)
  }
  # Otherwise (a reference added by hand, or a catalogue that doesn't report
  # constraints) fall back to chunking: consecutive columns of one table
  # pointing at the same table make one reference, as wide as that table's
  # primary key (datamodelr's rule -- two single-column FKs to the same table
  # stay two references).
  if (any(!known)) {
    id <- if (any(known)) max(refs$ref_id, na.rm = TRUE) else 0L
    rows <- which(!known)
    pos <- 1L
    while (pos <= length(rows)) {
      i <- rows[pos]
      width <- max(1L, length(key_cols[[refs$ref[i]]]))
      run <- i
      while (length(run) < width) {
        nxt <- rows[pos + length(run)]
        if (is.na(nxt) || nxt != run[length(run)] + 1L) break
        if (refs$table[nxt] != refs$table[i] || refs$ref[nxt] != refs$ref[i]) break
        run <- c(run, nxt)
      }
      id <- id + 1L
      refs$ref_id[run] <- id
      refs$ref_col_num[run] <- seq_along(run)
      pos <- pos + length(run)
    }
  }

  no_col <- is.na(refs$ref_col)
  if (any(no_col)) {
    refs$ref_col[no_col] <- vapply(which(no_col), function(k) {
      target <- key_cols[[refs$ref[k]]]
      if (length(target) >= refs$ref_col_num[k]) target[refs$ref_col_num[k]] else NA_character_
    }, character(1))
  }

  data.table::setDT(refs)[]
}

duckdt_dm_check <- function(dm) {
  if (!is_duckdt_data_model(dm)) {
    stop("duckdt: expected a data model object from duckdt_data_model().", call. = FALSE)
  }
  invisible(dm)
}

# DBI connections are S4, so they don't inherit from anything in S3 terms.
duckdt_is_connection <- function(x) methods::is(x, "DBIConnection")
