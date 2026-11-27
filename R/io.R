#' Open a CSV file as a duckdt view
#'
#' Creates a lazy DuckDB view over the file using `read_csv_auto` — the file
#' is not read into R; querying is pushed down and executed out-of-core in
#' DuckDB, `fread`-style ergonomics included. This is inherently DuckDB-only
#' (there's no MS SQL Server equivalent of `read_csv_auto`); the resulting
#' `"duckdt"` handle can still be pointed at from a DuckDB connection only.
#'
#' The view is a `TEMP` view: it belongs to the connection and disappears
#' with it, so opening a file against a persistent `.duckdb` database doesn't
#' leave a view behind in it pointing at a path that may be gone by the next
#' session. That also means this works on a `read_only = TRUE` connection.
#'
#' @param path Path to one or more CSV files. A glob (`"data/*.csv"`) is
#'   expanded by DuckDB.
#' @param conn A `DBI` connection to DuckDB; a new in-memory one is created
#'   if `NULL`.
#' @param name View name to use inside DuckDB. Defaults to a name derived
#'   from `path`.
#' @param overwrite Replace an existing view of the same `name`. Default
#'   `FALSE`, which errors instead -- two files opened under one name would
#'   otherwise leave the first handle reading the second file's rows.
#' @param ... Reader options, passed to `read_csv_auto`/`read_parquet` as
#'   named arguments. `TRUE`/`FALSE` become `true`/`false`, a named character
#'   vector becomes a struct (for `types` and `columns`), and anything else
#'   is sent as a literal. Use these when the defaults don't fit the file:
#'   `all_varchar = TRUE` or `types = c(id = "VARCHAR")` for a column the
#'   sniffer gets wrong, `sample_size = -1` to make it read everything,
#'   `delim = "|"`, `header = FALSE`, `filename = TRUE` to see which file a
#'   row came from. `union_by_name` defaults to `TRUE` when `path` names more
#'   than one file, so columns line up by name rather than by position.
#'
#' @return A `"duckdt"` object (a view, i.e. not writable via `:=`).
#' @examples
#' tmp <- tempfile(fileext = ".csv")
#' data.table::fwrite(datasets::iris, tmp)
#' v <- dbdt_csv(tmp)
#' v[, .N, by = Species]
#'
#' # A column the sniffer would read as a number, kept as text:
#' v2 <- dbdt_csv(tmp, name = "iris_text", all_varchar = TRUE)
#' head(v2, 2)
#' @export
duckdt_csv <- function(path, conn = NULL, name = NULL, overwrite = FALSE, ...) {
  duckdt_from_reader(path, conn, name, reader = "read_csv_auto",
    overwrite = overwrite, opts = list(...))
}

#' Open Parquet file(s) as a duckdt view
#'
#' @inheritParams duckdt_csv
#' @return A `"duckdt"` object (a view, i.e. not writable via `:=`).
#' @examples
#' con <- dbdt_connect(quiet = TRUE)
#' DBI::dbExecute(con, "CREATE TABLE t AS SELECT * FROM (VALUES (1, 10.0), (2, 20.0)) AS t(id, x)")
#' tmp <- tempfile(fileext = ".parquet")
#' DBI::dbExecute(con, sprintf("COPY t TO '%s' (FORMAT PARQUET)", tmp))
#' p <- dbdt_parquet(tmp, conn = con)
#' p[, .N]
#' dbdt_disconnect(con)
#' @export
duckdt_parquet <- function(path, conn = NULL, name = NULL, overwrite = FALSE, ...) {
  duckdt_from_reader(path, conn, name, reader = "read_parquet",
    overwrite = overwrite, opts = list(...))
}

duckdt_from_reader <- function(path, conn, name, reader, overwrite = FALSE,
                               opts = list()) {
  if (!is.character(path) || !length(path) || anyNA(path) || !all(nzchar(path))) {
    stop("duckdt: `path` must be one or more file paths.", call. = FALSE)
  }
  if (is.null(conn)) {
    conn <- DBI::dbConnect(duckdb::duckdb())
    # Ours until the handle over it is returned: close it if setup fails.
    owned <- TRUE
    on.exit(if (owned) try(DBI::dbDisconnect(conn, shutdown = TRUE), silent = TRUE), add = TRUE)
    duckdt_hint_erd()
  }
  if (is.null(name)) name <- duckdt_reader_name(path)
  if (!overwrite && duckdt_object_exists(conn, name, duckdt_dialect(conn))) {
    stop(sprintf(paste0(
      "duckdt: '%s' already exists on this connection. Pass `overwrite = TRUE` to ",
      "replace it, or give another `name`."
    ), name), call. = FALSE)
  }
  qpaths <- paste(
    vapply(path, function(p) as.character(DBI::dbQuoteString(conn, p)), character(1)),
    collapse = ", "
  )
  # Files are bound by position from the first one's header unless told
  # otherwise, so two files with the same columns in a different order came
  # back with the values swapped and no error.
  if (length(path) > 1L && is.null(opts$union_by_name)) opts$union_by_name <- TRUE
  args <- c(paste0("[", qpaths, "]"), duckdt_reader_opts(conn, opts))
  # A TEMP view, so nothing is written into a persistent database file and
  # this works on a read-only connection.
  sql <- sprintf(
    "CREATE OR REPLACE TEMP VIEW %s AS SELECT * FROM %s(%s)",
    DBI::dbQuoteIdentifier(conn, name), reader, paste(args, collapse = ", ")
  )
  duckdt_execute(conn, sql)
  out <- duckdt_handle(conn, name, materialized = FALSE, writable = FALSE)
  owned <- FALSE
  out
}

# A default view name. The file's own base name, as before -- "iris.csv"
# still becomes `iris` -- except where that says nothing: basename() of a
# glob like "data/*.csv" is "*.csv", which make.names() turned into "X.", so
# every glob got the same default name and the second one silently replaced
# the first. A glob is named after its folder instead.
duckdt_reader_name <- function(path) {
  clean <- function(s) gsub("^_+|_+$", "", gsub("[^A-Za-z0-9_]+", "_", s))
  first <- path[1]
  stem <- clean(tools::file_path_sans_ext(basename(first)))
  globbed <- grepl("[*?[]", basename(first))
  parts <- c(
    if (globbed || !nzchar(stem)) clean(basename(dirname(first))),
    if (!globbed) stem,
    if (length(path) > 1L) paste0("and", length(path) - 1L, "more")
  )
  nm <- clean(paste(parts[nzchar(parts)], collapse = "_"))
  # A view name has to start like an identifier.
  if (nzchar(nm) && !grepl("^[A-Za-z_]", nm)) nm <- paste0("f_", nm)
  if (!nzchar(nm)) "duckdt_file" else nm
}

# Named reader options as DuckDB named arguments.
duckdt_reader_opts <- function(conn, opts) {
  if (!length(opts)) return(character(0))
  nms <- names(opts)
  if (is.null(nms) || !all(nzchar(nms))) {
    stop("duckdt: reader options must be named, e.g. `all_varchar = TRUE`.", call. = FALSE)
  }
  vapply(seq_along(opts), function(i) {
    paste0(nms[i], " = ", duckdt_reader_value(conn, opts[[i]]))
  }, character(1))
}

duckdt_reader_value <- function(conn, v) {
  if (is.logical(v) && length(v) == 1L && !is.na(v)) return(if (v) "true" else "false")
  if (is.character(v) && !is.null(names(v)) && all(nzchar(names(v)))) {
    # `types = c(id = "VARCHAR")` and `columns = ...` take a struct.
    fields <- paste0(
      DBI::dbQuoteIdentifier(conn, names(v)), ": ", DBI::dbQuoteString(conn, unname(v))
    )
    return(paste0("{", paste(fields, collapse = ", "), "}"))
  }
  if (is.character(v)) {
    lits <- as.character(DBI::dbQuoteString(conn, v))
    return(if (length(v) == 1L) lits else paste0("[", paste(lits, collapse = ", "), "]"))
  }
  if (is.numeric(v) && length(v) == 1L && !is.na(v)) {
    return(format(v, scientific = FALSE, trim = TRUE))
  }
  stop("duckdt: can't send a reader option of this type to DuckDB: ",
    paste(class(v), collapse = "/"), call. = FALSE)
}
