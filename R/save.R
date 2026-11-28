#' Save datasets in a DuckDB file and record their history
#'
#' Save a snapshot with [dbdt_save()], look up its path with [dbdt_history()],
#' and read a table with [dbdt_read()]. To filter or aggregate before bringing
#' data into R, use [dbdt_connect()] and [dbdt()] on the recorded path.
#'
#' @param x A data.frame, data.table, or nonempty list of these. A single
#'   dataset is stored as the table `data`. List names become table names.
#'   Unnamed elements become `item_1`, `item_2`, etc. by position. Table and
#'   column names must be unique within their scope, ignoring ASCII case.
#'   Each dataset needs at least one column. DuckDB-compatible list-columns
#'   are stored as native database columns. Convert meaningful row names to
#'   an explicit column before saving.
#' @param path A path to a new database file for saving, or an existing
#'   snapshot for reading. Saving defaults to `<object name>.duckdb` for a
#'   simple object name, or `data.duckdb` for an expression. The parent
#'   directory must exist. Choose a new path for each version.
#' @param description Optional text to help find the dataset again.
#' @param history_dir Directory for the history. Defaults to the global option
#'   `duckdt.history_dir`, or `.duckdt-history` under the current working
#'   directory. Saving creates the directory as needed. For team use, set
#'   this option to the same writable network directory for each user, and
#'   save databases at paths everyone can read (e.g. a common UNC path).
#' @param table Name of the table to retrieve. May be omitted for a
#'   single-table snapshot.
#' @return `dbdt_save()` invisibly returns the absolute database path.
#'   `dbdt_read()` returns the selected table as a data.table, with DuckDB's
#'   R column types. `dbdt_history()` returns a data.table, newest saves first,
#'   with one row per table: save ID, UTC timestamp, OS user and host, absolute
#'   database path, source object name (if supplied as a name), table name,
#'   row and column counts, and description. Rows from a list share a save ID.
#' @details The history consists of one UTF-8 CSV per save. A completed file
#'   is renamed into place, so writers to a shared history directory never
#'   need to append to the same file. Entries describe the time of saving
#'   and remain in the history if someone later moves or removes a database.
#' @examples
#' path <- tempfile(fileext = ".duckdb")
#' log_dir <- tempfile()
#' dbdt_save(iris, path, description = "Flower measurements", history_dir = log_dir)
#' dbdt_history(log_dir)
#' head(dbdt_read(path))
#' unlink(c(path, log_dir), recursive = TRUE)
#' @export
dbdt_save <- function(x, path = NULL, description = "",
                      history_dir = getOption("duckdt.history_dir", ".duckdt-history")) {
  expr <- substitute(x)
  object_name <- if (is.symbol(expr)) as.character(expr) else ""
  if (is.null(path)) {
    stem <- if (nzchar(object_name)) make.names(object_name) else "data"
    path <- paste0(stem, ".duckdb")
  }
  snapshot_string(path, "path")
  snapshot_string(history_dir, "history_dir")
  snapshot_string(description, "description", allow_empty = TRUE)
  tables <- snapshot_tables(x)
  path <- file.path(normalizePath(dirname(path), winslash = "/", mustWork = TRUE),
                    basename(path))
  if (file.exists(path)) stop("Database path already exists: ", path, call. = FALSE)
  if (!dir.exists(history_dir)) dir.create(history_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(history_dir)) stop("Cannot create history directory: ", history_dir, call. = FALSE)

  # Reserve this destination across processes and stage on its own filesystem.
  # A killed writer can leave this directory for manual inspection.
  stage <- paste0(path, ".saving")
  if (!dir.create(stage, showWarnings = FALSE)) {
    stop("Cannot reserve ", stage, ". Check directory permissions or an existing save.", call. = FALSE)
  }
  on.exit(unlink(stage, recursive = TRUE, expand = FALSE), add = TRUE)
  if (file.exists(path)) stop("Database path already exists: ", path, call. = FALSE)
  staged_db <- file.path(stage, "snapshot.duckdb")
  save_id <- snapshot_write(tables, staged_db)

  machine <- Sys.info()
  record <- data.table::data.table(
    save_id = save_id, saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC"),
    user = unname(machine["user"]), host = unname(machine["nodename"]),
    path = path, object = object_name, table = names(tables),
    rows = vapply(tables, nrow, numeric(1)), columns = vapply(tables, ncol, integer(1)),
    description = description
  )
  entry <- file.path(history_dir, paste0("save-", save_id, ".csv"))
  pending <- paste0(entry, ".tmp")
  on.exit(unlink(pending, expand = FALSE), add = TRUE)
  data.table::fwrite(record, pending, quote = TRUE, encoding = "UTF-8")
  suspendInterrupts({
    if (!suppressWarnings(file.rename(staged_db, path))) {
      stop("Cannot publish database: ", path, call. = FALSE)
    }
    if (!suppressWarnings(file.rename(pending, entry))) {
      if (unlink(path, expand = FALSE) != 0L) {
        stop("History write failed. The database remains at ", path, call. = FALSE)
      }
      stop("Cannot publish save history: ", entry, call. = FALSE)
    }
  })
  invisible(path)
}

snapshot_string <- function(value, arg, allow_empty = FALSE) {
  if (!is.character(value) || length(value) != 1L || is.na(value) ||
      (!allow_empty && !nzchar(value))) {
    stop("Invalid `", arg, "`. Supply a single string.", call. = FALSE)
  }
}

snapshot_tables <- function(x) {
  if (is.data.frame(x)) x <- list(data = x)
  if (!is.list(x) || !length(x) || !all(vapply(x, is.data.frame, logical(1)))) {
    stop("Supply a dataset or a nonempty list of data frames or data.tables.", call. = FALSE)
  }
  nms <- names(x)
  if (is.null(nms)) nms <- rep("", length(x))
  unnamed <- which(is.na(nms) | !nzchar(nms))
  nms[unnamed] <- paste0("item_", unnamed, recycle0 = TRUE)
  fold <- function(s) chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", s)
  if (anyDuplicated(fold(nms))) stop("Duplicate table names in the list.", call. = FALSE)
  names(x) <- nms
  for (i in seq_along(x)) {
    cols <- names(x[[i]])
    if (!length(cols) || anyNA(cols) || any(!nzchar(cols)) || anyDuplicated(fold(cols))) {
      stop("Table '", nms[i], "' needs nonempty, unique column names.", call. = FALSE)
    }
  }
  x
}

snapshot_write <- function(tables, path) {
  conn <- dbdt_connect(path, quiet = TRUE)
  on.exit(dbdt_disconnect(conn))
  for (name in names(tables)) {
    tryCatch(as.dbdt(tables[[name]], conn = conn, name = name, copy = TRUE),
      error = function(e) stop("Could not save table '", name, "': ", conditionMessage(e),
                               call. = FALSE))
  }
  duckdt_get_query(conn, "SELECT CAST(uuid() AS VARCHAR) AS id")$id
}

#' @rdname dbdt_save
#' @export
dbdt_history <- function(history_dir = getOption("duckdt.history_dir", ".duckdt-history")) {
  snapshot_string(history_dir, "history_dir")
  empty <- data.table::data.table(
    save_id = character(), saved_at = character(), user = character(), host = character(),
    path = character(), object = character(), table = character(), rows = numeric(),
    columns = integer(), description = character()
  )
  if (!file.exists(history_dir)) return(empty[])
  if (!dir.exists(history_dir) || file.access(history_dir, 4L) != 0L) {
    stop("Cannot read history directory: ", history_dir, call. = FALSE)
  }
  files <- list.files(history_dir, "^save-[0-9a-f-]{36}\\.csv$", full.names = TRUE)
  if (!length(files)) return(empty[])
  types <- vapply(empty, typeof, character(1))
  read_entry <- function(file) {
    entry <- utils::read.csv(file, colClasses = types, encoding = "UTF-8",
                             na.strings = character(), check.names = FALSE)
    if (!identical(names(entry), names(empty))) stop("Invalid history record: ", file, call. = FALSE)
    entry
  }
  out <- data.table::rbindlist(lapply(files, read_entry))
  data.table::setorderv(out, c("saved_at", "save_id"), c(-1L, 1L))[]
}

#' @rdname dbdt_save
#' @export
dbdt_read <- function(path, table = NULL) {
  snapshot_string(path, "path")
  if (!is.null(table)) snapshot_string(table, "table")
  conn <- dbdt_connect(normalizePath(path, mustWork = TRUE), read_only = TRUE, quiet = TRUE)
  on.exit(dbdt_disconnect(conn))
  if (is.null(table)) {
    tables <- dbdt_tables(conn)$name
    if (length(tables) != 1L) {
      stop("Select a table with `table`. Available tables: ", paste(tables, collapse = ", "),
           call. = FALSE)
    }
    table <- tables[[1L]]
  }
  data.table::setDT(DBI::dbReadTable(conn, table, check.names = FALSE))[]
}
