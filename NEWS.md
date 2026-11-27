# data.table.ext (development version)

## DuckDB correctness

Every robustness pass so far had gone into the SQL Server side. These are what
an audit of the DuckDB path turned up. Each one returned a plausible wrong
answer, or reached the wrong table, rather than failing -- so if you have
results you depend on from an earlier version, they are worth re-running.

* A non-integer number in a query is now sent with enough precision to mean
  what R means. `as.character()` on a double gives 15 significant digits,
  which is not enough to come back as the same double -- `as.character(0.1 +
  0.2)` is `"0.3"` -- so `d[x == 0.1 + 0.2]` asked the database for a
  different number and quietly matched nothing. Non-integer literals are now
  written round-trippably and cast to `DOUBLE`/`FLOAT`, because a decimal
  literal is `DECIMAL` in both engines and comparing one with a double
  converts the double. `Inf` and `-Inf` are now numbers rather than a bare
  `Inf` that the database read as a column name.
* `keyby =` works. It was not an argument of `[`, and since it isn't a prefix
  of `by` it landed in `...` and was dropped: `d[, .N, keyby = g]` returned a
  single ungrouped count. Any other argument `[` doesn't translate --
  data.table's `with`, `nomatch`, `.SDcols`, `env` -- is now an error rather
  than silently ignored.
* A row position in `i` is refused. `d[2]` became `WHERE 2`, which DuckDB
  reads as a true condition, so it returned **every** row; `d[1:5]` produced
  a parser error. Row positions are still unsupported (a database table has
  no row order), but they now say so.
* `by` and `j` accept column names held in a variable, as data.table does.
  `by = gv` grouped by an identifier called `gv`; `by = c(gv)` was worse --
  the symbol fell through to the literal path and the query grouped by the
  *string* `'g'`, a constant, returning one row for the whole table.
  `d[, c("a", "b")]` and `d[, cols_var]` now select those columns too.
* `round()`, `%%` and `is.na()` follow R rather than the engine. `round(0.5)`
  was 1 and `round(2.5)` was 3 (R rounds a tie to even, both engines round it
  away from zero); `-5 %% 3` was -2 where R gives 1 (R takes the sign of the
  divisor, the engines take the dividend's), which misclassified every
  negative row in the common `x %% 2 == 0` idiom. On DuckDB, `NaN` is a value
  distinct from `NULL` while R's `is.na()` covers both, so `is.na(x)`
  under-counted it and `x != 1`, `x > 1` and `x >= 1` kept a `NaN` row that
  data.table drops. The emitted SQL is longer for these three; the
  comparisons that already agreed are unchanged.
* `as.POSIXct()`, `Sys.Date()` and any other call that reads no column are
  evaluated in R and sent as a value. `as.POSIXct("2020-01-01", tz = "UTC")`
  became `AS.POSIXCT(...)`, which DuckDB read as a schema-qualified function
  and could not find -- so filtering a `TIMESTAMP` column by an inline
  date-time simply did not work. `max(a, b)` and `min(a, b)` over two columns
  now translate to `greatest`/`least` instead of a two-argument aggregate
  neither engine has. A function name that could not be a SQL function name
  now raises `can't translate`, which also closes the one place a name
  reached the SQL unescaped.
* A computed `j` entry named after a grouping column is kept.
  `d[, .(g = max(g)), by = g]` dropped the `max()`, because the
  de-duplication that removes a bare repeat of a `by` column matched on the
  alias alone.
* A variable holding more than one value, used where a single value belongs,
  is now an error naming it. `x + v` with `v <- c(1, 2)` became
  `SELECT x + 1, 2 AS z` -- an extra selected column. A mistyped column name
  that happens to match a function (`max(c)`) now says so, instead of
  `cannot coerce type 'builtin'`.
* `order()` refuses a non-column variable. `k <- 2; d[order(k)]` emitted
  `ORDER BY 2`, which is a select-list position, so it sorted by the second
  column; `order(gv)` with `gv <- "g"` now sorts by that column.

## DuckDB: the right table, and not the wrong one

* `dbdt_drop()` drops the handle's own table. It sent an unqualified name, so
  dropping a handle on `sales.orders` took `main.orders` -- an unrelated
  table -- and left `sales.orders` standing. With no namesake present it was a
  silent no-op, so the drop looked as though it had worked.
* `dbdt_temp(name = )` will not take a name that already belongs to
  something, the guard SQL Server already had. A DuckDB temporary table
  shadows a base table of the same name for the rest of the session, so
  `dbdt_temp(d, name = "orders")` made every later read of `orders` return
  the subset -- through handles that already existed. Relatedly, dropping a
  `dbdt_temp()` handle twice used to resolve past the gone temporary table and
  drop the base table underneath it.
* `dbdt()` resolves a name the way a query does. `information_schema` was
  matched on the table name alone, so a namesake in another schema, in an
  attached database, or in this session's temporary catalogue could answer for
  it: a view was reported as a materialized table (so `:=` and `dbdt_merge()`
  were let through their guards and then failed in the database), and a bare
  name that lived off the search path was accepted though no query could
  reach it.
* `as.dbdt(name = )` will not register over an existing object.
  `duckdb_register()` puts its view in the temporary catalogue, which DuckDB
  resolves first, so this shadowed a real table of that name -- with no error,
  even with `overwrite = FALSE`, and with the table no longer reachable by its
  own name.
* `dbdt_erd()` no longer fails, and `dbdt_data_model()` no longer merges two
  tables, when a name appears in more than one catalogue. DuckDB's
  `information_schema` spans every attached database and this session's
  `temp`, all of which call their schema `main`, so a temporary table named
  after a real one arrived as two rows with the same identity: their columns
  were merged into one entity and `dbdt_erd()` died on the duplicate. A model
  now leaves temporary tables out and carries the catalogue, which
  `dbdt_tables()`, `dbdt_schema()` and `dbdt_relationships()` report in a new
  `catalog` column; a table's identity escalates from `name` to `schema.name`
  to `catalog.schema.name` only as far as it must.
* A compound primary key keeps the order the key declares. Its columns were
  numbered by their position in the table, so `PRIMARY KEY (b, a)` read back
  -- and drew -- as `a+b`, and an inferred compound reference then paired its
  columns against that wrong order. `dbdt_schema()` reports the position in a
  new `key_pos` column.
* Two compound foreign keys between the same pair of tables stay two. Without
  a constraint identity, the columns of a key had to be guessed from how they
  sat next to each other, so interleaved keys were regrouped into one wrong
  key and `dbdt_dm_query()` joined a child's two different columns to the same
  parent column. Both now come from DuckDB's `duckdb_constraints()`, in one
  query, replacing a two-query primary-key path and a three-way join for
  foreign keys.
* `tail()` on DuckDB takes the last rows in a single pass, numbering the rows
  as it counts them. It used to count and then read past an offset: two
  passes, and -- because the two could see different numbers of rows -- the
  offset could run off the end, so `tail()` of a view holding a random sample
  returned nothing at all about half the time. Past about 2.1 billion rows it
  failed outright, because the offset went through `as.integer()` and became
  `NA`; every `LIMIT`, `TOP` and `OFFSET` now shares one renderer that writes
  a large number out. `dbdt_dm_query(limit = )` had the same defect,
  reachable from `dbdt_explorer()` whenever its number box was cleared.
* `d[, n := .N]` works. `count(*)` is an aggregate and illegal in an
  `UPDATE`'s `SET`, so this ran the `ALTER TABLE` and then failed on the
  update; the count now goes in as a scalar subquery over the rows `i` keeps.
* `dbdt_join(by.x = , by.y = )` keeps the result's column names unique. A
  `y`-side column named after the `x`-side key escaped `suffixes`, so the
  result had two columns of that name and `result$a` silently returned only
  the first. `by = character(0)` and a repeated `by` column now error instead
  of producing invalid SQL.
* `dbdt_csv()` and `dbdt_parquet()` make a **`TEMP`** view, so opening a file
  against a persistent `.duckdb` database no longer leaves a view behind in it
  pointing at a path that may be gone by the next session -- and they now work
  on a `read_only = TRUE` connection, which `dbdt_connect()` recommends. Their
  `...` is passed to the reader instead of being discarded, so
  `all_varchar = TRUE`, `types = c(id = "VARCHAR")`, `sample_size = -1`,
  `delim`, `header` and `filename` all do something; with more than one file,
  `union_by_name` now defaults to `TRUE`, where binding by position returned
  two files' columns transposed with no error. The default view name no longer
  collapses every glob to the same thing (`basename("data/*.csv")` is
  `"*.csv"`, which became `"X."`), so two globbed handles no longer silently
  read each other's files, and a name collision errors unless
  `overwrite = TRUE`.
* `dbdt_profile()` counts `NaN` as missing, leaves it out of the distinct
  count, and keeps the column's real maximum. `NaN` sorts above every finite
  number, so it became the reported `MAX` and then formatted to `NA` --
  losing the maximum entirely -- while `n_na` disagreed with `na_dt()` and
  `n_distinct` disagreed with its own documented `uniqueN(x, na.rm = TRUE)`.
* `dbdt_connect()` can no longer lose the connection it just opened. cli
  evaluates `{...}` in a message as R code, and the connection summary pasted
  table names and the file path into the template, so a table called `t{x}`
  threw `object 'x' not found` -- out of `dbdt_connect()`, after the
  connection was open and before it was returned, leaving it unreachable and,
  for a file database, still holding the lock.

## SQL Server and large databases

* A handle looks its table up once and keeps its column list, so a query
  sends only the query. On SQL Server, `dbdt()` finds the table with a single
  `OBJECT_ID()` lookup and columns come from `sys.columns`, replacing ODBC's
  `SQLTables`/`SQLColumns` pattern searches and `INFORMATION_SCHEMA`, which
  each `[` call used to pay for twice. `:=` refreshes the column list.
* `dbdt_schema()`, `dbdt_tables()` and so `dbdt_data_model()`, `dbdt_erd()`
  and `dbdt_explorer()` read SQL Server's `sys.*` catalogue views directly.
  With `row_counts = TRUE`, every table's row count comes from partition
  metadata in one query instead of a `count(*)` per table.
* Building, inferring, drawing and serialising a data model is vectorised.
  On a 2,000-table, 50,000-column catalogue, `dbdt_dm_infer_references()`
  went from 306 s to 0.2 s, `dbdt_erd()` from 25 s to 0.4 s and
  `dbdt_dm_mermaid()` from 10 s to 0.1 s, with identical output.
* `print()` on a SQL Server table shows the row count from partition
  metadata, marked `~`, instead of `?`.
* On SQL Server, `nrow()` and `dim()` read the same metadata instead of
  running `count(*)`, and are `NA` for a view; `d[, .N]` counts exactly.
  Editors call `dim()` on every workspace object after each command (VS
  Code's R session watcher does), so a handle on a large table made every
  line, even `print()` of an unrelated data.table, wait for a full scan.
* `tail()` on a SQL Server table with a clustered index reads the index
  backwards and takes the last rows by its key, instead of a `count(*)`
  followed by an `OFFSET` past every other row. Those were two full scans,
  so on a ~300M-row table `tail()` took minutes where `head()` took
  milliseconds. Heaps, clustered columnstore indexes and views still count.
* `row_counts = TRUE` / `include_row_counts = TRUE` no longer count SQL
  Server views, each of which ran the view's query on the server.
* `options(duckdt.trace = TRUE)` prints every statement sent and how long it
  took. New `dbdt_sql()` returns the SQL `d[i, j, by]` would run.
* `dbdt(con, table, schema = "sales")` reaches tables outside the default
  schema.

## Writes

* `:=` changes a table in place: `UPDATE` for an existing column (with `i`
  as the `WHERE` clause), `ALTER TABLE ... ADD` then `UPDATE` for a new one,
  `col := NULL` to drop one. Primary keys, constraints, indexes and (on SQL
  Server) permissions and triggers are kept; previously every assigned column
  rebuilt the whole table. All assignments in a call are translated before
  anything is written and run in one transaction. A new column from an R
  literal gets R's type, and new SQL Server text columns are widened, so a
  later, longer value fits.
* `dbdt_merge()` and `dbdt_join()` stage data under random names, so they can
  no longer replace and drop a table of yours that happens to share the
  derived name. On SQL Server, `dbdt_temp(name = )` refuses to replace a
  table this session didn't create.
* `as.dbdt()`, `dbdt_csv()` and `dbdt_parquet()` close the connection they
  opened if setting up the table fails.

## Queries

* New translations: `ifelse()`, `fifelse()`, `fcase()`, `uniqueN()`,
  `between()`, `%notin%`, `paste0()`, `paste()`, `substr()`, `substring()`,
  `grepl()`, `startsWith()`, `endsWith()`, `trimws()`, `as.numeric()`,
  `as.integer()`, `as.character()`, `as.Date()`, `pmin()`, `pmax()`, `log()`
  with a base, `log2()`, `log10()`, `trunc()`, `^`, `%%`, `%/%`, and the
  date parts `year()`, `month()`, `quarter()`, `mday()`, `wday()`, `yday()`,
  `hour()`, `minute()`, `second()`. `pkg::` prefixes are ignored.
* `order()` in `i` sorts in the database.
* `na.rm` is accepted and dropped instead of producing invalid SQL.
* Date-time values from R are quoted correctly in a query.
* On DuckDB, `log(x)` is now the natural logarithm (it was base 10), and
  `mean()` of a comparison works.
* On SQL Server: comparisons can be used as values (`sum(x > 1)`,
  `.(big = x > 1)`) and bit columns as conditions; `mean()` and `/` no longer
  do integer arithmetic; `round(x)` is valid; `median()` works in `j`; and a
  `%like%` pattern that is plain text becomes `LIKE`, so it works on every
  version instead of needing SQL Server 2025.
* `dbdt_dm_query()` writes `TOP (n)` for SQL Server (`dialect =`, taken from
  the connection), so the Shiny explorer's row limit works there.

## New functions

* `dbdt_profile()`: missing, distinct, min and max for every column, computed
  in the database in one query.
* `dbdt_sql()`: the SQL a query would run.
* `compare_dt()`: every difference between two versions of a `data.table`.

## Documentation

* The README is now an overview pointing into the documentation site, which
  covers every function. `WORKFLOW.md` was folded into the site's
  "A database that outlives the session" section.

# data.table.ext 0.2.0

* Database helpers are available as `dbdt()`, `as.dbdt()` and `dbdt_*()`.
  All original names, S3 classes and options remain compatible.
* Table and column listing no longer use the unquoted SQL Server reserved
  alias `schema`. Single-table column inspection filters both catalogue
  queries on the server.
* `dbdt_sample(..., method = "fast")` uses SQL Server page sampling to avoid
  randomizing the entire table. It requires a local base table and returns
  at most the requested number of rows, possibly zero; it is not a uniform
  row sample. The default exact random sampling behavior is unchanged.
* SQL Server print previews skip full-table counts by default. Use
  `print(x, count = TRUE)` for an exact total.
