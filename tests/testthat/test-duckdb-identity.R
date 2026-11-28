# Which object a name refers to, and what gets dropped. Each of these either
# reached the wrong table or merged two of them together.

local_duck <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  con
}

test_that("dbdt_drop() drops the handle's own table, not a namesake", {
  con <- local_duck()
  DBI::dbExecute(con, "CREATE SCHEMA sales")
  DBI::dbExecute(con, "CREATE TABLE sales.orders AS SELECT 1 AS id")
  DBI::dbExecute(con, "CREATE TABLE orders AS SELECT 2 AS id")
  # An unqualified DROP resolved in the default schema, so this took
  # main.orders and left sales.orders standing.
  dbdt_drop(dbdt(con, "orders", schema = "sales"), force = TRUE)
  expect_true(DBI::dbExistsTable(con, "orders"))
  expect_false(DBI::dbExistsTable(con, DBI::Id(schema = "sales", table = "orders")))
})

test_that("dbdt_temp() won't take a name that already belongs to something", {
  con <- local_duck()
  DBI::dbExecute(con, "CREATE TABLE orders AS SELECT 2 AS id")
  d <- dbdt(con, "orders")
  # A DuckDB temporary table shadows a base one of the same name for the rest
  # of the session, so this made every later read of `orders` return the
  # subset instead -- through handles that already existed.
  expect_error(dbdt_temp(d, id == 2, name = "orders"), "already exists")
  expect_equal(nrow(as.data.table(d)), 1L)
})

test_that("dropping a dbdt_temp() handle twice cannot reach a base table", {
  con <- local_duck()
  DBI::dbExecute(con, "CREATE TABLE keepme AS SELECT 1 AS id")
  t1 <- dbdt_temp(dbdt(con, "keepme"))
  expect_equal(nrow(t1), 1L)
  dbdt_drop(t1)
  # The second drop used to resolve past the gone temporary table to the
  # base table of that name.
  dbdt_drop(t1)
  expect_true(DBI::dbExistsTable(con, "keepme"))
})

test_that("a view is not reported as a materialized table because of a namesake", {
  con <- local_duck()
  DBI::dbExecute(con, "CREATE SCHEMA archive")
  DBI::dbExecute(con, "CREATE TABLE archive.dual AS SELECT 1 AS a")
  DBI::dbExecute(con, "CREATE VIEW dual AS SELECT 2 AS a")
  # information_schema was matched on table_name alone, so archive.dual
  # answered for main.dual and `:=` was let through the view guard.
  expect_false(dbdt(con, "dual")$materialized)
  expect_error(dbdt(con, "dual", writable = TRUE)[, a := 1], "read-only view")
})

test_that("dbdt() refuses a bare name that lives off the search path", {
  con <- local_duck()
  DBI::dbExecute(con, "CREATE SCHEMA hidden")
  DBI::dbExecute(con, "CREATE TABLE hidden.only_here AS SELECT 1 AS id")
  expect_error(dbdt(con, "only_here"), "does not exist")
  expect_equal(names(dbdt(con, "only_here", schema = "hidden")), "id")
})

test_that("as.dbdt() won't register over an existing object", {
  con <- local_duck()
  DBI::dbExecute(con, "CREATE TABLE taken AS SELECT 1 AS a")
  # duckdb_register() puts its view in the temporary catalogue, which wins
  # over the database's own, so this shadowed the table silently.
  expect_error(as.dbdt(data.frame(b = 1:3), conn = con, name = "taken"), "already exists")
  expect_equal(names(as.dbdt(data.frame(b = 1:3), conn = con, name = "taken",
    overwrite = TRUE)), "b")
  expect_equal(names(as.dbdt(data.frame(cc = 1:2), conn = con, name = "taken",
    overwrite = TRUE, copy = TRUE)), "cc")
})

test_that("a temporary table does not merge into the data model or break the ERD", {
  con <- local_duck()
  DBI::dbExecute(con, "CREATE TABLE z AS SELECT 1 AS id")
  DBI::dbExecute(con, "CREATE TEMP TABLE z AS SELECT 'a' AS other, 2 AS more")
  dm <- dbdt_data_model(con)
  # Both arrived as (schema = "main", name = "z"), so their columns were
  # merged under one entity and dbdt_erd() died on the duplicate factor level.
  expect_equal(as.data.frame(dm$tables)$table, "z")
  expect_equal(as.data.frame(dm$columns)$column, "id")
  expect_no_error(dbdt_erd(con, open = FALSE))
})

test_that("a table identity is always unique, and the catalogue breaks a tie", {
  expect_equal(
    anyDuplicated(duckdt_dm_table_ids(c("main", "main"), c("q", "q"),
      catalog = c("memory", "memory"))),
    0L
  )
  expect_equal(
    duckdt_dm_table_ids(c("main", "main"), c("s", "s"), catalog = c("memory", "att")),
    c("memory.main.s", "att.main.s")
  )
  expect_equal(duckdt_dm_table_ids("main", "solo", catalog = "memory"), "solo")
})

test_that("a compound primary key keeps the order the key declares", {
  con <- local_duck()
  DBI::dbExecute(con, "CREATE TABLE par (a INTEGER, b INTEGER, PRIMARY KEY (b, a))")
  cols <- as.data.frame(dbdt_schema(con, table = "par"))
  expect_equal(cols$key_pos[cols$column == "b"], 1L)
  expect_equal(cols$key_pos[cols$column == "a"], 2L)
  # The model used to number key columns by their position in the table, so
  # this read back as a+b.
  mc <- as.data.frame(dbdt_data_model(con)$columns)
  expect_equal(mc$column[order(mc$key)][1:2], c("b", "a"))
})

test_that("two interleaved compound foreign keys stay two, with their own pairings", {
  con <- local_duck()
  DBI::dbExecute(con, "CREATE TABLE par (a INTEGER, b INTEGER, PRIMARY KEY (b, a))")
  DBI::dbExecute(con, "CREATE TABLE ch (p_a INTEGER, q_a INTEGER, p_b INTEGER, q_b INTEGER,
      FOREIGN KEY (p_a, p_b) REFERENCES par(b, a),
      FOREIGN KEY (q_a, q_b) REFERENCES par(b, a))")
  dm <- dbdt_data_model(con, tables = c("par", "ch"))
  refs <- as.data.frame(dm$references)
  # Grouping by column adjacency put p_a with q_a, so the generated join
  # matched two different child columns to the same parent column.
  expect_equal(length(unique(refs$ref_id)), 2L)
  expect_equal(
    sort(paste(refs$column, refs$ref_col)),
    sort(c("p_a b", "p_b a", "q_a b", "q_b a"))
  )
  q <- dbdt_dm_query(dm, c("ch", "par"))
  expect_match(q, 'c."p_a" = p."b"', fixed = TRUE)
  expect_match(q, 'c."p_b" = p."a"', fixed = TRUE)
})
