# connector::list_columns_cnt() takes the scope of the catalog query from the
# catalog and schema fields of both table connectors. The connection of
# ConnectorDatabricksTable is not bound to the schema (names are qualified with
# DBI::Id()), so the fields are the only reliable source.

# A table connector that never connects: ANSI quoting stands in for the driver
dummy_dbi_connector <- function(class) {
  structure(
    list(
      conn = DBI::ANSI(),
      catalog = "dummy_catalog",
      schema = "Dummy_Schema"
    ),
    class = c(class, "ConnectorDBI", "Connector", "R6")
  )
}

# Answer the catalog query as Unity Catalog would (lower-case schema names) and
# record the SQL
local_catalog_query <- function(env = parent.frame()) {
  sql <- new.env()
  sql$queries <- character(0)
  local_mocked_bindings(
    catalog_query = function(conn, x) {
      sql$queries <- c(sql$queries, x)
      data.frame(
        table_schema = "dummy_schema",
        table_name = c("adsl", "adsl", "adae"),
        column_name = c("AGE", "USUBJID", "AETERM"),
        ordinal_position = c(2, 1, 1)
      )
    },
    # Any per-table read would need a real connection
    read_header = function(connector_object, name) {
      stop("Unexpected read of ", name)
    },
    .package = "connector",
    .env = env
  )
  sql
}

for (class in c("ConnectorDatabricksTable", "ConnectorDatabricksSQL")) {
  test_that(paste("list_columns_cnt queries the catalog for", class), {
    cnt <- dummy_dbi_connector(class)
    sql <- local_catalog_query()

    # Users often write "ADSL" for the table `adsl`: it is returned as requested
    connector::list_columns_cnt(cnt, c("ADSL", "adae")) |>
      expect_equal(data.frame(
        table_name = c("ADSL", "ADSL", "adae"),
        column_name = c("USUBJID", "AGE", "AETERM")
      ))

    expect_length(sql$queries, 1)
    expect_match(
      sql$queries,
      'FROM "dummy_catalog"."information_schema"."columns" WHERE',
      fixed = TRUE
    )
    # The schema field and the table names are matched ignoring case
    expect_match(
      sql$queries,
      "LOWER(table_schema) IN ('dummy_schema')",
      fixed = TRUE
    )
    expect_match(
      sql$queries,
      "LOWER(table_name) IN ('adsl', 'adae')",
      fixed = TRUE
    )
  })
}

test_that("the Databricks log method works with list_columns_cnt logging", {
  skip_if_not_installed("whirl")
  cnt <- dummy_dbi_connector("ConnectorDatabricksTable")
  class(cnt) <- c("ConnectorLogger", class(cnt))
  local_catalog_query()
  # The real log_connector_message() needs a live odbc connection. This one has
  # the same two arguments, so passing more would still fail.
  local_mocked_bindings(
    log_connector_message = function(connector_object, name) {
      paste(name, "@", connector_object$catalog)
    }
  )
  logged <- character(0)
  local_mocked_bindings(
    log_read = function(message, ...) logged <<- c(logged, message),
    .package = "whirl"
  )

  connector::list_columns_cnt(cnt, "adsl") |>
    expect_no_error()
  expect_equal(logged, ". @ dummy_catalog")
})

test_that("list_columns_cnt works on Databricks", {
  skip_offline_test()
  skip_on_cran()

  check_live <- function(cnt, type) {
    name <- tolower(paste0(gsub("-", "_", temp_table_name()), "_", type))
    cnt$write_cnt(mtcars_dataset(), name, overwrite = TRUE)
    withr::defer(cnt$remove_cnt(name))

    catalog <- connector::list_columns_cnt(cnt, name)
    expect_equal(catalog$column_name, names(mtcars_dataset()))

    per_table <- withr::with_options(
      list(connector.list_columns_catalog = FALSE),
      connector::list_columns_cnt(cnt, name)
    )
    expect_equal(catalog, per_table)
  }

  check_live(setup_table_connector, "table")
  check_live(setup_sql_connector, "sql")
})
