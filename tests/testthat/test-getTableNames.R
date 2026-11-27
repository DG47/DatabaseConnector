library(testthat)

for (testServer in testServers) {
  test_that(addDbmsToLabel("Get table names", testServer), {
    connection <- connect(testServer$connectionDetails)
    on.exit(disconnect(connection))
    tables <- getTableNames(connection, testServer$cdmDatabaseSchema)
    expect_true("person" %in% tables)
    expect_true(existsTable(connection, testServer$cdmDatabaseSchema, "person"))
    # This does not work on SQL Server or BigQuery:
    if (!testServer$connectionDetails$dbms %in% c("sql server", "bigquery")) {
      expect_true(DBI::dbExistsTable(connection, "person"))
    }
    
    # Quotes in schema identifier:
    if (testServer$connectionDetails$dbms == "spark") {
      tables <- getTableNames(connection, paste0("`", testServer$cdmDatabaseSchema, "`"))
      expect_true("person" %in% tables)
    }
    
  })
}

test_that("Get table names in schema using a DBI Postgres connection", {
  skip_if(Sys.getenv("CDM5_POSTGRESQL_SERVER") == "", "No Postgres test server")
  skip_if_not_installed("RPostgres")
  parts <- unlist(strsplit(Sys.getenv("CDM5_POSTGRESQL_SERVER"), "/"))
  connectionDetails <- createDbiConnectionDetails(
    dbms = "postgresql",
    drv = RPostgres::Postgres(),
    dbname = parts[2],
    host = parts[1],
    user = Sys.getenv("CDM5_POSTGRESQL_USER"),
    password = URLdecode(Sys.getenv("CDM5_POSTGRESQL_PASSWORD"))
  )
  connection <- connect(connectionDetails)
  on.exit(disconnect(connection))
  cdmDatabaseSchema <- Sys.getenv("CDM5_POSTGRESQL_CDM54_SCHEMA")
  tables <- getTableNames(connection, cdmDatabaseSchema)
  expect_true("person" %in% tables)
  expect_true(existsTable(connection, cdmDatabaseSchema, "person"))
  expect_false(existsTable(connection, "non_existing_schema", "person"))
})

test_that("Get table names on SQLite excludes temp tables", {
  connection <- connect(dbms = "sqlite", server = ":memory:")
  on.exit(disconnect(connection))
  insertTable(connection, "main", "person", data.frame(person_id = 1:3))
  renderTranslateExecuteSql(connection, "CREATE TABLE #scratch (x INT);", progressBar = FALSE, reportOverallTime = FALSE)
  
  expect_equal(getTableNames(connection, "main"), "person")
  expect_false(existsTable(connection, "main", "scratch"))
  expect_false(existsTable(connection, "non_existing_schema", "person"))
  expect_setequal(getTableNames(connection), c("person", "scratch"))
  
  rawConnection <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(rawConnection), add = TRUE)
  DBI::dbWriteTable(rawConnection, "person", data.frame(person_id = 1:3))
  DBI::dbWriteTable(rawConnection, "scratch", data.frame(x = 1), temporary = TRUE)
  expect_equal(getTableNames(rawConnection, "main"), "person")
})
