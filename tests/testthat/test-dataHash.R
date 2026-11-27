library(testthat)

for (testServer in testServers) {
  test_that(addDbmsToLabel("Compute data hash", testServer), {
    connection <- connect(testServer$connectionDetails)
    on.exit(disconnect(connection))
    hash <- computeDataHash(connection, testServer$cdmDatabaseSchema)
    expect_true(is.character(hash))
  })
}

test_that("Compute data hash on SQLite ignores temp tables", {
  connection <- connect(dbms = "sqlite", server = ":memory:")
  on.exit(disconnect(connection))
  insertTable(connection, "main", "person", data.frame(person_id = 1:3))
  hash <- computeDataHash(connection, "main", progressBar = FALSE)
  
  renderTranslateExecuteSql(connection, "CREATE TABLE #scratch (x INT);", progressBar = FALSE, reportOverallTime = FALSE)
  expect_equal(computeDataHash(connection, "main", progressBar = FALSE), hash)
})
