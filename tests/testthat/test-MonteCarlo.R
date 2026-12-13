test_that("Temporal Monte Carlo works", {
  
  # CREATE COMPARISON DATA
  # Import presence data
  pathpresence <-  test_path("testdata", "presenceData.csv")
  datapresence <- read.csv(pathpresence, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  nit = 10000
  score <- monteCarlo(9, 5, 6, nit, datapresence) 
  result = score/nit
  
  # TEST
  expect_equal(result, 0.01, tolerance = 0.01)
})


test_that("correctPresence() works", {
  
  # CREATE COMPARISON DATA
  # Import presence data with siteid and datasetid
  pathSiteDatasetRaw <-  test_path("testdata", "inputData_siteid_datasetid.csv")
  dataSiteDatasetRaw <- read.csv(pathSiteDatasetRaw, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  # Expected result with siteid and datasetid
  pathSiteDatasetExpected <- test_path("testdata", "correctedPresence_siteid_datasetid.csv")
  dataSiteDatasetExpected <- read.csv(pathSiteDatasetExpected)
  
  # PERFORM FUNCTION
  correctedSiteDatset <- correctPresence(dataSiteDatasetRaw)
  
  # TEST
  expect_equal(correctedSiteDatset, dataSiteDatasetExpected)
})
