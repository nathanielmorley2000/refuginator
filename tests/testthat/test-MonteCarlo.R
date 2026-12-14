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
  
  # CREATE COMPARISON DATA FOR SITEID and DATASETID
  # Import presence data with siteid and datasetid
  pathSiteDatasetRaw <-  test_path("testdata", "data_siteid_datasetid.csv")
  dataSiteDatasetRaw <- read.csv(pathSiteDatasetRaw, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  # Expected result with siteid and datasetid
  pathSiteDatasetExpected <- test_path("testdata", "correctedPresence_siteid_datasetid.csv")
  dataSiteDatasetExpected <- read.csv(pathSiteDatasetExpected, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  # PERFORM FUNCTION
  correctedSiteDatset <- correctPresence(dataSiteDatasetRaw)
  
  
  # CREATE COMPARISON DATA FOR SITEID and DATASETID
  # Import presence data with siteid and datasetid
  pathRaw <-  test_path("testdata", "data_nositeid_nodatasetid.csv")
  dataRaw <- read.csv(pathSiteDatasetRaw, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  # Expected result with siteid and datasetid
  pathExpected <- test_path("testdata", "correctedPresence_nositeid_nodatasetid.csv")
  dataExpected <- read.csv(pathSiteDatasetExpected, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  # PERFORM FUNCTION
  corrected <- correctPresence(dataRaw)
  
  
  # TEST
  expect_equal(correctedSiteDatset, dataSiteDatasetExpected)
  expect_equal(corrected, dataExpected)
})


test_that("findRankDistance() works", {
  
  # CREATE COMPARISON DATA
  # Import presence data with siteid and datasetid
  distancesRawPath <-  test_path("testdata", "distances.csv")
  distancesRaw <- read.csv(distancesRawPath, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  # Expected result with siteid and datasetid
  rankDistancesExpectedPath <- test_path("testdata", "distance_travelled.csv")
  rankDistancesExpected <- read.csv(rankDistancesExpectedPath, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  # Import corrected presence
  correctedPresencePath <- test_path("testdata", "correctedPresence_nositeid_nodatasetid.csv")
  correctedPresence <- read.csv(correctedPresencePath, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  # Import raw data
  rawDataPath <-  test_path("testdata", "data_nositeid_nodatasetid.csv")
  rawData <- read.csv(rawDataPath, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  
  # PERFORM FUNCTION
  result <- findRankDistance(start = "12000", 
                             end = "6500", 
                             refugium = "Kollioksak Lake",
                             distances = distancesRaw, 
                             corrected.Presence = correctedPresence,
                             rawData = rawData)
  
  
  # TEST
  expect_equal(result, rankDistancesExpected)
})



test_that("spatialMonteCarlo() works", {
  
  # CREATE COMPARISON DATA
  # Expected result with siteid and datasetid
  rankDistancesPath <- test_path("testdata", "distance_travelled.csv")
  rankDistances <- read.csv(rankDistancesPath, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  # Actual correlation for rank distances
  result <- stats::cor.test(rankDistances$Age, rankDistances$Distance, method = "spearman", exact = FALSE)
  
  # Import raw data
  rawDataPath <-  test_path("testdata", "data_nositeid_nodatasetid.csv")
  rawData <- read.csv(rawDataPath, header = TRUE, sep = ",", quote = '"', check.names = FALSE)
  
  
  # PERFORM FUNCTION
  # Calculate Monte Carlo for significance of correlation of expansion from MonteCarlo.R
  spatialResult <- spatialMonteCarlo(distance_travelled = rankDistances, 
                                     result = result, 
                                     nit = 1000, 
                                     rawData = rawData)
  
  # TEST
  expect_equal(spatialResult, 0.25, tolerance = 0.03)
})


