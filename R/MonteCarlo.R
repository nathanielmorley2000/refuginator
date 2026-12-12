# TEMPORAL MONTE CARLO ---------------------------------------------------------

monteCarlo <- function(entry, decline, duration, nit, summary) {
  
  # Set trackers to default
  it = 1
  score = 0
  count = 0
  
  # Calculate number of iterations where the there is a dip with a magnitude and duration that matches or exceeds that specified
  for(it in 1:nit){
    vec = floor(stats::runif(nrow(summary), min = 0, max = summary$localities_with_data + 1)) # Randomly generate integer for each time bin between 0 and the number of available localities
    indices_greater_than_entry = which(vec >= entry)
    if(length(indices_greater_than_entry) > 1){
      for(i in 1:length(indices_greater_than_entry)){
        count = 0
        if(i + 1 <= length(indices_greater_than_entry)){
          index_lower = indices_greater_than_entry[i]
          index_higher = indices_greater_than_entry[i + 1]
          for(j in index_lower:index_higher){
            if(vec[j] <= decline){
              count <- count + 1
            }
          }
          if(count >= duration) {
            score = score + 1
            break
          }
        }
      }
    }
  }
  return(score)
}



# SPATIAL MONTE CARLO ----------------------------------------------------------


# Create custom function for creating a corrected presence dataframe
correctPresence <- function(data) {
  
  # Find out how many metadata columns are present in the dataframe
  metadata_columns <- c("sitename", "lat", "long", "siteid", "datasetid")
  n_metadata <- base::sum(metadata_columns %in% base::names(data))
  
  # Find presence/absence for spatial data
  presence <- base::data.frame(data[, 1:n_metadata])
  for (i in (n_metadata + 1):base::ncol(data)) {
    presence[, i] <- base::ifelse(data[, i] > 0, 1, data[, i])
  }
  base::colnames(presence) <- base::colnames(data)
  
  # Create NA-adjusted P/A data
  corrected.Presence <- presence
  for (i in (base::ncol(data) - 1):(n_metadata + 1)) {
    j <- i + 1
    corrected.Presence[, i] <- base::ifelse(
      base::is.na(corrected.Presence[, i]),
      corrected.Presence[, j],
      corrected.Presence[, i]
    )
  }
  base::colnames(corrected.Presence) <- base::colnames(data)
  
  return(corrected.Presence)
}


# Create custom function to find average ranked distance between refugium and adjacent localities for each time bin
findRankDistance <- function(start, end, refugium, distances, corrected.Presence, rawData) {
  
  # Initialize data frame to store correlation data
  distance_travelled <- base::data.frame(
    Age = base::numeric(0),
    Distance = base::numeric(0)
  )
  
  # Isolate initial and expanded time bins
  t0 <- dplyr::select(corrected.Presence, start)
  t1 <- corrected.Presence %>%
    dplyr::select(base::which(base::names(corrected.Presence) == start) - 1)
  t.final <- dplyr::select(corrected.Presence, end)
  
  # Isolate distances to only include those with the refugium and rank them
  rankDistances <- distances %>%
    dplyr::filter(.data$Site_1 == refugium) %>%
    dplyr::mutate(Rank_Distance = base::rank(.data$Distance) - 1)
  
  while (base::names(t1) != base::names(t.final)) {
    
    # Are there any differences between t1 and t0?
    sites <- (t1 > t0) %>%
      (\(x) base::ifelse(base::is.na(x), FALSE, x))()
    
    # Create loop to calculate total distance from refugium for a given time bin
    totalRank <- 0
    for (i in 1:base::as.numeric(base::length(sites))) {
      if (sites[i] == TRUE) {
        
        # Find site name for given difference
        sitename <- rawData$sitename[i]
        
        # Find all distances between site and previous sites
        individualDistance <- rankDistances %>%
          dplyr::filter(.data$Site_2 == sitename)
        
        # Pick smallest distance
        totalRank <- totalRank + individualDistance$Rank_Distance
      }
    }
    
    # Calculate average ranked distance for a given time bin
    averageRank <- totalRank / base::length(base::which(sites == TRUE))
    
    # Store results in data frame
    distance_travelled[base::nrow(distance_travelled) + 1, ] <-
      base::c(base::names(t1), averageRank)
    
    # Advance conditions
    t0 <- t1
    t1 <- corrected.Presence %>%
      dplyr::select(
        base::which(base::names(corrected.Presence) == base::names(t0)) - 1
      )
  }
  
  # Correct transcription artefacts so correlation can be performed
  distance_travelled$Age <- -1 * base::as.numeric(
    stringr::str_remove(distance_travelled$Age, "X")
  )
  distance_travelled$Distance <- base::as.numeric(distance_travelled$Distance)
  
  return(distance_travelled)
}



# Create custom Monte Carlo to identify spatial pattern
spatialMonteCarlo <- function(distance_travelled, result, nit, rawData) {
  
  # Reset counter to 0
  it <- 0
  for (i in 1:nit) {
    test <- stats::runif(n = base::nrow(distance_travelled), 1, (base::nrow(rawData) - 1))
    
    testResult <- stats::cor.test(distance_travelled$Age, test, method = "spearman", exact = FALSE)
    
    # Check that test correlation is significant
    if (testResult$p.value < 0.05) {
      
      # Check whether test correlation is better than actual correlation
      if (testResult$estimate >= result$estimate) {
        
        # Add to counter
        it <- it + 1
      }
    }
  }
  
  # Calculate success ratio
  success <- it / nit
  success
}

