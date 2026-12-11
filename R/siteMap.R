
plot_sites <- function(df) {
  
  # Build tooltip text
  labels <- paste0(
    "<strong>", htmltools::htmlEscape(df$sitename), "</strong>",
    "<br>Latitude: ", df$lat,
    "<br>Longitude: ", df$long
  )
  
  # Add optional columns if present
  if ("siteid" %in% names(df)) {
    labels <- paste0(
      labels,
      "<br>Site ID: ", htmltools::htmlEscape(as.character(df$siteid))
    )
  }
  
  if ("datasetid" %in% names(df)) {
    labels <- paste0(
      labels,
      "<br>Dataset ID: ", htmltools::htmlEscape(as.character(df$datasetid))
    )
  }
  
  # Generate map
  leaflet::leaflet(df) %>%
    leaflet::addTiles() %>%
    leaflet::addCircleMarkers(
      lng = ~long,
      lat = ~lat,
      radius = 7,
      stroke = TRUE,
      weight = 3,
      color = "black",
      opacity = 1,
      fillColor = "white",
      fillOpacity = 1,
      label = lapply(labels, htmltools::HTML)
    ) %>%
    leaflet::fitBounds(
      lng1 = min(df$long, na.rm = TRUE),
      lat1 = min(df$lat, na.rm = TRUE),
      lng2 = max(df$long, na.rm = TRUE),
      lat2 = max(df$lat, na.rm = TRUE)
    )
}
