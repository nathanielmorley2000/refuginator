
stillHeatmap <- function(map_data, expanded_bbox, expanded_bbox_sfc,
                         countries, timebin, max_value = NULL) {
  
  # Organize map_data so lowest values are plotted under highest values
  map_data <- map_data %>%
    dplyr::filter(.data$time == timebin) %>%
    dplyr::arrange(.data$value)
  
  # Create base map
  base_map <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = countries,
      fill = "lightgrey",
      color = "black"
    ) +
    ggplot2::geom_sf(
      data = expanded_bbox_sfc,
      fill = NA,
      color = "black",
      linewidth = 2
    ) +
    ggplot2::coord_sf(
      xlim = c(expanded_bbox$xmin, expanded_bbox$xmax),
      ylim = c(expanded_bbox$ymin, expanded_bbox$ymax),
      expand = FALSE
    ) +
    ggplot2::xlab("Longitude") +
    ggplot2::ylab("Latitude") +
    ggplot2::theme_minimal(base_size = 20)
  
  # Determine consistent colour scale
  if (is.null(max_value)) {
    max_value <- max(map_data$value, na.rm = TRUE)
  }
  
  if (!is.finite(max_value) || max_value <= 0) {
    max_value <- 1
  }
  
  # Plot data onto base map
  map_with_data <- base_map +
    ggplot2::geom_point(
      data = map_data,
      ggplot2::aes(
        x = .data$long,
        y = .data$lat,
        fill = .data$value
      ),
      shape = 21,
      size = 10,
      colour = "black"
    ) +
    ggplot2::scale_fill_gradientn(
      colors = c("white", viridis::viridis(256)),
      limits = c(0, max_value),
      na.value = NA
    ) +
    ggplot2::labs(
      fill = "Abundance",
      title = paste("Year:", timebin)
    )
  
  return(map_with_data)
}




renderHeatmapFrames <- function(map_data, expanded_bbox,
                                expanded_bbox_sfc, countries,
                                timebins, output_dir) {
  
  if (!base::dir.exists(output_dir)) {
    base::dir.create(output_dir, recursive = TRUE)
  }
  
  # Calculate maximum abundance across all time bins
  max_value <- max(map_data$value, na.rm = TRUE)
  
  if (!is.finite(max_value) || max_value <= 0) {
    max_value <- 1
  }
  
  # Generate one image for each time bin
  frame_files <- base::vapply(
    seq_along(timebins),
    function(i) {
      
      p <- stillHeatmap(
        map_data = map_data,
        expanded_bbox = expanded_bbox,
        expanded_bbox_sfc = expanded_bbox_sfc,
        countries = countries,
        timebin = timebins[i],
        max_value = max_value
      )
      
      filename <- base::file.path(
        output_dir,
        paste0("frame_", i, ".png")
      )
      
      ggplot2::ggsave(
        filename = filename,
        plot = p,
        width = 10,
        height = 8,
        units = "in",
        dpi = 150
      )
      
      filename
    },
    FUN.VALUE = character(1)
  )
  
  # Check that all frames were generated
  if (length(frame_files) != length(timebins)) {
    stop("Not all heatmap frames were generated.")
  }
  
  if (!base::all(base::file.exists(frame_files))) {
    stop("One or more heatmap frame files are missing.")
  }
  
  return(frame_files)
}


