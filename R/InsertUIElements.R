# Insert tab for temporal graphs and Monte Carlo analysis
insertTemporalAnalysis <- function() {
  
  # Dynamically insert new REGIONAL ANALYSIS tab
  shiny::insertTab(inputId = "main_tabs",
            shiny::tabPanel("Temporal Analysis",
                     value = paste("Temporal Analysis"),
                     shiny::sidebarLayout(
                       
                       # Sidebar panel for Monte Carlo inputs
                       shiny::sidebarPanel(
                         shiny::tags$h2("Monte Carlo Analysis"),
                         shiny::tags$div(style = "height: 10px;"),
                         shiny::numericInput("entry", "Entry Presence", value = 9),
                         shiny::numericInput("decline", "Decline Presence", value = 5),
                         shiny::numericInput("duration", "Duration of Decline (Number of Time Bins)", value = 1),
                         shiny::numericInput("nit", "Number of Iterations", value = 10000),
                         shiny::actionButton("calcButton", "Calculate"),
                         shiny::tags$hr(),
                         shiny::tags$h4("Monte Carlo result:"),
                         shiny::verbatimTextOutput("calcResult")
                       ),
                       
                       # Main panel for displaying regional presence plot
                       shiny::mainPanel(
                         shiny::tags$h2("Regional Presence Plot"),
                         shinycssloaders::withSpinner(plotly::plotlyOutput("dataPlot"), type = 6)
                       ))),
            
            # Place new tab after UPLOAD DATA
            target = "Upload Data",
            position = "after"
  )
}


# Insert tab for spatial graphs and Monte Carlo analysis
insertSpatialAnalysis <- function() {
  
  # Dynamically insert new REGIONAL ANALYSIS tab
  shiny::insertTab(inputId = "main_tabs",
                   shiny::tabPanel("Spatial Analysis",
                                   value = paste("Spatial Analysis"),
                                   shiny::sidebarLayout(
                                     
                                     # Sidebar panel for Monte Carlo inputs
                                     shiny::sidebarPanel(
                                       shiny::tags$h2("Monte Carlo Analysis"),
                                       shiny::tags$div(style = "height: 10px;"),
                                       shiny::textInput("startRefugium", "When did the re-expansion start?", value = "12000"),
                                       shiny::textInput("endRefugium", "When did the re-expansion finish?", value = "6500"),
                                       shiny::numericInput("nitRefugium", "Number of Iterations", value = 10000),
                                       shiny::textInput("localityRefugium", label = "Refugium locality name", value = "Kollioksak Lake"),
                                       shiny::actionButton("calcSpatial", "Calculate"),
                                       shiny::tags$hr(),
                                       shiny::tags$h4("Correlation results:"),
                                       shiny::verbatimTextOutput("correlationResult"),
                                       shiny::tags$h4("Monte Carlo Result:"),
                                       shiny::verbatimTextOutput("spatialResult")
                                     ),
                                     
                                     # Main panel for displaying outputs
                                     shiny::mainPanel(
                                       
                                       # Animated Heat map controls and display
                                       shiny::tags$h2("Animated Heat Map"),
                                       shiny::fluidRow(
                                         shiny::column(
                                           width = 12,
                                           
                                           # Animation controls and download button above display
                                           shiny::uiOutput("time_slider"),
                                           shiny::fluidRow(
                                             shiny::column(
                                               width = 1,
                                               shiny::uiOutput("heatmap_controls")),
                                             shiny::column(
                                               width = 1,
                                               shiny::downloadButton(
                                                 "downloadAnimation",
                                                 "Download GIF"))),
                                           
                                           # Heatmap
                                           shiny::tags$div(
                                             style = "width: 100%; max-width: 100%; overflow: hidden;",
                                             shiny::imageOutput(
                                               outputId = "heatmap_animation",
                                               width = "100%",
                                               height = "auto"))
                                             ))))),
                   
                   # Place new tab after UPLOAD DATA
                   target = "Upload Data",
                   position = "after"
  )
}



# Insert tab for Interactive Site Map
insertSiteMap <- function() {
  
  # Dynamically insert new REGIONAL ANALYSIS tab
  shiny::insertTab(inputId = "main_tabs",
                   shiny::tabPanel("Site Map",
                                   value = paste("Site Map"),
                                   shiny::tags$h2("Interactive Site Map"),
                                   leaflet::leafletOutput("site_map",
                                                          width = "80%",
                                                          height = "500px")),
                   
                   # Place new tab after UPLOAD DATA
                   target = "Upload Data",
                   position = "after"
  )
}