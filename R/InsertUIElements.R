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
                         shiny::tags$h4("Realized p-value:"),
                         shiny::verbatimTextOutput("calcResult")
                       ),
                       
                       # Main panel for displaying outputs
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
                                       shiny::numericInput("entry", "Entry Presence", value = 9),
                                       shiny::numericInput("decline", "Decline Presence", value = 5),
                                       shiny::numericInput("duration", "Duration of Decline (Number of Time Bins)", value = 1),
                                       shiny::numericInput("nit", "Number of Iterations", value = 10000),
                                       shiny::actionButton("calcButton", "Calculate"),
                                       shiny::tags$hr(),
                                       shiny::tags$h4("Realized p-value:"),
                                       shiny::verbatimTextOutput("calcResult")
                                     ),
                                     
                                     # Main panel for displaying outputs
                                     shiny::mainPanel(
                                       #shiny::tags$h2("Interactive Site Map"),
                                       #leaflet::leafletOutput("site_map"),
                                       shiny::tags$h2("Animated Heat Map"),
                                       
                                       shiny::fluidRow(
                                         
                                         shiny::column(
                                           width = 12,
                                           
                                           
                                           
                                           shiny::downloadButton("downloadAnimation", "Download Animation"),
                                           
                                           # Animation controls below the image
                                           shiny::uiOutput("heatmap_controls"),
                                           
                                           # Time-bin slider
                                           shiny::uiOutput("time_slider"),
                                          
                                            # Heatmap image
                                           shiny::tags$div(
                                             style = "width: 100%; max-width: 100%; overflow: hidden;",
                                             shiny::imageOutput(
                                               outputId = "heatmap_animation",
                                               width = "100%",
                                               height = "auto"
                                             )
                                           )
                                           
                                           
                                           
                                         )
                                         
                                       )
                                       
                                     ))),
                   
                   # Place new tab after UPLOAD DATA
                   target = "Upload Data",
                   position = "after"
  )
}