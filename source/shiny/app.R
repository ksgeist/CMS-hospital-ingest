## -------------------------------------------------------------------------- ##
## Author:     K.S. Geist
## Date:       14 December 2026
## Purpose:    Application script to deploy CMS hospital ingestion modules
## TO RUN:
#### shinyApp(ui = ui, server = server)

## DEVELOPER NOTES:

## -------------------------------------------------------------------------- ##

# SETUP ----------------------------------------------------------------------
## Install pacman if it's missing:
if (!requireNamespace("pacman", quietly = TRUE)) { install.packages("pacman") }

## Load the packages needed
pacman::p_load(tidyverse,
               shiny,
               shinyjs
)

## Source application modules ------------------------------------------------
source("../backend/retrieveCMShospitalAPI.R")
source("../backend/cleanJoinCMS.R")




# source("source/shiny/dataSelectionUI.R")
source("dataSelectionUI.R")
# source("source/shiny/dataSelectionServer.R")
source("dataSelectionServer.R")

# source("source/shiny/dataCleaningUI.R")
source("dataCleaningUI.R")
# source("source/shiny/dataCleaningServer.R")
source("dataCleaningServer.R")

# source("R/mod_measure_selection.R")
# source("R/mod_field_selection.R")
# source("R/mod_results.R")
# source("R/cms_backend.R") # Data loading happens only in response to user action

ui <- fluidPage(
  
  ## Declare shinyjs (needed for interactive toggles and exposures)
  useShinyjs(),
  
  ## Set title
  titlePanel("CMS Hospital Readmissions Data Ingestion & Preparation"),
  
  ## Set sidebar
  sidebarLayout(
    
    sidebarPanel(
      width = 3,
      
## SECTION 1 -----------------------------------------------------------------
      ## Start with the data selection; which datasets does the user want?
      dataSelectionUI("data"),
      
      hr(),

## SECTION 2 -----------------------------------------------------------------
      ## Time to clean the data!
      dataCleaningUI("data"),

      hr(),


## SECTION 3 -----------------------------------------------------------------

      h4("Data Configuration"),
      
      checkboxInput(
        inputId = "demo1",
        label = "Use Demo 1 configuration",
        value = FALSE
      ),
      
      actionButton(
        inputId = "load_data",
        label = "Load CMS Data",
        class = "btn-primary"
      ),
      
      hr(),

## SECTION 3 -----------------------------------------------------------------

      sliderInput(
        inputId = "maxMissing",
        label = "Maximum allowable missingness (%)",
        min = 0,
        max = 100,
        value = 30,
        step = 5
      ),
      
      actionButton(
        inputId = "prepare_data",
        label = "Prepare Selected Data",
        class = "btn-success"
      )
    ),
    
    mainPanel(
      width = 9,
      
      tabsetPanel(
        
        tabPanel(
          "Datasets",
          uiOutput("measure_selection_ui")
        ),
        
        tabPanel(
          "Fields",
          uiOutput("field_selection_ui")
        ),
        
        tabPanel(
          "Results",
          uiOutput("results_ui")
        )
        
      )
    )
  )
)

server <- function(input, output, session) {
  
    ## Dataset selection module:
    dataSelection <- dataSelectionServer(
      id = "data"
    )
    # # Data Selection Module
    # dataSelection <- dataSelectionServer(
    #   id = "data",
    #   demo1 = reactive(input$demo1)
    #   # loadTrigger = reactive(input$load_data)
    # )
    
    # Access the returned reactive values:
    # dataSelection$cmsData()
    # dataSelection$selectedDatasets()
    
}

shinyApp(ui = ui, server = server)
