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
               shinyjs,
               here,
               shinyFiles,
               purrr,
               snakecase
)

## Establish project paths
projectRoot <- normalizePath(
  file.path(here(), "..", ".."),  ## 2 levels up from current dir
  winslash = "/",
  mustWork = TRUE
)

## Set an explicit data directory that resolves for every user who installs/forks
## the application
datadir <- file.path(projectRoot, "data", "raw")

## Create data directory if it doesn't exist (silently)
dir.create(
  datadir,
  recursive = TRUE,
  showWarnings = FALSE
)

## Source application modules ------------------------------------------------
source("../backend/retrieveCMShospitalAPI.R")
source("../backend/tidyNjoin.R")
source("dataSelectionUI.R")
source("dataSelectionServer.R")
source("dataCleaningUI.R")
source("dataCleaningServer.R")
source("readmissionsUI.R")
source("readmissionsServer.R")
source("screeningUI.R")
source("screeningServer.R")

## UI Layout -----------------------------------------------------------------
ui <- fluidPage(
  
  ## Declare shinyjs (needed for interactive toggles and exposures)
  useShinyjs(),
  
  ## Set title
  titlePanel("CMS Hospital Readmissions Data Ingestion & Preparation"),
  
  ## Opting for horizontal panels right now:
  tabsetPanel(
      
      ## Handles API retrieval
      tabPanel(
        "Data Retrieval",
        dataSelectionUI("data")
      ),
      
      ## Handles cleaning and pivoting long-format tables
      tabPanel(
        "Data Cleaning & Pivoting",
        dataCleaningUI(
          id = "cleaning",
          datadir = datadir
        )
      ),
      
      ## Handles selection & formatting of the readmissions outcomes
      tabPanel(
        "Readmissions Outcomes",
        readmissionsUI("readmissions")
      ),
      
      ## Handles screening for zero variance and high missingness + variable selection
      tabPanel(
        "Screen & Select Variables",
        screeningUI("screening")
      )
    )
)

# Server side ----------------------------------------------------------------

server <- function(input, output, session) {
  
  ## Dataset retrieval module
  dataSelection <- dataSelectionServer(
    id = "data",
    datadir = datadir
  )
    
  ## Data cleaning & pivoting module
  dataCleaning <- dataCleaningServer(
    id = "cleaning",
    retrievedData = dataSelection$cmsData,
    datadir = datadir
  )
   
  ## Readmissions outcome module 
  readmissions <- readmissionsServer(
    id = "readmissions",
    cmsData = dataCleaning$cmsData
  )
  
  ## Screening & variable selection module
  screening <- screeningServer(
    id = "screening",
    cmsData = dataCleaning$cmsPivoted
  )
}

shinyApp(ui = ui, server = server)
