## -------------------------------------------------------------------------- ##
## Author:     K.S. Geist
## Date:       18 December 2026
## Purpose:    User interface (frontend) script for the variable screening & selection module
## TO RUN:
#### REQUIRES `App.R`: shinyApp(ui = ui, server = server)

## DEVELOPER NOTES:

#### Creates a dropdown to which readmision conditions should be used for outcomes
#### Provides status and help messages 
#### Displays a summary table

## -------------------------------------------------------------------------- ##

## -------------------------------------------------------------------------- ##
## Purpose: User interface for CMS variable screening and selection
## -------------------------------------------------------------------------- ##

screeningUI <- function(id) {
  
  ## extract namespace
  ns <- NS(id)
  
  tagList(
    
    h4("Screen Variables"),
    
    helpText(
      "Screen pivoted datasets for excessive missingness (generally defined as greater than 30%) and zero variance. Facility identifiers and protected structural fields are retained automatically, as well as some predictors of common interest."),
    
    h5("Choose the maximum percent missingness you are willing to accept. Zero variance is returned automatically."),
    
    ## Create a slider for the user to choose proportion missingness to accept; default 30%
    sliderInput(
      inputId = ns("maxMissing"),
      label = "Maximum allowable missingness:",
      min = 0,
      max = 1,
      value = 0.30,
      step = 0.05
      #post = "%"
    ),
    
    ## Create an action button for the screening to commence
    actionButton(
      inputId = ns("screen"),
      label = "Run Variable Screening",
      icon = icon("filter"),
      class = "btn-primary"
    ),
    
    tags$hr(),
    
    h4("Screening Results"),
    
    ## Display area for the screening results
    tableOutput(ns("screeningResults")),
    
    tags$hr(),
    
    ## Display area for the dynamically produced variable options
    h4("Select Variables to Retain"),
    
    helpText(
      "Choose the variables you want to retain in each dataset. Facility ID, protected geographic fields, and some predictors are retained automatically, so take note of their proportion missingness.",
      "Datasets without selected variables will be omitted from downstream joins and analyses."
    ),
    
    ## Present the available fields
    uiOutput(ns("availableFieldsUI")),
    
    ## And then create the action button to save the variable selections
    actionButton(
      inputId = ns("selectFields"),
      label = "Save Variable Selections",
      icon = icon("check"),
      class = "btn-primary"
    ),
    
    tags$hr(),
    
    h4("Variable Selection Results"),
    
    verbatimTextOutput(ns("selectionSummary")),
    
    tags$hr(),
    
    ## Also creates the option to download (remove once we get to joining)
    h4("Export Processed Data"),
    
    helpText(
      "Export each selected dataset as an individual CSV and Rdata file. ",
      "Files will be saved to the `root/data/processed` directory."
    ),
    
    ## Create the action button
    actionButton(
      inputId = ns("exportData"),
      label = "Export Selected Datasets",
      icon = icon("download"),
      class = "btn-success"
    ),
    
    verbatimTextOutput(ns("exportSummary"))
    
  )
}