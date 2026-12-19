## -------------------------------------------------------------------------- ##
## Author:     K.S. Geist
## Date:       18 December 2026
## Purpose:    User interface (frontend) script for the readmissions (outcome) prep module
## TO RUN:
#### REQUIRES `App.R`: shinyApp(ui = ui, server = server)

## DEVELOPER NOTES:
#### Creates a dropdown to which readmision conditions should be used for outcomes
#### Provides status and help messages 
#### Displays a summary table

## -------------------------------------------------------------------------- ##

readmissionsUI <- function(id) {
  
  ## namespace extraction
  ns <- NS(id)
  
  
  tagList(
    
    h4("Prepare Readmissions Outcomes"),
    
    helpText(
      "Select the readmissions outcomes to retain. ",
      "You may select one or more conditions."
    ),
    
    ## Input from user for conditions
    selectizeInput(
      inputId = ns("conditions"),
      label = "Readmissions conditions:",
      choices = c(
        "Pneumonia (PN)" = "PN",
        "Chronic Obstructive Pulmonary Disease (COPD)" = "COPD",
        "Total Hip/Knee Arthroplasty (HIP-KNEE)" = "HIP-KNEE",
        "Acute Myocardial Infarction (AMI)" = "AMI",
        "Heart Failure (HF)" = "HF",
        "Coronary Artery Bypass Graft (CABG)" = "CABG"
      ),
      selected = NULL,
      multiple = TRUE,
      options = list(
        plugins = list("remove_button"),
        placeholder = "Select one or more conditions"
      )
    ),
    
    ## Action button to process 
    actionButton(
      inputId = ns("process"),
      label = "Process Readmissions Data",
      icon = icon("check"),
      class = "btn-primary"
    ),
    
    tags$hr(),
    
    ## Area for the summary table:
    h4("Readmissions Processing Results"),
    uiOutput(ns("resultsUI"))
  )
}
