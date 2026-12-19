## -------------------------------------------------------------------------- ##
## Author:     K.S. Geist
## Date:       17 December 2026
## Purpose:    User interface (frontend) script for the data selection module
## TO RUN:
#### REQUIRES `App.R`: shinyApp(ui = ui, server = server)

## DEVELOPER NOTES:
#### Creates a dropdown for user input selection of CMS datasets from a 
#    predefined set available
#### Creates a check box for users to select an option to download a .Rdata file 
#### Provides help messages
#### Creates an action button to begin the API retrieval

## -------------------------------------------------------------------------- ##

dataSelectionUI <- function(id, datadir) {
  
  ns <- NS(id)
  
  tagList(
    
    h4("Select CMS Hospital Datasets"),
    
    ## Create some help text to give context to this choice.
    helpText(
      "By default, you will minimally download the readmissions and general hospital information files through the API. You can add other datasets for analysis."),
    
    tags$p(
      class = "small text-muted",
      tags$a(
        href = "https://data.cms.gov/provider-data/datasets?theme[0]=Hospitals",
        target = "_blank",
        "Need help deciding which ones? See the CMS Hospital Data Catalog"
      )
    ),
    
    ## This allows for the multiple selection feature
    selectizeInput(
      inputId = ns("datasets"),
      label = "Additional CMS datasets to include:",
      choices = NULL,
      selected = NULL,
      multiple = TRUE,
      options = list(
        plugins = list("remove_button"),
        placeholder = "Select CMS datasets"
      )
    ),
    
    ## Add a checkbox that allows the user to also save an .Rdata file (list of dataframes)
    checkboxInput(
      inputId = ns("saveRdata"),
      label = "Save a .RData file also",
      value = FALSE
    ),
    
    ## Create some help text to give context to this choice.
    helpText(
      "CSV files are always downloaded. Check this option to also save ",
      "the retrieved datasets as a .RData file."),
    
    ## Creates the retrieve data button to launch rawCMS()
    actionButton(
      inputId = ns("retrieve"),
      label = "Begin API Retrieval",
      icon = icon("download"),
      class = "btn-primary"
    ),
    
    ## Create some help text to give context to this choice.
    helpText(
      "NOTE: If all datasets are chosen, API calls can take over an hour on some connections. "
    )
    
  )
}
