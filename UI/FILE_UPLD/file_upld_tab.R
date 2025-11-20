library(shiny)
library(bs4Dash)
library(readr)

file_upld_tab <- function(){
 
  
  
  tabItem(
    tabName = "file_upld_tab",
    
    
    #DATE SELECTION
    box(
      title = "Select Date", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("fl_from_date", "From:", value = Sys.Date() - 150)),
      # To Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("fl_to_date", "To:", value = Sys.Date())),
      div(
        style = "display: inline-block; width: 20%; margin-bottom:-5px",
        actionButton("fl_fetch_data", "Fetch Data", width="100%", status = "danger"))
    ),
    
     
    
    ## Info boxes ----
    fluidRow(
      
      column(
        width = 6,
        infoBoxOutput("totalNumFlUp", width = 12)
      ),
      
      column(
        width = 6,
        
        infoBoxOutput("totalFlSz", width = 12)
      )
    ),
    
    
    fluidRow(
      sortable(
        width = 6,
        box(
          title = "Module and App Wise File Upload",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          
          plotlyOutput("plot_pie_per_mod")
        )
      ),
      sortable(
        width = 6,
        box(
          title = "File Type Wise File Upload",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          
          plotlyOutput("plot_bar_per_typ")
        )
      ),
      sortable(
        width = 12,
        box(
          title = "File upload per Source per Module",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          
          plotlyOutput("plot_bar_mod_per_source")
        )
      )
      
    ),
    ## Tab box ----
    tabBox(
      title = "Data",
      width = 12,
      type = "tabs",
      status = "olive",
      solidHeader = TRUE,
      
      
      tabPanel(
        "File Details",
        DTOutput("FL_TABLE"),
        downloadButton("fl_download_csv", "Download")
      )
    )
    
    
  )
}
