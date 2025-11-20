tableDef_tab <- function(){
    tabItem(
    tabName = "tableDef_tab",
    #DATE SELECTION
    box(
      title = "Select Date", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      
      div(
        style = "display: inline-block; width: 100%;",
        div(
          style = "display: inline-block; width: 39.5%;",
          dateInput("adTabDefLog_from_date", "From:", value = Sys.Date() - 150)
        ),
        # To Date Input
        div(
          style = "display: inline-block; width: 39.5%;",
          dateInput("adTabDefLog_to_date", "To:", value = Sys.Date())
        ),
        div(
          style = "display: inline-block; width: 20%; margin-bottom:-5px",
          actionButton("adTabDefLog_fetch_data", "Fetch Data", width="100%", status = "danger")
        )
      )
    ),

    fluidRow(
      tabBox(## Tab box ----
        title = "AD Table Def Log",
        width = 12,
        type = "tabs",
        status = "olive",
        solidHeader = TRUE,
        
        tabPanel(
          "TABLE",
          DTOutput("AdTabDefLog_TABLE"),
          downloadButton("AdTabDefLog_DNLD", "Download")
        )
      )

    
  )
  )
}