adTable_tab <- function(){
    tabItem(
    tabName = "adTable_tab",
    #DATE SELECTION
    box(
      title = "Select Date and Audit Sequence No.", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      
      div(
        style = "display: inline-block; width: 100%;",
        div(
          style = "display: inline-block; width: 39.5%;",
          dateInput("adTab_from_date", "From:", value = Sys.Date() - 150)
        ),
        # To Date Input
        div(
          style = "display: inline-block; width: 39.5%;",
          dateInput("adTab_to_date", "To:", value = Sys.Date())
        ),
        div(
          style = "display: inline-block; width: 20%; margin-bottom:-5px",
          actionButton("adTab_fetch_data", "Fetch Data", width="100%", status = "danger")
        )
      ),
      div(
        style = "display: inline-block; width: 100%;",
        textInput(
          inputId = "auditSeqNo", 
          label = "Audit Seq No:", 
          placeholder = "[Optional]"
        )
      )
    ),

    fluidRow(
      tabBox(## Tab box ----
        title = "Ad Log Tab01",
        width = 6,
        type = "tabs",
        status = "olive",
        solidHeader = TRUE,
        
        tabPanel(
          "TABLE",
          tags$script(HTML("
          $(document).on('click', 'button.action-btn', function() {
            var row_id = $(this).data('row-id');
            Shiny.setInputValue('button_click', row_id, {priority: 'event'});
          });")),
          DTOutput("AdLogTab01_TABLE"),
          downloadButton("AdLogTab01_DNLD", "Download")
        )
      ),## Tab box end----
      sortable(
        width = 6,
        uiOutput("AdDataLog_badge"),
        tabBox(## Tab box ----
          title = "Data Log Tab01",
          width = 12,
          type = "tabs",
          status = "olive",
          solidHeader = TRUE,

          tabPanel(
            "TABLE",
            DTOutput("AdDataLogTab01_TABLE"),
            downloadButton("AdDataLogTab01_DNLD", "Download")
          )
        )## Tab box end----
      )
    ) 
  )
}