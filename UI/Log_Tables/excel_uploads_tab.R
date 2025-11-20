
excel_uploads_tab <- function(){
    tabItem(
        tabName = "excel_Upload_Log",
        #DATE SELECTION
        box(
            title = NULL, 
            width = 12,  
            collapsible = FALSE, 
            maximizable = FALSE,
            # uiOutput("module_exlLogTab_badge"),
            # div(
            #     style = "display: inline-block; width: 100%;",
            #     pickerInput(
            #         inputId = "module_exlLogTab_autocomplete",
            #         label = "Search and select Module",
            #         choices = NULL, # Initially no choices, populated dynamically
            #         multiple = FALSE,
            #         options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
            #     )
            # ),
            # uiOutput("app_exlLogTab_badge"),
            # div(
            #     style = "display: inline-block; width: 100%;",
            #     pickerInput(
            #         inputId = "app_exlLogTab_autocomplete",
            #         label = "Search and select App Name",
            #         choices = NULL, # Initially no choices, populated dynamically
            #         multiple = FALSE,
            #         options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
            #     )
            # ),
            # From Date Input
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("exlLog_from_date", "From:", value = Sys.Date() - 150)),
            # To Date Input
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("exlLog_to_date", "To:", value = Sys.Date())),
            div(
                style = "display: inline-block; width: 20%; margin-bottom:-5px",
                actionButton("exlLog_fetch_data", "Fetch Data", width="100%", status = "danger")
                )
        ),

# inside UI
# fluidRow(
#   valueBoxOutput("vb_total_imports"),
#   valueBoxOutput("vb_total_records"),
#   valueBoxOutput("vb_total_errors"),
#   valueBoxOutput("vb_success_rate")
# ),

 ## Info boxes start ----
    fluidRow(
      column(
        width = 4,
        infoBoxOutput("vb_total_imports", width = 12)
      ),
      column(
        width = 4,
        infoBoxOutput("vb_total_records", width = 12)
      ),
      column(
        width = 4,
        infoBoxOutput("vb_total_errors", width = 12)
      ),
      #  column(
      #   width = 3,
      #   infoBoxOutput("vb_success_rate", width = 12)
      # ),

    ),

    fluidRow(
        sortable(
        width = 6,
        box(
          title = "Module Wise Excel Uploads",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          plotlyOutput("plot_excel_uploads_modulewise_pie")
        )
      ),
       sortable(
        width = 6,
        box(
          title = "User Wise Excel Uploads",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          plotlyOutput("plot_userwise_imports")
        )
      ),
      sortable(
        width = 6,
        box(
          title = "Device Wise Excel Uploads",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          plotlyOutput("plot_devicewise_imports")
        )
      ),
      # sortable(
      #   width = 6,
      #   box(
      #     title = "obj frequency",
      #     width = 12,
      #     status = "olive",
      #     collapsible = TRUE,
      #     maximizable = TRUE,
      #     plotlyOutput("plot_obj_frequency")
      #   )
      # ),

       sortable(
        width = 12,
        box(
          title = "Message Per Form ( Within Selected Date )",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          pickerInput(
            "Email_UploadData_timePeriod",
            "Select Time Period:",
            choices = list(
              "Daily" = "Daily",
              "Weekly" = "Weekly",
              "Monthly" = "Monthly"
            ),
            selected = "Monthly",
            multiple = FALSE,
            options = pickerOptions(liveSearch = FALSE, actionsBox = FALSE)
          ),
          plotlyOutput("plot_bar_Emailwise")
        )
      )

    ),


  
  # fluidRow(
  #   column(
  #     6,
  #     plotlyOutput("plot_obj_frequency")   # Object Upload Frequency
  #   ),
  #   column(
  #     6,
  #     plotlyOutput("plot_obj_rowcount")    # Row Count per Object
  #   )
  # ),
  
  # fluidRow(
  #   column(
  #     12,
  #     DTOutput("table_obj_summary")       # Detailed table of objects
  #   )
  # ),

        tabBox(
          title = "TABLE",
          width = 12,
          type = "tabs",
          status = "olive",
          solidHeader = TRUE,
          
          
          tabPanel(
            "Exel Upload Log Table",
            DTOutput("exlLog_table"),
            downloadButton("exlLog_table_dwnld", "Download")
          )
        )## Tab box end----
    )
}