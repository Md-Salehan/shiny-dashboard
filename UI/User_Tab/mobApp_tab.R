mobApp_tab <- function(){
    tabItem(
    tabName = "mobApp_tab",
    #DATE SELECTION
    box(
      title = "Select Date", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("mobApp_from_date", "From:", value = Sys.Date() - 300)
      ),
      # To Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("mobApp_to_date", "To:", value = Sys.Date())
      ),
      div(
        style = "display: inline-block; width: 20%; margin-bottom:-5px",
        actionButton("mobApp_fetch_data", "Fetch Data", width="100%", status = "danger")
      )
    ),
    ## Info boxes ----
    fluidRow(
      column(
        width = 6,
        infoBoxOutput("MOB_TtlUsrLogNum", width = 12)
      ),
      column(
        width = 6,
        
        infoBoxOutput("MOB_TtlUsrNum", width = 12)
      )
    ),
    fluidRow(
        box(
          title = "App wise User login",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,

          pickerInput(
            "mobAppLog_timePeriod",
            "Select Time Period:",
            choices = list(
              "Daily" = "Daily",
              "Monthly" = "Monthly",
              "Yearly" = "Yearly"
            ),
            selected = "Monthly",
            multiple = FALSE,
            options = pickerOptions(liveSearch = FALSE, actionsBox = FALSE)
          ),
          plotlyOutput("plot_bar_mobAppLog")
          
        ),

        sortable(
        width = 6,
        box(
          title = "Total Login per App Type",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_pie_mobUserlogAppType")
          
        )
      ),

      sortable(
        width = 6,
        box(
          title = "Total No. of user App Wise", 
          width = 12, 
          status = "olive",
          collapsible = TRUE, 
          maximizable = TRUE,
          uiOutput("mobAppUserDtlCall_badge"),
          plotlyOutput("plot_pie_numOfUserPerApp")
        )
      ),

      sortable(
        width = 12,
        ## Tab box ----
        tabBox(
          title = "TABLE",
          width = 12,
          type = "tabs",
          status = "olive",
          solidHeader = TRUE,
          
          
          tabPanel(
            "List of Users",
            DTOutput("mobLogUser_table"),
            downloadButton("mobLogUser_dwnld", "Download")
          )
        )## Tab box end----
      ),

      sortable(
        width = 12,
        ## Tab box ----
        tabBox(
          title = "TABLE",
          width = 12,
          type = "tabs",
          status = "olive",
          solidHeader = TRUE,
          
          
          tabPanel(
            "Login Detail",
            DTOutput("lastApiAccess_table"),
            downloadButton("lastApiAccess_dwnld", "Download")
          )
        )## Tab box end----
      ),

      
    )



    )
}