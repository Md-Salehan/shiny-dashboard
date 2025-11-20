
mobUserLog_tab <- function(){
  tabItem(
    tabName = "mobUsersLog_tab",
    #DATE SELECTION
    box(
      title = "Select Date", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("mobUserLog_from_date", "From:", value = Sys.Date() - 150)
      ),
      # To Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("mobUserLog_to_date", "To:", value = Sys.Date())
      ),
      div(
        style = "display: inline-block; width: 20%; margin-bottom:-5px",
        actionButton("mobUserLog_fetch_data", "Fetch Data", width="100%", status = "danger")
      )
    ),
    
    ## Info boxes ----
    fluidRow(
      
      column(
        width = 6,
        infoBoxOutput("mobUserLog_totalNumRes", width = 12)
      ),
      
      column(
        width = 6,
        
        infoBoxOutput("mobUserLog_totalNumUsers", width = 12)
      )
    ),
    
    fluidRow(# fluidRow start
      sortable(
        width = 12,
        box(
          title = "Logins",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          pickerInput(
            "mobUserLog_timePeriod",
            "Select Time Period:",
            choices = list(
              "Last Day" = "lastDay",
              "Last Week" = "lastWeek",
              "Last 2 Weeks" = "last2Week",
              "Last Month" = "lastMonth",
              "This Year" = "thisYear"
            ),
            selected = "thisYear",
            multiple = FALSE,
            options = pickerOptions(liveSearch = FALSE, actionsBox = FALSE)
          ),
          plotlyOutput("plot_bar_appLog")
          
        )
      ),
      
      
      
      
      sortable(
        width = 6,
        box(
          title = "Register Type",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_pie_mobUserAppType")
          
        )
      ),
      
      sortable(
        width = 6,
        ## Tab box ----
        tabBox(
          title = "ALL DATA",
          width = 12,
          type = "tabs",
          status = "olive",
          solidHeader = TRUE,
          
          
          tabPanel(
            "USERS LOGIN",
            DTOutput("mobLogUser_table"),
            downloadButton("mobLogUser_dwnld", "Download")
          )
        )## Tab box end----
      ),
      
    ),# fluidRow end
    
    ## Tab box ----
    tabBox(
      title = "ALL DATA",
      width = 12,
      type = "tabs",
      status = "olive",
      solidHeader = TRUE,
      
      
      tabPanel(
        "USERS",
        DTOutput("MOB_USER_LOG_ALLDATA_TABLE"),
        downloadButton("MOB_USER_LOG_ALLDATA_DNLD", "Download")
      )
    )## Tab box end----
  )
  
  
}