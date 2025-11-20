library(shiny)
library(bs4Dash)
library(readr)



internalUser_log_tab <- function(){
  
  tabItem(
    tabName = "internalUser_log_tab",
    #DATE SELECTION
    box(
      title = "Select Date", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("int_usersLog_from_date", "From:", value = Sys.Date() - 150)
      ),
      # To Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("int_usersLog_to_date", "To:", value = Sys.Date())
      ),
      div(
        style = "display: inline-block; width: 20%; margin-bottom:-5px",
        actionButton("int_usersLog_fetch_data", "Fetch Data", width="100%", status = "danger")
      )
    ),
    
    ## Info boxes ----
    fluidRow(
      
      column(
        width = 4,
        infoBoxOutput("int_usersLog_totalNumRes", width = 12)
      ),
      
      column(
        width = 4,
        
        infoBoxOutput("int_usersLog_totalNumUsers", width = 12)
      ),
      column(
        width = 4,
        
        infoBoxOutput("int_lginDataRefNumUsers", width = 12)
      ),
      column(
        width = 12,
        
        infoBoxOutput("int_lginLvlRefNumUsers", width = 12)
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
            "intLog_timePeriod",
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
          plotlyOutput("plot_bar_int_login")
          
        )
      ),
      sortable(
        width = 6,
        box(
          title = "Login per User Type:",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_bar_loginPerUserType")
          
        )
      ),
      
      sortable(
        width = 6,
        ## Tab box ----
        tabBox(
          title = "DATA",
          width = 12,
          type = "tabs",
          status = "olive",
          solidHeader = TRUE,
          
          
          tabPanel(
            "USERS LOGIN",
            DTOutput("int_usersLog_table"),
            downloadButton("int_usersLog_dwnld", "Download")
          )
        )## Tab box end----
      ),
      
      sortable(
        width = 6,
        box(
          title = "Login per Level Ref:",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_bar_int_loginPerLvlRef")
          
        )
      ),
      
      sortable(
        width = 6,
        box(
          title = "Login per Data Ref:",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_bar_int_loginPerDataRef")
          
        )
      ),
      
      sortable(
        width = 6,
        box(
          title = "Login From",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_pie_intUsersLogingType")
          
        )
      ),
      
      sortable(# table USERS List start
        width = 12,
        div(
          style = "display: inline-block; width: 100%;",
          pickerInput(
            inputId = "autocomplete_intUser",
            label = "Search and select user",
            choices = NULL, # Initially no choices, populated dynamically
            multiple = FALSE,
            options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
          )
        ),
       fluidRow(
         
         tabBox(
           title = "TABLE",
           width = 6,
           type = "tabs",
           status = "olive",
           solidHeader = TRUE,
           
           
           tabPanel(
             "Last Password Change",
             DTOutput("USERS_LAST_PWDCHNG_TABLE"),
             downloadButton("users_pwdchng_download_csv", "Download")
           )
         ),
         
         fluidRow(
           
           column(
             width = 6,
             infoBoxOutput("int_userTotalLogNum", width = 12)
           ),
           
           column(
             uiOutput("intLogCal_badge"),
             width = 6,
             infoBoxOutput("int_userTotalLogAttempNum", width = 12)
           )
         )
       )
      )# table USERS List end
      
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
        DTOutput("INT_USERS_LOG_ALLDATA_TABLE"),
        downloadButton("INT_USERS_LOG_ALLDATA_DNLD", "Download")
      )
    )## Tab box end----
    
    
  )
  
}
