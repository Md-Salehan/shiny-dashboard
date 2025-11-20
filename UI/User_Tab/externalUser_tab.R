library(shiny)
library(bs4Dash)
library(readr)



externalUser_log_tab <- function(){
  tabItem(
    tabName = "extUsers_log_tab",
    
    #DATE SELECTION
    box(
      title = "Select Date", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("ext_users_from_date", "From:", value = Sys.Date() - 300)
      ),
      # To Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("ext_users_to_date", "To:", value = Sys.Date())
      ),
      div(
        style = "display: inline-block; width: 20%; margin-bottom:-5px",
        actionButton("ext_users_fetch_data", "Fetch Data", width="100%", status = "danger")
      )
    ),
    
    ## Info boxes ----
    fluidRow(
      
      column(
        width = 4,
        infoBoxOutput("ext_totalNumRes", width = 12)
      ),
      
      column(
        width = 4,
        
        infoBoxOutput("ext_totalNumUsers", width = 12)
      ),
      column(
        width = 4,
        
        infoBoxOutput("ext_lginDataRefNumUsers", width = 12)
      ),
      column(
        width = 12,
        
        infoBoxOutput("ext_lginLvlRefNumUsers", width = 12)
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
            "extLog_timePeriod",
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
          plotlyOutput("plot_bar_login")
          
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
            DTOutput("login_ext_user_table"),
            downloadButton("login_ext_user_dwnld", "Download")
          )
        )## Tab box end----
      ),
      
      
      
      
      sortable(
        width = 6,
        box(
          title = "Login From",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_pie_extUsersLogingType")
          
        )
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
        DTOutput("EXT_USERS_ALLDATA_TABLE"),
        downloadButton("EXT_USERS_ALLDATA_DNLD", "Download")
      )
    )## Tab box end----
    
    
  )
 
  
}


externalUser_reg_tab <- function(){
  tabItem(
    tabName = "extUsers_reg_tab",
    #DATE SELECTION
    box(
      title = "Select Date", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("ext_usersReg_from_date", "From:", value = Sys.Date() - 100)
      ),
      # To Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("ext_usersReg_to_date", "To:", value = Sys.Date())
      ),
      div(
        style = "display: inline-block; width: 20%; margin-bottom:-5px",
        actionButton("ext_usersReg_fetch_data", "Fetch Data", width="100%", status = "danger")
      )
    ),
    
    ## Info boxes ----
    fluidRow(
      
      column(
        width = 6,
        infoBoxOutput("ext_usersReg_totalNumRes", width = 12)
      ),
      
      column(
        width = 6,
        
        infoBoxOutput("ext_usersReg_totalNumUsersType", width = 12)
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
            "extReg_timePeriod",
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
          plotlyOutput("plot_bar_extReg")
          
        )
      ),
     
    
      
     
      sortable(
        width = 12,
        box(
          title = "Register Type",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_pie_extUsersRegType")
          
        )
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
        DTOutput("EXT_USERS_REG_ALLDATA_TABLE"),
        downloadButton("EXT_USERS_REG_ALLDATA_DNLD", "Download")
      )
    )## Tab box end----
  )
  
  
}