library(shiny)
library(bs4Dash)
library(readr)



externalUserSummary_tab <- function(){
  
  tabItem(
    tabName = "externalUserSummary_tab",
    #DATE SELECTION
    box(
      title = "Select Date", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("extUserSummary_from_date", "From:", value = Sys.Date() - 300)
      ),
      # To Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("extUserSummary_to_date", "To:", value = Sys.Date())
      ),
      div(
        style = "display: inline-block; width: 20%; margin-bottom:-5px",
        actionButton("extUserSummary_fetch_data", "Fetch Data", width="100%", status = "danger")
      )
    ),
    ## Info boxes ----
      fluidRow(
        
        column(
          width = 12,
          infoBoxOutput("EUS_TtlUsrNum", width = 12)
        )
      ),
    fluidRow(
      sortable(
        width = 12,
        box(
          title = "User Registration Per Type ( Within Selected Date )",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          pickerInput(
            "EUS_RegData_timePeriod",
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
          plotlyOutput("plot_bar_EUS_UserRegPerTyp")
        )
      ),
      sortable(
        width = 6,
        box(
          title = "User Registration Per Type",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,

          plotlyOutput("plot_pie_extUserbyType")
          
        )
      ),
      sortable(
        width = 6,
        tabBox(
           title = "TABLE",
           width = 12,
           type = "tabs",
           status = "olive",
           solidHeader = TRUE,
           
           
           tabPanel(
             "Last User Registrations",
             DTOutput("EUS_lastUserRegistr_TABLE"),
             downloadButton("lastUserRegistr_download_csv", "Download")
           )
         )
      ),

      sortable(
        width = 6,
        box(
          title = "Users Registered with/without GSTIN",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          
          plotlyOutput("plot_pie_EUS_GSTIN")
        )
      ),
      sortable(
        width = 6,
        box(
          title = "User Login From",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_pie_EUSLogingFrom")
          
        )
      ),

      sortable(
        width = 12,
        box(
          title = "User Login",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          uiOutput("eusLogDataCall_badge"),
          pickerInput(
            "EUS_logData_timePeriod",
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
          plotlyOutput("plot_bar_EUS_UserLogin")
        )
      ),



      sortable(
      width = 12,
      box(
        title = "", 
        width = 12, 
        status = "olive",
        collapsible = TRUE, 
        maximizable = TRUE,

        div(
            style = "display: inline-block; width: 100%;",
            pickerInput(
              inputId = "extUser_autocomplete",
              label = "Search and select user",
              choices = NULL, # Initially no choices, populated dynamically
              multiple = FALSE,
              options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
            )
        ),

        fluidRow(
          box(
          title = "Location Mapping", 
          width = 6, 
          status = "lightblue",
          collapsible = FALSE, 
          maximizable = FALSE,
          uiOutput("locMappedCall_extTab_badge"),
          column(
            width = 12,
            infoBoxOutput("extSp_NumLocMaped", width = 12)
          ),
          tabPanel(
            "List",
            DTOutput("extSp_LocMaped_TABLE"),
            downloadButton("extSp_LocMaped_download", "Download")
          )
        ),

        box(
          title = "Role Mapping", 
          width = 6, 
          status = "lightblue",
          collapsible = FALSE, 
          maximizable = FALSE,
          uiOutput("roleMappedCall_extTab_badge"),
          column(
            width = 12,
            infoBoxOutput("extSp_NumRoleMaped", width = 12)
          ),
          tabPanel(
            "List",
            DTOutput("extSp_RoleMaped_TABLE"),
            downloadButton("extSp_RoleMaped_download", "Download")
          )
        )
        )
      )
    )
  )
)
  
}
