library(shiny)
library(bs4Dash)
library(readr)



internalUserSummary_tab <- function(){
  
  tabItem(
    tabName = "internalUserSummary_tab",
    box(
      title = "Internal User", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      uiOutput("intUsrSummaryCall_badge"),
      ## Info boxes ----
      fluidRow(
        
        column(
          width = 12,
          infoBoxOutput("IUS_TtlUsrNum", width = 12)
        ),
        
        column(
          width = 6,
          infoBoxOutput("IUS_ActiveUsrNum", width = 12)
        ),

        column(
          width = 6,
          infoBoxOutput("IUS_InactiveUsrNum", width = 12)
        )
      )
    
    ),
    box(
          title = "Logins",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          div(
            style = "display: inline-block; width: 100%;",
            # From Date Input
            div(
              style = "display: inline-block; width: 39.5%;",
              dateInput("intUsersLogSummary_from_date", "From:", value = Sys.Date() - 150)
            ),
            # To Date Input
            div(
              style = "display: inline-block; width: 39.5%;",
              dateInput("intUsersLogSummary_to_date", "To:", value = Sys.Date())
            ),
            div(
              style = "display: inline-block; width: 20%; margin-bottom:-5px",
              actionButton("int_usersLogSummary_fetch_data", "Fetch Data", width="100%", status = "danger")
            )
          ),
          
           ## Info boxes ----
    fluidRow(
      
      column(
        width = 6,
        infoBoxOutput("IUS_usersLog_totalNumRes", width = 12)
      ),
      
      column(
        width = 6,
        
        infoBoxOutput("IUS_usersLog_totalNumUsers", width = 12)
      ),
      column(
        width = 6,
        
        infoBoxOutput("IUS_lginDataRefNumUsers", width = 12)
      ),
      column(
        width = 6,
        
        infoBoxOutput("IUS_lginLvlRefNumUsers", width = 12)
      )
    ),
    pickerInput(
            "intLog_timePeriod",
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
    plotlyOutput("plot_bar_intSummaryLogin")
          
    ),
    fluidRow(
      sortable(
        width = 6,
        box(
          title = "Login per Data Ref:",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_bar_intUserSummaryLoginPerDataRef")
          
        )
      ),

      sortable(
        width = 6,
        box(
          title = "Login per Level Ref:",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_bar_intUserSummaryLoginPerLvlRef")
          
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
          
          plotlyOutput("plot_pie_IUS_LoginFrom")
          
        )
      ),

      # sortable(
      #   width = 6,
      #   box(
      #     title = "Location Tree",
      #     width = 12,  
      #     status = "olive",
      #     collapsible = TRUE,
      #     maximizable = TRUE,
          
          
      #   )
      # ),
      # sortable(
      #   width = 6,
      #   box(
      #     title = "Mapped Users",
      #     width = 12,  
      #     status = "olive",
      #     collapsible = TRUE,
      #     maximizable = TRUE,

      #     textInput("selected_node", "Selected Node", value = "")
          
      #   )
      # )
      
    )


    
    
    
  )
  
}
