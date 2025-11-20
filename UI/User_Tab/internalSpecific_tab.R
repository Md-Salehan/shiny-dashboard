library(shiny)
library(bs4Dash)
library(readr)



internalSpecific_tab <- function(){

  tabItem(
    tabName = "intSp_tab",
    #DATE SELECTION
    box(
      title = "Select Date and User", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      uiOutput("intUserDtlCall_spTab_badge"),
      div(
          style = "display: inline-block; width: 100%;",
          pickerInput(
            inputId = "intUser_autocomplete",
            label = "Search and select user",
            choices = NULL, # Initially no choices, populated dynamically
            multiple = FALSE,
            options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
          )
      ),
      div(
        style = "display: inline-block; width: 100%;",
        div(
          style = "display: inline-block; width: 39.5%;",
          dateInput("intUserSp_from_date", "From:", value = Sys.Date() - 150)
        ),
        # To Date Input
        div(
          style = "display: inline-block; width: 39.5%;",
          dateInput("intUserSp_to_date", "To:", value = Sys.Date())
        ),
        div(
          style = "display: inline-block; width: 20%; margin-bottom:-5px",
          actionButton("intUserSp_fetch_data", "Fetch Data", width="100%", status = "danger")
        )
      )
    ),

    fluidRow(
      sortable(
        width = 12,
        box(
          title = "Logins", 
          width = 12, 
          status = "olive",
          collapsible = TRUE, 
          maximizable = TRUE,
          pickerInput(
            "intSp_timePeriod",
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
          uiOutput("intUserLogCall_spTab_badge"),
          column(
            width = 12,
            infoBoxOutput("intSp_lastLogin", width = 12)
          ),
          plotlyOutput("plot_bar_intSpLogin")
        )
    ),

    sortable(
        width = 12,
        box(
          title = "Active Period", 
          width = 12, 
          status = "olive",
          collapsible = TRUE, 
          maximizable = TRUE,
          # pickerInput(
          #   "intSp_ActTimePeriod",
          #   "Select Time Period:",
          #   choices = list(
          #     "Daily" = "Daily",
          #     "Monthly" = "Monthly",
          #     "Yearly" = "Yearly"
          #   ),
          #   selected = "Monthly",
          #   multiple = FALSE,
          #   options = pickerOptions(liveSearch = FALSE, actionsBox = FALSE)
          # ),
          uiOutput("intUserActLogCall_spTab_badge"),

          plotlyOutput("plot_line_intSpActLogPeriod")
        )
    ),

    sortable(
        width = 12,
        box(
          title = "Logins Attemps", 
          width = 12, 

          status = "olive",
          collapsible = TRUE, 
          maximizable = TRUE,
          pickerInput(
            "intSpLogAttp_timePeriod",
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
          uiOutput("intUserLogAttpCall_spTab_badge"),
          plotlyOutput("plot_bar_intSpLogAttp")
        )
    ),

    sortable(
      width = 6,
      box(
        title = "Locations Mapping", 
        width = 12, 
        status = "olive",
        collapsible = TRUE, 
        maximizable = TRUE,

        uiOutput("locMappedCall_spTab_badge"),
        column(
          width = 12,
          infoBoxOutput("intSp_NumLocMaped", width = 12)
        ),
        tabPanel(
          "List",
          DTOutput("intSp_LocMaped_TABLE"),
          downloadButton("intSp_LocMaped_download", "Download")
        )

      )
    ),

    sortable(
      width = 6,
      box(
        title = "Role Mapping", 
        width = 12, 
        status = "olive",
        collapsible = TRUE, 
        maximizable = TRUE,

        uiOutput("roleMappedCall_spTab_badge"),
        column(
          width = 12,
          infoBoxOutput("intSp_NumRoleMaped", width = 12)
        ),
        tabPanel(
          "List",
          DTOutput("intSp_RoleMaped_TABLE"),
          downloadButton("intSp_RoleMaped_download", "Download")
        )

      )
    ),

    box(
      title = "User Role Menu Mapped Data", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      uiOutput("roleMenuMapped_spTab_badge"),
      div(
          style = "display: inline-block; width: 100%;",
          pickerInput(
            inputId = "userRole_autocomplete",
            label = "Search and select role",
            choices = NULL, # Initially no choices, populated dynamically
            multiple = FALSE,
            options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
          )
      ),

        column(
          width = 12,
          infoBoxOutput("intSp_NumRoleMenuMapped", width = 12)
        ),
        tabPanel(
          "List",
          DTOutput("intSp_RoleMenuMapped_TABLE"),
          downloadButton("intSp_RoleMenuMapped_download", "Download")
        )
      
    ),

    sortable(
      width = 6,
      uiOutput("intPwdCall_spTab_badge"),
      tabBox(
           title = "TABLE",
           width = 12,
           type = "tabs",
           status = "olive",
           solidHeader = TRUE,
           tabPanel(
             "Last Password Change",
             DTOutput("intPwd_spTab_TABLE"),
             downloadButton("intPwd_spTab_download", "Download")
           )
      )
    )
    )
    
  )
}
