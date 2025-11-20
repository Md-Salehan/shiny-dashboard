library(shiny)
library(bs4Dash)
library(tidyverse)
library(plotly)
# library(leaflet)
library(DT)
library(lubridate)
library(httr)
library(jsonlite)

library(shinyjs)
# library(future)
# library(promises)
# library(magrittr)
library(shinyWidgets)

# need To Install on server
# library(shinyTree)

plot_colour <- "#8965CD"

OTP_APP_ID <- "SUA00769"
FILE_UPLD_APP_ID <- "SUA00768"
USERS_APP_ID <- "SUA00779"
EXT_USER_APP_ID <- "SUA00796"

# OTP_URL <- "http://192.168.0.44/SuV4Sa/SUF00174/getDbOtpDtl"
# FILE_UPLD_URL <- "http://192.168.0.44/SuV4Sa/SUF00174/getDbFileUpldDtl"

OTP_URL <- "http://111.93.217.78/SuV4SaTst/SUF00174/getDbOtpDtl"
FILE_UPLD_URL <- "http://111.93.217.78/SuV4SaTst/SUF00174/getDbFileUpldDtl"
USERS_URL <- "http://192.168.0.44/SuV4Sa/SUF00174/getDbAppUserLogDtl"
EXT_USERS_URL <- "http://192.168.0.44/SuV4Sa/SUF00174/getExternalAppUserLogDtl"

# SERVER_URL <- "http://192.168.0.44/SuV4Sa"

# getwd()
# setwd("C:/Users/SCPL/Desktop/SU_DASHBOARD/")



# view(pwdchg_masterTable)

source("./global.R")
# import UI
source("./UI/OTP_Tab/otp_tab.R")
source("./UI/FILE_UPLD/file_upld_tab.R")
# source("./UI/User_Tab/user_tab.R")
source("./UI/User_Tab/internalUser_tab.R")
source("./UI/User_Tab/externalUser_tab.R")
source("./UI/User_Tab/mobUser_tab.R")
source("./UI/User_Tab/internalUserSummary_tab.R")
source("./UI/User_Tab/internalSpecific_tab.R")
source("./UI/User_Tab/externalUserSummary_tab.R")
source("./UI/User_Tab/mobApp_tab.R")
source("./UI/User_Tab/mobAppSpecific_tab.R")
source("./UI/User_Tab/adTable_tab.R")
source("./UI/AdLog_Tab/TableDef.ui.R")
source("./UI/Log_Tables/excel_uploads_tab.R")
source("./UI/Log_Tables/whatsapp_log_tab.R")
source("./UI/Log_Tables/FTMlog_tab.R")
source("./UI/Log_Tables/webservice_tab.R")
source("./UI/Log_Tables/FTMdetailsView_tab.R")
source("./UI/Log_Tables/email_OTP_log_view_tab.R")

# import Server
source("./Server/OTP_Server/otp_tab_server.R")
source("./Server/File_Upld_Server/file_upld_tab_server.R")
# source("./Server/Users_Server/users_server.R")
source("./Server/Users_Server/internalUser_server.R")
source("./Server/Users_Server/externalUser_server.R")
source("./Server/Users_Server/mobUser_server.R")
source("./Server/Users_Server/internalUserSummary_Server.R")
source("./Server/Users_Server/internalSpecific_server.R")
source("./Server/Users_Server/externalUserSummary_server.R")
source("./Server/Users_Server/mobApp_server.R")
source("./Server/Users_Server/mobAppSpecific_server.R")
source("./Server/Users_Server/adTable_server.R")
source("./Server/AdLog_Server/TableDef.server.R")
source("./Server/Log_Tables/excel_uploads_server.R")
source("./Server/Log_Tables/whatsapp_log_server.R")
source("./Server/Log_Tables/FTMlog_server.R")
source("./Server/Log_Tables/webservice_server.R")
source("./Server/Log_Tables/FTMdetailsView_server.R")
source("./Server/Log_Tables/email_OTP_log_view_server.R")




# Define UI for application that draws a histogram
ui <- dashboardPage(
  dark = NULL,
  help = NULL,
  fullscreen = TRUE,
  useShinyjs(),
  title = "SU Dashboard",
  header = dashboardHeader(
    title = dashboardBrand(
      title = "SU Dashboard",
      image = "img/dashboard-color.png"
    )
  ),
  # Inject CSS to change the sidebar width
  tags$head(
    tags$style(HTML("
      .main-sidebar {
        width: 300px !important; /* Set the desired width */
      }
      .content-wrapper, .main-footer, .main-header {
        margin-left: 300px; /* Adjust margin to match the sidebar width */
      }
    "))
  ),
  sidebar = dashboardSidebar(
    sidebarMenu(
      id = "sidebarMenuid",

       menuItem(
        "OTP",
        icon = icon("comment-dots", class = "fas fa-comment-dots"),
        tabName = NULL, # `tabName` is not needed for menus with sub-items

        menuSubItem(
          "Mobile OTP",
          tabName = "otp"
        ),
        menuSubItem(
          "Email OTP",
          tabName = "email_OTP_log"
        )
      ),
      # menuItem(
      #   "OTP",
      #   tabName = "otp",
      #   icon = icon("comment-dots", class = "fas fa-comment-dots")
      # ),
      menuItem(
        "File Upload",
        tabName = "file_upld_tab",
        icon = icon("file-upload", class = "fas fa-file-upload")
      ),
      menuItem(
        "User",
        icon = icon("users", class = "fas fa-users"),
        tabName = NULL, # `tabName` is not needed for menus with sub-items

        menuSubItem(
          "Internal User Summary",
          tabName = "internalUserSummary_tab"
        ),
        menuSubItem(
          "Internal Specific User",
          tabName = "intSp_tab"
        ),
        menuSubItem(
          "External User Summary",
          tabName = "externalUserSummary_tab"
        ),
        menuSubItem(
          "Mobile App User",
          tabName = "mobApp_tab"
        ),
        menuSubItem(
          "Mobile Specific User",
          tabName = "mobAppSpecific_tab"
        )
      ),
      menuItem(
        "AD Log",
        icon = icon("bars", class = "fas fa-bars"),
        tabName = NULL, # `tabName` is not needed for menus with sub-items

        menuSubItem(
          "Data Change",
          tabName = "adTable_tab"
        ),
        menuSubItem(
          "Table Defination",
          tabName = "tableDef_tab"
        )
      ),
      menuItem(
        "Log View",
        icon = icon("comment-dots", class = "fas fa-comment-dots"),
        tabName = NULL, # `tabName` is not needed for menus with sub-items

        menuSubItem(
          "FTM Log",
          tabName = "ftmLog"
        ),
        menuSubItem(
          "WhatsApp log",
          tabName = "whatsappLog",
        ),
        menuSubItem(
          "Webservice log",
          tabName = "webserviceLog",
        ),
        menuSubItem(
          "Excel Upload log",
          tabName = "excel_Upload_Log",
        )
      )
      # menuItem(
      #   "Email OTP Log",
      #   tabName = "email_OTP_log",
      #   icon = icon("comment-dots", class = "fas fa-comment-dots")
      # )
    )
  ),
  controlbar = dashboardControlbar(),
  footer = dashboardFooter(),
  body = dashboardBody(
    # useShinyjs(),  # Initialize shinyjs for JavaScript use
    # tags$script(HTML("
    #   Shiny.addCustomMessageHandler('enableFetchButton', function(message) {
    #     $('#exlLog_fetch_data').prop('disabled', false);
    #     $('#exlLog_fetch_data').html('Fetch Data');
    #   });
    # ")),
    tabItems(
      otp_Tab(),
      file_upld_tab(),
      internalUserSummary_tab(),
      internalSpecific_tab(),
      externalUserSummary_tab(),
      mobApp_tab(),
      mobAppSpecific_tab(),
      adTable_tab(),
      tableDef_tab(),
      excel_uploads_tab(),
      whatsappLog_tab(),
      ftmLog_tab(),
      webserviceLog_tab(),
      ftmDetailsViewLog_tab(),
      email_OTP_log_view_tab()
    )
  )
)


# Define server logic required to draw a histogram
server <- function(input, output, session) {
  # Use observe or reactive to access session$clientData$url_search reactively
  # Reactive value to store the bearer token
  bearer_token <- reactiveVal("")
  SERVER_URL <- reactiveVal("")
  url_preFix <- reactiveVal("")

  # Observe the session URL and extract the 'authtoken' parameter
  observe({
    params <- shiny::parseQueryString(session$clientData$url_search)

    # Set bearer_token only if 'authtoken' exists
    if (!is.null(params$authtoken)) {
      bearer_token(params$authtoken)
      print("xxxxxxxxxxxxxxxxxxxxxxxxx")
      print(params$api_url_prefix)
      SERVER_URL(params$api_url_prefix)
    }

    # Retrieve components of the current URL
    hostname <- session$clientData$url_hostname
    port <- session$clientData$url_port
    pathname <- session$clientData$url_pathname
    protocol <- session$clientData$url_protocol

    # Construct the full URL
    url_preFix(paste0(protocol, "//", hostname, ":", port))
  })

  handle_otp_tab_Server(input, output, session, bearer_token, OTP_APP_ID, OTP_URL,SERVER_URL, plot_colour)

  handle_file_upld_tab_Server(input, output, session, bearer_token, FILE_UPLD_APP_ID, FILE_UPLD_URL,SERVER_URL, plot_colour, url_preFix)

  internalUserSummary_Server(input, output, session, bearer_token, USERS_APP_ID, USERS_URL,SERVER_URL, plot_colour)
  internalSpecific_server(input, output, session, bearer_token, USERS_APP_ID, USERS_URL,SERVER_URL, plot_colour)

  externalUsersSummary_Server(input, output, session, bearer_token, USERS_APP_ID, USERS_URL,SERVER_URL, plot_colour)

  mobApp_Server(input, output, session, bearer_token, USERS_APP_ID, USERS_URL,SERVER_URL, plot_colour)
  mobAppSpecific_Server(input, output, session, bearer_token, USERS_APP_ID, USERS_URL,SERVER_URL, plot_colour)

  adTable_Server(input, output, session, bearer_token, USERS_APP_ID, USERS_URL,SERVER_URL, plot_colour)
  tableDef_Server(input, output, session, bearer_token, USERS_APP_ID, USERS_URL,SERVER_URL, plot_colour)

  excelUploadLog_Server(input, output, session, bearer_token, SERVER_URL, plot_colour)
  whatsAppLog_Server(input, output, session, bearer_token, SERVER_URL, plot_colour)
  ftmLog_Server(input, output, session, bearer_token, SERVER_URL, plot_colour)
  webserviceLog_Server(input, output, session, bearer_token, SERVER_URL, plot_colour)
  ftmDetailsViewLog_Server(input, output, session, bearer_token, SERVER_URL, plot_colour)
  emailOTP_log_view_server(input, output, session, bearer_token, SERVER_URL, plot_colour)
}


# Run the application
shinyApp(ui = ui, server = server)
