library(shiny)
library(bs4Dash)
library(readr)

otp_Tab <- function(){
  
  
  tabItem(
    tabName = "otp",
    
    
    #DATE SELECTION
    box(
      title = "Select Date", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("from_date", "From:", value = Sys.Date() - 100)
      ),
      # To Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("to_date", "To:", value = Sys.Date())
      ),
      div(
        style = "display: inline-block; width: 20%; margin-bottom:-5px",
        actionButton("fetch_data", "Fetch Data", width="100%", status = "danger")
      )
    ),
    
    
    ## Info boxes ----
    fluidRow(
      
      column(
        width = 4,
        infoBoxOutput("totalNumOtp", width = 12)
      ),
      
      column(
        width = 4,
        
        infoBoxOutput("totalValidOtp", width = 12)
      ),
      
      column(
        width = 4,
        infoBoxOutput("totalunValidOtp", width = 12)
      )
    ),
    
    
    
    
    
    
    fluidRow(
      sortable(
        width = 12,
        
        box(
          title = "Number of OTPs by Type", 
          width = 12, 
          status = "olive",
          collapsible = TRUE, 
          maximizable = TRUE,
          
          plotlyOutput("plot_numOfOtpByType")
        )
      ),
      
      sortable(
        width = 6,
        box(
          title = "SMS used by Form and App",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_pie_otpByFormAndApp")
          
        )
      ),
      sortable(
        width = 6,
        box(
          title = "plot_otp_per_day_by_source",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          fluidRow(
            column(4, actionButton("btn_daily", "Daily", class = "btn-primary")),
            column(4, actionButton("btn_monthly", "Monthly", class = "btn-primary")),
            column(4, actionButton("btn_yearly", "Yearly", class = "btn-primary"))
          ),
          
          plotlyOutput("plot_otp_per_day_by_source")
        )
      )
      
      
      # ,
      # sortable(
      #   width = 12,
      #   box(
      #     title = "plot_otp_per_day_by_source",
      #     width = 12,  
      #     status = "olive",
      #     collapsible = TRUE,
      #     maximizable = TRUE,
      #     fluidRow(
      #       column(4, actionButton("btn_daily", "Daily", class = "btn-primary")),
      #       column(4, actionButton("btn_monthly", "Monthly", class = "btn-primary")),
      #       column(4, actionButton("btn_yearly", "Yearly", class = "btn-primary"))
      #     ),
          
      #     plotlyOutput("plot_bar_otp_per_day_by_source")
      #   )
      # )
    ),
    
    ## Tab box ----
    tabBox(
      title = "Data",
      width = 12,
      type = "tabs",
      status = "olive",
      solidHeader = TRUE,
      
      
      tabPanel(
        "SUT_OTP_CRL_DATA",
        DTOutput("OPT_TABLE"),
        downloadButton("otp_download_csv", "Download")
      )
    )## Tab box end----
    
    
  )
}
