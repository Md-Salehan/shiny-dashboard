callApi<-function(api_body, api_url,api_data, token, badgeState=FALSE,session, onCallEnd=FALSE){
  # Perform the async call
    later::later(function() {
      # Ensure token is available
      req(token)


      # Make the POST request with Bearer token
      response <- POST(
        api_url,
        body = toJSON(api_body, auto_unbox = TRUE),
        encode = "json",
        add_headers(Authorization = paste("Bearer", token)), 
        content_type_json()
      )
      
      # Process the response
      if (status_code(response) == 200) {
        data <- content(response, "parsed", simplifyVector = TRUE)
        if (!is.null(data$content$qryRsltSet) & length(data$content$qryRsltSet)) {
          qry_data <- data$content$qryRsltSet
          qry_tibble <- as_tibble(qry_data)

          badgeState(list(visible = FALSE, text = "", exist= FALSE))
          api_data(qry_tibble)  # Update reactive value within main reactive context
        } else {
          api_data(tibble())
          badgeState(list(visible = FALSE, text = "0 Record Found", exist= FALSE))

          print("No data found in qryRsltSet")
        }
      } else {
        badgeState(list(visible = FALSE, text = "Failed to fetch data", exist= FALSE))
        api_data(tibble())
      }
      onCallEnd()
    }, 0)  # Set delay to 0 for immediate async execution
}

adTable_Server <- function(input, output,session, bearer_token,App_Id, api_url,SERVER_URL, plot_colour){
  AdLogTab01Data <- reactiveVal(tibble())

  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}

  AdDataLogTab01_badgeText <- "Fetching data, please wait..."
  AdDataLogTab01_badgeState <- reactiveVal(list(visible = FALSE, text = AdDataLogTab01_badgeText, exist=FALSE))
  AdDataLogTab01_data <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$AdDataLog_badge <- renderUI({
    state <- AdDataLogTab01_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")
  # Observe changes in the input and update reactiveVal
  observeEvent(input$adTab_from_date, {
    fd(input$adTab_from_date)
  })
  observeEvent(input$adTab_to_date, {
    td(input$adTab_to_date)
  })
 # Observe the fetch_data button click and make API call
  observeEvent(input$adTab_fetch_data, {
    AdLogTab01Data(tibble())
    AdDataLogTab01_data(tibble())
    DataLogApiCallStatus(TRUE)

    # Disable the button and update text to "Fetching"
    shinyjs::disable("adTab_fetch_data")
    updateActionButton(session, "adTab_fetch_data", label = "Fetching...")
    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")

    if(!is.null(input$auditSeqNo)){
       selectedAuditSeqNo(input$auditSeqNo)
    }else{
       selectedAuditSeqNo(NULL)
    }

    # Prepare API body
    api_body <- list(
      apiId = "SUA00858",
      criteria = list(
        auditSeqNo = input$auditSeqNo,
        fmDt = from_date_iso,
        toDt = to_date_iso
      )
    )
    
    api_url <- paste0(server_url , "/SUF00174/getAdLogTab01")

    print(api_url)
    print(api_body)
    onEndCall <- function(){
      DataLogApiCallStatus(FALSE)
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("adTab_fetch_data")
        updateActionButton(session, "adTab_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    callApi(api_body, api_url, AdLogTab01Data, token, dummyReactVal, session, onEndCall)
  })


  # Data table rendering
  output$AdLogTab01_TABLE <- renderDT({
    req(AdLogTab01Data())

    if(length(AdLogTab01Data()))
      datatable(AdLogTab01Data(), 
                selection = "single",
                options = list(
                scrollX = TRUE,
                pageLength = 5,  # Default number of rows
                lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
   ))
    
    
  })
# Render the DataTable with buttons
output$AdLogTab01_TABLE <- renderDT({
  data <- AdLogTab01Data()

  # Add a column with action buttons and format date/time correctly
  data_with_buttons <- if(length(data)){
    data %>%
      mutate(
        ID = row_number(),
        auditSeqTm = format(as.POSIXct(auditSeqDt, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"), "%H:%M:%S"), # Extract time first
        auditSeqDt = format(as.POSIXct(auditSeqDt, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"), "%d-%m-%Y"), # Then format date
        Action = sprintf(
          '<button class="btn btn-primary action-btn" data-row-id="%s">View</button>',
          ID
        )
      ) %>%
      select(Action,auditSeqDt,auditSeqTm, everything())  # Move 'Action' to the first column
  } else {
    data
  }

  
  datatable(
    data_with_buttons,
    escape = FALSE,  # To render HTML buttons
    selection = "none",  # Disable row selection
    options = list(
      scrollX = TRUE,
      pageLength = 5,
      lengthMenu = c(5, 10, 25, 50)
    )
  ) 
})

selectedAuditSeqNo <- reactiveVal(NULL)
DataLogApiCallStatus <- reactiveVal(FALSE)
  
  # Capture the button click event
  observeEvent(input$button_click, {
    req(AdLogTab01Data())
    DataLogApiCallStatus(TRUE)

    data <- AdLogTab01Data() %>%
            mutate(ID = row_number())

    row_id <- as.numeric(input$button_click)  # Extract row ID from input
    selectedAuditSeqNo(data %>% filter(ID == row_id) %>% pull(auditSeqNo))  # Update the reactiveVal
  })
  


  # Download handler for exporting data as CSV
  output$AdLogTab01_DNLD <- downloadHandler(
    filename = function() {
      paste("AdLogTab01_DNLD_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(AdLogTab01Data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )


# Observe API call
observe({
  # Extract reactive values
  token <- isolate(bearer_token()) 
  server_url <- isolate(SERVER_URL())
  
  req(selectedAuditSeqNo)  # Ensure selectedAuditSeqNo is not NULL
  
  # Perform the async call if `selectedAuditSeqNo` is valid
  if (!is.null(selectedAuditSeqNo()) && selectedAuditSeqNo() != "" && DataLogApiCallStatus()) {  
    # Ensure selectedAuditSeqNo is a valid value
    AdDataLogTab01_badgeState(list(visible = TRUE, text = AdDataLogTab01_badgeText, exist = TRUE))
    auditSeqNoVal <- selectedAuditSeqNo()
    # API body
    api_body <- list(
      apiId = "SUA00854",
      criteria = list(
        auditSeqNo = auditSeqNoVal
      )
    )
    api_url <- paste0(server_url , "/SUF00174/getDataLogTab01")
    print(api_url)
    print(api_body)

    onEndCall <- function(){
      DataLogApiCallStatus(FALSE)
    }
    callApi(api_body, api_url, AdDataLogTab01_data, token, AdDataLogTab01_badgeState, session, onEndCall)
  }
})

  # Data table rendering
  output$AdDataLogTab01_TABLE <- renderDT({
    req(AdDataLogTab01_data())

    if(length(AdDataLogTab01_data()))
      datatable(AdDataLogTab01_data(), 
                selection = "single",
                options = list(
                scrollX = TRUE,
                pageLength = 5,  # Default number of rows
                lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
   ))
    
    
  })
  # Download handler for exporting data as CSV
  output$AdDataLogTab01_DNLD <- downloadHandler(
    filename = function() {
      paste("AdDataLogTab01_DNLD_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(AdDataLogTab01_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )




}