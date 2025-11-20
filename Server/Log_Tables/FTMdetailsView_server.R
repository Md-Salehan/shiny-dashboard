
ftmDetailsViewLog_Server <- function(input, output,session, bearer_token,SERVER_URL, plot_colour){
    
  selected_userId <- reactiveVal("")

  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}

  user_badgeText <- "Fetching data, please wait..."
  user_badgeState <- reactiveVal(list(visible = TRUE, text = user_badgeText, exist=TRUE))
  userData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$user_ftmDetailsViewLog_badge <- renderUI({
    state <- user_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })
  # Observe API call
  observe({ 
    user_badgeState(list(visible = TRUE, text = user_badgeText, exist= TRUE))

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)  # Ensure token is not NULL

    api_body <- list(
        apiId = "SUA01014"
    )
    api_url <- paste0(server_url, "/SUF00174/Lov/getAllUser")
    # Perform the async call
    handleApiCall(api_body, api_url, userData, token, user_badgeState, session, dummyFunc)
  })


  observe({
    data <- userData()
    # Ensure data is not null and contains the userNm column
    if (!is.null(data) && "userNm" %in% names(data)) {
        # Get distinct userNm values
        choices <- c("",unique(data$userNm))
    } else {
        # Fallback to an empty list of choices
        choices <- character()
    }
    
    # Update the pickerInput with distinct userNm values
    updatePickerInput(
        session,
        inputId = "user_ftmDetailsViewLog_autocomplete",
        choices = choices
    )
  })

    # Update selected_userId when userNm is selected
observeEvent(input$user_ftmDetailsViewLog_autocomplete, {
  data <- userData()
  
  if (!is.null(data)) {
    selected_row <- data[data$userNm == input$user_ftmDetailsViewLog_autocomplete, ]
    
    if (nrow(selected_row) > 0) {
      selected_userId(selected_row$userId[1])  # Use [1] in case of duplicates
    } else {
      selected_userId("")
    }
  }
})




  ftmDetailsViewLogData <- reactiveVal(tibble())
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")

    # Observe changes in the input and update reactiveVal
  observeEvent(input$ftmDetailsViewLog_from_date, {
    fd(input$ftmDetailsViewLog_from_date)
  })
  observeEvent(input$ftmDetailsViewLog_to_date, {
    td(input$ftmDetailsViewLog_to_date)
  })

 # Observe the fetch_data button click and make API call
  observeEvent(input$ftmDetailsViewLog_fetch_data, {

    # Disable the button and update text to "Fetching"
    shinyjs::disable("ftmDetailsViewLog_fetch_data")
    updateActionButton(session, "ftmDetailsViewLog_fetch_data", label = "Fetching...")

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()
    userId <- selected_userId()

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")
      
    # Prepare API body
    api_body <- list(
      apiId = "SUA01008",
      criteria = list(
        frDt = from_date_iso,
        toDt = to_date_iso,
        userId = userId
      )
    )
    
    api_url <- paste0(server_url, "/SUF00174/getWebserviceLogView")

    onEndCall <- function(){
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("ftmDetailsViewLog_fetch_data")
        updateActionButton(session, "ftmDetailsViewLog_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    handleApiCall(api_body, api_url, ftmDetailsViewLogData, token, dummyReactVal, session, onEndCall)
  })

  filteredWebserviceLogData <- reactive({
  req(ftmDetailsViewLogData())
  
    # Use dplyr to select and rename columns
    ftmDetailsViewLogData() %>%
      select(
        "Log No." = appSqnsNo,
        "Log Date" = loginDt,
        "Log Time" = loginTm,
        "User" = userNm,
        "Webservice Description" = wsDesc,
        "Query" = qryId,
        "Run Date" = runDt,
        "Run Time" = runTm,
        "Total Record" = wsDwnRcdCnt
      )
  })

  output$ftmDetailsViewLog_table <- renderDT({
    data <- filteredWebserviceLogData()
    req(data)

    if(length(data))
      datatable(data, 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                )) 
  })
  
  # Download handler for exporting data as CSV
  output$ftmDetailsViewLog_table_dwnld <- downloadHandler(
    filename = function() {
      paste("Excel_Log_Download_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(filteredWebserviceLogData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )




}