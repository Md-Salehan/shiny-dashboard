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

tableDef_Server <- function(input, output,session, bearer_token,App_Id, api_url,SERVER_URL, plot_colour){
  AdDefLogData <- reactiveVal(tibble())

  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}





  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")
  # Observe changes in the input and update reactiveVal
  observeEvent(input$adTabDefLog_from_date, {
    fd(input$adTabDefLog_from_date)
  })
  observeEvent(input$adTabDefLog_to_date, {
    td(input$adTabDefLog_to_date)
  })
 # Observe the fetch_data button click and make API call
  observeEvent(input$adTabDefLog_fetch_data, {
    AdDefLogData(tibble())

    # Disable the button and update text to "Fetching"
    shinyjs::disable("adTabDefLog_fetch_data")
    updateActionButton(session, "adTabDefLog_fetch_data", label = "Fetching...")
    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())

    from_date <- fd()
    to_date <- td()

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")
      
    # Prepare API body
    api_body <- list(
      apiId = "SUA00853",
      criteria = list(
        fmDt = from_date_iso,
        toDt = to_date_iso
      )
    )
    
    api_url <- paste0(server_url , "/SUF00174/getAdTabDefLog")

    # print(api_url)
    # print(api_body)
    onEndCall <- function(){
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("adTabDefLog_fetch_data")
        updateActionButton(session, "adTabDefLog_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    callApi(api_body, api_url, AdDefLogData, token, dummyReactVal, session, onEndCall)
  })


  # Data table rendering
  output$AdTabDefLog_TABLE <- renderDT({
    req(AdDefLogData())

    if(length(AdDefLogData()))
      datatable(
        AdDefLogData()%>%
        mutate(
          logTm = format(as.POSIXct(logDt, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"), "%H:%M:%S"), # Extract time first
          logDt = format(as.POSIXct(logDt, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"), "%d-%m-%Y"), # Then format date
          adEnabledTm = format(as.POSIXct(adEnabledDt, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"), "%H:%M:%S"), # Extract time first
          adEnabledDt = format(as.POSIXct(adEnabledDt, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"), "%d-%m-%Y"), # Then format date
          dataLogTm = format(as.POSIXct(dataLogDt, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"), "%H:%M:%S"), # Extract time first
          dataLogDt = format(as.POSIXct(dataLogDt, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"), "%d-%m-%Y"), # Then format date
        )%>%
        select(logDt,logTm,adEnabledDt,adEnabledTm,dataLogDt,dataLogTm, everything()), 
                selection = "single",
                options = list(
                scrollX = TRUE,
                pageLength = 5,  # Default number of rows
                lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
   ))
    
    
  })
  # Download handler for exporting data as CSV
  output$AdTabDefLog_DNLD <- downloadHandler(
    filename = function() {
      paste("AdTabDefLog_DNLD", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(AdDefLogData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )





}