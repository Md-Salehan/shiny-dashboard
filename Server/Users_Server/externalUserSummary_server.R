callApi<-function(api_body, api_url,apiData, token, badgeState=FALSE,session, onCallEnd=FALSE){
  # Perform the async call
    later::later(function() {
      # Ensure token is available
      req(token)
        print(api_body)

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
          apiData(qry_tibble)  # Update reactive value within main reactive context
        } else {
          apiData(tibble())
          badgeState(list(visible = FALSE, text = "0 Record Found", exist= FALSE))

          print("No data found in qryRsltSet")
        }
      } else {
        badgeState(list(visible = FALSE, text = "Failed to fetch data", exist= FALSE))
        apiData(tibble())
      }
      onCallEnd()
    }, 0)  # Set delay to 0 for immediate async execution
}

externalUsersSummary_Server <- function(input, output,session, bearer_token,App_Id, api_url, SERVER_URL, plot_colour){
  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}

  extUserRegData <- reactiveVal(tibble())
  extLogData <- reactiveVal(tibble())

  eusLogDataCall_badgeText <- "Fetching data, please wait..."
  eusLogDataCall_badgeState <- reactiveVal(list(visible = TRUE, text = eusLogDataCall_badgeText, exist=FALSE))
  

  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}
  
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")

  # Render the badge dynamically based on state
  output$eusLogDataCall_badge <- renderUI({
    state <- eusLogDataCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

  # Observe changes in the input and update reactiveVal
  observeEvent(input$extUserSummary_from_date, {
    fd(input$extUserSummary_from_date)
  })
  observeEvent(input$extUserSummary_to_date, {
    td(input$extUserSummary_to_date)
  })
 # Observe the fetch_data button click and make API call
  observeEvent(input$extUserSummary_fetch_data, {

    # Disable the button and update text to "Fetching"
    shinyjs::disable("extUserSummary_fetch_data")
    updateActionButton(session, "extUserSummary_fetch_data", label = "Fetching...")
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
      apiId = "SUA00802",
      criteria = list(
        fromDt = from_date_iso,
        toDt = to_date_iso
      )
    )
    api_url <- paste0(server_url,"/SUF00174/getExtUserRegDtl")
    onEndCall <- function(){
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("extUserSummary_fetch_data")
        updateActionButton(session, "extUserSummary_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    callApi(api_body, api_url, extUserRegData, token, dummyReactVal, session, onEndCall)
  })
  
   # Observe the fetch_data button click and make API call
  observeEvent(input$extUserSummary_fetch_data, {

    eusLogDataCall_badgeState(list(visible = TRUE, text = "Calculating, Please Wait", exist= TRUE))

    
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
      apiId = "SUA00796",
      criteria = list(
        fmDt = from_date_iso,
        toDt = to_date_iso,
        userId = ""
      )
    )
    api_url <- paste0(server_url,"/SUF00174/getExternalAppUserLogDtl")
    onEndCall <- function(){
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("extUserSummary_fetch_data")
        updateActionButton(session, "extUserSummary_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    callApi(api_body, api_url, extLogData, token, eusLogDataCall_badgeState, session, dummyFunc)
  })

    # INFOBOX
  output$EUS_TtlUsrNum <- renderInfoBox({
    req(length(extUserRegData()))
    
    infoBoxCount <- if ("sysRegNo" %in% names(extUserRegData())) {

      length(extUserRegData()$sysRegNo)
    } else {
      0  # Default to 0 if column is missing
    }

    infoBox(
      value = infoBoxCount,
      title = "Total Number Of User",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

  # Bar Graph
  # registeration per type date wise
#   output$plot_bar_EUS_UserRegPerTyp <- renderPlotly({
#     if(length(extUserRegData())){
#       # Generate a sequence of time periods based on the selected time period
#     time_period_seq <- switch(
#       input$EUS_RegData_timePeriod,
#       "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
#       "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
#       NULL # For "Daily", no predefined sequence
#     )
     
#       aggregated_data <- extUserRegData() %>%
#         mutate(sysRegDt = as.POSIXct(sysRegDt, format = "%Y-%m-%d %H:%M:%S",tz = "UTC")) %>%
#         mutate(
#           time_period = case_when(
#             input$EUS_RegData_timePeriod == "Daily" ~ sysRegDt,
#             input$EUS_RegData_timePeriod == "Monthly" ~ floor_date(sysRegDt, "month"),
#             input$EUS_RegData_timePeriod == "Yearly" ~ floor_date(sysRegDt, "year")
#           )
#         ) %>%
#         group_by(time_period, extUserTypCd) %>%
#         summarise(count = n(), .groups = 'drop', extUserTypDesc=first(extUserTypDesc)) %>%
#         mutate(display_time_period = time_period)

#         # Ensure all time periods are represented, filling missing ones with count = 0
#     complete_data <- if(input$EUS_RegData_timePeriod != "Daily"){
#       expand.grid(
#       time_period = time_period_seq,
#       extUserTypDesc = unique(aggregated_data$extUserTypDesc),
#       stringsAsFactors = FALSE
#     ) %>%
#       left_join(aggregated_data, by = c("time_period", "extUserTypDesc")) %>%
#       mutate(count = ifelse(is.na(count), 0, count))
#     }else{
#       aggregated_data
#     }

#     # Fix display_time_period calculation with explicit handling of time zones
#     bar_data <- if(input$EUS_RegData_timePeriod == "Yearly"){
#       complete_data %>%
#       mutate(
#         display_time_period = case_when(
#           input$EUS_RegData_timePeriod == "Yearly" ~ format(as.POSIXct(time_period, tz = "UTC"), "%Y"),
#           TRUE ~ as.character(time_period)  # For other cases, keep the original time_period
#         )
#       )
#     }else{
#       complete_data
#     }

#       plot_ly(
#         bar_data,
#         x = ~display_time_period,   # Use time_period for the x-axis
#         y = ~count,         # Number of OTPs per time period
#         color = ~extUserTypCd,   # Color based on formId
#         type = "bar",        # Use bar type for bar chart
#         orientation = "v"
#       ) %>%
#         layout(
#           xaxis = list(title = "Dates"),
#           yaxis = list(title = "User Count"),
#           barmode = 'stack'   # Optional: 'stack' if you want stacked bars, remove for grouped bars
#         ) %>%
#         plotly::config(displayModeBar = FALSE)
#     }
    
   
#   })

output$plot_bar_EUS_UserRegPerTyp <- renderPlotly({
  if (length(extUserRegData())) {
    # Generate a sequence of time periods based on the selected time period
    time_period_seq <- switch(
      input$EUS_RegData_timePeriod,
      "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
      "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
      NULL # For "Daily", no predefined sequence
    )
    print(time_period_seq)
    
    # Prepare and aggregate the data
    aggregated_data <- extUserRegData() %>%
      mutate(sysRegDt = as.POSIXct(sysRegDt, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")) %>%
      mutate(
        time_period = case_when(
          input$EUS_RegData_timePeriod == "Daily" ~ sysRegDt,
          input$EUS_RegData_timePeriod == "Monthly" ~ floor_date(sysRegDt, "month"),
          input$EUS_RegData_timePeriod == "Yearly" ~ floor_date(sysRegDt, "year")
        )
      ) %>%
      group_by(time_period, extUserTypCd) %>%
      summarise(count = n(), .groups = 'drop', extUserTypDesc = first(extUserTypDesc)) %>%
      mutate(display_time_period = time_period)
    
    print(aggregated_data)
    # Ensure all time periods are represented, filling missing ones with count = 0
    complete_data <- if(input$EUS_RegData_timePeriod != "Daily"){
      exp <- expand.grid(
      time_period = time_period_seq,
      extUserTypDesc = unique(aggregated_data$extUserTypDesc),
      stringsAsFactors = FALSE
    )

      exp %>% left_join(aggregated_data, by = c("time_period","extUserTypDesc")) %>%
      mutate(count = ifelse(is.na(count), 0, count)) %>%
      mutate(display_time_period = time_period)
    }else{
      aggregated_data
    }



    complete_data <- if(input$EUS_RegData_timePeriod == "Monthly"){
      complete_data %>% 
      mutate(
        display_time_period = format(time_period, "%b %Y"),
        display_time_period = factor(display_time_period, levels = unique(format(time_period, "%b %Y")))
      )
    }else{
      complete_data
    }


    print(complete_data)
    # Fix display_time_period calculation with explicit handling of time zones
    bar_data <- if(input$EUS_RegData_timePeriod == "Yearly"){
      complete_data %>%
      mutate(
        display_time_period = case_when(
          input$EUS_RegData_timePeriod == "Yearly" ~ format(as.POSIXct(time_period, tz = "UTC"), "%Y"),
          TRUE ~ as.character(time_period)  # For other cases, keep the original time_period
        )
      )
    }else{
      complete_data
    }

    # Generate the plot
    plot_ly(
      bar_data,
      x = ~display_time_period,  # Use the formatted display_time_period for the x-axis
      y = ~count,                # Number of OTPs per time period
      color = ~extUserTypDesc,        # Color based on formId
      type = "bar",              # Use bar type for bar chart
      orientation = "v"
    ) %>%
      layout(
        xaxis = list(title = "Dates"),
        yaxis = list(title = "User Count"),
        barmode = 'stack'         # Optional: 'stack' if you want stacked bars, remove for grouped bars
      ) %>%
      plotly::config(displayModeBar = TRUE)
  }
})

   #pie-Graph
   #Ext User Type Pie
  output$plot_pie_extUserbyType <- renderPlotly({
    
    if(length(extUserRegData())){
      data <- extUserRegData() %>% 
      group_by(extUserTypCd) %>% 
      summarise(Count = n(), extUserTypDesc=first(extUserTypDesc), .groups = "drop")

      plot_ly(
          data,
          labels = ~extUserTypDesc,   # Correctly map the labels
          values = ~Count, # Map the values to be used in the pie chart
          type = "pie",
          hoverinfo = 'label+value',  # Include formId, count, and FORM_NAME in tooltip
          textinfo = 'none' 
        ) %>% 
        layout(
          xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
          yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
    
  })

  # Table rendering
  lastUserRegistr <- reactiveVal(tibble())
  output$EUS_lastUserRegistr_TABLE <- renderDT({
    req(extUserRegData())

    data <- if(length(extUserRegData())){
      extUserRegData() %>% 
      mutate(sysRegDt = as.POSIXct(sysRegDt, format = "%Y-%m-%d %H:%M:%S")) %>%
      arrange(desc(sysRegDt))
    }else{
      tibble()
    }
    lastUserRegistr(data)
    if(length(lastUserRegistr()))
    datatable(lastUserRegistr() %>%
      mutate(
        sysRegTm = format(as.POSIXct(sysRegDt, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"), "%H:%M:%S"),
        sysRegDt = format(as.POSIXct(sysRegDt, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"), "%d-%m-%Y")
      ) %>%
      select(sysRegDt,sysRegTm,everything())
      , 
      selection = "single",
      options = list(
      scrollX = TRUE,
      pageLength = 5,  # Default number of rows
      lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
     ))
  })
  # Download handler for exporting data as CSV
  output$lastUserRegistr_download_csv <- downloadHandler(
    filename = function() {
      paste("lastUserRegistr_download_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(lastUserRegistr(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )

  # Pie Chart
  # GST
  output$plot_pie_EUS_GSTIN <- renderPlotly({
    if(length(extUserRegData())){
      # Data wrangling
      #replacing formId with appId if formId is NA
      data <- extUserRegData() %>%
      mutate(withGST = ifelse(is.na(gstNo), "Without GST", "With GST"))

      
      data %>% 
        group_by(withGST) %>%
        summarise(
          count = n(), 
          .groups = 'drop') %>%  # Drop extra grouping
        arrange(desc(count)) %>% 
        mutate(withGST = factor(withGST, levels = rev(.$withGST))) %>% 
        plot_ly(
          labels = ~withGST,   # Correctly map the labels
          values = ~count, # Map the values to be used in the pie chart
          type = "pie",
          hoverinfo = 'label+value',  # Include formId, count, and FORM_NAME in tooltip
          textinfo = 'none' 
        ) %>% 
        layout(
          xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
          yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
    
  })

  # Pie Chart
  # EXT Users Loging Type
  output$plot_pie_EUSLogingFrom <- renderPlotly({
    if(length(extLogData())){
      
      data <- extLogData() %>% filter(logTyp != "")
      
      data %>% 
        group_by(logTyp) %>%
        summarise(
          count = n(), 
          FORM_NAME = first(logTypTxt),
          .groups = 'drop') %>%  # Drop extra grouping
        arrange(desc(count)) %>% 
        mutate(logTyp = factor(logTyp, levels = rev(.$logTyp))) %>% 
        plot_ly(
          labels = ~FORM_NAME,   # Correctly map the labels
          values = ~count, # Map the values to be used in the pie chart
          type = "pie",
          text = ~FORM_NAME,   # Additional text for tooltip
          hoverinfo = 'label+value',  # Include formId, count, and FORM_NAME in tooltip
          textinfo = 'none' 
        ) %>% 
        layout(
          xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
          yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
    
  })



# Bar Graph 
# Login
output$plot_bar_EUS_UserLogin <- renderPlotly({
  if (length(extLogData())) {
    # Generate a sequence of time periods based on the selected time period
    time_period_seq <- switch(
      input$EUS_logData_timePeriod,
      "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
      "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
      NULL # For "Daily", no predefined sequence
    )
    
    # Prepare and aggregate the data
    aggregated_data <- extLogData() %>%
      mutate(loginDt = as.POSIXct(loginDt, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")) %>%
      mutate(
        time_period = case_when(
          input$EUS_logData_timePeriod == "Daily" ~ loginDt,
          input$EUS_logData_timePeriod == "Monthly" ~ floor_date(loginDt, "month"),
          input$EUS_logData_timePeriod == "Yearly" ~ floor_date(loginDt, "year")
        )
      ) %>%
      group_by(time_period, userTypCd) %>%
      summarise(count = n(), .groups = 'drop', userTypNm = first(userTypNm)) %>%
      mutate(display_time_period = time_period,
      hover_text = paste(userTypNm, count, sep=": ")
      )
    
    # Ensure all time periods are represented, filling missing ones with count = 0
    complete_data <- if(input$EUS_logData_timePeriod != "Daily"){
      expand.grid(
      time_period = time_period_seq,
      userTypNm = unique(aggregated_data$userTypNm),
      stringsAsFactors = FALSE
    ) %>%
      left_join(aggregated_data, by = c("time_period", "userTypNm")) %>%
      mutate(count = ifelse(is.na(count), 0, count)) %>%
      mutate(display_time_period = time_period)
    }else{
      aggregated_data
    }


    
    complete_data <- if(input$EUS_logData_timePeriod == "Monthly"){
      complete_data %>% 
      mutate(
        display_time_period = format(time_period, "%b %Y"),
        display_time_period = factor(display_time_period, levels = unique(format(time_period, "%b %Y")))
      )
    }else{
      complete_data
    }


    # Fix display_time_period calculation with explicit handling of time zones
    bar_data <- if(input$EUS_logData_timePeriod == "Yearly"){
      complete_data %>%
      mutate(
        display_time_period = case_when(
          input$EUS_logData_timePeriod == "Yearly" ~ format(time_period, "%Y"),
          TRUE ~ as.character(time_period)  # For other cases, keep the original time_period
        )
      )
    }else{
      complete_data
    }


    # Generate the plot
    plot_ly(
      bar_data,
      x = ~display_time_period,  # Use the formatted display_time_period for the x-axis
      y = ~count,                # Number of OTPs per time period
      color = ~userTypNm,        # Color based on formId
      type = "bar",              # Use bar type for bar chart
      orientation = "v"        
    ) %>%
      layout(
        xaxis = list(title = "Dates"),
        yaxis = list(title = "User Count"),
        barmode = 'stack'         # Optional: 'stack' if you want stacked bars, remove for grouped bars
      ) %>%
      plotly::config(displayModeBar = FALSE)
  }
})




  observe({
  data <- extUserRegData() 
  
  # Ensure data is not null and contains the appId column
  if (!is.null(data) && "userId" %in% names(data)) {
    # Get distinct appId values
    #extUser <- data %>% filter(!is.null(dummyUserId))
    choices <- unique(data$userId)
  } else {
    # Fallback to an empty list of choices
    choices <- character()
  }
  
  # Update the pickerInput with distinct appId values
  updatePickerInput(
    session,
    inputId = "extUser_autocomplete",
    choices = choices
  )
  })



  #Location MAPPING
  fetchBadgeText <- "Fetching data, please wait"
  locMappedData <- reactiveVal(tibble())
  locMappedCall_badgeState <- reactiveVal(list(visible = FALSE, text = fetchBadgeText, exist=FALSE))
  
  # Render the badge dynamically based on state
  output$locMappedCall_extTab_badge <- renderUI({
    state <- locMappedCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

  # Observe API call
  observe({ 
    req(input$extUser_autocomplete)

    locMappedCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist= TRUE))
    extUser_autocomplete <- input$extUser_autocomplete
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)

    api_body <- list(
      apiId = "SUA00053",
      criteria = list(
        userId = extUser_autocomplete
      )
    )
    api_url <- paste0(server_url,"/SUF00019/getListPageData")
    locMappedData(tibble())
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
        if (!is.null(data$content$qryRsltSetMap) & length(data$content$qryRsltSetMap)) {
          qry_data <- data$content$qryRsltSetMap
          qry_tibble <- as_tibble(qry_data)
          
          locMappedCall_badgeState(list(visible = FALSE, text = "", exist= FALSE))
          locMappedData(qry_tibble)  # Update reactive value within main reactive context
        } else {
          locMappedData(tibble())
          locMappedCall_badgeState(list(visible = FALSE, text = "0 Record Found", exist= FALSE))

          print("No data found in qryRsltSetMap")
        }
      } else {
        locMappedCall_badgeState(list(visible = FALSE, text = "Failed to fetch data", exist= FALSE))
        locMappedData(tibble())
      }
    })

  })


  # Render infoBox
  output$extSp_NumLocMaped <- renderInfoBox({
    req(locMappedData())
    
    totalRescount <- if (length(locMappedData())) {
      length(locMappedData()$userId)
    } else {
      0 
    }
    
    infoBox(
      value = totalRescount,
      title = "Total Num of Locations Mapped",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

  # Data table rendering
  output$extSp_LocMaped_TABLE <- renderDT({
    
    if(length(locMappedData()))
      datatable(locMappedData(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                   pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                ))
    
    
  })
  # Download handler for exporting data as CSV
  output$extSp_LocMaped_download <- downloadHandler(
    filename = function() {
      paste("intSp_locMaped_download_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(locMappedData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )


  #ROLE MAPPING
  fetchBadgeText <- "Fetching data, please wait"
  roleMappedData <- reactiveVal(tibble())
  roleMappedCall_badgeState <- reactiveVal(list(visible = FALSE, text = fetchBadgeText, exist=FALSE))
  
  # Render the badge dynamically based on state
  output$roleMappedCall_extTab_badge <- renderUI({
    state <- roleMappedCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

  # Observe API call
  observe({ 
    req(input$extUser_autocomplete)

    roleMappedCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist= TRUE))
    extUser_autocomplete <- input$extUser_autocomplete
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)

    api_body <- list(
      apiId = "SUA00042",
      criteria = list(
        userId = extUser_autocomplete
      )
    )
    api_url <- paste0(server_url,"/SUF00011/getListPageData")
    roleMappedData(tibble())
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
        if (!is.null(data$content$qryRsltSetMap) & length(data$content$qryRsltSetMap)) {
          qry_data <- data$content$qryRsltSetMap
          qry_tibble <- as_tibble(qry_data)
          
          roleMappedCall_badgeState(list(visible = FALSE, text = "", exist= FALSE))
          roleMappedData(qry_tibble)  # Update reactive value within main reactive context
        } else {
          roleMappedData(tibble())
          roleMappedCall_badgeState(list(visible = FALSE, text = "0 Record Found", exist= FALSE))

          print("No data found in qryRsltSetMap")
        }
      } else {
        roleMappedCall_badgeState(list(visible = FALSE, text = "Failed to fetch data", exist= FALSE))
        roleMappedData(tibble())
      }
    })

  })


  # Render infoBox
  output$extSp_NumRoleMaped <- renderInfoBox({
    req(roleMappedData())
    
    totalRescount <- if (length(roleMappedData())) {
      length(roleMappedData()$userId)
    } else {
      0 
    }
    
    infoBox(
      value = totalRescount,
      title = "Total Num of Role Mapped",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

  # Data table rendering
  output$extSp_RoleMaped_TABLE <- renderDT({
    
    if(length(roleMappedData()))
      datatable(roleMappedData(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                   pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                ))
    
    
  })
  # Download handler for exporting data as CSV
  output$extSp_RoleMaped_download <- downloadHandler(
    filename = function() {
      paste("intSp_RoleMaped_download", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(roleMappedData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )






}
