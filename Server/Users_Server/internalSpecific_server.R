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
          badgeState(list(visible = TRUE, text = "0 Record Found", exist= TRUE))

          print("No data found in qryRsltSet!")
        }
      } else {
        badgeState(list(visible = TRUE, text = "Failed to fetch data", exist= TRUE))
        api_data(tibble())
      }
      onCallEnd()
    }, 0)  # Set delay to 0 for immediate async execution
}
internalSpecific_server <- function(input, output,session, bearer_token,App_Id, api_url,SERVER_URL, plot_colour){
  intUserData <- reactiveVal(tibble())
  intUserSpLogData <- reactiveVal(tibble())
  intUserSpLogAttpData <- reactiveVal(tibble())
  

  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}

  fetchBadgeText <- "Fetching data, please wait..."
  intUserDtlCall_badgeState <- reactiveVal(list(visible = TRUE, text = fetchBadgeText, exist=TRUE))
  intUserLogCall_badgeState <- reactiveVal(list(visible = TRUE, text = fetchBadgeText, exist=FALSE))
  intUserLogAttpCall_badgeState <- reactiveVal(list(visible = TRUE, text = fetchBadgeText, exist=FALSE))

  # Render the badge dynamically based on state
  output$intUserDtlCall_spTab_badge <- renderUI({
    state <- intUserDtlCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })



    # Render the badge dynamically based on state
  output$intUserLogCall_spTab_badge <- renderUI({
    state <- intUserLogCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

      # Render the badge dynamically based on state
  output$intUserActLogCall_spTab_badge <- renderUI({
    state <- intUserLogCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

    # Render the badge dynamically based on state
  output$intUserLogAttpCall_spTab_badge <- renderUI({
    state <- intUserLogAttpCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

  # Observe API call
  observe({ 
    intUserDtlCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist= TRUE))

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)  # Ensure token is not NULL

    # API body
    api_body <- list(
      apiId = "SUA00801",
      criteria = list(
        userId = ""
      )
    )
    api_url <- paste0(server_url , "/SUF00174/getDbAllUserDtl")
    print(api_body)
    # Perform the async call
    callApi(api_body, api_url, intUserData, token, intUserDtlCall_badgeState, session, dummyFunc)
  })

observe({
  data <- intUserData() 
  
  # Ensure data is not null and contains the appId column
  if (!is.null(data) && "userId" %in% names(data)) {
    # Get distinct appId values
    intUser <- data %>% filter(!is.null(dummyUserId) & dummyUserId == "N")
    choices <- unique(intUser$userId)
  } else {
    # Fallback to an empty list of choices
    choices <- character()
  }
  
  # Update the pickerInput with distinct appId values
  updatePickerInput(
    session,
    inputId = "intUser_autocomplete",
    choices = choices
  )
})
  
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")

    # Observe changes in the input and update reactiveVal
  observeEvent(input$intUserSp_from_date, {
    fd(input$intUserSp_from_date)
  })
  observeEvent(input$intUserSp_to_date, {
    td(input$intUserSp_to_date)
  })
  
#  Observe the fetch_data button click and make API call
  observeEvent(input$intUserSp_fetch_data, {
    intUserLogCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist= TRUE))


    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()
    intUser_autocomplete <- input$intUser_autocomplete

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")
      
    # Prepare API body
    api_body <- list(
      apiId = "SUA00779",
      criteria = list(
        fmDt = from_date_iso,
        toDt = to_date_iso,
        userId = intUser_autocomplete
      )
    )
    api_url <- paste0(server_url , "/SUF00174/getInternalAppUserLogDtl")
  
   
    intUserSpLogData(tibble())
    # Perform the async call
    callApi(api_body, api_url, intUserSpLogData, token, intUserLogCall_badgeState, session, dummyFunc)
  })

# Observe the fetch_data button click and make API call
  observeEvent(input$intUserSp_fetch_data, {
    intUserLogAttpCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist= TRUE))
    intUserSpLogAttpData(tibble())
    # # Disable the button and update text to "Fetching"
    shinyjs::disable("intUserSp_fetch_data")
    updateActionButton(session, "intUserSp_fetch_data", label = "Fetching...")

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()
    intUser_autocomplete <- input$intUser_autocomplete

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")
      
    # Prepare API body
    api_body <- list(
      apiId = "SUA00797",
      criteria = list(
        fromDt = from_date_iso,
        toDt = to_date_iso,
        userId = intUser_autocomplete
      )
    )
    api_url <- paste0(server_url , "/SUF00174/getDbLoginAttmptLogDtl")
  print(api_body)
    onEndCall <- function(){
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("intUserSp_fetch_data")
        updateActionButton(session, "intUserSp_fetch_data", label = "Fetch Data")
      })
    }
    
    # Perform the async call
    callApi(api_body, api_url, intUserSpLogAttpData, token, intUserLogAttpCall_badgeState, session, onEndCall)
  })

#  observe({
#     req(intUserSpLogData())
#     req(intUserSpLogAttpData())

#     if(("appLogNo" %in% names(intUserSpLogData()) & length(intUserSpLogData()$appLogNo)) &
#        ("loginAttmptNo" %in% names(intUserSpLogAttpData()) & length(intUserSpLogAttpData()$loginAttmptNo))
#     ){
#       
#       intUserLogCall_badgeState(list(visible = FALSE, text = "", exist = FALSE))
#       intUserLogAttpCall_badgeState(list(visible = FALSE, text = "", exist = FALSE))

#       # session$onFlushed(function() {
#       #   shinyjs::enable("intUserSp_fetch_data")
#       #   updateActionButton(session, "intUserSp_fetch_data", label = "Fetch Data")
#       # })
#     }else{
#       currentState <- intUserLogCall_badgeState()
#       intUserLogCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist=currentState$exist))
      
#       currentState2 <- intUserLogAttpCall_badgeState()
#       intUserLogAttpCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist=currentState$exist))

#     #   if(currentState$exist & currentState2$exist){
#     #     shinyjs::disable("intUserSp_fetch_data")
#     #     updateActionButton(session, "intUserSp_fetch_data", label = "Fetching...")
#     #   }
 
#     }
    
#   })

  # Render infoBox for total OTPs
  output$intSp_lastLogin <- renderInfoBox({
    req(intUserSpLogData())
    
    lstLoginDt <- if (length(intUserSpLogData())) {
      row <- intUserSpLogData() %>% slice(1)
      row$loginDt
    } else {
      "DD-MM-YYYY HH:MM:SS" 
    }
    
    infoBox(
      value = lstLoginDt,
      title = "Last Login",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })


  output$plot_bar_intSpLogin <- renderPlotly({
    if(length(intUserSpLogData())){
      data <- intUserSpLogData() %>%
        mutate(
          loginDt = as.POSIXct(loginDt, format = "%Y-%m-%d %H:%M:%S"),  # Ensure correct date conversion
        )

      # Generate a sequence of time periods based on the selected time period
      time_period_seq <- switch(
        input$intSp_timePeriod,
        "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
        "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
        NULL # For "Daily", no predefined sequence
      )

      aggregated_data <- data %>% 
        mutate(
          time_period = case_when(
            input$intSp_timePeriod == "Daily" ~ loginDt,
            input$intSp_timePeriod == "Monthly" ~ floor_date(loginDt, "month"),
            input$intSp_timePeriod == "Yearly" ~ floor_date(loginDt, "year")
          )
        ) %>%
        group_by(time_period) %>%
        summarize(count = n(), .groups = "drop") %>%
        mutate(display_time_period = time_period)


      # Ensure all time periods are represented, filling missing ones with count = 0
    complete_data <- if(input$intSp_timePeriod != "Daily"){
      expand.grid(
      time_period = time_period_seq,
      stringsAsFactors = FALSE
    ) %>%
      left_join(aggregated_data, by = c("time_period")) %>%
      mutate(count = ifelse(is.na(count), 0, count)) %>%
      mutate(display_time_period = time_period)
    }else{
      aggregated_data
    }


    
    complete_data <- if(input$intSp_timePeriod == "Monthly"){
      complete_data %>% 
      mutate(
          display_time_period = format(time_period, "%b %Y"),
          display_time_period = factor(display_time_period, levels = unique(format(time_period, "%b %Y")))
        ) 
    }else{
      complete_data
    }


    # Fix display_time_period calculation with explicit handling of time zones
    bar_data <- if(input$intSp_timePeriod == "Yearly"){
      complete_data %>%
      mutate(
        display_time_period = case_when(
          input$intSp_timePeriod == "Yearly" ~ format(as.POSIXct(time_period, tz = "UTC"), "%Y"),
          TRUE ~ as.character(time_period)  # For other cases, keep the original time_period
        )
      )
    }else{
      complete_data
    }

      plot_ly(
        bar_data,
        x = ~display_time_period,
        y = ~count,
        type = "bar",
        marker = list(color = plot_colour),
        orientation = "v"
      ) %>%
      layout(
        xaxis = list(title = "Month", tickformat = "%b %Y"), # Format months
        yaxis = list(title = "Number")
      ) %>%
      plotly::config(displayModeBar = TRUE)
    }
  })

  output$plot_line_intSpActLogPeriod <- renderPlotly({
    if(length(intUserSpLogData())){
      data <- intUserSpLogData()

      # Filter and calculate active logging periods
      filtered_logData <- data %>%
        filter(logoutFlg == "Y") %>%
        mutate(
          loginDt = as.POSIXct(loginDt, format = "%Y-%m-%d %H:%M:%S"),
          logoutDt = as.POSIXct(logoutDt, format = "%Y-%m-%d %H:%M:%S"),
          activePeriod = as.numeric(difftime(logoutDt, loginDt, units = "hours"))
        )

      plot_ly(
      data = filtered_logData,
      x = ~loginDt,
      y = ~activePeriod,
      type = 'scatter',
      mode = 'lines+markers',
      line = list(color = 'blue'),
      marker = list(size = 10)
    ) %>%
      layout(
        title = "Active Logging Period",
        xaxis = list(title = "Login Time"),
        yaxis = list(title = "Active Period (hours)")
      )%>% 
      plotly::config(displayModeBar = TRUE)
  
  }})

  output$plot_bar_intSpLogAttp <- renderPlotly({
    if(length(intUserSpLogAttpData())){

      # Generate a sequence of time periods based on the selected time period
      time_period_seq <- switch(
        input$intSpLogAttp_timePeriod,
        "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
        "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
        NULL # For "Daily", no predefined sequence
      )

      data <- intUserSpLogAttpData() %>%
        mutate(
          modDt = as.POSIXct(modDt, format = "%Y-%m-%d"),  # Ensure correct date conversion
        )

      aggregated_data <- data %>%
        mutate(
          time_period = case_when(
            input$intSpLogAttp_timePeriod == "Daily" ~ modDt,
            input$intSpLogAttp_timePeriod == "Monthly" ~ floor_date(modDt, "month"),
            input$intSpLogAttp_timePeriod == "Yearly" ~ floor_date(modDt, "year")
          )
        ) %>%
        group_by(time_period) %>%
        summarize(count = n(), .groups = "drop") %>%
        mutate(display_time_period = time_period)

      
    # Ensure all time periods are represented, filling missing ones with count = 0
    complete_data <- if(input$intSpLogAttp_timePeriod != "Daily"){
      expand.grid(
      time_period = time_period_seq,
      stringsAsFactors = FALSE
    ) %>%
      left_join(aggregated_data, by = c("time_period")) %>%
      mutate(count = ifelse(is.na(count), 0, count)) %>%
      mutate(display_time_period = time_period)
    }else{
      aggregated_data
    }
    
    complete_data <- if(input$intSpLogAttp_timePeriod == "Monthly"){
      complete_data %>% 
      mutate(
          display_time_period = format(time_period, "%b %Y"),
          display_time_period = factor(display_time_period, levels = unique(format(time_period, "%b %Y")))
        )
    }else{
      complete_data
    }

    # Fix display_time_period calculation with explicit handling of time zones
    bar_data <- if(input$intSpLogAttp_timePeriod == "Yearly"){
      complete_data %>%
      mutate(
        display_time_period = case_when(
          input$intSpLogAttp_timePeriod == "Yearly" ~ format(as.POSIXct(time_period), "%Y"),
          TRUE ~ as.character(time_period)  # For other cases, keep the original time_period
        )
      )
    }else{
      complete_data
    }


      plot_ly( 
        bar_data,
        x = ~display_time_period,
        y = ~count,
        type = "bar",
        marker = list(color = plot_colour),
        orientation = "v"
      ) %>%
      layout(
        xaxis = list(title = "Month", tickformat = "%b %Y"), # Format months
        yaxis = list(title = "Number")
      ) %>%
      plotly::config(displayModeBar = TRUE)
    }
  })

#LOCATON MAPPING
  locMappedData <- reactiveVal(tibble())
  locMappedCall_badgeState <- reactiveVal(list(visible = FALSE, text = fetchBadgeText, exist=FALSE))
  
  # Render the badge dynamically based on state
  output$locMappedCall_spTab_badge <- renderUI({
    state <- locMappedCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

  # Observe API call
  observeEvent(input$intUserSp_fetch_data,{ 
    req(input$intUser_autocomplete)

    locMappedCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist= TRUE))
    intUser_autocomplete <- input$intUser_autocomplete
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)

    api_body <- list(
      apiId = "SUA00053",
      criteria = list(
        userId = intUser_autocomplete
      )
    )
    api_url <- paste0(server_url , "/SUF00019/getListPageData")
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


  # Render infoBox for total OTPs
  output$intSp_NumLocMaped <- renderInfoBox({
    req(locMappedData())
    
    totalRescount <- if (length(locMappedData())) {
      length(locMappedData()$userId)
    } else {
      0 
    }
    
    infoBox(
      value = totalRescount,
      title = "Total Num of Location Mapped",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

    # Data table rendering
  output$intSp_LocMaped_TABLE <- renderDT({
    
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
  output$intSp_LocMaped_download <- downloadHandler(
    filename = function() {
      paste("intSp_LocMaped_download", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(locMappedData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )



  #ROLE MAPPING
  roleMappedData <- reactiveVal(tibble())
  roleMappedCall_badgeState <- reactiveVal(list(visible = FALSE, text = fetchBadgeText, exist=FALSE))
  
  # Render the badge dynamically based on state
  output$roleMappedCall_spTab_badge <- renderUI({
    state <- roleMappedCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

  # Observe API call
  observeEvent(input$intUserSp_fetch_data,{ 
    req(input$intUser_autocomplete)

    roleMappedCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist= TRUE))
    intUser_autocomplete <- input$intUser_autocomplete
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)

    api_body <- list(
      apiId = "SUA00042",
      criteria = list(
        userId = intUser_autocomplete
      )
    )
    api_url <- paste0(server_url , "/SUF00011/getListPageData")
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
  output$intSp_NumRoleMaped <- renderInfoBox({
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
  output$intSp_RoleMaped_TABLE <- renderDT({
    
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
  output$intSp_RoleMaped_download <- downloadHandler(
    filename = function() {
      paste("intSp_RoleMaped_download", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(roleMappedData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )




  #ROLE_MENU_MAPPED_DATA

  observe({
    data <- roleMappedData() 
    
    # Ensure data is not null and contains the appId column
    if (!is.null(data) && "roleNm" %in% names(data)) {
      # Get distinct appId values
      # intUser <- data %>% filter(!is.null(dummyUserId) & dummyUserId == "N")
      choices <- unique(data$roleNm)
    } else {
      # Fallback to an empty list of choices
      choices <- character()
    }
    
    # Update the pickerInput with distinct appId values
    updatePickerInput(
      session,
      inputId = "userRole_autocomplete",
      choices = choices
    )
  })

    
  roleMenuMapped <- reactiveVal(tibble())
  roleMenuMappedCall_badgeState <- reactiveVal(list(visible = FALSE, text = fetchBadgeText, exist=FALSE))
  
  # Render the badge dynamically based on state
  output$roleMenuMapped_spTab_badge <- renderUI({
    state <- roleMenuMappedCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

  # Observe API call
  observeEvent(input$userRole_autocomplete,{ 
    req(input$userRole_autocomplete)

    roleMenuMappedCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist= TRUE))
    roleRow <- roleMappedData() %>% filter(!is.null(roleNm) & roleNm == input$userRole_autocomplete)
    roleId <- roleRow$roleId
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)

    api_body <- list(
      apiId = "SUA00900",
      criteria = list(
        roleId = roleId
      )
    )
    api_url <- paste0(server_url , "/SUF00174/getUserRoleMenuMappedData")
    roleMenuMapped(tibble())
    
    callApi(api_body, api_url, roleMenuMapped, token, roleMenuMappedCall_badgeState, session, dummyFunc)

  })




    # Render infoBox
  output$intSp_NumRoleMenuMapped <- renderInfoBox({
    req(roleMenuMapped())
    
    totalRescount <- if (length(roleMenuMapped())) {
      length(roleMenuMapped()$menuId)
    } else {
      0 
    }
    
    infoBox(
      value = totalRescount,
      title = "Total Num of Menu Mapped",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

  # Data table rendering
  output$intSp_RoleMenuMapped_TABLE <- renderDT({
    
    if(length(roleMenuMapped()))
      datatable(roleMenuMapped(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                ))
    
    
  })
  # Download handler for exporting data as CSV
  output$intSp_RoleMenuMapped_download <- downloadHandler(
    filename = function() {
      paste("RoleMenuMapped_download ", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(roleMenuMapped(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )


   observe({
    req(roleMappedData())
    if(!length(roleMappedData())){
      roleMenuMapped(tibble())
    }
    
  })


    #ROLE_MENU_MAPPED_DATA_ENDs





  #PASSWORD CHANGE
  pwdChngData <- reactiveVal(tibble())
  pwdChngCall_badgeState <- reactiveVal(list(visible = FALSE, text = fetchBadgeText, exist=FALSE))
  
  # Render the badge dynamically based on state
  output$intPwdCall_spTab_badge <- renderUI({
    state <- pwdChngCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })
  #  Observe the fetch_data button click and make API call
  observeEvent(input$intUserSp_fetch_data, {
    pwdChngCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist= TRUE))

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()
    intUser_autocomplete <- input$intUser_autocomplete

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d %H:%M:%S")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d %H:%M:%S")
      
    # Prepare API body
    api_body <- list(
      apiId = "SUA00798",
      criteria = list(
        userId = intUser_autocomplete
      )
    )
    api_url <- paste0(server_url , "/SUF00174/getUserPwdchgDtl")
    print(api_body)

    pwdChngData(tibble())
    # Perform the async call
    callApi(api_body, api_url, pwdChngData, token, pwdChngCall_badgeState, session, dummyFunc)
  })

  pwdChng_tableData <- reactiveVal(tibble())
  # Data table rendering
  output$intPwd_spTab_TABLE <- renderDT({
     # Check if 'otp' column exists
    if (length(pwdChngData())) {
      # Arrange the tibble in descending order by date and time
      data_sorted <- pwdChngData() %>%
        mutate(
          modDt = as.POSIXct(modDt, format = "%Y-%m-%d %H:%M:%S")
          # datetime_combined = as.POSIXct(paste(modDt, lstApiAccessTm), format = "%Y-%m-%d %H:%M")
        ) %>%
        arrange(desc(modDt))
        # %>%
        # select(appLogNo, appId, modDt, lstApiAccessTm) # Remove the intermediate column if not needed

        pwdChng_tableData(data_sorted)
    } else {
      pwdChng_tableData(tibble())
    }
    
    if(length(pwdChng_tableData()))
      datatable(pwdChng_tableData(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                ))
    
    
  })
  # Download handler for exporting data as CSV
  output$intSp_RoleMaped_download <- downloadHandler(
    filename = function() {
      paste("intPwd_spTab_download_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(pwdChng_tableData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )




}

