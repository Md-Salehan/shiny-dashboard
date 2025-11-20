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
internalUserSummary_Server <- function(input, output,session, bearer_token,App_Id, api_url, SERVER_URL, plot_colour, masterTable, pwdchg_masterTable){
  apiIntUserData <- reactiveVal(tibble())
  apiIntLogData <- reactiveVal(tibble())
  totalLginUsers <- reactiveVal(tibble())
  LginLvlRef <- reactiveVal(tibble())
  DataLvlRef <- reactiveVal(tibble())

  IUS_TtlUsrNum <- reactiveVal(tibble())
  IUS_ActiveUsrNum <- reactiveVal(tibble())
  IUS_InactiveUsrNum <- reactiveVal(tibble())
  intUsrSummaryCall_badgeText <- "Fetching data, please wait..."
  intUsrSummaryCall_badgeState <- reactiveVal(list(visible = TRUE, text = intUsrSummaryCall_badgeText, exist=TRUE))

  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}

  # Render the badge dynamically based on state
  output$intUsrSummaryCall_badge <- renderUI({
    state <- intUsrSummaryCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })
  


    # Observe the fetch_data button click and make API call
  observe({
    
    intUsrSummaryCall_badgeState(list(visible = TRUE, text = intUsrSummaryCall_badgeText, exist= TRUE))
    

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)  # Ensure token is not NULL

    api_body <- list(
        apiId = "SUA00801",
        criteria = list(
          userId = ""
      )
    )
    api_url <- paste0(server_url , "/SUF00174/getDbAllUserDtl")
    
    # Perform the async call
    callApi(api_body, api_url, apiIntUserData, token, intUsrSummaryCall_badgeState, session, dummyFunc)
  })

  # INFOBOX
  output$IUS_TtlUsrNum <- renderInfoBox({
    req(length(apiIntUserData()))
    infoBoxCount <- if ("dummyUserId" %in% names(apiIntUserData())) {
      # Get a list of unique users by userId
      users_res <- apiIntUserData() %>%
        filter(dummyUserId == "N") 
        # %>% distinct(mobNo, .keep_all = TRUE)

      IUS_TtlUsrNum(users_res)
      length(users_res$dummyUserId)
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

  # INFOBOX
  output$IUS_ActiveUsrNum <- renderInfoBox({
    req(length(IUS_TtlUsrNum()))
    infoBoxCount <- if ("actFlg" %in% names(IUS_TtlUsrNum())) {
      users_res <- IUS_TtlUsrNum() %>%
        filter(actFlg == "A") 

      IUS_ActiveUsrNum(users_res)
      length(users_res$actFlg)
    } else {
      0  # Default to 0 if column is missing
    }

    infoBox(
      value = infoBoxCount,
      title = "Total Number Active Of User",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

  # INFOBOX
  output$IUS_InactiveUsrNum <- renderInfoBox({
    req(length(IUS_TtlUsrNum()))
    
    infoBoxCount <- if ("actFlg" %in% names(IUS_TtlUsrNum())) {
      # Get a list of unique users by userId
      users_res <- IUS_TtlUsrNum() %>%
        filter(actFlg == "I") 
      
      IUS_InactiveUsrNum(users_res)
      length(users_res$actFlg)
    } else {
      0  # Default to 0 if column is missing
    }

    infoBox(
      value = infoBoxCount,
      title = "Total Number Inactive Of User",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")
  # Observe changes in the input and update reactiveVal
  observeEvent(input$intUsersLogSummary_from_date, {
    fd(input$intUsersLogSummary_from_date)
  })
  observeEvent(input$intUsersLogSummary_to_date, {
    td(input$intUsersLogSummary_to_date)
  })
 # Observe the fetch_data button click and make API call
  observeEvent(input$int_usersLogSummary_fetch_data, {

    # Disable the button and update text to "Fetching"
    shinyjs::disable("int_usersLogSummary_fetch_data")
    updateActionButton(session, "int_usersLogSummary_fetch_data", label = "Fetching...")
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
      apiId = "SUA00779",
      criteria = list(
        fmDt = from_date_iso,
        toDt = to_date_iso,
        userId = ""
      )
    )
    api_url <- paste0(server_url , "/SUF00174/getInternalAppUserLogDtl")
    onEndCall <- function(){
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("int_usersLogSummary_fetch_data")
        updateActionButton(session, "int_usersLogSummary_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    callApi(api_body, api_url, apiIntLogData, token, dummyReactVal, session, onEndCall)
  })

  # Render infoBox
  output$IUS_usersLog_totalNumRes <- renderInfoBox({
    req(apiIntLogData())
    
    # Check if 'otp' column exists
    totalRescount <- if (length(apiIntLogData())) {
      length(apiIntLogData()$appLogNo)
    } else {
      0  # Default to 0 if column is missing
    }
    
    infoBox(
      value = totalRescount,
      title = "Total Num of Logins",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  # Render INFOBOX
  output$IUS_usersLog_totalNumUsers <- renderInfoBox({
    req(apiIntLogData())

    UsersCount <- if ("userId" %in% names(apiIntLogData())) {
      # Get a list of unique users by userId
      unique_users <- apiIntLogData() %>%
        filter(!is.na(userId)) %>%
        distinct(userId, .keep_all = TRUE)
      
      totalLginUsers(unique_users)
      
      length(unique_users$appLogNo)
      
    } else {
      0  # Default to 0 if column is missing
    }
    
    
    infoBox(
      value = UsersCount,
      title = "Total Num of Users",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  # INFOBOX
  output$IUS_lginDataRefNumUsers <- renderInfoBox({
    req(apiIntLogData())
    
    infoBoxCount <- if ("dataLvlRefNm" %in% names(apiIntLogData())) {
      # Get a list of unique users by userId
      res <- apiIntLogData() %>% 
      group_by(dataLvlRefNm) %>% 
      summarise(
        count = n(),
        TYP_NAME = first(dataLvlRefNm)
      ) %>% 
      arrange(count)
      
      DataLvlRef(res)
      length(res$dataLvlRefNm)
      
    } else {
      0  # Default to 0 if column is missing
    }
    
    
    infoBox(
      value = infoBoxCount,
      title = "Total Num of Data Level Ref:",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  # INFOBOX
  output$IUS_lginLvlRefNumUsers <- renderInfoBox({
    req(apiIntLogData())
    
    infoBoxCount <- if ("loginLvlRefCd" %in% names(apiIntLogData())) {
      # Get a list of unique users by userId
      res <- apiIntLogData() %>% 
      group_by(loginLvlRefNm) %>% 
      summarise(
        count = n(),
        TYP_NAME = first(loginLvlRefNm)
      ) %>% 
      arrange(count)
      
      LginLvlRef(res)
      
      length(res$loginLvlRefNm)
      
    } else {
      0  # Default to 0 if column is missing
    }
    
    
    infoBox(
      value = infoBoxCount,
      title = "Total Num of Login Level Ref:",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })




  output$plot_bar_intSummaryLogin <- renderPlotly({
    if(length(apiIntLogData())){
      data <- apiIntLogData() %>%
        mutate(
          loginDt = as.POSIXct(loginDt, format = "%Y-%m-%d %H:%M:%S"),  # Ensure correct date conversion
        )


      # Generate a sequence of time periods based on the selected time period
      time_period_seq <- switch(
        input$intLog_timePeriod,
        "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
        "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
        NULL # For "Daily", no predefined sequence
      )
      
      aggregated_data <- data %>%
        mutate(
          time_period = case_when(
            input$intLog_timePeriod == "Daily" ~ loginDt,
            input$intLog_timePeriod == "Monthly" ~ floor_date(loginDt, "month"),
            input$intLog_timePeriod == "Yearly" ~ floor_date(loginDt, "year")
          )
        ) %>% 
      group_by(time_period) %>%
      summarize(count = n(), .groups = "drop") %>%
      mutate(display_time_period = time_period)

      # Ensure all time periods are represented, filling missing ones with count = 0
    complete_data <- if(input$intLog_timePeriod != "Daily"){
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

    complete_data <- if(input$intLog_timePeriod == "Monthly"){
      complete_data %>% 
      mutate(
        display_time_period = format(time_period, "%b %Y"),
        display_time_period = factor(display_time_period, levels = unique(format(time_period, "%b %Y")))
      ) 
    }else{
      complete_data
    }


    # Fix display_time_period calculation with explicit handling of time zones
    bar_data <- if(input$intLog_timePeriod == "Yearly"){
      complete_data %>%
      mutate(
        display_time_period = case_when(
          input$intLog_timePeriod == "Yearly" ~ format(as.POSIXct(time_period, tz = "UTC"), "%Y"),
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

   # Pie Chart
  # EXT Users Loging Type
  output$plot_pie_IUS_LoginFrom <- renderPlotly({
    if(length(apiIntLogData())){
      
      data <- apiIntLogData() %>% filter(logTyp != "")
      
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

  #Bar-Graph
  #Login per Lvl Ref
  output$plot_bar_intUserSummaryLoginPerLvlRef <- renderPlotly({
    
    if(length(apiIntLogData()))
      
      plot_ly(
        LginLvlRef(),
        x = ~TYP_NAME,
        y = ~count,
        type = "bar",
        marker = list(color = plot_colour),
        orientation = "v"
      ) %>% 
      layout(
        xaxis = list(title = "Login Lvl Ref"),
        yaxis = list(title = "Number") 
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

  #Bar-Graph
  #Login per data Ref
  output$plot_bar_intUserSummaryLoginPerDataRef <- renderPlotly({
    
    if(length(apiIntLogData()))
      plot_ly(
        DataLvlRef(),
        x = ~TYP_NAME,
        y = ~count,
        type = "bar",
        marker = list(color = plot_colour),
        orientation = "v"
      ) %>% 
      layout(
        xaxis = list(title = "Login Data Ref"),
        yaxis = list(title = "Number") 
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })










#   #Location USER MAPPING
#   fetchBadgeText <- "Fetching data, please wait"
#   allLocData <- reactiveVal(tibble())
#   allLocCall_badgeState <- reactiveVal(list(visible = FALSE, text = fetchBadgeText, exist=FALSE))
  
#   # Render the badge dynamically based on state
#   output$allLocCall_intSmTab_badge <- renderUI({
#     state <- allLocCall_badgeState()
#     if (state$visible & state$exist) {
#       dashboardBadge(state$text, color = "danger")
#     } else {
#       NULL # Render nothing if not visible
#     }
#   })

# # Shiny server code
# observe({
#   allLocCall_badgeState(list(visible = TRUE, text = fetchBadgeText, exist = TRUE))
#   token <- isolate(bearer_token())
#   req(token)

#   api_body <- list(
#     apiId = "SUA00154"
#   )
#   print(api_body)
#   api_url <- "http://192.168.0.44/SuV4Sa/SUF00021/getAllLocations"

#   allLocData(tibble())  # Initialize the reactive value as an empty tibble
#   later::later(function() {
#     # Ensure token is available
#     req(token)

#     # Make the POST request with Bearer token
#     response <- POST(
#       api_url,
#       body = toJSON(api_body, auto_unbox = TRUE),
#       encode = "json",
#       add_headers(Authorization = paste("Bearer", token)),
#       content_type_json()
#     )

#     emptyNode <- list(
#       text = "No Data",
#       children = list()
#     )
    
#     # Process the response
#     if (status_code(response) == 200) {
#       # Extract response content as text and parse JSON
#       response_text <- content(response, "text", encoding = "UTF-8")
#       data <- fromJSON(response_text, simplifyVector = TRUE)
      
#       if (!is.null(data$content$qryRsltSet) && length(data$content$qryRsltSet)) {
#         qry_data <- data$content$qryRsltSet
#         str(qry_data)  # Check the structure of the data

#         # Initialize the empty tibble
#         empty_tibble <- tibble(Location = character())

#         # Define the traverse_tree function to recursively traverse the data
#         traverse_tree <- function(node) {
#           # Check if the node is a list and has a 'text' field
#           if (is.list(node)) {
#             # Ensure the node has a 'text' field and add to tibble
#             if (!is.null(node$text)) {
#               print(node$text)
#               empty_tibble <<- add_row(empty_tibble, Location = node$text)
#             }

#             # Check for children and recursively traverse them
#             if (!is.null(node$children) && length(node$children) > 0) {
#               for (child in node$children) {
#                 traverse_tree(child)  # Recursively process each child
#               }
#             }
#           } else if (is.data.frame(node)) {
#             # If the node is a data frame, iterate over each row
#             apply(node, 1, function(row) {
#               # Extract the 'text' value as a character vector
#               if (!is.null(row["text"])) {
#                 empty_tibble <<- add_row(empty_tibble, Location = as.character(row["text"]))
#               }
#             })
#           }
#         }

#         # Start the tree traversal from the root of the data
#         lapply(qry_data, traverse_tree)


        
#         # Update the reactive state
#         allLocCall_badgeState(list(visible = FALSE, text = "", exist = FALSE))
#         allLocData(empty_tibble)  # Update the reactive value within the main reactive context
#       } else {
#         # Handle the case when no data is found
#         allLocData(tibble())
#         allLocCall_badgeState(list(visible = FALSE, text = "0 Record Found", exist = FALSE))

#         print("No data found in qryRsltSet")
#       }
#     } else {
#       # Handle the error when the API request fails
#       allLocCall_badgeState(list(visible = FALSE, text = "Failed to fetch data", exist = FALSE))
#       allLocData(tibble())
#     }
#   })
# })








  # # Render infoBox
  # output$extSp_NumLocMaped <- renderInfoBox({
  #   req(allLocData())
    
  #   totalRescount <- if (length(allLocData())) {
  #     length(allLocData()$userId)
  #   } else {
  #     0 
  #   }
    
  #   infoBox(
  #     value = totalRescount,
  #     title = "Total Num of Locations Mapped",
  #     icon = icon("bars", class = "fas fa-bars"),
  #     color = "primary"
  #   )
  # })

  # # Data table rendering
  # output$extSp_LocMaped_TABLE <- renderDT({
    
  #   if(length(allLocData()))
  #     datatable(allLocData(), 
  #               selection = "single",
  #               options = list(
  #                 scrollX = TRUE,
  #                  pageLength = 5,  # Default number of rows
  #                 lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
  #               ))
    
    
  # })
  # # Download handler for exporting data as CSV
  # output$extSp_LocMaped_download <- downloadHandler(
  #   filename = function() {
  #     paste("intSp_locMaped_download_", Sys.Date(), ".csv", sep = "")
  #   },
  #   content = function(file) {
  #     write.csv(allLocData(), file, row.names = FALSE) # Ensure `data` is a data.frame
  #   },
  #   contentType = "text/csv"
  # )






}

