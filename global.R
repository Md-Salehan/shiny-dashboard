handleApiCall <-function(api_body, api_url,api_data, token, badgeState=FALSE,session, onCallEnd=FALSE){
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

      status <- status_code(response)
      message <- ""
      
      # Process the response
      if (status == 200) {
        data <- content(response, "parsed", simplifyVector = TRUE)
        message <- if (!is.null(data$appMsgList$list[0]$errDesc)) data$appMsgList$list[0]$errDesc else "No msg"

        if (!is.null(data$content$qryRsltSet) & length(data$content$qryRsltSet)) {
          qry_data <- data$content$qryRsltSet
          qry_tibble <- as_tibble(qry_data)

          badgeState(list(visible = FALSE, text = "", exist= FALSE))
          api_data(qry_tibble)  # Update reactive value within main reactive context
        } else {
          api_data(tibble(
              message = message,
              success = FALSE,
              !!!as.list(api_body$criteria)
            ))
          badgeState(list(visible = FALSE, text = "0 Record Found", exist= FALSE))
          print("No data found in qryRsltSet")
        }
      } else {
        api_data(tibble(
              message = message,
              success = FALSE,
              !!!as.list(api_body$criteria)
            ))
        badgeState(list(visible = FALSE, text = "Failed to fetch data", exist= FALSE))
      }
      onCallEnd()
    }, 0)  # Set delay to 0 for immediate async execution
}




handleApiCall2 <- function(api_body, api_url, callBack, token, badgeState=FALSE, session, onCallEnd=FALSE) {
  later::later(function() {
    req(token)
    print("----------------API CALL---------------------")
    print(api_url)
    print(api_body)

    response <- POST(
      api_url,
      body = toJSON(api_body, auto_unbox = TRUE),
      encode = "json",
      add_headers(Authorization = paste("Bearer", token)), 
      content_type_json()
    )

    status <- status_code(response)
    message <- ""
    content_obj <- NULL

    if (status == 200) {
      data <- content(response, "parsed", simplifyVector = TRUE)
      message <- if (!is.null(data$appMsgList$list[0]$errDesc)) data$appMsgList$list[0]$errDesc else "No msg"
      content_obj <- data$content
      badgeState(list(visible = FALSE, text = "", exist= FALSE))
    } else {
      message <- "Failed to fetch data"
      content_obj <- NULL
      badgeState(list(visible = FALSE, text = message, exist= FALSE))
      print("Error at lvl 1")
    }

    # Call the callback with the object
    callBack(
      list(
      status = status,
      message = message,
      content = content_obj
      ), 
      api_body
    )

    onCallEnd()
    print("---------------------------------------------")
  }, 0)
}