#' Handle last command errors
#'
#' When the last command endpoint fails, handle errors
#'
#' @param handle HTTR handle
#'
#' @importFrom httr GET content
#' @importFrom stringr str_extract str_remove
#' @importFrom jsonlite fromJSON
#' @importFrom cli cli_abort
#'
#' @return error message only
#'
#' @noRd
.handle_last_command_error <- function(conn) {
  command <- GET(
    handle = conn@handle,
    path = "/lastcommand",
    config = add_headers(.get_auth_header(conn))
  )
    json_returned <- content(command)

    if(command$status == 404) {json_returned <- list(status = "404")}
    if (json_returned$status == "FAILED") {
    command <- json_returned$expression %>%
    str_extract("(?<=value=\\{)(.+)") %>%
    str_remove("\\}\\)\\)")
    expression <- json_returned$expression
    message <- fromJSON(str_extract(json_returned$message, "\\{(.*)\\}"))$message

    if (is.na(command)) {
      command <- expression
    }
    cli_abort(
      c(
        "Command {.val {command}} failed on {.val {conn@name}}.",
        "x" = "Error whilst evaluating {.code {expression}}.",
        .describe_server_message(message)
      ),
      call = NULL
    )
  }
}

#' Handle generic request errrors
#'
#' @param response HTTR response
#'
#' @importFrom httr content
#' @importFrom cli cli_abort
#'
#' @noRd
.handle_request_error <- function(response) {
  status <- response$status_code
  if (status == 400) {
    message <- content(response)$message
    cli_abort(c("Bad request.", .describe_server_message(message)), call = NULL)
  } else if (status == 401) {
    cli_abort(
      c("Unauthorized.", "x" = "Server returned status {status}."),
      call = NULL
    )
  } else if (status == 403) {
    cli_abort(
      c("Access denied.", "x" = "Server returned status {status}."),
      call = NULL
    )
  } else if (status == 404) {
    message <- content(response)$message
    cli_abort(
      c(
        "Not found.",
        "x" = "Server returned status {status}.",
        .describe_server_message(message)
      ),
      call = NULL
    )
  } else if (status == 500) {
    message <- content(response, "text", encoding = "UTF-8")
    cli_abort(
      c("Internal server error.", .describe_server_message(message)),
      call = NULL
    )
  } else if (status == 503) {
    message <- content(response, "text", encoding = "UTF-8")
    cli_abort(
      c("Service unavailable.", .describe_server_message(message)),
      call = NULL
    )
  }
}

#' Describe the text returned by the server as an error bullet
#'
#' @param message the message returned by the server
#' @return a cli bullet, or NULL when the server returned no text
#'
#' @noRd
.describe_server_message <- function(message) {
  if (length(message) == 0 || !nzchar(message[1])) {
    return(NULL)
  }
  c("x" = "Server returned: {message}")
}

#' Unlist character list
#'
#' @param character_list list of character values
#'
#' @noRd
.unlist_character_list <- function(character_list) {
  if (length(character_list) == 0) {
    character()
  } else {
    unlist(character_list)
  }
}

#' Convert list to data.frame
#'
#' @param list list object in R
#' @importFrom dplyr bind_rows %>%
#'
#' @noRd

.list_to_data_frame <- function(response){
  out <- bind_rows(response) %>% data.frame
  return(out)
}

#' Retry request after timeout
#'
#' @param conn HTTR connection
#'
#' @importFrom httr content add_headers RETRY
#'
#' @noRd
.retry_until_last_result <- function(conn) {
  response <- RETRY(
    verb = "GET",
    handle = conn@handle,
    path = "/lastresult",
    terminate_on = c(200, 404, 401),
    config = add_headers(c("Accept" = "application/octet-stream",
                                 .get_auth_header(conn)))
  )

  if (response$status_code == 404) {
    return(.handle_last_command_error(conn))
  }

  .handle_request_error(response)

  content <- content(response)
  if (is.null(content)) {
    NULL
  } else {
    unserialize(content)
  }
}

#' Rename a column
#'
#' @param data_frame data.frame containing the column
#' @param name old name
#' @param new_name new name
#'
#' @noRd
.rename_column <- function(data_frame, name, new_name) {
  colnames(data_frame)[colnames(data_frame) == name] <- new_name
  data_frame
}

#' Fill column with a value
#'
#' @param data_frame containing the column
#' @param column designated column
#' @param value new value
#'
#' @noRd
.fill_column <- function(data_frame, column, value) {
  if (length(data_frame) > 0) {
    data_frame[column] <- value
  }
  data_frame
}

#' Deparse expression
#'
#' This function turns unevaluated expressions
#' (where ‘expression’ is taken in a wider sense than the
#' strict concept of a vector of mode "expression" used in expression)
#' into character strings (a kind of inverse to parse).
#'
#' @param expr expression to parse
#'
#' @seealso \code{\link{deparse}}
#'
#' @noRd
.deparse <- function(expr) {
  expression <- expr
  # convert a call to a string
  if (is.language(expr)) {
    expression <- deparse(expr)
    if (length(expression) > 1) {
      expression <- paste(expression, collapse = "\n")
    }
  } else if (!is.character(expr)) {
    cli_abort(
      "{.arg expr} must be a call or a character vector, not {.obj_type_friendly {expr}}.",
      call = NULL
    )
  }
  return(expression)
}

#' Creates an authorization header if the connection was created using a token.
#'
#' @param conn HTTR connection
#'
#' @noRd
.get_auth_header <- function(conn) {
  if (stringr::str_length(conn@token) > 0) {
    c("Authorization" = paste0("Bearer ", conn@token))
  } else {
    c()
  }
}

## Needed to mock base function in tests
deparse <- NULL
