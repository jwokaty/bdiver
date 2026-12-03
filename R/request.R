## Internal helpers for talking to the BacDive v2 API.

.bdBaseUrl <- function() {
    getOption("bdiver.base_url", "https://api.bacdive.dsmz.de/v2/")
}

## Maximum number of BacDive IDs accepted by the fetch endpoint. Exports
## and the cache work in batches of this size.
.bdMaxIds <- function() {
    100L
}

.bdUserAgent <- function() {
    version <- tryCatch(
        as.character(utils::packageVersion("bdiver")),
        error = function(e) "devel"
    )
    paste0("bdiver/", version, " (https://github.com/jwokaty/bdiver)")
}

## Extract a readable error message from a BacDive error response.
.bdErrorBody <- function(resp) {
    body <- tryCatch(
        httr2::resp_body_json(resp),
        error = function(e) NULL
    )
    if (is.null(body))
        return(NULL)
    msgs <- vapply(body[["exception"]], function(x) {
        as.character(x[["message"]] %||% "")
    }, character(1))
    c(body[["message"]], msgs[nzchar(msgs)])
}

## Build a request for a path (e.g. "fetch/1") or a full URL. Requests are
## rate limited and retried after server or network errors.
.bdRequest <- function(url, query = list(),
    timeout = getOption("bdiver.timeout", 300),
    maxTries = getOption("bdiver.max_tries", 5L)) {
    if (!grepl("^https?://", url))
        url <- paste0(.bdBaseUrl(), url)
    req <- httr2::request(url)
    req <- httr2::req_url_query(req, !!!query)
    req <- httr2::req_headers(req, Accept = "application/json")
    req <- httr2::req_user_agent(req, .bdUserAgent())
    req <- httr2::req_timeout(req, timeout)
    req <- httr2::req_retry(
        req,
        max_tries = maxTries,
        is_transient = function(resp) {
            httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)
        },
        retry_on_failure = TRUE
    )
    req <- httr2::req_throttle(req, rate = getOption("bdiver.rate", 1))
    httr2::req_error(req, body = .bdErrorBody)
}

## Perform a request and return the parsed JSON body. Objects are returned
## as named lists and arrays as unnamed lists.
.bdGet <- function(url, query = list(),
    timeout = getOption("bdiver.timeout", 300),
    maxTries = getOption("bdiver.max_tries", 5L)) {
    .bdCheckTerms()
    ## Quick requests (one try) skip the check, so they stay quick.
    if (maxTries > 1L && !.bdReachable())
        .bdOfflineError()
    req <- .bdRequest(url, query, timeout = timeout, maxTries = maxTries)
    resp <- tryCatch(httr2::req_perform(req),
        httr2_failure = function(e) .bdOfflineError())
    httr2::resp_body_json(resp, simplifyVector = FALSE)
}

#' Check that BacDive can be reached
#'
#' `bdAvailable()` checks whether BacDive's web service answers, for example
#' before running code that downloads data. Once BacDive has answered, it is
#' not checked again in the R session.
#'
#' @return `TRUE` if BacDive can be reached, otherwise `FALSE`.
#'
#' @examples
#' if (bdAvailable()) {
#'     bdSearchCultureCollection("DSM 26640")
#' }
#'
#' @export
bdAvailable <- function() {
    .bdReachable()
}

## Whether BacDive can be reached, checked with a quick request. Once it
## succeeds, it is not checked again in the session.
.bdReachable <- function() {
    if (isTRUE(.bdState[["reachable"]]))
        return(TRUE)
    req <- httr2::request(.bdBaseUrl())
    req <- httr2::req_user_agent(req, .bdUserAgent())
    req <- httr2::req_timeout(req, 10)
    req <- httr2::req_retry(req, max_tries = 2L, retry_on_failure = TRUE)
    ## Any answer, even an error page, means BacDive is reachable.
    req <- httr2::req_error(req, is_error = function(resp) FALSE)
    reachable <- tryCatch({
        httr2::req_perform(req)
        TRUE
    }, error = function(e) FALSE)
    if (reachable)
        .bdState[["reachable"]] <- TRUE
    reachable
}

.bdOfflineError <- function() {
    stop("cannot reach BacDive (", httr2::url_parse(.bdBaseUrl())$hostname,
        "). Check your internet connection. Records already in the cache ",
        "can still be used; see ?bdCache.", call. = FALSE)
}

## Percent-encode one or more values for use in a URL path. Multiple values
## are separated by semicolons, which BacDive interprets as "any of".
.bdPathValue <- function(x) {
    x <- trimws(as.character(x))
    if (!length(x) || anyNA(x) || any(!nzchar(x)))
        stop("search values must be non-empty, non-missing strings",
            call. = FALSE)
    paste(vapply(x, utils::URLencode, character(1), reserved = TRUE),
        collapse = ";")
}
