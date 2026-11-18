## BacDive's terms of use
##
## Before the first download, interactive users are shown a summary of
## BacDive's terms of use and asked to agree; the answer is saved with the
## other settings. Sessions that are not interactive cannot be asked, so
## they are shown the summary once per session instead.

.bdTermsUrl <- function() {
    "https://bacdive.dsmz.de/about"
}

.bdTermsText <- function() {
    paste(c(
        "BacDive's terms of use",
        "    BacDive data are licensed under the Creative Commons Attribution",
        "    4.0 International License (CC BY 4.0): you may use and share",
        "    them if you credit BacDive. Please cite: Schober I, et al.",
        "    BacDive in 2025: the core database for prokaryotic strain data.",
        "    Nucleic Acids Research (2025), doi:10.1093/nar/gkae959.",
        "    For commercial use, contact BacDive. The data may be subject to",
        "    benefit-sharing obligations under the Convention on Biological",
        "    Diversity.",
        paste0("    Full terms: ", .bdTermsUrl())
    ), collapse = "\n")
}

## TRUE when the user agreed, FALSE when they declined, NULL when they
## have not been asked yet.
.bdTermsAccepted <- function() {
    .bdSetting("terms_accepted")
}

## Called before every request to BacDive.
.bdCheckTerms <- function() {
    if (isTRUE(.bdTermsAccepted()))
        return(invisible(TRUE))
    if (!.bdInteractive()) {
        if (!isTRUE(.bdState[["termsShown"]])) {
            .bdState[["termsShown"]] <- TRUE
            message(.bdTermsText(), "\nBy downloading BacDive data you ",
                "agree to these terms.")
        }
        return(invisible(TRUE))
    }
    if (!bdTerms())
        stop("you need to agree to BacDive's terms of use to download ",
            "data; run bdTerms() to see them again", call. = FALSE)
    invisible(TRUE)
}

#' BacDive's terms of use
#'
#' BacDive data are free to use under the Creative Commons Attribution 4.0
#' International License, provided you credit BacDive. Before bdiver first
#' downloads data, it shows a summary of the terms and asks you to agree;
#' your answer is saved. `bdTerms()` shows the summary again and, in an
#' interactive session, asks again.
#'
#' The full terms are at <https://bacdive.dsmz.de/about>.
#'
#' @return `TRUE` if you agree to the terms, `FALSE` otherwise, invisibly.
#'
#' @examples
#' bdTerms()
#'
#' @export
bdTerms <- function() {
    message(.bdTermsText())
    if (!.bdInteractive())
        return(invisible(isTRUE(.bdTermsAccepted())))
    answer <- .bdAsk("Do you agree to BacDive's terms of use?")
    agreed <- isTRUE(answer)
    .bdSaveSetting("terms_accepted", agreed)
    invisible(agreed)
}
