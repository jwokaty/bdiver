## The message shown when bdiver is attached, for example:
##
##   BacDive release 20251217.10
##   119 records (693.1 kB) in cache (~/.cache/R/bdiver)
##   A new BacDive release 20260601.11 is available
##
## `currentRelease` is BacDive's current release, or NA when unknown.
## Returns NULL when there is nothing to say.
.bdStartupMessage <- function(currentRelease = NA_character_,
    interactive = interactive()) {
    summary <- .bdCacheSummary()
    cachedReleases <- summary[["releases"]]
    lines <- character()

    ## The release of the cached records, or else BacDive's current one.
    shownRelease <- if (length(cachedReleases)) cachedReleases else
        currentRelease[!is.na(currentRelease)]
    if (length(shownRelease))
        lines <- paste("BacDive release",
            paste(shownRelease, collapse = " and "))

    if (!is.null(summary)) {
        lines <- c(lines, paste0(format(summary[["strains"]],
            big.mark = ","), " records (", .bdFormatSize(.bdCacheSize()),
            ") in cache (", .bdShortPath(.bdCacheDir()), ")"))
    } else if (is.null(.bdCacheChoice()) && interactive) {
        lines <- c(lines, paste0("bdiver can cache downloaded records; you ",
            "will be asked the first time you download\ndata. See ?bdCache."))
    }

    if (length(cachedReleases) && !is.na(currentRelease) &&
        any(cachedReleases < currentRelease))
        lines <- c(lines, paste("A new BacDive release", currentRelease,
            "is available"))

    if (.bdUsePredictions())
        lines <- c(lines, paste0("AI-predicted traits are included; turn ",
            "this off with bdPredictionsDisable()."))
    if (!length(lines))
        return(NULL)
    paste(lines, collapse = "\n")
}

## A path with the home directory written as "~".
.bdShortPath <- function(path) {
    home <- normalizePath("~", winslash = "/", mustWork = FALSE)
    path <- normalizePath(path, winslash = "/", mustWork = FALSE)
    if (startsWith(path, paste0(home, "/")))
        path <- paste0("~", substring(path, nchar(home) + 1L))
    path
}

## BacDive's current release, looked up only in interactive sessions where
## the terms of use were agreed to and the check is on; NA otherwise.
.bdStartupRelease <- function() {
    if (!interactive() || !isTRUE(.bdTermsAccepted()) ||
        !isTRUE(getOption("bdiver.check_release", TRUE)))
        return(NA_character_)
    release <- .bdCurrentRelease(quick = TRUE)
    ## The new-release notice is shown here, so not again on first use.
    .bdState[["notified"]] <- TRUE
    release
}

.onAttach <- function(libname, pkgname) {
    msg <- tryCatch(.bdStartupMessage(.bdStartupRelease()),
        error = function(e) NULL)
    if (!is.null(msg))
        packageStartupMessage(msg)
}
