## The message shown when bdiver is attached, for example:
##
##   BacDive release 20251217.10, 1,496 records available in the cache
##   Cache: ~/.cache/R/bdiver (8.1 MB). To clear it, run bdCacheClear().
##   A new BacDive release is available: 20260601.11
##
## `currentRelease` is BacDive's current release, or NA when unknown.
## Returns NULL when there is nothing to say.
.bdStartupMessage <- function(currentRelease = NA_character_,
    interactive = interactive()) {
    lines <- character()
    summary <- .bdCacheSummary()
    cachedReleases <- summary[["releases"]]

    if (length(cachedReleases)) {
        lines <- paste0("BacDive release ",
            paste(cachedReleases, collapse = " and "), ", ",
            format(summary[["strains"]], big.mark = ","),
            " records available in the cache")
    } else if (!is.na(currentRelease)) {
        lines <- paste0("BacDive release ", currentRelease)
    }

    if (!is.null(summary)) {
        lines <- c(lines, paste0("Cache: ", .bdCacheDir(), " (",
            .bdFormatSize(.bdCacheSize()), "). To clear it, run ",
            "bdCacheClear()."))
    } else if (is.null(.bdCacheChoice()) && interactive) {
        lines <- c(lines, paste0("bdiver can cache downloaded records; you ",
            "will be asked the first time you download\ndata. See ?bdCache."))
    }

    if (length(cachedReleases) && !is.na(currentRelease) &&
        any(cachedReleases < currentRelease))
        lines <- c(lines, paste0("A new BacDive release is available: ",
            currentRelease))

    if (.bdUsePredictions())
        lines <- c(lines, paste0("AI-predicted traits are included; turn ",
            "this off with bdPredictionsDisable()."))
    if (!length(lines))
        return(NULL)
    paste(lines, collapse = "\n")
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
