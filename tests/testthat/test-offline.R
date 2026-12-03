test_that("without a connection, downloads stop at once with a clear error", {
    rm(list = ls(.bdState), envir = .bdState)
    withr::defer(rm(list = ls(.bdState), envir = .bdState))
    local_mocked_bindings(.bdReachable = function() FALSE)
    started <- Sys.time()
    expect_error(bdSearchTaxon("Phaeobacter"), "cannot reach BacDive")
    expect_error(bdFetch(1, cache = FALSE), "Check your internet connection")
    expect_lt(as.numeric(Sys.time() - started, units = "secs"), 5)
})

test_that("a connection lost during a session gives the same error", {
    rm(list = ls(.bdState), envir = .bdState)
    withr::defer(rm(list = ls(.bdState), envir = .bdState))
    local_mocked_bindings(.bdReachable = function() TRUE)
    ## Nothing listens on port 9, so the connection fails.
    withr::local_options(bdiver.base_url = "http://127.0.0.1:9/",
        bdiver.max_tries = 2L)
    expect_error(bdFetch(1, cache = FALSE), "cannot reach BacDive")
})

test_that("cached records can be used without a connection", {
    localCache()
    local_mocked_bindings(.bdFetchBatch = fakeBacDive(1:3)$fetch)
    bdFetch(1:3)
    local_mocked_bindings(.bdFetchBatch = function(ids, ...) {
        stop("no connection expected")
    })
    expect_length(bdFetch(1:3), 3L)
})

test_that("an unreachable BacDive is detected", {
    rm(list = ls(.bdState), envir = .bdState)
    withr::defer(rm(list = ls(.bdState), envir = .bdState))
    withr::local_options(bdiver.base_url = "http://127.0.0.1:9/")
    expect_false(.bdReachable())
    expect_null(.bdState[["reachable"]])
})
