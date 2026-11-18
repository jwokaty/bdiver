## Use temporary settings, with the terms not yet agreed to.
localTerms <- function(env = parent.frame()) {
    withr::local_options(bdiver.terms_accepted = NULL,
        bdiver.config_dir = withr::local_tempdir(.local_envir = env),
        .local_envir = env)
    rm(list = ls(.bdState), envir = .bdState)
    withr::defer(rm(list = ls(.bdState), envir = .bdState), envir = env)
}

test_that("interactive users are asked once, and their answer is saved", {
    localTerms()
    asked <- 0L
    local_mocked_bindings(.bdInteractive = function() TRUE,
        .bdAsk = function(question) {
            asked <<- asked + 1L
            TRUE
        })
    expect_message(.bdCheckTerms(), "CC BY 4.0")
    expect_true(.bdTermsAccepted())
    expect_silent(.bdCheckTerms())
    expect_identical(asked, 1L)
})

test_that("downloads stop when the terms are declined", {
    localTerms()
    local_mocked_bindings(.bdInteractive = function() TRUE,
        .bdAsk = function(question) FALSE)
    expect_error(suppressMessages(.bdGet("fetch/1")),
        "agree to BacDive's terms")
    expect_false(.bdTermsAccepted())
})

test_that("sessions that are not interactive are shown the terms once", {
    localTerms()
    local_mocked_bindings(.bdInteractive = function() FALSE)
    expect_message(.bdCheckTerms(), "you agree to these terms")
    expect_silent(.bdCheckTerms())
    expect_null(.bdTermsAccepted())
})

test_that("bdTerms shows the terms and a link", {
    localTerms()
    local_mocked_bindings(.bdInteractive = function() FALSE)
    expect_message(bdTerms(), "https://bacdive.dsmz.de/about", fixed = TRUE)
    expect_false(suppressMessages(bdTerms()))
    expect_output(print(bdSettings()), "terms of use: not agreed yet")
})
