registered <- getDLLRegisteredRoutines("naryn")$.Call
num_args <- purrr::map_int(registered, "numParameters")

test_that("the registered numbers of arguments match the C++ definitions", {
    src_files <- list.files(test_path("../../src"), pattern = "\\.cpp$", full.names = TRUE)
    skip_if(length(src_files) == 0, "The sources are not available")

    src <- purrr::map_chr(src_files, ~ paste(sub("//.*", "", readLines(.x, warn = FALSE)), collapse = "\n"))
    defs <- stringr::str_match_all(src, "\nSEXP\\s+((?:C_)?(?:emr|update|logical)_\\w+)\\s*\\(([^)]*)\\)\\s*\\{")
    defs <- do.call(rbind, defs)
    expected <- stringr::str_count(defs[, 3], "SEXP")
    names(expected) <- defs[, 2]

    expect_gt(length(expected), 0)
    expect_equal(num_args[sort(names(num_args))], expected[sort(names(expected))])
})

test_that("R code calls only registered functions and with the right number of arguments", {
    find_calls <- function(x) {
        if (identical(x[[1]], quote(.emr_call)) && is.character(x[[2]])) {
            x$silent <- NULL
            return(stats::setNames(length(x) - 2L, x[[2]]))
        }
        unlist(purrr::map(Filter(is.call, as.list(x)), find_calls))
    }

    ns <- asNamespace("naryn")
    funcs <- purrr::keep(mget(ls(ns, all.names = TRUE), envir = ns), is.function)
    calls <- unlist(purrr::map(Filter(is.call, purrr::map(unname(funcs), body)), find_calls))

    expect_gt(length(calls), 0)
    expect_equal(calls, num_args[names(calls)])
})
