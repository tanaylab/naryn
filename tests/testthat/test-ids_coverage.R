load_test_db()


test_that("emr_ids_coverage works", {
    expect_equal(
        emr_ids_coverage(data.frame(id = 0:200), c("track7", "track6")),
        c(track7 = 201L, track6 = 63L)
    )
})

test_that("emr_ids_coverage works with filter", {
    expect_equal(
        emr_ids_coverage(data.frame(id = 0:200), c("track7", "track6"), filter = "track2"),
        c(track7 = 201L, track6 = 24L)
    )
})

test_that("emr_ids_coverage works with data frame", {
    r <- emr_extract("track4")
    expect_equal(
        emr_ids_coverage(r, c("track7", "track6")),
        c(track7 = 409L, track6 = 131L)
    )
    expect_equal(
        emr_ids_coverage(r, c("track7", "track6"), filter = "track2"),
        c(track7 = 409L, track6 = 41L)
    )
})

test_that("emr_ids_coverage with filter", {
    expect_equal(
        emr_ids_coverage("track5", c("track7", "track6"), filter = "track1"),
        c(track7 = 909L, track6 = 11L)
    )
})

test_that("emr_ids_vals_coverage works", {
    expect_regression(emr_ids_vals_coverage(data.frame(id = 0:200), c("track7", "track6")), "ids_coverage.1")
})

test_that("emr_ids_vals_coverage works with filter", {
    expect_regression(emr_ids_vals_coverage(data.frame(id = 0:200), c("track7", "track6"), filter = "track2"), "ids_coverage.2")
})

test_that("emr_ids_vals_coverage works with filter emr_extract df ", {
    r <- emr_extract("track4")
    expect_regression(emr_ids_vals_coverage(r, c("track7", "track6")), "ids_coverage.3")
})

test_that("emr_ids_vals_coverage works with emr_extract df and a filter", {
    r <- emr_extract("track4")
    expect_regression(emr_ids_vals_coverage(r, c("track7", "track6"), filter = "track2"), "ids_coverage.4")
})

test_that("emr_ids_vals_coverage works with track name and filter", {
    expect_regression(emr_ids_vals_coverage("track5", c("track7", "track6"), filter = "track1"), "ids_coverage.5")
})

test_that("ids can be given as a logical track", {
    emr_track.logical.create("l_ids", "track7", c(1, 2))
    withr::defer(emr_track.logical.rm("l_ids", force = TRUE))
    ids <- emr_track.ids("l_ids")

    expect_equal(emr_ids_coverage("l_ids", c("track7", "track6")), emr_ids_coverage(ids, c("track7", "track6")))
    expect_equal(emr_ids_coverage("l_ids", c("l_ids", "track6")), emr_ids_coverage(ids, c("l_ids", "track6")))
    expect_equal(emr_ids_vals_coverage("l_ids", c("track7", "l_ids")), emr_ids_vals_coverage(ids, c("track7", "l_ids")))
})

test_that("the filter of a coverage can be a local data frame", {
    emr_track.logical.create("l_cov", "track7", c(1, 2))
    emr_vtrack.create("v_cov", "track7", func = "exists", params = 1)
    emr_filter.create("f_cov", "v_cov")
    withr::defer({
        emr_track.logical.rm("l_cov", force = TRUE)
        emr_filter.rm("f_cov")
        emr_vtrack.rm("v_cov")
    })
    ids <- data.frame(id = 0:200)

    with_local <- function(fun, tracks, filter) {
        local_ids <- data.frame(id = 0:50)
        res <- fun(ids, tracks, filter = filter)
        expect_equal(ls(all.names = TRUE), c("filter", "fun", "local_ids", "res", "tracks"))
        res
    }
    with_global <- function(fun, tracks, filter) {
        assign("global_ids", data.frame(id = 0:50), envir = globalenv())
        withr::defer(rm("global_ids", envir = globalenv()))
        fun(ids, tracks, filter = sub("local_ids", "global_ids", filter))
    }

    for (fun in list(emr_ids_coverage, emr_ids_vals_coverage)) {
        # a logical track and several tracks with a filter on a virtual track call the function again
        expect_equal(with_local(fun, "l_cov", "local_ids"), with_global(fun, "l_cov", "local_ids"))
        for (tracks in list("track7", c("track7", "l_cov"))) {
            expect_equal(with_local(fun, tracks, "local_ids & f_cov"), with_global(fun, tracks, "local_ids & f_cov"))
        }
    }
})

test_that("emr_ids_vals_coverage ignores missing values", {
    withr::defer(emr_track.rm("cat_na", force = TRUE))
    records <- data.frame(id = c(1, 2, 3, 4, 5, 1, 2), time = 1:7, value = c(1, 2, NaN, 1, NaN, 2, 1))
    emr_track.import("cat_na", space = "global", categorical = TRUE, src = records)
    res <- emr_ids_vals_coverage(data.frame(id = 1:5), "cat_na")
    expect_equal(res$val, c(1, 2))
    expect_equal(res$count, c(3, 2))
    expect_equal(as.character(res$track), rep("cat_na", 2))
})
