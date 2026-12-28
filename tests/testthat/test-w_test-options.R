load_test_db()


test_that("emr_multitasking works", {
    withr::local_options(emr_multitasking = TRUE)
    r1 <- emr_summary("track2", iterator = 4, stime = 20, etime = 9000, keepref = TRUE, filter = "track0|track1|track3|track4|track5|track6|track7|track8")
    expect_regression(r1, "options.1")
    withr::local_options(emr_multitasking = FALSE)
    r2 <- emr_summary("track2", iterator = 4, stime = 20, etime = 9000, keepref = TRUE, filter = "track0|track1|track3|track4|track5|track6|track7|track8")
    expect_regression(r2, "options.2")
    expect_equal(r1, r2)
})

test_that("emr_max.data.size works", {
    withr::local_options(emr_multitasking = TRUE)
    withr::local_options(emr_max.data.size = 200000000)
    r1 <- emr_extract("track2", sort = TRUE, iterator = 4, stime = 20, etime = 9000, keepref = TRUE, filter = "track0|track1|track3|track4|track5|track6|track7|track8")
    expect_regression(r1, "options.3")
    withr::local_options(emr_multitasking = FALSE)
    withr::local_options(emr_max.data.size = 10000000)
    expect_error(emr_extract("track2", sort = TRUE, iterator = 4, stime = 20, etime = 9000, keepref = TRUE, filter = "track0|track1|track3|track4|track5|track6|track7|track8"))
})

test_that("a call that fails because no database is loaded leaves nothing behind", {
    emr_filter.create("f1", "track1")
    withr::defer(emr_filter.rm("f1"))
    db_dirs <- c(.naryn$EMR_GROOT, .naryn$EMR_UROOT)
    old_umask <- Sys.umask("022")
    withr::defer(Sys.umask(old_umask))

    emr_db.unload()
    withr::defer(emr_db.connect(db_dirs))
    expect_error(emr_filter.attr.time.shift("f1", 10), "Database was not loaded")
    expect_equal(Sys.umask(), as.octmode("022"))

    # the options are read again by the next call
    emr_db.connect(db_dirs)
    withr::local_options(emr_max.data.size = 5)
    expect_error(emr_extract("track1"), "size exceeded the maximal allowed")
})

test_that("multitasking leaves the child processes of others alone", {
    skip_on_os("windows")
    withr::local_options(emr_multitasking = TRUE)
    con <- pipe("exit 3", "r")
    readLines(con) # until the process ends; it is collected by close(), which returns its status
    Sys.sleep(0.2)
    emr_summary("track2", iterator = 4, stime = 20, etime = 9000, keepref = TRUE)
    expect_gt(close(con), 0) # -1 if it was collected by others
})
