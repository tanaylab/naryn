load_test_db()

test_that("filter works", {
    emr_filter.clear()
    fname <- emr_filter.create("f1", "track1", keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1"), "filter.1")
    expect_equal(fname, "f1")
})

test_that("time.shift is not allowed when keepref is TRUE", {
    expect_error(emr_filter.create("f1", "track1", keepref = TRUE, time.shift = 10))
})

test_that("'val' parameter of length greater than 1 can be used only with categorical tracks", {
    expect_error(emr_filter.create("f1", "track1", val = c(3, 5)))
})

test_that("filter works with time shift", {
    emr_filter.clear()
    emr_filter.create("f1", "track8", val = c(3, 5), time.shift = c(-10, 10))
    expect_regression(emr_extract("track7", keepref = TRUE, filter = "f1"), "filter.2")
})

test_that("'expiration' must be a positive integer", {
    expect_error(emr_filter.create("f1", "track8", expiration = -10))
})

test_that("'expiration' cannot be used when keepref is 'TRUE'", {
    expect_error(emr_filter.create("f1", "track8", keepref = TRUE, expiration = 100))
})

test_that("filter works with keepref", {
    emr_filter.clear()
    emr_filter.create("f1", "track8", expiration = 100)
    expect_regression(emr_extract("track7", keepref = TRUE, filter = "f1"), "filter.3")
})

test_that("filter works with keepref and val", {
    emr_filter.clear()
    emr_filter.create("f1", "track8", expiration = 100, val = c(3, 5))
    expect_regression(emr_extract("track7", keepref = TRUE, filter = "f1"), "filter.4")
})

test_that("filter works with keepref and time shift", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", keepref = FALSE, time.shift = 10)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1"), "filter.5")
})

test_that("filter works with keepref and time shift and stime etime #1", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", keepref = FALSE, time.shift = c(10, 20))
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1"), "filter.6")
})

test_that("use a track as filter", {
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "!track1"), "filter.7")
})

test_that("use multiple tracks as filter", {
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "!track0 | !track1"), "filter.8")
})

test_that("filter works with keepref and time shift and stime etime #1", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "!f1"), "filter.9")
})

test_that("use multiple tracks as filter", {
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "track0 & track1"), "filter.10")
})

test_that("filter works", {
    emr_filter.clear()
    emr_filter.create("f1", "track0", keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1 & track1"), "filter.11")
})

test_that("filter works", {
    emr_filter.clear()
    emr_filter.create("f1", "track0", keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = FALSE, filter = "(f1 | track1) & !track5"), "filter.12")
})

test_that("filter works", {
    emr_filter.clear()
    emr_filter.create("f1", "track0", keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "(f1 | track1) & !track5"), "filter.13")
})

test_that("filter works", {
    emr_filter.clear()
    emr_filter.create("f1", "track0_sparse", keepref = TRUE)
    expect_regression(emr_extract("track2_sparse", stime = 10, etime = 1000, keepref = TRUE, filter = "(f1 | track1) & !track5_sparse"), "filter.14")
})

test_that("Id-time list contains two or more points that differ only by reference", {
    i1 <- emr_extract("track1", keepref = TRUE)
    expect_error(emr_extract("2 * track2", stime = 10, etime = 1000, keepref = TRUE, filter = "i1"))
})

test_that("filter works", {
    i1 <- emr_extract("track1", keepref = FALSE)
    expect_regression(emr_extract("2 * track2", stime = 10, etime = 1000, keepref = TRUE, filter = "i1"), "filter.15")
})

test_that("filter works", {
    i1 <- emr_extract("track1_sparse", keepref = FALSE)
    expect_regression(emr_extract("track2_sparse", stime = 10, etime = 1000, keepref = TRUE, filter = "i1"), "filter.16")
})

test_that("filter works", {
    emr_filter.clear()
    i1 <- emr_extract("track1", keepref = TRUE)
    emr_filter.create("f1", i1, keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1"), "filter.17")
})

test_that("filter works", {
    emr_filter.clear()
    i1 <- emr_extract("track1", keepref = FALSE)
    emr_filter.create("f1", i1, keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1"), "filter.18")
})

test_that("'time.shift' is not allowed when keepref is 'TRUE'", {
    emr_filter.clear()
    i1 <- emr_extract("track1", keepref = TRUE)
    expect_error(emr_filter.create("f1", i1, keepref = TRUE, time.shift = 10))
    expect_error(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1"))
})

test_that("filter works", {
    emr_filter.clear()
    i1 <- emr_extract("track1", keepref = FALSE)
    emr_filter.create("f1", i1, keepref = FALSE, time.shift = 10)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1"), "filter.19")
})

test_that("filter works", {
    emr_filter.clear()
    i1 <- emr_extract("track1", keepref = FALSE)
    emr_filter.create("f1", i1, keepref = FALSE, time.shift = c(10, 20))
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1"), "filter.20")
})

test_that("filter works", {
    i1 <- emr_extract("track1", keepref = FALSE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "!i1"), "filter.21")
})

test_that("filter works", {
    emr_filter.clear()
    i1 <- emr_extract("track1", keepref = TRUE)
    emr_filter.create("f1", i1, keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "!f1"), "filter.22")
})

test_that("filter works", {
    i0 <- emr_extract("track0", keepref = FALSE)
    i1 <- emr_extract("track1", keepref = FALSE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "i0 & i1"), "filter.23")
})

test_that("filter works", {
    emr_filter.clear()
    i0 <- emr_extract("track0", keepref = TRUE)
    i1 <- emr_extract("track1", keepref = FALSE)
    emr_filter.create("f1", i0, keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1 & i1"), "filter.24")
})

test_that("filter works", {
    emr_filter.clear()
    i0 <- emr_extract("track0", keepref = TRUE)
    i1 <- emr_extract("track1", keepref = FALSE)
    emr_filter.create("f1", i0, keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "f1 | i1"), "filter.25")
})

test_that("filter works", {
    emr_filter.clear()
    i0 <- emr_extract("track0", keepref = TRUE)
    i1 <- emr_extract("track1", keepref = FALSE)
    emr_filter.create("f1", i0, keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = FALSE, filter = "(f1 | i1) & !track5"), "filter.26")
})

test_that("filter works", {
    emr_filter.clear()
    i0 <- emr_extract("track0", keepref = TRUE)
    i1 <- emr_extract("track1", keepref = FALSE)
    emr_filter.create("f1", i0, keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "(f1 | i1) & !track5"), "filter.27")
})

test_that("filter works", {
    emr_filter.clear()
    i1 <- emr_extract("track1", keepref = FALSE)
    emr_filter.create("f1", "track0_sparse", keepref = TRUE)
    expect_regression(emr_extract("track2_sparse", stime = 10, etime = 1000, keepref = TRUE, filter = "(f1 | i1) & !track5_sparse"), "filter.28")
})

test_that("filter works", {
    i1 <- emr_screen("track1>990", stime = 500, etime = 2000)
    i1 <- data.frame(id = unique(i1$id))
    expect_regression(emr_extract("2 * track2", stime = 10, etime = 1000, keepref = TRUE, filter = "i1"), "filter.29")
})

test_that("Invalid format of id-time points", {
    emr_filter.clear()
    i1 <- emr_screen("track1>990", stime = 500, etime = 2000)
    i1 <- data.frame(id = unique(i1$id))
    expect_error(emr_filter.create("f1", i1, keepref = TRUE))
})

test_that("filter works", {
    i1 <- emr_screen("track1>990", stime = 500, etime = 2000)
    i1 <- data.frame(id = unique(i1$id))
    expect_regression(emr_extract("2 * track2", stime = 10, etime = 1000, keepref = TRUE, filter = "i1"), "filter.30")
})

test_that("filter works", {
    i1 <- emr_screen("track1>990", stime = 500, etime = 2000)
    i1 <- data.frame(id = unique(i1$id))
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "!i1"), "filter.31")
})

test_that("filter works", {
    i0 <- emr_screen("track0>990", stime = 500, etime = 2000)
    i0 <- data.frame(id = unique(i0$id))
    i1 <- emr_screen("track1>990", stime = 500, etime = 2000)
    i1 <- data.frame(id = unique(i1$id))
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "i0 & i1"), "filter.32")
})

test_that("filter works", {
    i0 <- emr_screen("track0>990", stime = 500, etime = 2000)
    i0 <- data.frame(id = unique(i0$id))
    i1 <- emr_screen("track1>990", stime = 500, etime = 2000)
    i1 <- data.frame(id = unique(i1$id))
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "i0 | i1"), "filter.33")
})

test_that("filter works", {
    i0 <- emr_screen("track0>990", stime = 500, etime = 2000)
    i0 <- data.frame(id = unique(i0$id))
    i1 <- emr_screen("track1>990", stime = 500, etime = 2000)
    i1 <- data.frame(id = unique(i1$id))
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = FALSE, filter = "(i0 | i1) & !track5"), "filter.34")
})

test_that("filter works", {
    emr_filter.clear()
    i0 <- emr_extract("track0", keepref = TRUE)
    i1 <- emr_screen("track1>990", stime = 500, etime = 2000)
    i1 <- data.frame(id = unique(i1$id))
    emr_filter.create("f1", i0, keepref = TRUE)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = "(f1 | i1) & !track5"), "filter.35")
})

test_that("start time cannot exceed end time", {
    i0 <- emr_screen("track0>700", keepref = FALSE)
    i1 <- emr_screen("track0<300", keepref = FALSE)
    num.rows <- min(nrow(i0), nrow(i1))
    t <- data.frame(stime = i0$time[1:num.rows], etime = i1$time[1:num.rows])
    expect_error(emr_extract("track2", stime = 10, etime = 20, keepref = TRUE, filter = "t"))
})

test_that("filter works", {
    i0 <- emr_screen("track5>990", keepref = FALSE)
    i1 <- emr_screen("track5<10", keepref = FALSE)
    num.rows <- min(nrow(i0), nrow(i1))
    t <- data.frame(stime = pmin(i0$time[1:num.rows], i1$time[1:num.rows]), etime = pmax(i0$time[1:num.rows], i1$time[1:num.rows]))
    expect_regression(emr_extract("track2", stime = 10, etime = 2000, keepref = TRUE, filter = "t"), "filter.36")
})

test_that("Invalid format of id-time points", {
    emr_filter.clear()
    i0 <- emr_screen("track5>990", keepref = FALSE)
    i1 <- emr_screen("track5<10", keepref = FALSE)
    num.rows <- min(nrow(i0), nrow(i1))
    t <- data.frame(stime = pmin(i0$time[1:num.rows], i1$time[1:num.rows]), etime = pmax(i0$time[1:num.rows], i1$time[1:num.rows]))
    expect_error(emr_filter.create("f1", t, keepref = FALSE, time.shift = c(1000, 3000)))
})

test_that("filter works", {
    expect_regression(emr_extract("track1", iterator = 1, keepref = FALSE, stime = 10, etime = 15), "filter.37")
})

test_that("beat iterator warning", {
    expect_warning(emr_extract("track1", iterator = 1, keepref = TRUE, stime = 10, etime = 15))
    expect_warning(expect_regression(emr_extract("track1", iterator = 1, keepref = TRUE, stime = 10, etime = 15), "filter.38"))
})

test_that("Cannot use an implicit time scope with Beat Iterator: please specify 'stime' and 'etime'", {
    emr_filter.clear()
    emr_filter.create("f1", "track0", keepref = FALSE, time.shift = c(10, 50))
    emr_filter.create("f2", "track3", keepref = TRUE)
    expect_error(emr_extract("track1", iterator = 1, keepref = TRUE, filter = "f1 & f2"))
})

test_that("filter works", {
    emr_filter.clear()
    emr_filter.create("f1", "track0", keepref = FALSE, time.shift = c(10, 50))
    emr_filter.create("f2", "track3", keepref = TRUE)
    expect_regression(emr_extract("track1", iterator = 1, stime = 20, etime = 5000, keepref = TRUE, filter = "f1 & f2"), "filter.39")
})

test_that("filter works", {
    emr_filter.clear()
    emr_filter.create("f1", "track0", keepref = FALSE, time.shift = c(10, 50))
    emr_filter.create("f2", "track3", keepref = FALSE)
    expect_regression(emr_extract("track1", iterator = 1, stime = 20, etime = 5000, keepref = TRUE, filter = "f1 & f2"), "filter.40")
})

test_that("filter works", {
    expect_regression(emr_extract("track1", iterator = 2, keepref = FALSE, stime = 10, etime = 15), "filter.41")
})

test_that("filter works", {
    expect_warning(expect_regression(emr_extract("track1", iterator = 2, keepref = TRUE, stime = 10, etime = 15), "filter.42"))
})

test_that("filter works", {
    emr_filter.clear()
    emr_filter.create("f1", "track0", keepref = FALSE, time.shift = c(10, 50))
    emr_filter.create("f2", "track3", keepref = TRUE)
    expect_regression(emr_extract("track1", iterator = 2, stime = 20, etime = 5000, keepref = TRUE, filter = "f1 & f2"), "filter.43")
})

test_that("filter works", {
    emr_filter.clear()
    emr_filter.create("f1", "track0", keepref = FALSE, time.shift = c(10, 50))
    emr_filter.create("f2", "track3", keepref = FALSE)
    expect_regression(emr_extract("track1", iterator = 2, stime = 20, etime = 5000, keepref = TRUE, filter = "f1 & f2"), "filter.44")
})

test_that("filter works", {
    set.seed(0)
    expect_regression(emr_extract("track1", iterator = list(2, data.frame(id = sample(1:1000, 500), time = sample(1:100, 500, replace = TRUE))), stime = 10, etime = 15), "filter.45")
})

test_that("filter works", {
    emr_filter.clear()
    emr_track.rm("test_track1", TRUE)
    emr_filter.create("f1", "track6", expiration = 100000)
    emr_track.create("test_track1", "user", TRUE, "track6", keepref = TRUE, filter = "f1")
    r <- emr_extract("track1", iterator = list(7, "test_track1"), stime = 40, etime = 190)
    emr_track.rm("test_track1", TRUE)
    expect_regression(r, "filter.46")
})

test_that("emr_filter.attr.src works", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", time.shift = c(-10, 20))
    emr_filter.attr.src("f1", "track2")
    expect_equal(emr_filter.attr.src("f1"), "track2")
})

test_that("emr_filter.attr.src fails when track doesn't exist", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", time.shift = c(-10, 20))
    expect_error(emr_filter.attr.src("f1", "track10"))
    expect_equal(emr_filter.attr.src("f1"), "track1")
})

test_that("emr_filter.attr.src works wotj data frame", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", time.shift = c(-10, 20))
    emr_filter.attr.src("f1", data.frame(id = c(1, 3), time = c(10, 30)))
    expect_equal(
        emr_filter.attr.src("f1"),
        structure(list(id = c(1, 3), time = c(10, 30)), class = "data.frame", row.names = c(NA, -2L))
    )
})

test_that("emr_filter.attr.src fails with invalit dataframe", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", time.shift = c(-10, 20))
    expect_error(emr_filter.attr.src("f1", data.frame(bla = 2)))
    expect_equal(emr_filter.attr.src("f1"), "track1")
})

test_that("emr_filter.attr.src works with a virtual track", {
    emr_filter.clear()
    emr_vtrack.clear()
    withr::defer(emr_vtrack.clear())
    emr_vtrack.create("vt", "track2")
    emr_filter.create("f1", "track1", val = 500, operator = ">")
    emr_filter.attr.src("f1", "vt")
    expect_equal(emr_filter.attr.src("f1"), "vt")

    emr_filter.create("f2", "vt", val = 500, operator = ">")
    expect_equal(
        emr_extract("track2", iterator = "track2", keepref = TRUE, filter = "f1"),
        emr_extract("track2", iterator = "track2", keepref = TRUE, filter = "f2")
    )
})

test_that("emr_filter.attr.keepref works", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", time.shift = c(-10, 20))
    emr_filter.attr.keepref("f1", TRUE)
    expect_true(emr_filter.attr.keepref("f1"))
})

test_that("emr_filter.attr.time.shift works", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", time.shift = c(-10, 20))
    emr_filter.attr.time.shift("f1", c(-17, 30))
    expect_equal(emr_filter.attr.time.shift("f1"), c(-17, 30))
})

test_that("emr_filter.attr.val works", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", time.shift = c(-10, 20))
    emr_filter.attr.val("f1", 500)
    expect_equal(emr_filter.attr.val("f1"), 500)
})

test_that("emr_filter.attr.val and emr_filter.attr.time.shift accept NULL", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", val = 700, time.shift = c(-10, 10))
    emr_filter.attr.val("f1", NULL)
    expect_null(emr_filter.attr.val("f1"))
    emr_filter.attr.time.shift("f1", NULL)
    expect_null(emr_filter.attr.time.shift("f1"))

    emr_filter.create("f2", "track1")
    expect_equal(emr_extract("track2", keepref = TRUE, filter = "f1"), emr_extract("track2", keepref = TRUE, filter = "f2"))
})

test_that("emr_filter.attr.expiration works", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", time.shift = c(-10, 20))
    emr_filter.attr.expiration("f1", 300)
    expect_equal(emr_filter.attr.expiration("f1"), 300)
})

test_that("emr_filter.exists works", {
    emr_filter.clear()
    emr_filter.create("f1", "track2", keepref = FALSE, time.shift = c(-10, 20))
    emr_filter.create("f2", "track2", keepref = FALSE, time.shift = c(-10, 30))
    expect_true(emr_filter.exists("f1"))
})

test_that("emr_filter.exists works", {
    emr_filter.clear()
    emr_filter.create("f1", "track2", keepref = FALSE, time.shift = c(-10, 20))
    emr_filter.create("f2", "track2", keepref = FALSE, time.shift = c(-10, 30))
    expect_false(emr_filter.exists("sdaf"))
})

test_that("emr_filter.info works", {
    emr_filter.clear()
    emr_filter.create("f1", "track2", keepref = FALSE, time.shift = c(-10, 20))
    expect_equal(
        emr_filter.info("f1"),
        list(
            src = "track2", time_shift = c(-10, 20), keepref = FALSE,
            val = NULL, expiration = NULL, operator = "=", use_values = FALSE
        )
    )
})

test_that("emr_filters.info works", {
    emr_filter.clear()
    emr_filter.create("f1", "track1", keepref = FALSE, time.shift = c(-10, 20))
    emr_filter.create("f2", "track2", keepref = FALSE, time.shift = c(-10, 30))
    expect_equal(
        emr_filters.info("f1 & (f2 | f2)"),
        list(
            f1 = list(
                src = "track1", time_shift = c(-10, 20), keepref = FALSE,
                val = NULL, expiration = NULL, operator = "=", use_values = FALSE
            ),
            f2 = list(
                src = "track2", time_shift = c(-10, 30), keepref = FALSE,
                val = NULL, expiration = NULL, operator = "=", use_values = FALSE
            )
        )
    )

    expect_error(emr_filters.info("f1 & savta"))
    expect_equal(emr_filters.info(""), list())
})

test_that("emr_filter.create works with -1 as val (kr issues)", {
    emr_filter.clear()
    df <- data.frame(id = 1, time = c(1, 2, 2), value = c(-1, 4, 3), ref = c(0, 0, 1))
    emr_track.import("minusone", space = .naryn$EMR_UROOT, categorical = TRUE, src = df)
    withr::defer(emr_track.rm("minusone", force = TRUE))
    emr_filter.create("f", "minusone", val = -1)
    t <- emr_extract("minusone", filter = "f")
    expect_equal(data.frame(id = 1, time = 1, ref = -1, minusone = -1), t)
})

test_that("emr_filter.ls works", {
    emr_filter.clear()
    emr_filter.create("f1", "track2", keepref = FALSE, time.shift = c(-10, 20))
    emr_filter.create("f2", "track2", keepref = FALSE, time.shift = c(-10, 30))
    expect_equal(emr_filter.ls(), c("f1", "f2"))
})

test_that("emr_filter.ls works", {
    emr_filter.clear()
    expect_error(emr_filter.create("f1", "track10", keepref = FALSE, time.shift = c(-10, 20)))
    emr_filter.create("f2", "track1", keepref = FALSE, time.shift = c(-10, 30))
    expect_equal(emr_filter.ls(), "f2")
})

test_that("emr_filter.ls works", {
    emr_filter.clear()
    emr_filter.create("f1", "track2", keepref = FALSE, time.shift = c(-10, 20))
    emr_filter.create("f2", "track2", keepref = FALSE, time.shift = c(-10, 30))
    emr_filter.rm("f1")
    expect_equal(emr_filter.ls(), "f2")
})


test_that("emr_filter.clear works", {
    emr_filter.clear()
    expect_equal(emr_filter.ls(), character(0))
    emr_filter.create("f1", "track2", keepref = FALSE, time.shift = c(-10, 20))
    emr_filter.create("f2", "track2", keepref = FALSE, time.shift = c(-10, 30))
    emr_filter.clear()
    expect_equal(emr_filter.ls(), character(0))
})

test_that("cannot create filters with invalid names", {
    expect_error(emr_filter.create("..emr_savta", "track0"))
    expect_error(emr_filter.create(".. savta", "track0"))
    expect_error(emr_filter.create("savta?", "track0"))
    expect_error(emr_filter.create("saba!", "track0"))
    expect_error(emr_filter.create("bamba+bissli", "track0"))
})

test_that("emr_filter.name works", {
    expect_equal(
        emr_filter.name("track10", keepref = FALSE, time.shift = c(-10, 20)),
        "f_track10.krF.ts_minus10_20"
    )

    expect_equal(
        emr_filter.name("track10", keepref = TRUE, time.shift = c(-10, 30)),
        "f_track10.krT.ts_minus10_30"
    )

    expect_equal(
        emr_filter.name("track10", keepref = TRUE, time.shift = c(-10, 30), expiration = 100),
        "f_track10.krT.ts_minus10_30.exp_100"
    )

    expect_equal(
        emr_filter.name("track10", keepref = FALSE, time.shift = c(-10, 30), val = c(15, 16, 17), expiration = 100),
        "f_track10.krF.vals_15_16_17.ts_minus10_30.exp_100"
    )

    expect_equal(
        emr_filter.name("track10"),
        "f_track10.krF"
    )

    expect_equal(
        emr_filter.name("track10", time.shift = c(-10, 30)),
        "f_track10.krF.ts_minus10_30"
    )

    expect_equal(
        emr_filter.name("track10", expiration = 100),
        "f_track10.krF.exp_100"
    )

    expect_equal(
        emr_filter.name("track10", val = 15:17),
        "f_track10.krF.vals_15_16_17"
    )

    expect_equal(
        emr_filter.name("track1", keepref = FALSE, time.shift = 10),
        "f_track1.krF.ts_10"
    )

    expect_equal(
        emr_filter.name("track.kr.krT.krF.kr", keepref = FALSE, time.shift = 10),
        "f_track.kr.krT.krF.kr.krF.ts_10"
    )

    expect_equal(
        emr_filter.name("track0", keepref = FALSE, time.shift = 10, val = 4, operator = "<="),
        "f_track0.krF.vals_4.ts_10.op_lte"
    )

    expect_equal(
        emr_filter.name("track0", val = 4, operator = ">"),
        "f_track0.krF.vals_4.op_gt"
    )

    expect_error(emr_filter.name("track10", time.shift = 1:10))
})

test_that("filter works with automatic naming", {
    emr_filter.clear()
    fname <- emr_filter.create(NULL, "track1", keepref = TRUE)
    expect_equal(fname, "f_track1.krT")
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = fname), "filter.1")

    fname <- emr_filter.create(NULL, "track8", val = c(3, 5), time.shift = c(-10, 10))
    expect_equal(fname, "f_track8.krF.vals_3_5.ts_minus10_10")
    expect_regression(emr_extract("track7", keepref = TRUE, filter = fname), "filter.2")
})

test_that("emr_filter.create_from_name works", {
    emr_filter.clear()
    fname <- emr_filter.name("track8", val = c(3, 5), time.shift = c(-10, 10))
    fname2 <- emr_filter.create_from_name(fname)
    expect_equal(fname, fname2)
    expect_true(fname %in% emr_filter.ls())
    expect_regression(emr_extract("track7", keepref = TRUE, filter = fname), "filter.2")

    fname <- emr_filter.name("track1", keepref = TRUE)
    emr_filter.create_from_name(fname)
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = fname), "filter.1")

    fname <- emr_filter.name("track8", expiration = 100)
    emr_filter.create_from_name(fname)
    expect_regression(emr_extract("track7", keepref = TRUE, filter = fname), "filter.3")

    fname <- emr_filter.name("track8", expiration = 100, val = c(3, 5))
    emr_filter.create_from_name(fname)
    expect_regression(emr_extract("track7", keepref = TRUE, filter = fname), "filter.4")

    fname <- emr_filter.create_from_name(emr_filter.name("track1", keepref = FALSE, time.shift = 10))
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = fname), "filter.5")

    fname <- emr_filter.create_from_name(emr_filter.name("track1", keepref = FALSE, time.shift = c(10, 20)))
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = fname), "filter.6")

    fname <- emr_filter.create_from_name(emr_filter.name("track0", keepref = TRUE))
    expect_regression(emr_extract("track2", stime = 10, etime = 1000, keepref = TRUE, filter = glue::glue("{fname} & track1")), "filter.11")

    i1 <- emr_extract("track1", keepref = FALSE)
    expect_error(emr_filter.name(i1, keepref = FALSE, time.shift = 10), "Cannot generate automatic filter name when source is a data.frame")

    fname1 <- emr_filter.create_from_name(emr_filter.name("track0", keepref = FALSE, time.shift = c(10, 50)))
    fname2 <- emr_filter.create_from_name(emr_filter.name("track3", keepref = TRUE))
    expect_regression(emr_extract("track1", iterator = 1, stime = 20, etime = 5000, keepref = TRUE, filter = glue::glue("{fname1} & {fname2}")), "filter.39")

    fname1 <- emr_filter.create_from_name(emr_filter.name("track0", keepref = FALSE, time.shift = c(10, 50)))
    fname2 <- emr_filter.create_from_name(emr_filter.name("track3", keepref = FALSE))
    expect_regression(emr_extract("track1", iterator = 1, stime = 20, etime = 5000, keepref = TRUE, filter = glue::glue("{fname1} & {fname2}")), "filter.40")

    emr_filter.create("f1", "track2", keepref = FALSE, time.shift = c(-10, 20))
    fname <- emr_filter.name("track2", keepref = FALSE, time.shift = c(-10, 20))
    emr_filter.create_from_name(fname)
    expect_equal(emr_filter.info("f1"), emr_filter.info(fname))

    fname <- emr_filter.create_from_name(emr_filter.name("track0", keepref = TRUE, val = 414, operator = "<"))
    expect_equal(emr_extract("track0", keepref = TRUE) %>% dplyr::filter(track0 < 414), emr_extract("track0", keepref = TRUE, filter = fname))
})

test_that("emr_filter.create_from_name works when track name has '.'", {
    emr_track.create("track.1", "user", TRUE, "track1", keepref = TRUE)
    withr::defer(emr_track.rm("track.1", TRUE))
    fname <- emr_filter.create_from_name(emr_filter.name("track.1", keepref = TRUE))
    expect_equal(emr_filter.info(fname)$src, "track.1")
})

test_that("emr_filter.create_from_name works when track name has '.kr'", {
    emr_track.create("track.kr", "user", TRUE, "track1", keepref = TRUE)
    withr::defer(emr_track.rm("track.kr", TRUE))
    fname <- emr_filter.create_from_name(emr_filter.name("track.kr", keepref = TRUE))
    expect_equal(emr_filter.info(fname)$src, "track.kr")

    emr_track.create("track.kr.krT.kr_kr.kr", "user", TRUE, "track1", keepref = TRUE)
    withr::defer(emr_track.rm("track.kr.krT.kr_kr.kr", TRUE))
    fname <- emr_filter.create_from_name(emr_filter.name("track.kr.krT.kr_kr.kr", keepref = TRUE))
    expect_equal(emr_filter.info(fname)$src, "track.kr.krT.kr_kr.kr")
})

test_that("emr_filter.create_from_name works when track name has '.krT'", {
    emr_track.create("track.krT", "user", TRUE, "track1", keepref = TRUE)
    withr::defer(emr_track.rm("track.krT", TRUE))
    fname <- emr_filter.create_from_name(emr_filter.name("track.krT", keepref = TRUE))
    expect_equal(emr_filter.info(fname)$src, "track.krT")
})

test_that("emr_filter.create_from_name works when track name starts with 'f_'", {
    emr_track.create("f_track", "user", TRUE, "track1", keepref = TRUE)
    withr::defer(emr_track.rm("f_track", TRUE))
    fname <- emr_filter.create_from_name(emr_filter.name("f_track", keepref = TRUE))
    expect_equal(emr_filter.info(fname)$src, "f_track")
})

test_that("emr_filter.create_from_name works when track name has '_'", {
    emr_track.create("track_1", "user", TRUE, "track1", keepref = TRUE)
    withr::defer(emr_track.rm("track_1", TRUE))
    fname <- emr_filter.create_from_name(emr_filter.name("track_1", keepref = TRUE))
    expect_equal(emr_filter.info(fname)$src, "track_1")
})

test_that("emr_filter.create_from_name works when arguments have a '.'", {
    fname <- emr_filter.create_from_name(emr_filter.name("ph1", val = c(1, 2.5, 3.4)))
    expect_equal(emr_filter.info(fname)$src, "ph1")
    expect_equal(emr_filter.info(fname)$val, c(1, 2.5, 3.4))

    fname <- emr_filter.create_from_name(emr_filter.name("ph1", val = c(1, 2.5, 3.4), time.shift = c(-10, 50)))
    expect_equal(emr_filter.info(fname)$src, "ph1")
    expect_equal(emr_filter.info(fname)$val, c(1, 2.5, 3.4))
    expect_equal(emr_filter.info(fname)$time_shift, c(-10, 50))

    fname <- emr_filter.create_from_name(emr_filter.name("ph1", val = c(1, 2.5, 3.4), time.shift = c(-10, 50), expiration = 100))
    expect_equal(emr_filter.info(fname)$src, "ph1")
    expect_equal(emr_filter.info(fname)$val, c(1, 2.5, 3.4))
    expect_equal(emr_filter.info(fname)$time_shift, c(-10, 50))
    expect_equal(emr_filter.info(fname)$expiration, 100)

    fname <- emr_filter.create_from_name(emr_filter.name("ph1", val = c(1, 2.5, 3.4), time.shift = c(-10.5, 50.4)))
    expect_equal(emr_filter.info(fname)$src, "ph1")
    expect_equal(emr_filter.info(fname)$val, c(1, 2.5, 3.4))
    expect_equal(emr_filter.info(fname)$time_shift, c(-10.5, 50.4))

    fname <- emr_filter.create_from_name(emr_filter.name("ph1", time.shift = c(-10.5, 50.4)))
    expect_equal(emr_filter.info(fname)$src, "ph1")
    expect_null(emr_filter.info(fname)$val)
    expect_equal(emr_filter.info(fname)$time_shift, c(-10.5, 50.4))

    fname <- emr_filter.create_from_name(emr_filter.name("ph1", val = c(1, 2.5, 3.4), time.shift = c(-10.5, 50.4), expiration = 100))
    expect_equal(emr_filter.info(fname)$src, "ph1")
    expect_equal(emr_filter.info(fname)$val, c(1, 2.5, 3.4))
    expect_equal(emr_filter.info(fname)$time_shift, c(-10.5, 50.4))
    expect_equal(emr_filter.info(fname)$expiration, 100)

    fname <- emr_filter.create_from_name(emr_filter.name("ph1", time.shift = c(-10.5, 50.4), expiration = 100))
    expect_equal(emr_filter.info(fname)$src, "ph1")
    expect_equal(emr_filter.info(fname)$time_shift, c(-10.5, 50.4))
    expect_equal(emr_filter.info(fname)$expiration, 100)
})


test_that("emr_filter.create_from_name works with very large numbers", {
    withr::local_options(list(scipen = 1))
    fname <- emr_filter.name("ph1", keepref = TRUE, val = 1e9)
    expect_equal(fname, "f_ph1.krT.vals_1000000000")
    emr_filter.create_from_name(fname)
    expect_equal(emr_filter.info(fname)$val, 1e9)
})

test_that("emr_filter.create_from_name works when src is a vector", {
    fnames <- emr_filter.name(c("track0", "track1", "track3"), keepref = FALSE, time.shift = c(10, 50))
    expect_equal(fnames, c("f_track0.krF.ts_10_50", "f_track1.krF.ts_10_50", "f_track3.krF.ts_10_50"))
    fnames1 <- emr_filter.create_from_name(fnames)
    expect_equal(fnames, fnames1)
    expect_equal(purrr::map_chr(fnames, ~ emr_filter.info(.x)$src), c("track0", "track1", "track3"))
    purrr::walk(fnames, ~ {
        expect_equal(emr_filter.info(.x)$time_shift, c(10, 50))
        expect_equal(emr_filter.info(.x)$keepref, FALSE)
    })
})

test_that("emr_filter.create works when src is a vector (1)", {
    fnames <- emr_filter.create(filter = NULL, src = c("track0", "track1", "track3"), keepref = FALSE, time.shift = c(10, 50))
    expect_equal(fnames, c("f_track0.krF.ts_10_50", "f_track1.krF.ts_10_50", "f_track3.krF.ts_10_50"))
    expect_equal(purrr::map_chr(fnames, ~ emr_filter.info(.x)$src), c("track0", "track1", "track3"))
    purrr::walk(fnames, ~ {
        expect_equal(emr_filter.info(.x)$time_shift, c(10, 50))
        expect_equal(emr_filter.info(.x)$keepref, FALSE)
    })
})

test_that("emr_filter.create works when src is a vector (2)", {
    fnames <- emr_filter.create(filter = c("f1", "f2", "f3"), src = c("track0", "track1", "track3"), keepref = FALSE, time.shift = c(10, 50))
    expect_equal(fnames, c("f1", "f2", "f3"))
    expect_equal(purrr::map_chr(fnames, ~ emr_filter.info(.x)$src), c("track0", "track1", "track3"))
    purrr::walk(fnames, ~ {
        expect_equal(emr_filter.info(.x)$time_shift, c(10, 50))
        expect_equal(emr_filter.info(.x)$keepref, FALSE)
    })
})

test_that("emr_filter with operator works as expected on numerical tracks and keepref true", {
    emr_filter.clear()
    t1 <- emr_extract("track0", keepref = TRUE)

    emr_filter.create("eq", src = "track0", keepref = TRUE, val = 414, operator = "=")
    emr_filter.create("lte", src = "track0", keepref = TRUE, val = 414, operator = "<=")
    emr_filter.create("lt", src = "track0", keepref = TRUE, val = 414, operator = "<")
    emr_filter.create("gt", src = "track0", keepref = TRUE, val = 414, operator = ">")
    emr_filter.create("gte", src = "track0", keepref = TRUE, val = 414, operator = ">=")

    expect_error(emr_filter.create("gte", src = "track0", keepref = TRUE, val = 414, operator = "~"))
    expect_error(emr_filter.create("gte", src = "track0", keepref = TRUE, operator = ">"))
    expect_error(emr_filter.create("gte", src = "track0", keepref = TRUE, val = c(414, 888), operator = ">="))
    # time.shift is allowed when keepref is false
    expect_error(emr_filter.create("gte", src = "track0", keepref = TRUE, time.shift = c(-5, 5) * 24, val = 414, operator = "<="))

    t2 <- emr_extract("track0", keepref = TRUE, filter = "eq")
    expect_equal(t1 %>% dplyr::filter(track0 == 414), t2)

    t2 <- emr_extract("track0", keepref = TRUE, filter = "lte")
    expect_equal(t1 %>% dplyr::filter(track0 <= 414), t2)

    t2 <- emr_extract("track0", keepref = TRUE, filter = "lt")
    expect_equal(t1 %>% dplyr::filter(track0 < 414), t2)

    t2 <- emr_extract("track0", keepref = TRUE, filter = "gte")
    expect_equal(t1 %>% dplyr::filter(track0 >= 414), t2)

    t2 <- emr_extract("track0", keepref = TRUE, filter = "gt")
    expect_equal(t1 %>% dplyr::filter(track0 > 414), t2)
})

test_that("emr_filter with operator works as expected on numerical tracks and keepref false", {
    emr_filter.clear()

    # This should work the same as the test below - keepref is ignored for filters with operators

    df <- data.frame(id = c(1, 1, 2), time = c(5, 5, 7), ref = c(0, 1, 0), value = c(100, 500, 300))

    emr_track.import("t1", space = "user", categorical = FALSE, src = df)
    withr::defer(emr_track.rm("t1", force = TRUE))

    emr_filter.create("lt.150", src = "t1", val = 150, keepref = FALSE, operator = "<")
    emr_filter.create("gt.150", src = "t1", val = 150, keepref = FALSE, operator = ">")

    lt <- emr_extract("t1", filter = "lt.150")
    gt <- emr_extract("t1", filter = "gt.150")

    expect_equal(data.frame(id = 1, time = 5, ref = -1, t1 = 300), lt)
    expect_equal(data.frame(id = c(1, 2), time = c(5, 7), ref = c(-1, -1), t1 = c(300, 300)), gt)
})

test_that("emr_filter with operator works as expected on numerical tracks and mix of keeprefs", {
    emr_filter.clear()

    # This should work the same as the test above - keepref is ignored for filters with operators

    df <- data.frame(id = c(1, 1, 2), time = c(5, 5, 7), ref = c(0, 1, 0), value = c(100, 500, 300))

    emr_track.import("t1", space = "user", categorical = FALSE, src = df)
    withr::defer(emr_track.rm("t1", force = TRUE))

    emr_filter.create("lt.150", src = "t1", val = 150, keepref = TRUE, operator = "<")
    emr_filter.create("gt.150", src = "t1", val = 150, keepref = TRUE, operator = ">")

    lt <- emr_extract("t1", keepref = FALSE, filter = "lt.150")
    gt <- emr_extract("t1", keepref = FALSE, filter = "gt.150")

    expect_equal(data.frame(id = 1, time = 5, ref = -1, t1 = 300), lt)
    expect_equal(data.frame(id = c(1, 2), time = c(5, 7), ref = c(-1, -1), t1 = c(300, 300)), gt)
})

test_that("emr_filter with operator works as expected on numerical tracks and mix of keeprefs", {
    emr_filter.clear()
    df <- data.frame(id = c(1, 1, 2), time = c(5, 5, 7), ref = c(0, 1, 0), value = c(100, 500, 300))

    emr_track.import("t1", space = "user", categorical = FALSE, src = df)
    withr::defer(emr_track.rm("t1", force = TRUE))

    emr_filter.create("lt.150", src = "t1", val = 150, keepref = FALSE, operator = "<")
    emr_filter.create("gt.150", src = "t1", val = 150, keepref = FALSE, operator = ">")

    lt <- emr_extract("t1", keepref = TRUE, filter = "lt.150")
    gt <- emr_extract("t1", keepref = TRUE, filter = "gt.150")

    # both 100 and 500 are returned when kr is TRUE, since keepref is ignored in the filter
    # and 100 passes the filter for id,time = 1,5 therefore we get also 500 which has same id,time
    expect_equal(data.frame(id = c(1, 1), time = c(5, 5), ref = c(0, 1), t1 = c(100, 500)), lt)

    # we expect to get everything back, same case as before, now 500 passes the filter for if,time = 1,5
    # so we get also the other value of the point (100) which is lower than 150.
    expect_equal(data.frame(id = c(1, 1, 2), time = c(5, 5, 7), ref = c(0, 1, 0), t1 = c(100, 500, 300)), gt)
})

test_that("emr_filter with operator works as expected on categorical tracks", {
    emr_filter.clear()
    df <- data.frame(id = c(1, 1, 2), time = c(5, 5, 7), ref = c(0, 1, 0), value = c(2, 4, 4))

    emr_track.import("t1", space = "user", categorical = TRUE, src = df)
    withr::defer(emr_track.rm("t1", force = TRUE))

    emr_filter.create("lt.150", src = "t1", val = 3, keepref = FALSE, operator = "<")
    emr_filter.create("gt.150", src = "t1", val = 3, keepref = FALSE, operator = ">")

    lt <- emr_extract("t1", keepref = FALSE, filter = "lt.150")
    gt <- emr_extract("t1", keepref = FALSE, filter = "gt.150")

    expect_equal(data.frame(id = c(1), time = c(5), ref = c(-1), t1 = c(-1)), lt)
    expect_equal(data.frame(id = c(1, 2), time = c(5, 7), ref = c(-1, -1), t1 = c(-1, 4)), gt)

    emr_filter.create("lt.150", src = "t1", val = 3, keepref = TRUE, operator = "<")
    emr_filter.create("gt.150", src = "t1", val = 3, keepref = TRUE, operator = ">")

    lt <- emr_extract("t1", keepref = TRUE, filter = "lt.150")
    gt <- emr_extract("t1", keepref = TRUE, filter = "gt.150")

    expect_equal(data.frame(id = c(1), time = c(5), ref = c(0), t1 = c(2)), lt)
    expect_equal(data.frame(id = c(1, 2), time = c(5, 7), ref = c(1, 0), t1 = c(4, 4)), gt)

    emr_filter.create("lt.150", src = "t1", val = 3, keepref = FALSE, operator = "<")
    emr_filter.create("gt.150", src = "t1", val = 3, keepref = FALSE, operator = ">")

    lt <- emr_extract("t1", keepref = TRUE, filter = "lt.150")
    gt <- emr_extract("t1", keepref = TRUE, filter = "gt.150")

    expect_equal(data.frame(id = c(1, 1), time = c(5, 5), ref = c(0, 1), t1 = c(2, 4)), lt)
    expect_equal(data.frame(id = c(1, 1, 2), time = c(5, 5, 7), ref = c(0, 1, 0), t1 = c(2, 4, 4)), gt)

    emr_filter.create("lt.150", src = "t1", val = 3, keepref = TRUE, operator = "<")
    emr_filter.create("gt.150", src = "t1", val = 3, keepref = TRUE, operator = ">")

    lt <- emr_extract("t1", keepref = FALSE, filter = "lt.150")
    gt <- emr_extract("t1", keepref = FALSE, filter = "gt.150")

    expect_equal(data.frame(id = c(1), time = c(5), ref = c(-1), t1 = c(-1)), lt)
    expect_equal(data.frame(id = c(1, 2), time = c(5, 7), ref = c(-1, -1), t1 = c(-1, 4)), gt)
})

test_that("filter on vtrack works with avg", {
    emr_filter.clear()
    emr_vtrack.clear()

    df <- data.frame(id = c(1, 1, 3, 3), time = c(1, 3, 5, 7), value = c(1, 3, 5, 7))

    emr_track.import("t", src = df, categorical = FALSE)
    withr::defer(emr_track.rm("t", force = TRUE))

    emr_vtrack.create("vt", src = "t", func = "avg", time.shift = c(-2, 0))
    withr::defer(emr_vtrack.rm("vt"))

    expect_error(.emr_filter.create("fvt", src = "vt", operator = ">", use_values = TRUE))
    emr_filter.create("fvt", src = "vt", val = 3, operator = ">")

    withr::defer(emr_filter.rm("fvt"))

    t <- emr_extract("vt", iterator = "t", filter = "fvt")

    expect_equal(t, data.frame(id = c(3, 3), time = c(5, 7), ref = c(-1, -1), vt = c(5, 6)))
})

test_that("filter on vtrack works with sum", {
    emr_filter.clear()
    emr_vtrack.clear()

    df <- data.frame(id = c(1, 1, 3, 3), time = c(1, 3, 5, 7), value = c(1, 3, 5, 7))

    emr_track.import("t", src = df, categorical = FALSE)
    withr::defer(emr_track.rm("t", force = TRUE))

    emr_vtrack.create("vt", src = "t", func = "sum", time.shift = c(-2, 0))
    withr::defer(emr_vtrack.rm("vt"))

    emr_filter.create("fvt", src = "vt", val = 3, operator = ">")

    withr::defer(emr_filter.rm("fvt"))

    t <- emr_extract("vt", iterator = "t", filter = "fvt")

    expect_equal(t, data.frame(id = c(1, 3, 3), time = c(3, 5, 7), ref = c(-1, -1, -1), vt = c(4, 5, 12)))
})

test_that("filter on vtrack works with min/max", {
    emr_filter.clear()
    emr_vtrack.clear()

    df <- data.frame(id = c(1, 1, 3, 3), time = c(1, 3, 5, 7), value = c(1, 3, 5, 7))

    emr_track.import("t", src = df, categorical = FALSE)
    withr::defer(emr_track.rm("t", force = TRUE))

    emr_vtrack.create("vt", src = "t", func = "min", time.shift = c(-2, 0))
    withr::defer(emr_vtrack.rm("vt"))

    emr_filter.create("fvt", src = "vt", val = 3, operator = ">")
    withr::defer(emr_filter.rm("fvt"))

    t <- emr_extract("vt", iterator = "t", filter = "fvt")
    expect_equal(t, data.frame(id = c(3, 3), time = c(5, 7), ref = c(-1, -1), vt = c(5, 5)))

    emr_vtrack.create("vt", src = "t", func = "max", time.shift = c(-2, 0))
    withr::defer(emr_vtrack.rm("vt"))

    t <- emr_extract("vt", iterator = "t", filter = "fvt")
    expect_equal(t, data.frame(id = c(3, 3), time = c(5, 7), ref = c(-1, -1), vt = c(5, 7)))
})

test_that("filter on vtrack works with earliest/latest", {
    emr_filter.clear()
    emr_vtrack.clear()

    df <- data.frame(id = c(1, 1, 3, 3), time = c(1, 3, 5, 7), value = c(1, 3, 5, 7))

    emr_track.import("t", src = df, categorical = FALSE)
    withr::defer(emr_track.rm("t", force = TRUE))

    emr_vtrack.create("vt", src = "t", func = "earliest", time.shift = c(-2, 0))
    withr::defer(emr_vtrack.rm("vt"))

    emr_filter.create("fvt", src = "vt", val = 3, operator = ">")

    withr::defer(emr_filter.rm("fvt"))

    t <- emr_extract("vt", iterator = "t", filter = "fvt")
    expect_equal(t, data.frame(id = c(3, 3), time = c(5, 7), ref = c(-1, -1), vt = c(5, 5)))

    emr_vtrack.create("vt", src = "t", func = "latest", time.shift = c(-2, 0))
    withr::defer(emr_vtrack.rm("vt"))

    t <- emr_extract("vt", iterator = "t", filter = "fvt")
    expect_equal(t, data.frame(id = c(3, 3), time = c(5, 7), ref = c(-1, -1), vt = c(5, 7)))
})


test_that("filter on vtrack works with exists", {
    emr_filter.clear()
    emr_vtrack.clear()

    df <- data.frame(id = c(1, 1, 3, 3), time = c(1, 3, 5, 7), value = c(1, 3, 5, 7))

    emr_track.import("t", src = df, categorical = TRUE)
    withr::defer(emr_track.rm("t", force = TRUE))

    emr_vtrack.create("vt", src = "t", params = c(5), func = "exists", time.shift = c(-2, 0))
    withr::defer(emr_vtrack.rm("vt"))

    emr_filter.create("fvt", src = "vt", val = 0.5, operator = ">")
    withr::defer(emr_filter.rm("fvt"))

    t <- emr_extract("vt", iterator = "t", filter = "fvt")

    expect_equal(t, data.frame(id = c(3, 3), time = c(5, 7), ref = c(-1, -1), vt = c(1, 1)))
})

test_that("filter on vtrack works with combination of filters", {
    emr_filter.clear()
    emr_vtrack.clear()

    df <- data.frame(id = c(1, 1, 3, 3), time = c(1, 3, 5, 7), value = c(1, 3, 5, 7))

    emr_track.import("t", src = df, categorical = FALSE)
    withr::defer(emr_track.rm("t", force = TRUE))

    emr_vtrack.create("vt", src = "t", func = "min", time.shift = c(-2, 0))
    withr::defer(emr_vtrack.rm("vt"))

    emr_filter.create("fvt", src = "vt", val = 3, operator = ">")
    withr::defer(emr_filter.rm("fvt"))

    emr_filter.create("fnothing", src = "vt", val = c(50))
    withr::defer(emr_filter.rm("fnothing"))

    t <- emr_extract("vt", iterator = "t", filter = "fvt & fnothing")
    expect_equal(t, data.frame(id = as.numeric(), time = as.numeric(), ref = as.numeric(), vt = as.numeric()))

    t <- emr_extract("vt", iterator = "t", filter = "fvt | fnothing")
    expect_equal(t, data.frame(id = c(3, 3), time = c(5, 7), ref = c(-1, -1), vt = c(5, 5)))
})

test_that("filter on vtrack retores the original filter", {
    emr_filter.clear()
    emr_vtrack.clear()

    df <- data.frame(id = c(1, 1, 3, 3), time = c(1, 3, 5, 7), value = c(1, 3, 5, 7))

    emr_track.import("t", src = df, categorical = FALSE)
    withr::defer(emr_track.rm("t", force = TRUE))

    emr_vtrack.create("vt", src = "t", func = "avg", time.shift = c(-2, 0))
    orig_vt <- emr_vtrack.info("vt")
    withr::defer(emr_vtrack.rm("vt"))

    emr_filter.create("fvt", src = "vt", val = 3, operator = ">")
    orig_filter <- emr_filter.info("fvt")
    withr::defer(emr_filter.rm("fvt"))

    t <- emr_extract("vt", iterator = "t", filter = "fvt")
    expect_equal(orig_vt, emr_vtrack.info("vt"))
    expect_equal(orig_filter, emr_filter.info("fvt"))
})

test_that("emr_track.create works with value filters", {
    abnormal_glucose <- emr_screen("track0 > 700", keepref = TRUE) %>% dplyr::distinct(id, time)
    emr_track.create("abnormal_glucose", categorical = FALSE, expr = "track0", iterator = abnormal_glucose)
    f <- emr_filter.create(filter = NULL, src = "track0", val = 700, operator = ">")
    emr_track.create("abnormal_glucose1", categorical = FALSE, expr = "track0", filter = f)
    withr::defer({
        emr_filter.clear()
        emr_vtrack.clear()
        emr_track.rm("abnormal_glucose", force = TRUE)
        emr_track.rm("abnormal_glucose1", force = TRUE)
    })
    a <- emr_extract("abnormal_glucose", names = "v")
    b <- emr_extract("abnormal_glucose1", names = "v")
    expect_equal(a, b)
})

test_that("emr_extract with filter on vtrack is equivalent to emr_screen + emr_extract call", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")
    iter <- emr_screen("vt > 700")
    a <- emr_extract(c("track0", "vt"), iterator = iter)
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("emr_dist works with filters on vtrack", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")
    iter <- emr_screen("vt > 700")
    breaks <- emr_quantiles("track0", 0:20 / 20)
    a <- emr_dist("track0", breaks, iterator = iter)
    b <- emr_dist("track0", breaks, iterator = "track0", filter = f)
    expect_equal(a, b)

    emr_vtrack.create("vt", src = "track0", func = "earliest", time.shift = c(-30, 0))
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")
    iter <- emr_screen("vt > 700")
    breaks <- emr_quantiles("track0", 0:20 / 20)
    a <- emr_dist("track0", breaks, iterator = iter)
    b <- emr_dist("track0", breaks, iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("emr_cor works with filters on vtrack", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")
    iter <- emr_screen("vt > 700")
    breaks <- emr_quantiles("track0", 0:20 / 20)

    a <- emr_cor("track0", breaks, cor.exprs = c("track1", "track2"), iterator = iter)
    b <- emr_cor("track0", breaks, cor.exprs = c("track1", "track2"), iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("emr_quantiles works with vtrack with filters", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")
    iter <- emr_screen("vt > 700")

    a <- emr_quantiles("track0", 0:20 / 20, iterator = iter)
    b <- emr_quantiles("track0", 0:20 / 20, iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("emr_summary works with filters on vtrack", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")
    iter <- emr_screen("vt > 700")

    a <- emr_summary("track0", iterator = iter)
    b <- emr_summary("track0", iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("emr_screen works with filters on vtrack", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")
    iter <- emr_screen("vt > 700")

    a <- emr_screen("track0 <= 500", iterator = iter)
    b <- emr_screen("track0 <= 500", iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("emr_ids_coverage works with filters on vtrack", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")

    ids <- emr_extract("track7")

    tracks <- c("track0", "track1", "track3", "track4", "track5", "track6", "track7", "track8")

    b <- emr_ids_coverage(ids, tracks, filter = f)

    purrr::walk(tracks, ~ {
        iter <- emr_screen("vt > 700", iterator = .x, keepref = TRUE) %>% dplyr::distinct(id, time)
        a <- emr_extract(.x, iterator = iter)
        expect_equal(
            a %>%
                dplyr::filter(!is.na(!!rlang::sym(.x))) %>%
                dplyr::distinct(id) %>%
                dplyr::filter(id %in% ids$id) %>%
                nrow(),
            b[.x],
            ignore_attr = TRUE
        )
    })
})

test_that("emr_ids_vals_coverage works with filters on vtrack", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")

    ids <- emr_extract("track7")

    tracks <- c("track6", "track7", "track8")
    b <- emr_ids_vals_coverage(ids, tracks, filter = f) %>%
        dplyr::mutate(track = as.character(track))

    a <- purrr::map_dfr(tracks, ~ {
        iter <- emr_screen("vt > 700", iterator = .x, keepref = TRUE) %>% dplyr::distinct(id, time, ref)
        track_values <- emr_track.unique(.x)
        emr_extract(.x, iterator = iter, keepref = TRUE) %>%
            dplyr::select(-ref, -time) %>%
            dplyr::filter(id %in% ids$id) %>%
            tidyr::gather("track", "val", -id) %>%
            dplyr::filter(!is.na(val), val != -1) %>%
            dplyr::group_by(track, val) %>%
            dplyr::summarise(count = dplyr::n_distinct(id), .groups = "drop") %>%
            dplyr::mutate(val = factor(val, levels = track_values)) %>%
            tidyr::complete(track, val, fill = list(count = 0)) %>%
            dplyr::mutate(val = as.numeric(as.character(val))) %>%
            dplyr::arrange(track, val) %>%
            as.data.frame()
    })

    expect_equal(a, b)
})

test_that("explicit virtual tracks can be used as filters", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", time.shift = c(-30, 0))

    iter <- emr_extract(c("track6", "vt"), iterator = "track6") %>%
        dplyr::filter(!is.na(vt))
    a <- emr_extract(c("track6", "vt"), iterator = iter)
    b <- emr_extract(c("track6", "vt"), iterator = "track6", filter = "vt")
    expect_equal(a, b)

    # without a time shift
    emr_vtrack.create("vt", src = "track0")
    iter <- emr_extract(c("track6", "vt"), iterator = "track6") %>%
        dplyr::filter(!is.na(vt))
    a <- emr_extract(c("track6", "vt"), iterator = iter)
    b <- emr_extract(c("track6", "vt"), iterator = "track6", filter = "vt")
    expect_equal(a, b)
})

test_that("filters on vtracks when vtrack and filter have different time.shift", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    emr_track.create("vt_track", categorical = FALSE, expr = "vt", iterator = "track0", keepref = TRUE)
    withr::defer(emr_track.rm("vt_track", force = TRUE))
    f_screen <- emr_filter.create("f_screen", src = "vt_track", val = 700, operator = ">", time.shift = c(-15, 0))
    a <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f_screen)
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">", time.shift = c(-15, 0))
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)

    # without values
    f_screen <- emr_filter.create("f_screen", src = "vt_track", time.shift = c(-15, 0))
    a <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f_screen)
    f <- emr_filter.create(filter = NULL, src = "vt", time.shift = c(-15, 0))
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("filters on vtracks when vtrack and filter have the same time.shift", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    emr_track.create("vt_track", categorical = FALSE, expr = "vt", iterator = "track0", keepref = TRUE)
    withr::defer(emr_track.rm("vt_track", force = TRUE))
    f_screen <- emr_filter.create("f_screen", src = "vt_track", val = 700, operator = ">", time.shift = c(-30, 0))
    a <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f_screen)
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">", time.shift = c(-30, 0))
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)

    # without values
    f_screen <- emr_filter.create("f_screen", src = "vt_track", time.shift = c(-30, 0))
    a <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f_screen)
    f <- emr_filter.create(filter = NULL, src = "vt", time.shift = c(-30, 0))
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("filters on vtracks when only vtrack has time.shift", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg", time.shift = c(-30, 0))
    emr_track.create("vt_track", categorical = FALSE, expr = "vt", iterator = "track0", keepref = TRUE)
    withr::defer(emr_track.rm("vt_track", force = TRUE))
    f_screen <- emr_filter.create("f_screen", src = "vt_track", val = 700, operator = ">")
    a <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f_screen)
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)

    # without values
    f_screen <- emr_filter.create("f_screen", src = "vt_track")
    a <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f_screen)
    f <- emr_filter.create(filter = NULL, src = "vt")
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("filters on vtracks when only filter has time.shift", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", src = "track0", func = "avg")
    emr_track.create("vt_track", categorical = FALSE, expr = "vt", iterator = "track0", keepref = TRUE)
    withr::defer(emr_track.rm("vt_track", force = TRUE))
    f_screen <- emr_filter.create("f_screen", src = "vt_track", val = 700, operator = ">", time.shift = c(-30, 0))
    a <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f_screen)
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">", time.shift = c(-30, 0))
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)

    # without values
    f_screen <- emr_filter.create("f_screen", src = "vt_track", time.shift = c(-30, 0))
    a <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f_screen)
    f <- emr_filter.create(filter = NULL, src = "vt", time.shift = c(-30, 0))
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("filters on vtracks when source virtual track has a filter", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_filter.create("vt_f", src = "track7", time.shift = c(-5, 0))

    emr_vtrack.create("vt", src = "track0", func = "avg", filter = "vt_f")
    emr_track.create("vt_track", categorical = FALSE, expr = "vt", iterator = "track0", keepref = TRUE, filter = "vt_f")
    withr::defer(emr_track.rm("vt_track", force = TRUE))
    f_screen <- emr_filter.create("f_screen", src = "vt_track", val = 700, operator = ">")
    a <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f_screen)
    f <- emr_filter.create(filter = NULL, src = "vt", val = 700, operator = ">")
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)

    # without values
    f_screen <- emr_filter.create("f_screen", src = "vt_track")
    a <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f_screen)
    f <- emr_filter.create(filter = NULL, src = "vt")
    b <- emr_extract(c("track0", "vt"), iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("filters on vtracks when there is a combination of filters", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_filter.create("f1", src = "track5", time.shift = c(-20, 0))
    emr_filter.create("f2", src = "track0", time.shift = c(-30, 0), val = 700, operator = ">")

    emr_vtrack.create("vt1", src = "track1", func = "latest", time.shift = c(-5, 0))
    emr_vtrack.create("vt2", src = "track6", func = "earliest", time.shift = c(-10, 0))
    emr_vtrack.create("vt3", src = "track6", time.shift = c(-5, 0), filter = "f1")
    emr_vtrack.create("vt4", src = "track2", func = "min", time.shift = c(-5, 0), filter = "f2")
    emr_vtrack.create("vt5", src = "track3", func = "max")
    emr_vtrack.create("vt6", src = "track4")

    emr_filter.create("fvt_1", src = "vt1", time.shift = c(-5, 0), val = 3, operator = "<=")
    emr_filter.create("fvt_5", src = "vt5", time.shift = c(-20, 0))
    emr_filter.create("fvt_6", src = "vt1", val = 2, operator = "<=")

    f <- "fvt_1 | fvt_5 | vt2 & (vt3 | vt4) | (fvt_6 & f1) | (f2 & track1) | vt6"

    itr0 <- emr_extract("vt6", iterator = "track0") %>%
        dplyr::filter(!is.na(vt6)) %>%
        dplyr::distinct(id, time) # filter: vt6
    itr1 <- emr_extract("track0", iterator = "track0", filter = "f2 & track1") %>%
        dplyr::distinct(id, time) # filter: (f2 & track1)
    itr2 <- emr_extract("vt1", iterator = "track0", filter = "f1") %>%
        dplyr::filter(!is.na(vt1), vt1 <= 2) %>%
        dplyr::distinct(id, time) # filter: (fvt_6 & f1)
    itr3 <- emr_extract(c("vt2", "vt3", "vt4"), iterator = "track0") %>%
        dplyr::filter(!is.na(vt2) & (!is.na(vt3) | !is.na(vt4))) %>%
        dplyr::distinct(id, time) # filter: vt2 & (vt3 | vt4)

    # filter: fvt_1 & fvt_5
    emr_track.create("vt1_track", categorical = FALSE, expr = "vt1", iterator = "track0", keepref = TRUE)
    emr_filter.create("fvt1_track", src = "vt1_track", time.shift = c(-5, 0), val = 3, operator = "<=")
    emr_track.create("vt5_track", categorical = FALSE, expr = "vt5", iterator = "track3", keepref = TRUE)
    emr_filter.create("fvt5_track", src = "vt5_track", time.shift = c(-20, 0))
    withr::defer(emr_track.rm("vt1_track", force = TRUE))
    withr::defer(emr_track.rm("vt5_track", force = TRUE))


    a <- emr_extract("track0", iterator = "track0", filter = "fvt1_track | fvt5_track | itr3 | itr2 | itr1 | itr0")
    b <- emr_extract("track0", iterator = "track0", filter = f)
    expect_equal(a, b)
})

test_that("Cannot apply virtual track filters on virtual tracks (in order to avoid loops)", {
    emr_filter.clear()
    emr_vtrack.clear()

    emr_vtrack.create("vt", "track0")
    emr_filter.create("fvt", "vt")
    expect_error(emr_vtrack.create("vt", "track0", filter = "fvt"))
})

test_that("emr_filter.create passes the operator on when 'src' is a vector", {
    emr_filter.clear()
    emr_filter.create(c("f1", "f2"), c("track1", "track2"), val = 500, operator = ">")
    expect_equal(emr_filter.info("f1")$operator, ">")
    expect_equal(emr_filter.info("f2")$operator, ">")

    fnames <- emr_filter.create(NULL, c("track1", "track2"), val = 500, operator = "<")
    expect_equal(fnames, c("f_track1.krF.vals_500.op_lt", "f_track2.krF.vals_500.op_lt"))
    expect_equal(emr_filter.info(fnames[2])$operator, "<")
})

test_that("an operator other than '=' requires a single value on categorical tracks", {
    emr_filter.clear()
    expect_error(emr_filter.create("f1", "ph1", val = c(3, 15), operator = "<"), "one 'val'")
})

test_that("filter on a virtual track uses keepref and does not lose it", {
    load_test_db()
    emr_filter.clear()
    emr_vtrack.clear()
    withr::defer(emr_vtrack.clear())
    id <- emr_track.ids("track1")$id[1]
    emr_track.import("t1", space = "global", categorical = TRUE, src = data.frame(id = id, time = c(1, 1, 2), ref = c(0, 1, 0), value = c(1, 2, 1)))
    emr_track.import("t2", space = "global", categorical = TRUE, src = data.frame(id = id, time = c(1, 2), ref = c(0, 1), value = c(1, 2)))

    emr_vtrack.create("vt", "t2", keepref = TRUE)

    emr_filter.create("f1", "t2", keepref = TRUE)
    emr_filter.create("f2", "vt", keepref = TRUE)
    t1 <- emr_extract("t1", iterator = "t1", keepref = TRUE, filter = "f1")
    expect_equal(nrow(t1), 1)
    expect_equal(emr_extract("t1", iterator = "t1", keepref = TRUE, filter = "f2"), t1)
    expect_true(emr_filter.attr.keepref("f2"))

    emr_filter.create("f3", "vt", keepref = TRUE, val = 1)
    expect_equal(emr_extract("t1", iterator = "t1", keepref = TRUE, filter = "f3"), t1)
    expect_true(emr_filter.attr.keepref("f3"))
})

# the points at which the virtual track has a value
vtrack_points <- function(vtrack, iterator) {
    res <- emr_extract(vtrack, iterator = iterator, keepref = TRUE, names = "val")
    res <- res[!is.na(res$val), c("id", "time", "ref")]
    rownames(res) <- NULL
    res
}

filter_points <- function(filter, iterator) {
    emr_extract(iterator, iterator = iterator, keepref = TRUE, filter = filter)[, c("id", "time", "ref")]
}

load_vtrack_filter_db <- function(env = parent.frame()) {
    load_test_db()
    emr_filter.clear()
    emr_vtrack.clear()
    withr::defer(emr_vtrack.clear(), envir = env)
    ids <- emr_track.ids("track1")$id[1:4]
    emr_track.import("t_all", space = "global", categorical = TRUE, src = data.frame(id = rep(ids, each = 4), time = rep(1:4, 4), value = 5:8))
    emr_track.import("t_some", space = "global", categorical = TRUE, src = data.frame(id = ids[1:2], time = c(2, 3), value = c(5, 6)))
    data.frame(id1 = ids, id2 = rev(ids))
}

test_that("filter on a virtual track uses its id.map", {
    id_map <- load_vtrack_filter_db()
    emr_vtrack.create("vt", "t_some", id.map = id_map)
    expected <- vtrack_points("vt", "t_all")
    expect_equal(expected$id, id_map$id2[2:1])

    emr_filter.create("f1", "vt")
    expect_equal(filter_points("f1", "t_all"), expected)
    expect_equal(filter_points("vt", "t_all"), expected)

    emr_vtrack.create("vt_shift", "t_some", id.map = id_map, time.shift = 1)
    expect_equal(filter_points("vt_shift", "t_all"), vtrack_points("vt_shift", "t_all"))
})

test_that("virtual track with a filter and time.shift is shifted once when it is used as a filter", {
    load_vtrack_filter_db()
    emr_filter.create("f_some", "t_some")
    emr_vtrack.create("vt", "t_some", filter = "f_some", time.shift = 1)
    expect_equal(filter_points("vt", "t_all"), vtrack_points("vt", "t_all"))
})

test_that("filter on a virtual track with a filter does not limit the other virtual tracks", {
    id_map <- load_vtrack_filter_db()
    emr_filter.create("five", "t_all", val = 5)

    emr_vtrack.create("vt1", "t_all", filter = "five")
    emr_vtrack.create("vt2", "t_all")
    emr_filter.create("f1", "vt1")
    emr_filter.create("f2", "vt2", val = 6)
    emr_filter.create("expected", "t_all", val = c(5, 6))
    expect_equal(filter_points("f1 | f2", "t_all"), filter_points("expected", "t_all"))

    # the filter of the virtual track refers to the points of the source, not to the ones of the iterator
    emr_vtrack.create("vt_shift", "t_all", filter = "five", time.shift = -1)
    emr_filter.create("some", "t_some")
    emr_vtrack.create("vt_map", "t_all", filter = "some", id.map = id_map)
    for (vtrack in c("vt_shift", "vt_map")) {
        expected <- vtrack_points(vtrack, "t_all")
        expect_gt(nrow(expected), 0)
        emr_filter.create("f3", vtrack)
        expect_equal(filter_points("f3", "t_all"), expected)
    }
})

test_that("expiration on a virtual track which has to be extracted is not allowed", {
    id_map <- load_vtrack_filter_db()
    emr_filter.create("five", "t_all", val = 5)
    emr_vtrack.create("vt", "t_all")
    emr_vtrack.create("vt_filter", "t_all", filter = "five")
    emr_vtrack.create("vt_map", "t_all", id.map = id_map)

    expect_error(emr_filter.create("f1", "vt", val = 5, expiration = 10), "'expiration' cannot be used")
    expect_error(emr_filter.create("f1", "vt_filter", expiration = 10), "'expiration' cannot be used")
    expect_error(emr_filter.create("f1", "vt_map", expiration = 10), "'expiration' cannot be used")
    expect_false(emr_filter.exists("f1"))

    emr_filter.create("f1", "vt", expiration = 2)
    emr_filter.create("f2", "t_all", expiration = 2)
    expect_equal(filter_points("f1", "t_all"), filter_points("f2", "t_all"))

    # val which is added later is found when the filter is used, and nothing is left behind
    emr_filter.attr.val("f1", 5)
    expect_error(filter_points("f1 | vt", "t_all"), "'expiration' cannot be used")
    expect_false(emr_filter.exists("vt"))
    expect_equal(emr_filter.attr.val("f1"), 5)
})

test_that("filter on a virtual track without time.shift uses the time.shift of the virtual track", {
    load_vtrack_filter_db()
    withr::defer(clean_logical_tracks())
    emr_track.logical.create("l_alias", "t_some")
    emr_track.logical.create("l_vals", "t_some", c(5, 7))

    for (src in c("t_some", "l_alias", "l_vals")) {
        for (time.shift in list(1, -1, c(-1, 1), c(0, 2))) {
            emr_vtrack.create("vt", src, time.shift = time.shift)
            expected <- vtrack_points("vt", "t_all")
            expect_gt(nrow(expected), 0)

            for (keepref in c(FALSE, TRUE)) {
                emr_filter.create("f", "vt", keepref = keepref)
                emr_filter.create("f_val", "vt", keepref = keepref, val = c(5, 6))
                expect_equal(filter_points("f", "t_all"), expected)
                expect_equal(filter_points("f_val", "t_all"), expected)
            }
            expect_equal(filter_points("vt", "t_all"), expected)

            # the filter itself is not changed
            expect_null(emr_filter.attr.time.shift("f"))
        }
    }

    emr_vtrack.create("vt", "t_some")
    emr_filter.create("f", "vt")
    before <- filter_points("f", "t_all")
    emr_vtrack.attr.time.shift("vt", 1)
    expect_equal(filter_points("f", "t_all"), vtrack_points("vt", "t_all"))
    expect_equal(filter_points("f", "t_all")$time, before$time - 1)
})

test_that("filter on a virtual track with time.shift works without an iterator", {
    load_vtrack_filter_db()
    emr_vtrack.create("vt", "t_some", time.shift = c(-1, 1))
    emr_filter.create("f1", "vt")
    emr_filter.create("f2", "t_some", time.shift = c(-1, 1))
    expect_equal(emr_extract("t_all", keepref = TRUE, filter = "f1"), emr_extract("t_all", keepref = TRUE, filter = "f2"))
})

test_that("filter with expiration uses the time.shift of the virtual track", {
    load_vtrack_filter_db()
    emr_track.import("t_exp", space = "global", categorical = TRUE, src = data.frame(id = emr_track.ids("t_some")$id[1], time = c(1, 2, 4), value = 5))
    emr_vtrack.create("vt", "t_exp", time.shift = 1)
    emr_filter.create("f1", "vt", expiration = 1)
    emr_filter.create("f2", "t_exp", time.shift = 1, expiration = 1)
    expect_equal(filter_points("f1", "t_all")$time, 3)
    expect_equal(filter_points("f1", "t_all"), filter_points("f2", "t_all"))

    expect_error(emr_filter.create("f3", "vt", expiration = 1, keepref = TRUE), "'expiration' cannot be used")
})

test_that("filter which is not a string with an expression is refused", {
    emr_filter.clear()
    emr_vtrack.clear()
    withr::defer(clean_logical_tracks())
    emr_track.logical.create("l1", "ph1", c(15, 16))
    ids <- emr_track.ids("ph1")
    msg <- "'filter' must be a string"
    # an empty filter crashed the session
    for (filter in list(5, TRUE, NA, NA_character_, c("track0", "track1"), character(0), list("track0"), data.frame(id = 1), "", " ")) {
        for (track in c("track0", "l1")) {
            expect_error(emr_extract(track, filter = filter), msg)
            expect_error(emr_screen(paste(track, "> 0"), filter = filter), msg)
            expect_error(emr_summary(track, filter = filter), msg)
            expect_error(emr_quantiles(track, filter = filter), msg)
            expect_error(emr_dist(track, c(0, 100), filter = filter), msg)
            expect_error(emr_cor(track, c(0, 100), cor.exprs = track, filter = filter), msg)
            expect_error(emr_track.create("temp_track", "global", categorical = FALSE, expr = track, filter = filter), msg)
            expect_error(emr_vtrack.create("vt", track, filter = filter), msg)
        }
        expect_error(emr_ids_coverage(ids, "l1", filter = filter), msg)
        expect_error(emr_ids_vals_coverage(ids, "l1", filter = filter), msg)
    }
    emr_vtrack.create("vt", "track0")
    expect_error(emr_vtrack.attr.filter("vt", 5), msg)

    # a name works also on a logical track
    expect_equal(emr_extract("l1", filter = quote(ph1)), emr_extract("l1", filter = "ph1"))
    expect_error(emr_extract("l1", filter = "ph1 &"))
    expect_gt(nrow(emr_extract("ph1")), 0)
})

test_that("val of a filter on a logical track must be numeric", {
    emr_filter.clear()
    withr::defer(clean_logical_tracks())
    emr_track.logical.create(c("l1", "l2"), c("ph1", "ph1"), list(c(15, 16), NULL))
    for (src in c("ph1", "l1", "l2")) {
        expect_error(emr_filter.create("f1", src, val = "a"), "Filter f1: 'val' must be a numeric vector")
        expect_error(emr_filter.create("f1", src, val = TRUE), "Filter f1: 'val' must be a numeric vector")
    }
    expect_false(emr_filter.exists("f1"))
})

test_that("names of filters are exact and are read back", {
    emr_filter.clear()
    # names which did not lose anything stay as they are
    expect_equal(emr_filter.name("ph1", val = c(5, 0.5, 100000, -3, 12345678)), "f_ph1.krF.vals_minus3_0.5_100000_12345678_5")
    expect_equal(emr_filter.name("ph1", time.shift = c(-262800, 0), expiration = 8760), "f_ph1.krF.ts_minus262800_0.exp_8760")

    vals <- c(99999, 100000, -99999, 99995, 1.23456, 1.235, 0.1 + 0.2, 0.3, 1e-10 + 1, -123456.789)
    names <- purrr::map_chr(vals, ~ emr_filter.create(NULL, "ph1", val = .x))
    expect_equal(anyDuplicated(names), 0)
    expect_equal(names[1:5], paste0("f_ph1.krF.vals_", c("99999", "100000", "minus99999", "99995", "1.23456")))
    for (name in names) emr_filter.create_from_name(name)
    expect_identical(purrr::map_dbl(names, emr_filter.attr.val), vals)

    name <- emr_filter.name("ph1", time.shift = c(-99999, 0), expiration = 99999)
    expect_equal(name, "f_ph1.krF.ts_minus99999_0.exp_99999")
    emr_filter.create_from_name(name)
    expect_equal(emr_filter.attr.time.shift(name), c(-99999, 0))
    expect_equal(emr_filter.attr.expiration(name), 99999)

    expect_error(emr_filter.name("ph1", time.shift = 1:3), "cannot parse time.shift argument$")
    expect_error(emr_filter.create_from_name("f1"), "using emr_filter.name")
    expect_error(emr_filter.create_from_name("f_ph1.krF.vals_a"), "using emr_filter.name")
})

test_that("filter on a virtual track with a long filter works", {
    load_vtrack_filter_db()
    fnames <- paste0("filter_with_a_long_name_", 1:12)
    for (fname in fnames) emr_filter.create(fname, "t_some")
    emr_vtrack.create("vt", "t_all", filter = paste(fnames, collapse = " | "))
    emr_filter.create("f", "vt")
    expect_equal(filter_points("f", "t_all"), filter_points("t_some", "t_all"))
})

test_that("filter on a virtual track whose filter is a table of the caller works", {
    load_vtrack_filter_db()
    local_points <- emr_extract("t_some")
    emr_vtrack.create("vt", "t_all", filter = "local_points")
    emr_filter.create("f", "vt")
    expect_equal(emr_extract("t_all", iterator = "t_all", filter = "f"), emr_extract("t_all", iterator = "t_all", filter = "t_some"))
    expect_equal(emr_extract("t_all", iterator = "t_all", filter = "vt"), emr_extract("t_all", iterator = "t_all", filter = "t_some"))
    expect_equal(emr_summary("t_all", iterator = "t_all", filter = "f"), emr_summary("t_all", iterator = "t_all", filter = "t_some"))
    expect_equal(emr_ids_coverage(emr_track.ids("t_all"), "t_all", filter = "f"), emr_ids_coverage(emr_track.ids("t_all"), "t_all", filter = "t_some"))
})

test_that("time shifts of a filter and of its virtual track are both applied", {
    load_vtrack_filter_db()
    id <- emr_track.ids("t_all")$id[1]
    emr_track.import("t_grid", space = "global", categorical = TRUE, src = data.frame(id = id, time = 1:10, value = 1))
    emr_track.import("t_event", space = "global", categorical = TRUE, src = data.frame(id = id, time = 5, value = 5))
    selected <- function(vt_shift, filter_shift, ...) {
        emr_vtrack.create("vt", "t_event", time.shift = vt_shift)
        emr_filter.create("f", "vt", time.shift = filter_shift, ...)
        emr_extract("t_grid", iterator = "t_grid", filter = "f")$time
    }
    expect_equal(selected(1, 1), 3)
    expect_equal(selected(1, 1, val = 5), 3)
    expect_equal(selected(c(-1, 1), c(-1, 1)), 3:7)
    expect_equal(selected(c(-1, 1), c(-1, 1), val = 5), 3:7)
    expect_equal(selected(1, 2), 2)
    expect_equal(selected(c(1, -1), 2), 2:4)

    # without an iterator as well
    emr_vtrack.create("vt", "t_event", time.shift = 1)
    emr_filter.create("f", "vt", time.shift = 2)
    expect_equal(emr_extract("t_grid", filter = "f")$time, 2)
})

# A filter without val selects the points at which there is a record of the virtual track. The default function
# has a value exactly there.
test_that("filter on a virtual track selects the points at which the virtual track has records", {
    id_map <- load_vtrack_filter_db()
    withr::defer(clean_logical_tracks())
    ids <- id_map$id1
    df <- data.frame(id = rep(ids, 3), time = rep(c(2, 3, 3), each = 4), ref = rep(c(0, 0, 1), each = 4), value = c(5:7, 5, 6, 6, 7, 5, 7, 5, 6, 6))
    points <- expand.grid(id = ids, time = 1:5, ref = 0:1)
    emr_track.import("t_points", space = "global", categorical = TRUE, src = data.frame(points, value = 1))
    emr_track.import("t_cat", space = "global", categorical = TRUE, src = df)
    emr_track.import("t_num", space = "global", categorical = FALSE, src = df)
    emr_track.logical.create(c("l_alias", "l_vals"), c("t_cat", "t_cat"), list(NULL, c(5, 7)))
    emr_filter.create("some", "t_cat", val = c(5, 6), keepref = TRUE)

    grid <- expand.grid(
        src = c("t_cat", "t_num", "l_alias", "l_vals", "table"),
        func = c("default", "exists", "size", "stddev", "earliest"),
        params = c("NULL", "5", "NA"),
        vt_shift = c("NULL", "1", "c(-1, 1)"),
        shift = c("NULL", "1", "c(0, 2)"),
        id_map = c(FALSE, TRUE),
        filter = c("NULL", "'some'"),
        vt_keepref = c(FALSE, TRUE),
        keepref = c(FALSE, TRUE),
        iterator = c("t_points", "t_cat"),
        stringsAsFactors = FALSE
    ) %>%
        dplyr::filter(
            !(func == "stddev" & src != "t_num"), !(func == "exists" & src == "t_num"),
            !(params != "NULL" & src == "t_num"), !(filter != "NULL" & src == "table"),
            !(vt_keepref & (vt_shift != "NULL" | !(func %in% c("default", "exists")))),
            !(keepref & shift != "NULL")
        )
    set.seed(60427)
    grid <- grid[sample(nrow(grid), 150), ]

    value <- function(x) eval(parse(text = x))
    for (i in seq_len(nrow(grid))) {
        x <- grid[i, ]
        src <- if (x$src == "table") list(df, TRUE) else x$src
        create <- function(vtrack, func, keepref, time.shift) {
            emr_vtrack.create(vtrack, src,
                func = func, params = value(x$params), keepref = keepref,
                time.shift = time.shift, id.map = if (x$id_map) id_map, filter = value(x$filter)
            )
        }
        shift <- value(x$shift)
        vt_shift <- value(x$vt_shift)
        sum_shift <- if (is.null(shift) || is.null(vt_shift)) c(shift, vt_shift) else range(shift) + range(vt_shift)

        create("vt", if (x$func != "default") x$func, x$vt_keepref, vt_shift)
        create("vt_expected", NULL, (x$vt_keepref || x$keepref) && is.null(sum_shift), sum_shift)
        emr_filter.create("f", "vt", time.shift = shift, keepref = x$keepref)

        expect_equal(filter_points("f", x$iterator), vtrack_points("vt_expected", x$iterator), info = paste(names(x), x, collapse = ", "))
    }
    expect_equal(emr_vtrack.ls(), c("vt", "vt_expected"))
})

test_that("filter with val on exists and size of a virtual track with a filter sees the points without records", {
    load_vtrack_filter_db()
    emr_filter.create("five", "t_all", val = 5)
    for (func in c("exists", "size")) {
        emr_vtrack.create("vt", "t_all", func = func, params = 5, filter = "five")
        emr_filter.create("f", "vt", val = 0)
        res <- emr_extract("t_all", iterator = "t_all", filter = "f")
        expect_equal(sort(unique(res$t_all)), 6:8)
    }
})

test_that("filter on a virtual track counts NaN values as a filter on its source does", {
    load_vtrack_filter_db()
    df <- data.frame(id = emr_track.ids("t_all")$id[1:2], time = 1:2, value = c(NaN, 1))
    emr_track.import("t_nan", space = "global", categorical = FALSE, src = df)
    emr_filter.create("expected", "t_nan")
    emr_vtrack.create("vt", "t_nan")
    emr_vtrack.create("vt_table", list(df, FALSE))
    expect_equal(nrow(filter_points("expected", "t_all")), 2)
    expect_equal(filter_points("vt", "t_all"), filter_points("expected", "t_all"))
    expect_equal(filter_points("vt_table", "t_all"), filter_points("expected", "t_all"))
})

test_that("time.shift together with keepref is refused also on virtual tracks", {
    load_vtrack_filter_db()
    emr_vtrack.create("vt", "t_all")
    expect_error(emr_filter.create("f", "vt", time.shift = 1, keepref = TRUE), "'time.shift' is not allowed when keepref")
    expect_error(emr_filter.create("f", "vt", time.shift = 1:3), "time.shift")
})

test_that("an empty vector of values is refused, NULL is not", {
    withr::defer(emr_filter.clear())
    withr::defer(emr_vtrack.clear())
    expect_error(emr_filter.create("f_empty", "track1", val = numeric(0)), "'val' is empty")
    expect_error(emr_filter.create(NULL, "track1", val = numeric(0)), "'val' is empty")
    expect_false(emr_filter.exists("f_empty"))
    emr_filter.create("f_val", "track1", val = 5)
    expect_error(emr_filter.attr.val("f_val", integer(0)), "'val' is empty")
    expect_equal(emr_filter.attr.val("f_val"), 5)
    emr_filter.attr.val("f_val", NULL)
    expect_null(emr_filter.attr.val("f_val"))

    expect_error(emr_vtrack.create("vt_empty", "track1", params = numeric(0)), "'params' is empty")
    emr_vtrack.create("vt_params", "track6", params = 5)
    expect_error(emr_vtrack.attr.params("vt_params", numeric(0)), "'params' is empty")
    expect_equal(emr_vtrack.attr.params("vt_params"), 5)

    emr_track.logical.create("l_empty", "ph1", c(15, 16))
    withr::defer(emr_track.logical.rm("l_empty", force = TRUE))
    expect_error(emr_filter.create("f_empty", "l_empty", val = numeric(0)), "'val' is empty")
    expect_error(emr_vtrack.create("vt_empty", "l_empty", params = numeric(0)), "'params' is empty")
    # values that the logical track does not have are still allowed, and select nothing
    emr_filter.create("f_none", "l_empty", val = 1)
    expect_equal(nrow(emr_extract("l_empty", filter = "f_none")), 0)
})

test_that("filter on a virtual track with a filter and an id.map with time shifts works in a narrow time scope", {
    load_vtrack_filter_db()
    ids <- emr_track.ids("t_all")$id[1:4]
    emr_track.import("t_rec", space = "global", categorical = TRUE, src = data.frame(id = ids[2], time = c(5, 15), value = 5))
    emr_filter.create("rec", "t_rec")
    points <- data.frame(id = ids[1], time = 10)
    for (shift in c(-5, 5)) {
        id_map <- data.frame(id1 = ids[c(1, 3)], id2 = ids[c(2, 4)], time.shift = c(shift, 0))
        emr_vtrack.create("vt", "t_rec", id.map = id_map, filter = "rec")
        emr_filter.create("f", "vt")
        emr_filter.create("f_val", "vt", val = 5)
        expect_equal(emr_extract("vt", iterator = points, stime = 10, etime = 10)$vt, 5)
        for (filter in c("f", "f_val")) {
            expect_equal(nrow(emr_extract("1", iterator = points, stime = 10, etime = 10, filter = filter, names = "v")), 1)
        }
    }
})

test_that("filter on a virtual track with a filter or an id.map counts records with NaN values", {
    load_vtrack_filter_db()
    df <- data.frame(id = emr_track.ids("t_all")$id[1:3], time = c(1, 2, 2), value = c(NaN, 1, NaN))
    emr_track.import("t_nan", space = "global", categorical = FALSE, src = df)
    emr_filter.create("expected", "t_nan")
    emr_filter.create("rec", "t_nan", keepref = TRUE)
    emr_filter.create("not_rec", "t_all", val = 1000)
    id_map <- data.frame(id1 = df$id, id2 = df$id)

    emr_vtrack.create("vt_map", "t_nan", id.map = id_map)
    emr_vtrack.create("vt_table_map", list(df, FALSE), id.map = id_map)
    emr_vtrack.create("vt_filter", "t_nan", filter = "rec")
    emr_vtrack.create("vt_both", "t_nan", filter = "rec", id.map = id_map)
    for (vtrack in c("vt_map", "vt_table_map", "vt_filter", "vt_both")) {
        expect_equal(filter_points(vtrack, "t_all"), filter_points("expected", "t_all"), info = vtrack)
        res <- emr_extract("1", iterator = "t_all", stime = 1, etime = 1, filter = vtrack, names = "v")
        expect_equal(unique(res$id), df$id[1], info = vtrack)
    }

    emr_vtrack.create("vt_none", "t_nan", filter = "not_rec")
    expect_equal(nrow(filter_points("vt_none", "t_all")), 0)

    # the hour of the record is looked for with the shifts of the id.map and of the filter
    id_map$time.shift <- c(-3, 0, 0)
    emr_vtrack.create("vt_map", "t_nan", id.map = id_map, filter = "rec")
    emr_filter.create("f", "vt_map", time.shift = -4)
    res <- emr_extract("1", iterator = data.frame(id = df$id[1], time = 8), stime = 8, etime = 8, filter = "f", names = "v")
    expect_equal(nrow(res), 1)
    expect_equal(length(emr_vtrack.ls("tmp_vtrack")), 0)
})

test_that("filter with val and a time shift looks at the virtual track outside of the iterator", {
    load_vtrack_filter_db()
    id <- emr_track.ids("t_all")$id[1]
    emr_track.import("t_rec", space = "global", categorical = TRUE, src = data.frame(id = id, time = 11, value = 5))
    emr_vtrack.create("vt", "t_rec")
    emr_vtrack.create("vt_shift", "t_rec", time.shift = 1)
    emr_vtrack.create("vt_exists", "t_rec", func = "exists")
    n <- function(src, val, time.shift, hour) {
        emr_filter.create("f", src, val = val, time.shift = time.shift)
        nrow(emr_extract("1", iterator = data.frame(id = id, time = hour), stime = hour, etime = hour, filter = "f", names = "v"))
    }
    for (src in c("t_rec", "vt")) {
        expect_equal(n(src, 5, 1, 10), 1)
        expect_equal(n(src, 5, c(1, 1), 10), 1)
        expect_equal(n(src, 5, 1, 11), 0)
        expect_equal(n(src, 6, 1, 10), 0)
    }
    expect_equal(n("vt_shift", 5, 1, 9), 1)
    expect_equal(n("vt_shift", 5, 1, 10), 0)
    expect_equal(n("vt_exists", 0, 1, 11), 1)
    expect_equal(n("vt_exists", 0, 1, 10), 0)
})

test_that("a negated filter that has ended does not select points", {
    withr::local_options(emr_multitasking = FALSE) # all the ids are checked by one process
    load_vtrack_filter_db()
    ids <- tail(emr_track.ids("track1")$id, 2) # the filter ends with the last id of the db
    emr_track.import("t_a", space = "global", categorical = TRUE, src = data.frame(id = ids[c(1, 2, 2)], time = c(26, 1, 25), value = 1))
    emr_track.import("t_b", space = "global", categorical = TRUE, src = data.frame(id = ids[2], time = 22, value = 1))
    emr_track.import("t_p", space = "global", categorical = TRUE, src = data.frame(id = ids, time = c(14, 12), value = 1))
    emr_filter.create("fa", "t_a", time.shift = c(-13, 12))
    emr_filter.create("fb", "t_b", time.shift = c(13, 15))

    # both points pass fa and none passes fb
    for (filter in c("fb | !fa", "!fa | fb", "!(fa & !fb)", "fb | !(!(!fa))")) {
        expect_equal(NROW(emr_extract("t_p", stime = 6, etime = 15, filter = filter)), 0, info = filter)
        expect_equal(NROW(emr_screen("t_p == 1", iterator = "t_p", stime = 6, etime = 15, filter = filter)), 0, info = filter)
    }
    expect_equal(emr_extract("t_p", stime = 6, etime = 15, filter = "!(fb | !fa)")$id, ids)
})

# ids 1-3 at the hours 0-20
load_points_db <- function(env = parent.frame()) {
    load_vtrack_filter_db(env)
    ids <- emr_track.ids("t_all")$id[1:3]
    emr_track.import("t_points", space = "global", categorical = TRUE, src = data.frame(id = rep(ids, each = 21), time = 0:20, value = 1))
    ids
}

test_that("filter by a table of time intervals selects the points of all the ids", {
    ids <- load_points_db()
    intervs <- data.frame(stime = c(3, 15), etime = c(5, 18))
    inside <- c(3:5, 15:18)
    points <- function(filter) emr_extract("1", iterator = "t_points", filter = filter, names = "v")
    expect_equal(points("intervs")$time, rep(inside, 3))
    expect_equal(points("!intervs")$time, rep(setdiff(0:20, inside), 3))
})

test_that("filter by a table of id-time intervals respects the subset and the time scope", {
    ids <- load_points_db()
    intervs <- data.frame(id = ids[c(1, 2, 3)], stime = 10, etime = 12)
    points <- function(...) emr_extract("1", ..., names = "v")
    expect_equal(NROW(points(iterator = intervs, stime = 0, etime = 5)), 0)
    expect_equal(NROW(points(iterator = "t_points", stime = 0, etime = 5, filter = "intervs")), 0)
    expect_equal(points(iterator = "t_points", filter = "intervs")$time, rep(10:12, 3))

    # an excluded id has another interval, and the id that follows it is outside of the subset
    withr::local_options(emr_multitasking = FALSE)
    withr::defer(emr_db.subset(NULL))
    emr_db.subset(data.frame(id = ids[c(1, 3)]), 1, FALSE)
    intervs <- data.frame(id = ids[c(1, 1, 3)], stime = c(3, 10, 3), etime = c(4, 11, 4))
    excluded <- data.frame(id = ids[1])
    expect_equal(points(iterator = intervs, stime = 0, etime = 20, filter = "!excluded")$id, rep(ids[3], 2))
})

test_that("expiration is accepted when a logical track has none of the values", {
    load_vtrack_filter_db()
    withr::defer(emr_track.logical.rm("l_56", force = TRUE))
    emr_track.logical.create("l_56", "t_all", c(5, 6))
    for (args in list(list(val = 5, operator = "<"), list(val = 9))) {
        do.call(emr_filter.create, c(list("f", "l_56", expiration = 5), args))
        expect_equal(NROW(filter_points("f", "t_all")), 0)
        expect_equal(nrow(filter_points("!f", "t_all")), 16)
        expect_equal(emr_filter.attr.expiration("f"), 5)
        expect_equal(emr_filter.attr.val("f"), args$val)
    }
    emr_filter.attr.val("f", 6)
    emr_filter.create("expected", "t_all", val = 6, expiration = 5)
    expect_equal(filter_points("f", "t_all"), filter_points("expected", "t_all"))

    emr_vtrack.create("vt", "l_56", params = 9)
    emr_filter.create("f_vt", "vt", expiration = 5)
    expect_equal(NROW(filter_points("f_vt", "t_all")), 0)
})

test_that("time.shift of 0 is the same as no time.shift in a filter on a virtual track with keepref", {
    load_vtrack_filter_db()
    id <- emr_track.ids("t_all")$id[1]
    emr_track.import("t_ref", space = "global", categorical = TRUE, src = data.frame(id = id, time = 1, ref = 0:1, value = 1:2))
    emr_vtrack.create("vt", "t_ref", keepref = TRUE)
    for (time.shift in list(NULL, 0, c(0, 0))) {
        emr_filter.create("f", "vt", val = 1, time.shift = time.shift)
        expect_equal(filter_points("f", "t_ref")$ref, 0)
    }
})

test_that("negated filter with keepref in a virtual track does not hide records of the same hour", {
    load_vtrack_filter_db()
    id <- emr_track.ids("t_all")$id[1]
    emr_track.import("t_ref", space = "global", categorical = TRUE, src = data.frame(id = id, time = 1, ref = 0:1, value = 1:2))
    emr_track.import("t_first", space = "global", categorical = TRUE, src = data.frame(id = id, time = 1, ref = 0, value = 1))
    emr_filter.create("first", "t_first", keepref = TRUE)
    emr_vtrack.create("vt", "t_ref", func = "latest", filter = "!first")
    emr_filter.create("f", "vt", val = 2)
    expect_equal(emr_extract("vt", iterator = "t_ref")$vt, 2)
    expect_equal(nrow(emr_extract("1", iterator = "t_ref", filter = "f", names = "v")), 1)
})

test_that("a record without a reference passes a filter with keepref at every reference", {
    emr_track.import("lab_ref", space = "global", categorical = FALSE, src = data.frame(id = c(1, 1, 2, 3, 3), time = 5, ref = c(-1, 1, -1, 1, 3), value = 1:5))
    withr::defer(emr_track.rm("lab_ref", force = TRUE))
    points <- data.frame(id = rep(c(1, 2, 3), each = 5), time = 5, ref = rep(c(0:3, -1), 3))
    emr_filter.create("f_ref", "lab_ref", keepref = TRUE)
    withr::defer(emr_filter.rm("f_ref"))

    passed <- function(filter) {
        res <- emr_extract("1", iterator = points, keepref = TRUE, filter = filter)
        paste(res$id, res$ref)
    }
    expect_setequal(passed("f_ref"), c(paste(1, c(0:3, -1)), paste(2, c(0:3, -1)), "3 1", "3 3", "3 -1"))
    expect_setequal(passed("!f_ref"), c("3 0", "3 2"))
})

test_that("with keepref, reference -1 matches every reference", {
    all_ids <- sort(emr_track.ids("patients.dob")$id)
    # neighbouring ids make a dense track, distant ones a sparse track
    for (ids in list(all_ids[1:2], range(all_ids))) {
        emr_track.import("ref_a", space = "global", categorical = FALSE, override = TRUE, src = data.frame(id = rep(ids, each = 3), time = 5, ref = 0:2, value = 1:6))
        emr_track.import("ref_b", space = "global", categorical = FALSE, override = TRUE, src = data.frame(id = ids, time = 5, ref = c(-1, 1), value = c(10, 20)))
        r <- emr_extract("ref_b", iterator = "ref_a", keepref = TRUE, names = "v")
        expect_equal(r$v, c(10, 10, 10, NaN, 20, NaN))
        # the same rule as in filters
        expect_equal(emr_screen("!is.na(ref_b)", iterator = "ref_a", keepref = TRUE), emr_extract("ref_a", iterator = "ref_a", keepref = TRUE, filter = emr_filter.create(NULL, "ref_b", keepref = TRUE))[, 1:3], ignore_attr = TRUE)
        emr_vtrack.create("v_ref", "ref_b", func = "latest.time", keepref = TRUE)
        expect_equal(emr_extract("v_ref", iterator = "ref_a", keepref = TRUE, names = "v")$v, ifelse(is.na(r$v), NaN, 5))
        emr_track.import("ref_c", space = "global", categorical = TRUE, override = TRUE, src = data.frame(id = ids, time = 5, ref = c(-1, 1), value = c(10, 20)))
        expect_equal(emr_extract("ref_c", iterator = "ref_a", keepref = TRUE, names = "v")$v, r$v)
        emr_vtrack.create("v_ref", "ref_c", func = "exists", params = c(10, 20), keepref = TRUE)
        expect_equal(emr_extract("v_ref", iterator = "ref_a", keepref = TRUE, names = "v")$v, c(1, 1, 1, 0, 1, 0))
    }
})

test_that("with keepref, a track at its own records returns the value of each record", {
    id <- min(emr_track.ids("patients.dob")$id)
    records <- data.frame(id = id, time = 5, ref = c(0, 1, -1), value = c(3, 5, 1))
    values <- function(expr, ...) emr_extract(expr, keepref = TRUE, names = "v", ...)$v
    for (categorical in c(TRUE, FALSE)) {
        emr_track.import("ref_own", space = "global", categorical = categorical, override = TRUE, src = records)
        expect_equal(emr_extract("ref_own", keepref = TRUE, names = "value"), records, ignore_attr = TRUE)
        expect_equal(values("ref_own", iterator = "ref_own"), records$value)
        expect_equal(values("ref_own * 2"), records$value * 2)
        expect_equal(values("ref_own", filter = "ref_own"), records$value)
        # a virtual track on the same track, alone and next to it
        emr_vtrack.create("v_own", "ref_own", keepref = TRUE)
        expect_equal(values("v_own"), records$value)
        expect_equal(values("v_own + ref_own"), records$value * 2)
        emr_vtrack.create("v_own", "ref_own", keepref = TRUE, filter = "ref_own")
        expect_equal(values("v_own"), records$value)
        # without keepref all the records of the hour are one point
        expect_equal(emr_extract("ref_own", names = "v")$v, if (categorical) -1 else 3)
        # a virtual track without keepref takes all the records of the hour
        emr_vtrack.create("v_own", "ref_own", func = "size")
        expect_equal(values("v_own", iterator = "ref_own"), c(3, 3, 3))
        # a data frame as the source
        emr_vtrack.create("v_own", list(records, categorical), keepref = TRUE)
        expect_equal(values("v_own"), records$value)
        # the same points from a table are not the track's own records: -1 matches every reference
        expect_equal(values("ref_own", iterator = records[, 1:3]), if (categorical) c(-1, -1, -1) else c(2, 3, 3))
    }
    emr_track.import("ref_own", space = "global", categorical = TRUE, override = TRUE, src = records)
    emr_track.logical.create("l_own", "ref_own", c(1, 3))
    withr::defer(emr_track.logical.rm("l_own", force = TRUE))
    expect_equal(emr_extract("l_own", keepref = TRUE, names = "v")[, c("ref", "v")], data.frame(ref = c(0, -1), v = c(3, 1)), ignore_attr = TRUE)
    expect_equal(values("ref_own", iterator = "l_own"), c(3, 1))
    expect_equal(values("l_own", iterator = "ref_own"), c(3, NaN, 1))
})
