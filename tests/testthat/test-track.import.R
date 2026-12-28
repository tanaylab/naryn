load_test_db()

# not that the test db has a missing patient from 'patients.dob' track (2510). It only exists in 'ph1' track.
test_that("emr_track.import from data frame works", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    emr_track.import("temp_track", "global", categorical = FALSE, src = a)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    b <- emr_extract("temp_track", keepref = TRUE, names = "value")
    expect_equal(a, b)

    a <- emr_extract("track1", keepref = TRUE, names = "value")
    emr_track.import("u_temp_track", "user", categorical = FALSE, src = a)
    withr::defer(emr_track.rm("u_temp_track", force = TRUE))
    b <- emr_extract("u_temp_track", keepref = TRUE, names = "value")
    expect_equal(a, b)

    a <- emr_extract("track6", keepref = TRUE, names = "value")
    emr_track.import("temp_track1", "global", categorical = TRUE, src = a)
    withr::defer(emr_track.rm("temp_track1", force = TRUE))
    b <- emr_extract("temp_track1", keepref = TRUE, names = "value")
    expect_equal(a, b)


    a <- emr_extract("track6", keepref = TRUE, names = "value")
    emr_track.import("u_temp_track1", "user", categorical = TRUE, src = a)
    withr::defer(emr_track.rm("u_temp_track1", force = TRUE))
    b <- emr_extract("u_temp_track1", keepref = TRUE, names = "value")
    expect_equal(a, b)
})

test_that("emr_track.import from file works", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    fn <- tempfile()
    readr::write_tsv(a, fn, col_names = FALSE)
    emr_track.import("temp_track", "global", categorical = FALSE, src = fn)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    b <- emr_extract("temp_track", keepref = TRUE, names = "value")
    expect_equal(a, b)

    a <- emr_extract("track1", keepref = TRUE, names = "value")
    fn <- tempfile()
    readr::write_tsv(a, fn, col_names = FALSE)
    emr_track.import("u_temp_track", "user", categorical = FALSE, src = fn)
    withr::defer(emr_track.rm("u_temp_track", force = TRUE))
    b <- emr_extract("u_temp_track", keepref = TRUE, names = "value")
    expect_equal(a, b)

    a <- emr_extract("track6", keepref = TRUE, names = "value")
    fn <- tempfile()
    readr::write_tsv(a, fn, col_names = FALSE)
    emr_track.import("temp_track1", "global", categorical = TRUE, src = fn)
    withr::defer(emr_track.rm("temp_track1", force = TRUE))
    b <- emr_extract("temp_track1", keepref = TRUE, names = "value")
    expect_equal(a, b)


    a <- emr_extract("track6", keepref = TRUE, names = "value")
    fn <- tempfile()
    readr::write_tsv(a, fn, col_names = FALSE)
    emr_track.import("u_temp_track1", "user", categorical = TRUE, src = fn)
    withr::defer(emr_track.rm("u_temp_track1", force = TRUE))
    b <- emr_extract("u_temp_track1", keepref = TRUE, names = "value")
    expect_equal(a, b)
})

test_that("emr_track.addto works with data frame", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    a1 <- a[1:250000, ]
    a2 <- a[250001:500000, ]
    emr_track.import("temp_track", "global", categorical = FALSE, src = a1)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    emr_track.addto("temp_track", a2)
    b <- emr_extract("temp_track", keepref = TRUE, names = "value")
    expect_equal(a, b)
})

test_that("emr_track.addto works with file", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    a1 <- a[1:250000, ]
    a2 <- a[250001:500000, ]
    fn1 <- tempfile()
    fn2 <- tempfile()
    readr::write_tsv(a1, fn1, col_names = FALSE)
    readr::write_tsv(a2, fn2, col_names = FALSE)
    emr_track.import("temp_track", "global", categorical = FALSE, src = fn1)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    emr_track.addto("temp_track", fn2)
    b <- emr_extract("temp_track", keepref = TRUE, names = "value")
    expect_equal(a, b)
})

test_that("emr_track.addto fails when time points already exist with different values", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    b <- a
    b$value[1] <- 15
    emr_track.import("temp_track", "global", categorical = FALSE, src = a)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    expect_error(emr_track.addto("temp_track", b))
})

test_that("emr_track.addto works when time points already exist with the same value", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    emr_track.import("temp_track", "global", categorical = FALSE, src = a)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    emr_track.addto("temp_track", a[1:2, ])
    b <- emr_extract("temp_track", keepref = TRUE, names = "value")

    expect_equal(a, b)

    old <- brio::read_file_raw(file.path(.naryn$EMR_GROOT, "track1.nrtrack"))
    new <- brio::read_file_raw(file.path(.naryn$EMR_GROOT, "temp_track.nrtrack"))

    expect_identical(
        old,
        new
    )
})

test_that("creating a virtual track with duplicate values still fails", {
    a <- emr_extract("track1", names = "value")
    b <- rbind(a[1:3, ], a[1:3, ])
    emr_vtrack.create("vt", src = list(b, FALSE))
    expect_error(emr_extract("vt"))
    expect_error(emr_extract("vt", iterator = "track1"))
})

# test remove unknown with a data frame

test_that("emr_track.import failes with unknown id", {
    withr::defer(emr_track.rm("test", force = TRUE))
    expect_error(emr_track.import("test", .naryn$EMR_GROOT, categorical = TRUE, src = data.frame(id = 2000, time = 5, value = 1)))
    expect_true(!emr_track.exists("test"))
})

test_that("emr_track.import failes with multiple unknown ids", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    a <- rbind(a, data.frame(id = 2000, time = 5, ref = 0, value = 1))
    a <- rbind(a, data.frame(id = 3000, time = 6, ref = 0, value = 1))

    withr::defer(emr_track.rm("test", force = TRUE))
    expect_error(emr_track.import("test", .naryn$EMR_GROOT, categorical = TRUE, src = a))
    expect_true(!emr_track.exists("test"))
})

test_that("emr_track.import works when remove_unknown is TRUE", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    a <- rbind(a, data.frame(id = 2000, time = 5, ref = 0, value = 1))
    a <- rbind(a, data.frame(id = 3000, time = 6, ref = 0, value = 1))

    withr::defer(emr_track.rm("test", force = TRUE))
    emr_track.import("test", .naryn$EMR_GROOT, categorical = TRUE, src = a, remove_unknown = TRUE)
    expect_true(emr_track.exists("test"))
    expect_true(all(!(c(2000, 3000) %in% emr_extract("test")$id)))
})

# test remove unknown with a file
test_that("emr_track.import failes with unknown id", {
    fn <- tempfile()
    readr::write_tsv(data.frame(id = 2000, time = 5, ref = 0, value = 1), fn, col_names = FALSE)
    withr::defer(emr_track.rm("test", force = TRUE))
    expect_error(emr_track.import("test", .naryn$EMR_GROOT, categorical = TRUE, src = fn))
    expect_true(!emr_track.exists("test"))
})

test_that("emr_track.import failes with multiple unknown ids", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    a <- rbind(a, data.frame(id = 2000, time = 5, ref = 0, value = 1))
    a <- rbind(a, data.frame(id = 3000, time = 6, ref = 0, value = 1))

    fn <- tempfile()
    readr::write_tsv(a, fn, col_names = FALSE)

    withr::defer(emr_track.rm("test", force = TRUE))
    expect_error(emr_track.import("test", .naryn$EMR_GROOT, categorical = TRUE, src = fn))
    expect_true(!emr_track.exists("test"))
})

test_that("emr_track.import works when remove_unknown is TRUE", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    a <- rbind(a, data.frame(id = 2000, time = 5, ref = 0, value = 1))
    a <- rbind(a, data.frame(id = 3000, time = 6, ref = 0, value = 1))

    fn <- tempfile()
    readr::write_tsv(a, fn, col_names = FALSE)

    withr::defer(emr_track.rm("test", force = TRUE))
    emr_track.import("test", .naryn$EMR_GROOT, categorical = TRUE, src = fn, remove_unknown = TRUE)
    expect_true(emr_track.exists("test"))
    expect_true(all(!(c(2000, 3000) %in% emr_extract("test")$id)))
})


test_that("emr_track.addto fails with unknown ids", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    emr_track.import("temp_track", "global", categorical = FALSE, src = a)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    expect_error(emr_track.addto("temp_track", data.frame(id = 2000, time = 5, ref = 0, value = 1)))
})

test_that("emr_track.addto works with remove_unknown", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    emr_track.import("temp_track", "global", categorical = FALSE, src = a)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    emr_track.addto("temp_track", data.frame(id = 2000, time = 5, ref = 0, value = 1), remove_unknown = TRUE)
    expect_true(all(!(c(2000) %in% emr_extract("temp_track")$id)))
})

test_that("emr_track.addto fails with unknown ids with a file", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    fn <- tempfile()
    readr::write_tsv(a, fn, col_names = FALSE)
    emr_track.import("temp_track", "global", categorical = FALSE, src = fn)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    expect_error(emr_track.addto("temp_track", data.frame(id = 2000, time = 5, ref = 0, value = 1)))
})

test_that("emr_track.addto works with remove_unknown with a file", {
    a <- emr_extract("track1", keepref = TRUE, names = "value")
    fn <- tempfile()
    readr::write_tsv(a, fn, col_names = FALSE)
    emr_track.import("temp_track", "global", categorical = FALSE, src = fn)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    emr_track.addto("temp_track", data.frame(id = 2000, time = 5, ref = 0, value = 1), remove_unknown = TRUE)
    expect_true(all(!(c(2000) %in% emr_extract("temp_track")$id)))
})

test_that("ids, times and references out of range are refused", {
    id <- emr_track.ids("track1")$id[1]
    emr_track.import("temp_track", "global", categorical = FALSE, src = data.frame(id = id, time = 1, value = 1))
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    fn <- tempfile()

    check <- function(id, time, ref, error) {
        writeLines(c(paste(id0, 3, -1, 1), paste(id, time, ref, 3)), fn)
        df <- data.frame(id = as.numeric(id), time = as.numeric(time), ref = as.numeric(ref), value = 3)
        expect_error(emr_track.addto("temp_track", fn), paste0(fn, ", line 2: invalid ", error))
        expect_error(emr_track.addto("temp_track", df), paste0("Invalid ", error, ", row 1"))
        expect_error(emr_track.import("temp_track", "global", categorical = FALSE, src = fn, override = TRUE), "line 2")
        expect_error(emr_track.import("temp_track", "global", categorical = FALSE, src = df, override = TRUE), "row 1")
    }
    id0 <- id
    cut <- function(x) format(2^32 + x, scientific = FALSE)
    for (x in c(cut(id), "2147483648", "1.5", "-1")) check(x, 5, -1, "id")
    for (x in c(cut(5), "16777215", "5.5", "-5")) check(id, x, -1, "time")
    for (x in c(cut(5), "300", "0.5", "-2")) check(id, 5, x, "reference")

    df <- data.frame(id = id, time = 5, ref = 0, value = 3)
    for (col in c("id", "time", "ref")) {
        for (na in c(NA_integer_, NA_real_)) {
            expect_error(emr_track.addto("temp_track", replace(df, col, na)), "row 1")
        }
    }
    expect_equal(emr_track.info("temp_track")$num.vals, 1)

    emr_track.addto("temp_track", data.frame(id = id, time = c(0, 16777214), ref = c(-1, 254), value = 3))
    expect_equal(emr_track.info("temp_track")$num.vals, 3)
})

test_that("ids, times and references of a data frame may have a rounding error", {
    id <- emr_track.ids("track1")$id[1]
    err <- 0.1 * 3 * 10 - 3
    expect_true(err != 0)
    withr::defer(emr_track.rm("temp_track", force = TRUE))
    for (sign in c(1, -1)) {
        src <- data.frame(id = id + sign * 1e-7, time = 3 + sign * err, ref = 2 + sign * err, value = 1)
        emr_track.import("temp_track", "global", categorical = FALSE, src = src, override = TRUE)
        res <- emr_extract("temp_track", keepref = TRUE)
        expect_equal(unlist(res[c("id", "time", "ref")], use.names = FALSE), c(id, 3, 2))
    }
    expect_error(emr_track.addto("temp_track", data.frame(id = id, time = 3.001, value = 1)), "Invalid time, row 1")
})

test_that("an invalid last line is refused also without a new line at its end", {
    fn <- tempfile()
    withr::defer(if (emr_track.exists("temp_track")) emr_track.rm("temp_track", force = TRUE))
    id <- emr_track.ids("track1")$id[1:2]
    first <- paste(id[1], 10, -1, 5)
    for (last in paste(id[2], c("11 -1", "11", "", "11 -1 6 7"))) {
        cat(first, "\n", last, sep = "", file = fn)
        expect_error(emr_track.import("temp_track", "global", categorical = FALSE, src = fn), "line 2: file has invalid format")
        expect_false(emr_track.exists("temp_track"))
    }
    for (last in c("", "\n", "  ", "# comment", paste(id[2], 11, -1, 6))) {
        cat(first, "\n", last, sep = "", file = fn)
        emr_track.import("temp_track", "global", categorical = FALSE, src = fn, override = TRUE)
        expect_equal(emr_track.info("temp_track")$num.vals, 1 + startsWith(last, paste0(id[2], " ")))
    }
})
