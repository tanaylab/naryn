load_test_db()

test_that("emr_date2time fails with invalid dates", {
    expect_error(emr_date2time(0, 0, 0, 0))
    expect_error(emr_date2time(1, 1, 1000, 0))
    expect_error(emr_date2time(1, 1, 1000, 0))
    expect_error(emr_date2time(1, 1, 300000, 0))
})

test_that("emr_date2time works", {
    expect_equal(emr_date2time(1, 3, 1867, 0), 0)
    expect_equal(emr_date2time(29, 2, 1868, 10), 8770)
    expect_equal(emr_date2time(28, 2, 1868, 10), 8746)
    expect_equal(emr_date2time(15, c(2, 5, 6), 1869, 10), c(17218L, 19354L, 20098L))
})

test_that("emr_date2time with hour and month vector", {
    expect_equal(emr_date2time(15, c(2, 5, 6), 1869, c(10, 20, 23)), c(17218L, 19364L, 20111L))
})

test_that("emr_date2time fails when length of hour vector is different than month", {
    expect_error(emr_date2time(15, c(2, 5, 6), 1869, c(10, 20)))
})

test_that("emr_time2dayofmonth works", {
    r <- emr_extract("track2_sparse", stime = 10, etime = 1000, keepref = FALSE)
    expect_regression(emr_time2dayofmonth(r$time), "date2time.1")
})

test_that("emr_time2hour works", {
    r <- emr_extract("track2_sparse", stime = 10, etime = 1000, keepref = FALSE)
    expect_regression(emr_time2hour(r$time), "date2time.2")
})

test_that("emr_time2month works", {
    r <- emr_extract("track2_sparse", stime = 10, etime = 1000, keepref = FALSE)
    expect_regression(emr_time2month(r$time), "date2time.3")
})

test_that("emr_time2year works", {
    r <- emr_extract("track2_sparse", stime = 10, etime = 1000, keepref = FALSE)
    expect_regression(emr_time2year(r$time), "date2time.4")
})

test_that("emr_time functions work with NA's on numeric vectors", {
    v <- as.numeric(c(emr_date2time(1, 1, 2005), NA))
    expect_equal(emr_time2year(v), c(2005, NA))
    expect_equal(emr_time2month(v), c(1, NA))
    expect_equal(emr_time2dayofmonth(v), c(1, NA))
})

test_that("emr_time functions work with NA's on integer vectors", {
    v <- as.integer(c(emr_date2time(1, 1, 2005), NA))
    expect_equal(emr_time2year(v), c(2005, NA))
    expect_equal(emr_time2month(v), c(1, NA))
    expect_equal(emr_time2dayofmonth(v), c(1, NA))
})

test_that("emr_time functions fail with a single NA", {
    expect_error(emr_time2year(NA))
    expect_error(emr_time2month(NA))
    expect_error(emr_time2dayofmonth(NA))
})

test_that("emr_time functions fail with non-numeric values", {
    expect_error(emr_time2year("savta"))
    expect_error(emr_time2month("savta"))
    expect_error(emr_time2dayofmonth("savta"))
})

test_that("emr_time2date works", {
    t1 <- emr_date2time(30, 1, 1938, 6)
    t2 <- emr_date2time(2, 9, 2016, 7)
    expect_equal(
        emr_time2date(c(t1, t2)),
        data.frame(
            year = c(1938, 2016),
            month = c(1, 9),
            day = c(30, 2),
            hour = c(6, 7)
        )
    )
})

test_that("emr_time works", {
    expect_equal(emr_time(0, 0, 5), 5 * 365 * 24)
    expect_equal(emr_time(months = 4), 4 * 30 * 24)
    expect_equal(emr_time(2, 4, 1), c(365 + 4 * 30 + 2) * 24)
    expect_equal(year(), 365 * 24)
    expect_equal(years(5), 5 * 365 * 24)
    expect_equal(month(), 30 * 24)
    expect_equal(months(5), 5 * 30 * 24)
    expect_equal(day(), 24)
    expect_equal(days(9), 9 * 24)
    expect_equal(week(), 7 * 24)
    expect_equal(weeks(2), 14 * 24)
    expect_equal(hour(), 1)
    expect_equal(hours(5), 5)

    expect_equal(5 * year(), years(5))
    expect_equal(5 * month(), months(5))
    expect_equal(5 * day(), days(5))
    expect_equal(5 * week(), weeks(5))

    expect_equal(emr_time(0, 0, 5), years(5))
    expect_equal(emr_time(0, 4, 0), months(4))
    expect_equal(emr_time(4, 0, 0), days(4))
})

test_that("emr_yearly_iterator works", {
    iter <- emr_yearly_iterator(emr_date2time(1, 1, 2002), emr_date2time(30, 9, 2019), 50)
    stime <- emr_time2date(iter$stime)
    expect_equal(stime$year, 2002:2019)
    expect_true(all(stime$month == 1))
    expect_true(all(stime$day == 1))
    expect_true(all(stime$hour == 0))

    etime <- emr_time2date(iter$etime)
    expect_equal(etime$year, 2002:2019)
    expect_true(all(etime$month == 1))
    expect_true(all(etime$day == 1))
    expect_true(all(etime$hour == 0))

    iter <- emr_yearly_iterator(emr_date2time(1, 1, 2002), NULL, 3)
    stime <- emr_time2date(iter$stime)
    expect_equal(stime$year, 2002:2005)
    expect_true(all(stime$month == 1))
    expect_true(all(stime$day == 1))
    expect_true(all(stime$hour == 0))

    etime <- emr_time2date(iter$etime)
    expect_equal(etime$year, 2002:2005)
    expect_true(all(etime$month == 1))
    expect_true(all(etime$day == 1))
    expect_true(all(etime$hour == 0))

    iter <- emr_yearly_iterator(emr_date2time(1, 1, 2002), emr_date2time(30, 9, 2019), NULL)
    stime <- emr_time2date(iter$stime)
    expect_equal(stime$year, 2002:2019)
    expect_true(all(stime$month == 1))
    expect_true(all(stime$day == 1))
    expect_true(all(stime$hour == 0))

    etime <- emr_time2date(iter$etime)
    expect_equal(etime$year, 2002:2019)
    expect_true(all(etime$month == 1))
    expect_true(all(etime$day == 1))
    expect_true(all(etime$hour == 0))
})

test_that("emr_yearly_iterator works as iterator", {
    iter <- emr_yearly_iterator(emr_date2time(1, 1, 2002), emr_date2time(30, 9, 2019))
    a <- emr_extract("track1", iterator = iter)
    expect_equal(
        emr_time2date(a$time) %>% dplyr::distinct(year, month, day, hour),
        emr_time2date(iter$stime)
    )
})

test_that("emr_monthly_iterator works", {
    iter <- emr_monthly_iterator(emr_date2time(1, 1, 2002), emr_date2time(30, 9, 2019), 11)
    stime <- emr_time2date(iter$stime)
    expect_true(all(stime$year == 2002))
    expect_true(all(stime$month == 1:12))
    expect_true(all(stime$day == 1))
    expect_true(all(stime$hour == 0))

    etime <- emr_time2date(iter$etime)
    expect_true(all(etime$year == 2002))
    expect_true(all(etime$month == 1:12))
    expect_true(all(etime$day == 1))
    expect_true(all(etime$hour == 0))

    iter <- emr_monthly_iterator(emr_date2time(1, 1, 2002), NULL, 3)
    stime <- emr_time2date(iter$stime)
    expect_true(all(stime$year == 2002))
    expect_true(all(stime$month == 1:4))
    expect_true(all(stime$day == 1))
    expect_true(all(stime$hour == 0))

    etime <- emr_time2date(iter$etime)
    expect_true(all(etime$year == 2002))
    expect_true(all(etime$month == 1:4))
    expect_true(all(etime$day == 1))
    expect_true(all(etime$hour == 0))

    iter <- emr_monthly_iterator(emr_date2time(1, 1, 2002), emr_date2time(1, 1, 2019), NULL)
    stime <- emr_time2date(iter$stime)
    expect_true(all(stime$year %in% 2002:2019))
    expect_true(all(etime$month %in% 1:12))
    expect_true(all(stime$day == 1))
    expect_true(all(stime$hour == 0))

    etime <- emr_time2date(iter$etime)
    expect_true(all(etime$year %in% 2002:2019))
    expect_true(all(etime$month %in% 1:12))
    expect_true(all(etime$day == 1))
    expect_true(all(etime$hour == 0))
})

test_that("emr_monthly_iterator works as iterator", {
    iter <- emr_monthly_iterator(emr_date2time(1, 1, 2002), emr_date2time(30, 9, 2019))
    a <- emr_extract("track1", iterator = iter)
    expect_equal(
        emr_time2date(a$time) %>% dplyr::distinct(year, month, day, hour),
        emr_time2date(iter$stime)
    )
})

test_that("periodic iterators fail when not given etime and n", {
    expect_error(emr_monthly_iterator(emr_date2time(1, 1, 2002)))
    expect_error(emr_yearly_iterator(emr_date2time(1, 1, 2002)))
})

test_that("emr_time2posix returns correct POSIXct object without hour", {
    time <- emr_date2time(30, 1, 1938, 6)
    expected <- as.POSIXct("1938-01-30", format = "%Y-%m-%d", tz = "UTC")
    result <- emr_time2posix(time, show_hour = FALSE)
    expect_equal(result, expected)
})

test_that("emr_time2posix returns correct POSIXct object with hour", {
    time <- emr_date2time(30, 1, 1938, 6)
    expected <- as.POSIXct("1938-01-30 06:00:00", format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
    result <- emr_time2posix(time, show_hour = TRUE)
    expect_equal(result, expected)
})

test_that("emr_time2char returns correct character string without hour", {
    time <- emr_date2time(30, 1, 1938, 6)
    expected <- "1938-01-30"
    result <- emr_time2char(time, show_hour = FALSE)
    expect_equal(result, expected)
})

test_that("emr_time2char returns correct character string with hour", {
    time <- emr_date2time(30, 1, 1938, 6)
    expected <- "1938-01-30 06:00:00"
    result <- emr_time2char(time, show_hour = TRUE)
    expect_equal(result, expected)
})

# Test emr_time2posix function
test_that("emr_time2posix converts EMR time to POSIXct", {
    # Test case 1: EMR time with hour
    time1 <- emr_date2time(30, 1, 1938, 6)
    expected1 <- as.POSIXct("1938-01-30 06:00:00", tz = "UTC")
    expect_equal(emr_time2posix(time1, show_hour = TRUE), expected1)

    # Test case 2: EMR time without hour
    time2 <- emr_date2time(2, 9, 2016, 0)
    expected2 <- as.POSIXct("2016-09-02", tz = "UTC")
    expect_equal(emr_time2posix(time2, show_hour = FALSE), expected2)
})

# Test emr_time2char function
test_that("emr_time2char converts time to character format", {
    # Test case 1: Time with hour
    time1 <- emr_date2time(30, 1, 1938, 6)
    expected1 <- "1938-01-30 06:00:00"
    expect_equal(emr_time2char(time1, show_hour = TRUE), expected1)

    # Test case 2: Time without hour
    time2 <- emr_date2time(2, 9, 2016, 0)
    expected2 <- "2016-09-02"
    expect_equal(emr_time2char(time2, show_hour = FALSE), expected2)
})

test_that("times survive the conversion to characters and back in any time zone", {
    # the hours around the change to daylight saving time in the time zones below
    times <- c(
        emr_date2time(25, 3, 2016, 0:7), emr_date2time(13, 3, 2016, 0:7),
        emr_date2time(30, 10, 2016, 0:7), emr_date2time(2, 9, 1938, 7)
    )
    for (tz in c("UTC", "Asia/Jerusalem", "America/New_York")) {
        withr::with_timezone(tz, {
            expect_equal(emr_char2time(emr_time2char(times, show_hour = TRUE)), times)
            for (time in times) {
                expect_equal(emr_char2time(emr_time2char(time, show_hour = TRUE)), time)
            }
            expect_equal(emr_char2time(emr_time2char(times)), times - emr_time2hour(times))
            expect_equal(emr_posix2time(emr_time2posix(times, show_hour = TRUE)), times)
            expect_equal(emr_posix2time(emr_time2posix(times)), times - emr_time2hour(times))
        })
    }
})

test_that("emr_char2time converts every string in its own format", {
    day <- emr_date2time(25, 3, 2016)
    expect_equal(
        emr_char2time(c("2016-03-25", "2016/03/25 07:00", "2016-03-25 08:00:00", "2016/03/25")),
        day + c(0, 7, 8, 0)
    )
    expect_equal(emr_char2time(factor(c("2016-03-25", "2016-03-25 07:00:00"))), day + c(0, 7))
    expect_equal(emr_char2time(as.Date("2016-03-25")), day)
    expect_equal(emr_char2time(emr_time2posix(day + 2, show_hour = TRUE)), day + 2)
    expect_error(emr_char2time(c("2016-03-25", "savta")), "not in a standard unambiguous format")
})

test_that("periodic iterators do not pass the hour of etime", {
    stime <- emr_date2time(1, 1, 2002, 10)
    for (args in list(
        list(emr_monthly_iterator, emr_date2time(1, 3, 2002, 9), emr_date2time(1, 1:3, 2002, 10)),
        list(emr_yearly_iterator, emr_date2time(1, 1, 2004, 9), emr_date2time(1, 1, 2002:2004, 10))
    )) {
        etime <- args[[2]]
        expect_equal(args[[1]](stime, etime)$stime, args[[3]][1:2])
        expect_equal(args[[1]](stime, etime, n = 5)$stime, args[[3]][1:2])
        expect_equal(args[[1]](stime, etime, n = 1)$stime, args[[3]][1:2])
        expect_equal(args[[1]](stime, etime + 1)$stime, args[[3]])
    }
})

test_that("emr_time2char writes the hour of midnight", {
    midnight <- emr_date2time(25, 3, 2016)
    expect_equal(emr_time2char(midnight, show_hour = TRUE), "2016-03-25 00:00:00")
    expect_equal(
        emr_time2char(midnight + c(0, 7), show_hour = TRUE),
        c("2016-03-25 00:00:00", "2016-03-25 07:00:00")
    )
})

test_that("missing times stay missing in all the conversions", {
    times <- c(NA, emr_date2time(25, 3, 2016, 7), NA)
    expect_equal(emr_posix2time(emr_time2posix(times, show_hour = TRUE)), times)
    expect_equal(emr_char2time(emr_time2char(times, show_hour = TRUE)), times)
    expect_equal(emr_posix2time(as.POSIXct(NA)), NA_real_)
    expect_equal(emr_char2time(NA), NA_real_)
    expect_equal(emr_posix2time(as.POSIXct(character(0))), numeric(0))
})

test_that("conversions to time refuse what is not a date", {
    expect_error(emr_char2time(5), "'char' must be strings or dates")
    expect_error(emr_char2time(list(1)), "'char' must be strings or dates")
    expect_error(emr_posix2time(5), "'posix' must be dates")
    expect_error(emr_posix2time("2016-03-25"), "'posix' must be dates")
    expect_equal(suppressWarnings(emr_char2time(NULL)), numeric(0))
})

test_that("emr_char2time does not lose the hour of any string", {
    seven <- emr_date2time(2, 9, 2016, 7)
    expect_equal(emr_char2time(c("2016-09-02T07:00:00", "2016-09-02T07:00", "2016-09-02 07", "2016/09/02 7")), rep(seven, 4))
    expect_equal(emr_char2time(c("2016-09-02 07:00:00", "2016-09-02 ", "2016/9/2")), c(seven, seven - 7, seven - 7))
    expect_error(emr_char2time("2016-09-02 junk"), "standard unambiguous format")
    expect_error(emr_char2time("2016-09-02 25"), "standard unambiguous format")
    for (time in c(
        "2016-09-02 07:00 PM", "2016-09-02 7:00:00pm", "2016-09-02 07 am", "2016-09-02 07:00 p.m.", "2016-09-02 07:00 PM EST",
        "2016-09-02 07:00:00+02:00", "2016-09-02 07:00 junk", "2016-09-02 07:5x"
    )) {
        expect_error(emr_char2time(time), "standard unambiguous format")
    }
    expect_equal(emr_char2time(c("2016-09-02T07:00:00Z", "2016-09-02 07:00:00.25", " 2016-09-02 07:00 ")), rep(seven, 3))
    expect_equal(emr_char2time("2016-09-01 24:00"), seven - 7)
})
