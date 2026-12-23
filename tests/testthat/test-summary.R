load_test_db()


test_that("emr_summary works", {
    expect_equal(
        emr_summary("track1"),
        c(
            `Total values` = 487512, `NaN values` = 0, Min = 0, Max = 999,
            Sum = 243128239.75, Mean = 498.712318363446, `Std dev` = 286.952161649683
        )
    )
})

test_that("emr_summary works", {
    expect_equal(
        emr_summary("track4"),
        c(
            `Total values` = 500, `NaN values` = 0, Min = 1, Max = 997,
            Sum = 255122, Mean = 510.244, `Std dev` = 282.149813926924
        )
    )
})

test_that("emr_summary does not lose precision when the values are large", {
    vals <- emr_extract("track0", names = "v")$v
    expect_equal(emr_summary("track0")[["Std dev"]], sd(vals, na.rm = TRUE))
    for (offset in c("1e6", "1e9")) {
        expect_equal(emr_summary(paste("track0 +", offset))[["Std dev"]], sd(vals, na.rm = TRUE), tolerance = 1e-6)
    }
})
