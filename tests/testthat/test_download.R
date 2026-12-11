# vim:textwidth=128:expandtab:shiftwidth=4:softtabstop=4
data("index")

test_downloadWithRetries <- FALSE # see discussion on issue #605

context("bgc download")

test_that("getIndex()", {
    tempFile <- tempfile()
    dir.create(tempFile)
    # Comment out to avoid the problem of issue #605.  I suppose I could try to find
    # a way to combine try() and expect_silent() but this code has been working for
    # years, and I see no reason to keep testing.
    # <Issue 605> i <- expect_silent(getIndex(filename = "argo_bio-profile_index.txt.gz", quiet = TRUE, destdir = tempFile))
    i2 <- expect_error(getIndex(filename = "dog", "filename=\"dog\" doesn't exist. Try one of these: \"argo\", \"core\", \"bgc\", \"bgcargo\", or \"synthetic\"."))
    unlink(tempFile, recursive = TRUE)
})

test_that("getProfiles()", {
    # <issue610> Skip this test, even though I think they
    # will pass with the new changes in R/download.R (see
    # comments in that file that are flagged with <issue610>).
    # Also, I think CRAN policy recommends against
    # downloads in tests.  What we are really testing is how
    # the code works, and that should not be machine dependent.
    # Put another way, I think it is sufficient to
    # pass local tests plus github tests.
    skip_on_cran()
    skip_if_offline()
    tempFile <- tempfile()
    dir.create(tempFile)
    s <- expect_message(subset(index, 1:3), "Kept 3 cycles")
    p <- try(getProfiles(s, destdir = tempFile))
    if (!inherits(p, "try-error")) {
        expect <- expect_output(print(p), "argoFloats object of type \"profiles\" with 3 items")
        expect_equal(p[["cycle"]], c("124", "125", "126"))
        expect_equal(p[["length"]], 3)
    }
    unlink(tempFile, recursive = TRUE)
})

test_that("readProfiles()", {
    filename <- system.file("extdata", "D4900785_048.nc", package = "argoFloats")
    argos <- expect_silent(readProfiles(filename))
})

if (test_downloadWithRetries) {
    test_that("downloadWithRetries() can download files", {
        skip_if_offline()
        destDir <- tempfile()
        dir.create(destDir)
        urls <- rep("https://httpbin.org/get", 3)
        destFile <- c("file1", "file2", "file3")
        expect_identical(
            downloadWithRetries(urls, destDir, destFile, quiet = TRUE),
            file.path(destDir, destFile)
        )
        expect_true(all(file.exists(file.path(destDir, destFile))))
        unlink(destDir, recursive = TRUE)
    })

    test_that("downloadWithRetries() can download zero files", {
        expect_identical(
            downloadWithRetries(character(), tempfile(), character()),
            character()
        )
    })

    test_that("downloadWithRetries() skips downloads based on age", {
        destDir <- tempfile()
        dir.create(destDir)
        destFile <- file.path(destDir, "empty_file_that_exists.txt")
        expect_true(file.create(destFile))
        bogusUrlThatWillFail <- "this is not a url"

        expect_identical(
            downloadWithRetries(bogusUrlThatWillFail, destDir, basename(destFile),
                age = Inf
            ),
            destFile
        )

        unlink(destDir, recursive = TRUE)
    })

    test_that("downloadWithRetries() sets destination to NA on failure", {
        bogusUrlThatWillFail <- "this is not a url"

        expect_message(
            expect_identical(
                downloadWithRetries(bogusUrlThatWillFail, tempfile(), "dest", quiet = FALSE),
                NA_character_
            ),
            "failed download"
        )
    })


    test_that("downloadWithRetries() can download files with async=TRUE", {
        skip_if_offline()
        destDir <- tempfile()
        dir.create(destDir)
        urls <- rep("https://httpbin.org/get", 3)
        destFile <- c("file1", "file2", "file3")
        expect_identical(
            downloadWithRetries(urls, destDir, destFile,
                quiet = TRUE, async = TRUE
            ),
            file.path(destDir, destFile)
        )
        expect_true(all(file.exists(file.path(destDir, destFile))))
        unlink(destDir, recursive = TRUE)
    })

    test_that("downloadWithRetries() skips downloads based on age with async=TRUE", {
        destDir <- tempfile()
        dir.create(destDir)
        destFile <- file.path(destDir, "empty_file_that_exists.txt")
        expect_true(file.create(destFile))
        bogusUrlThatWillFail <- "this is not a url"

        expect_identical(
            downloadWithRetries(bogusUrlThatWillFail, destDir, basename(destFile),
                age = Inf, async = TRUE
            ),
            destFile
        )

        unlink(destDir, recursive = TRUE)
    })

    test_that("downloadWithRetries() sets destination to NA on failure with async=TRUE", {
        bogusUrlThatWillFail <- "this is not a url"

        expect_message(
            expect_identical(
                downloadWithRetries(bogusUrlThatWillFail, tempfile(), "dest",
                    quiet = FALSE, async = TRUE
                ),
                NA_character_
            ),
            "failed download"
        )
    })
}
