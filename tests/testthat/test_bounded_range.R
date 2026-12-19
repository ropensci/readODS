test_that("explicit ranges retain blank columns and rows beyond the data", {
    df <- data.frame(a = 1:2, b = 3:4)
    for (ext in c("ods", "fods")) {
        path <- tempfile(fileext = paste0(".", ext))
        write <- if (ext == "ods") write_ods else write_fods
        read <- if (ext == "ods") read_ods else read_fods
        write(df, path)
        result <- read(path, range = "A1:C3")
        expect_equal(names(result), c("a", "b", "...3"))
        expect_equal(result[[2]], 3:4)
        expect_true(all(is.na(result[["...3"]])))
        offset <- read(path, range = "B2:D4", col_names = FALSE)
        expect_equal(dim(offset), c(3L, 3L))
        expect_equal(offset[[1]], c(3, 4, NA))
        blank <- read(path, range = "C4:D5", col_names = FALSE)
        expect_equal(dim(blank), c(2L, 2L))
        expect_true(all(is.na(blank)))
        named <- read(path, range = "A1:C5", row_names = TRUE, as_tibble = FALSE)
        expect_equal(rownames(named), c("1", "2"))
        expect_equal(dim(named), c(2L, 2L))
        expect_equal(dim(read(path)), c(2L, 2L))
    }
})
