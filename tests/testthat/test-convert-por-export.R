test_that("POR export preserves values, labels, missing codes and notes", {
    destination <- tempfile(fileext = ".por")
    on.exit(unlink(destination))

    data <- data.frame(answer = c(1, 2, 97, NA_real_), text = c("Yes", "No", "Other", "NA"))
    attr(data, "label") <- "Survey"
    attr(data, "notes") <- "Interview notes"
    attr(data$answer, "labels") <- c(Yes = 1, No = 2, Refused = 97)
    attr(data$answer, "label") <- "Response"
    attr(data$answer, "na_values") <- 97

    data$integer <- 1:4
    attr(data$integer, "na_values") <- 3L

    convert(data, destination)
    result <- read_por(destination, user_na = TRUE)
    expect_identical(names(result), c("ANSWER", "TEXT", "INTEGER"))
    expect_equal(as.numeric(result$ANSWER), c(1, 2, NA_real_, NA_real_))
    expect_identical(attr(result$ANSWER, "na_index"), c("97" = 3L))
    expect_identical(as.character(result$TEXT), data$text)
    expect_equal(attr(result$ANSWER, "labels"), attr(data$answer, "labels"))
    expect_equal(attr(result$ANSWER, "na_values"), 97)
    expect_identical(attr(result$ANSWER, "label"), "Response")
    expect_identical(attr(result$INTEGER, "na_values"), 3)
    expect_identical(attr(result$INTEGER, "na_index"), c("3" = 3L))
    expect_identical(attr(result, "label"), "Survey")
    expect_identical(attr(result, "spss_metadata")$notes, "Interview notes")
})

test_that("unrepresentable POR exports preserve the existing destination", {
    destination <- tempfile(fileext = ".por")
    on.exit(unlink(destination))
    writeBin(charToRaw("original"), destination)

    expect_error(convert(data.frame(long_variable = 1), destination), "long_variable")
    expect_error(convert(data.frame(a = 1, A = 2), destination), "unique")
    expect_error(convert(data.frame(a = "\u6771\u4eac"), destination), "convert|encoding|character")
    expect_error(convert(data.frame(a = "\u00a3"), destination), "convert|encoding|character")
    expect_error(convert(data.frame(a = 1), destination, label = strrep("x", 21)), "20")
    expect_error(convert(data.frame(a = 1), destination, compress = TRUE), "compression")

    data <- data.frame(a = 1:4)
    attr(data$a, "na_values") <- 1:4
    expect_error(convert(data, destination), "user-missing")
    attr(data$a, "spss.attributes") <- list(source = "Archive")
    expect_error(convert(data, destination), "custom attributes")
    expect_identical(readBin(destination, "raw", n = 100L), charToRaw("original"))
})
