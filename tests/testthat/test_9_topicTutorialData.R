library(testthat)

library(topics)


test_that("topicsTutorialData processes a local Hippocorpus zip (no download)", {

  data_dir <- file.path(tempdir(), "hippocorpus_mock")
  dir.create(data_dir, showWarnings = FALSE)
  on.exit(unlink(data_dir, recursive = TRUE), add = TRUE)
  file.copy(testthat::test_path("fixtures", "hippocorpus_mock.zip"),
            file.path(data_dir, "hippocorpus.zip"))

  df <- topics::topicsTutorialData(
    sample_size = 5,
    min_word_count = 250,
    max_word_count = 750,
    seed = 42,
    verbose = FALSE,
    data_dir = data_dir)

  testthat::expect_true(tibble::is_tibble(df))
  testthat::expect_equal(nrow(df), 5)
  testthat::expect_true(all(c("text", "word_count", "annotatorGender") %in% colnames(df)))
  testthat::expect_true(all(df$memType == "recalled"))
  testthat::expect_true(all(df$annotatorGender %in% c(0, 1)))
  testthat::expect_true(all(df$word_count >= 250 & df$word_count <= 750))
  testthat::expect_false(any(duplicated(df$WorkerId)))
  testthat::expect_equal(df$text, trimws(df$text))

  # Same seed gives the same sample
  df2 <- topics::topicsTutorialData(
    sample_size = 5, seed = 42, verbose = FALSE, data_dir = data_dir)
  testthat::expect_identical(df, df2)

  # Asking for more stories than available returns all, with a warning
  testthat::expect_warning(
    df_all <- topics::topicsTutorialData(
      sample_size = 1000, verbose = TRUE, data_dir = data_dir),
    "stories met the criteria")
  testthat::expect_lt(nrow(df_all), 1000)

  # The verbose message points to the updated supplementary and tutorial
  msgs <- testthat::capture_messages(suppressWarnings(topics::topicsTutorialData(
    sample_size = 5, verbose = TRUE, data_dir = data_dir)))
  testthat::expect_true(any(grepl("doi.org/10.31234/osf.io/nxfvr", msgs, fixed = TRUE)))
  testthat::expect_true(any(grepl("r-text.org/articles/visualizations.html", msgs, fixed = TRUE)))
})


test_that("topicsTutorialData downloads the Hippocorpus data", {

  testthat::skip_on_os(c("linux", "windows"))  # Skip on Ubuntu (Linux) and Windows
  testthat::skip_on_cran()

  df <- tryCatch(
    topics::topicsTutorialData(verbose = FALSE),
    error = function(e) {
      testthat::skip(paste("Hippocorpus download unavailable:", conditionMessage(e)))
    })

  testthat::expect_true(tibble::is_tibble(df))
  testthat::expect_equal(nrow(df), 1000)
  testthat::expect_true(all(c("text", "word_count", "annotatorGender", "WorkerId") %in% colnames(df)))
  testthat::expect_true(all(df$word_count >= 250 & df$word_count <= 750))
  testthat::expect_false(any(duplicated(df$WorkerId)))
})
