#' Download and Prepare Tutorial Data
#'
#' Downloads the Hippocorpus dataset (Sap et al., 2022) from Microsoft, keeps
#' recalled stories within a word-count range, and returns a sample with one
#' story per participant. Note that this is a different dataset than the one
#' used in the supplementary material of the publication. The updated
#' supplementary material is available at <https://doi.org/10.31234/osf.io/nxfvr>,
#' and the tutorial at <https://r-text.org/articles/visualizations.html>.
#' @param sample_size (integer) The number of stories to return. Default is 1000.
#' @param min_word_count (integer) Minimum words per story. Default is 250.
#' @param max_word_count (integer) Maximum words per story. Default is 750.
#' @param seed (integer) Seed for reproducibility. Default is 42.
#' @param verbose (boolean) Whether to print status messages. Default is TRUE.
#' @param data_dir (string) Folder where the downloaded zip file and its
#'   contents are stored. Defaults to a folder in the R session's temporary
#'   directory, so the data are downloaded again in a new R session. Set a
#'   folder of your own (e.g., "hippocorpus_data") to download only once.
#' @return A tibble of stories ready for topic modeling, with the column
#'   \code{text} (the story), \code{word_count}, and \code{annotatorGender}
#'   coded 0 (woman) and 1 (man), plus the other Hippocorpus columns.
#' @importFrom dplyr filter mutate case_when group_by slice_sample ungroup
#' @importFrom utils download.file unzip read.csv
#' @export
topicsTutorialData <- function(
    sample_size = 1000,
    min_word_count = 250,
    max_word_count = 750,
    seed = 42,
    verbose = TRUE,
    data_dir = file.path(tempdir(), "hippocorpus_data")) {

  if (verbose) {
    message(colourise(paste0(
      "Note: this is the Hippocorpus dataset, which is a different dataset than ",
      "the one in the supplementary material of the publication. The updated ",
      "supplementary material is available at https://doi.org/10.31234/osf.io/nxfvr ",
      "and the tutorial at https://r-text.org/articles/visualizations.html"),
      "brown"))
  }

  zip_url <- paste0(
    "https://download.microsoft.com/download/3/c/3/",
    "3c388755-ac68-4858-8343-9acfb33c631d/hippocorpus-u20220112.zip")
  zip_file <- file.path(data_dir, "hippocorpus.zip")

  dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

  # Download (only if the zip file is not already there)
  if (!file.exists(zip_file)) {
    if (verbose) message(colourise("Downloading the Hippocorpus dataset from Microsoft...", "blue"))

    old_timeout <- options(timeout = max(300, getOption("timeout")))
    on.exit(options(old_timeout), add = TRUE)

    tryCatch({
      utils::download.file(zip_url, destfile = zip_file, mode = "wb", quiet = !verbose)
    }, error = function(e) {
      if (file.exists(zip_file)) unlink(zip_file)
      stop("Failed to download the Hippocorpus data from ", zip_url, ": ",
           conditionMessage(e), call. = FALSE)
    })
  }
  utils::unzip(zip_file, exdir = data_dir)

  # Find the file with the stories (normally "hippoCorpusV2.csv")
  csv_files <- list.files(data_dir, pattern = "\\.csv$",
                          recursive = TRUE, full.names = TRUE)
  csv_files <- c(csv_files[grepl("hippoCorpusV2\\.csv$", csv_files)],
                 csv_files[!grepl("hippoCorpusV2\\.csv$", csv_files)])
  story_file <- Find(function(f) {
    "story" %in% names(utils::read.csv(f, nrows = 1, check.names = FALSE))
  }, csv_files)
  if (is.null(story_file)) {
    stop("Could not find a file with stories in ", data_dir, call. = FALSE)
  }

  hippocorpus <- utils::read.csv(story_file, stringsAsFactors = FALSE,
                                 encoding = "UTF-8", check.names = FALSE)

  if (verbose) message(colourise("Processing and filtering data...", "blue"))

  # Select recalled stories within the word range, one per participant
  set.seed(seed)
  data <- hippocorpus %>%
    dplyr::filter(memType == "recalled") %>%
    dplyr::mutate(
      text = trimws(story),
      word_count = lengths(strsplit(text, "\\s+")),
      annotatorGender = dplyr::case_when(
        annotatorGender %in% c("woman", "transwoman") ~ 0,
        annotatorGender %in% c("man", "transman") ~ 1,
        TRUE ~ NA_real_)) %>%
    dplyr::filter(!is.na(annotatorGender)) %>%
    dplyr::filter(word_count >= min_word_count, word_count <= max_word_count) %>%
    dplyr::group_by(WorkerId) %>%
    dplyr::slice_sample(n = 1) %>%
    dplyr::ungroup()

  if (nrow(data) < sample_size && verbose) {
    warning(paste("Only", nrow(data), "stories met the criteria. Returning all."))
  }
  data <- dplyr::slice_sample(data, n = min(nrow(data), sample_size))

  if (verbose) message(colourise(paste("Successfully loaded", nrow(data), "stories."), "blue"))

  return(data)
}
