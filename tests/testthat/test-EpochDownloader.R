# This test will try to download actual data, ensure network connectivity
# and that the downloader is configured correctly.

# Initialize the downloader
dl <- EpochDownloader()

test_that("EpochDownloader initialization and listing", {
  expect_s4_class(dl, "EpochDownloader")
  # Check if names(dl) returns a character vector of available epochs
  available_epochs <- names(dl)
  expect_type(available_epochs, "character")
  expect_gt(length(available_epochs), 0) # Expect at least one epoch to be available
})

# test_that("EpochDownloader downloads an epoch successfully", {
#     skip("Skip download test to reduce the server burden")
#   # Attempt to download the first available epoch
#   # This is a live test and depends on the downloader's source being available
#   if (length(names(dl)) > 0) {
#     first_epoch_name <- names(dl)[1]
    
#     expect_no_error({
#       epoch <- dl[[first_epoch_name]]
#     })
#     expect_s4_class(epoch, "Epoch")
#   } else {
#     skip("No epochs available from EpochDownloader to test download.")
#   }
# })

test_id <- "fragility"
downloader <- EpochDownloader(id = test_id, verbose = FALSE)

test_that("EpochDownloader constructor initializes correctly", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  
  expect_s4_class(downloader, "EpochDownloader")
  expect_true(dir.exists(downloader@tmp_folder))
  expect_type(downloader@dataNames, "character")
  expect_gt(length(downloader@dataNames), 0)
})

test_that("Only .rds files are included in files and dataNames", {

  testthat::local_mocked_bindings(

    EpochRepos = function(verbose = TRUE) {
      list(
        fragility = list(
          repo = "UTMBuser/Multi_Center_Base",
          tag = "main"
        )
      )
    },

    .hf_read_data_names = function(repo, tag = "main") {
      c(
        "nih_sub001_run1.rds",
        "nih_sub001_run2.RDS",
        "audit.csv",
        "notes.txt",
        "README.md"
      )
    },

    .package = "Epoch"
  )

  downloader <- EpochDownloader(
    id = "fragility",
    verbose = FALSE
  )

  expect_true(
    all(
      grepl(
        "\\.rds$",
        downloader@files$name,
        ignore.case = TRUE
      )
    )
  )

  expect_identical(
    downloader@files$name,
    c(
      "nih_sub001_run1.rds",
      "nih_sub001_run2.RDS"
    )
  )

  expect_identical(
    downloader@dataNames,
    c(
      "nih_sub001_run1",
      "nih_sub001_run2"
    )
  )
})

test_that("EpochDownloader filters .rds files correctly", {

  # Mock repository configuration
  testthat::local_mocked_bindings(

    EpochRepos = function(verbose = TRUE) {
      list(
        fakeid = list(
          repo = "owner/fake_repo",
          tag = "main"
        )
      )
    },

    # Mock Hugging Face data_names response
    .hf_read_data_names = function(repo, tag = "main") {
      c(
        "file1.rds",
        "file2.RDS",   # uppercase extension
        "file3.csv",
        "notes.txt"
      )
    },

    .package = "Epoch"
  )

  downloader <- EpochDownloader(
    id = "fakeid",
    path = tempdir(),
    verbose = FALSE
  )

  # Only .rds files should remain
  expect_identical(
    downloader@files$name,
    c(
      "file1.rds",
      "file2.RDS"
    )
  )

  # dataNames should contain .rds names without extension
  expect_identical(
    downloader@dataNames,
    c(
      "file1",
      "file2"
    )
  )

  # Ensure no non-.rds files remain
  expect_false(
    any(
      grepl(
        "\\.csv$|\\.txt$",
        downloader@files$name,
        ignore.case = TRUE
      )
    )
  )
})

test_that("names() returns correct data names", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  
  expect_equal(names(downloader), downloader@dataNames)
})


test_that("length() returns correct number of files", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  
  expect_equal(length(downloader), length(downloader@dataNames))
})

test_that("[ indexing returns correct number of Epoch objects", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  
  subset_names <- downloader@dataNames[1:2]
  result <- downloader[subset_names]
  
  expect_type(result, "list")
  expect_length(result, 2)
  
  expect_s4_class(result[[1]], "Epoch")
})


test_that("[[ returns a single Epoch object", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  
  obj <- downloader[[1]]
  
  expect_true(!is.null(obj))
  expect_s4_class(obj, "Epoch")
})


test_that("$ returns a single Epoch object by name", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  name1 <- downloader@dataNames[1]
  
  obj <- do.call("$", list(downloader, name1))
  
  expect_true(!is.null(obj))
  expect_s4_class(obj, "Epoch")
})


test_that("Invalid index or name throws an error", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  
  expect_error(downloader[9999], "Index out of bounds")
  expect_error(downloader["nonexistent_name"], "do not exist")
})

test_that("get_file_names matches input names", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  
  sample_name <- downloader@dataNames[1]
  file_name <- get_file_names(downloader, sample_name)
  
  expect_true(is.character(file_name))
  expect_true(grepl("\\.rds$", file_name))
})


test_that("find_nonexist_files identifies missing files", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  
  sample_name <- downloader@dataNames[1]
  sample_file <- get_file_names(downloader, sample_name)
  
  # Ensure file is removed if it exists
  file_path <- file.path(downloader@tmp_folder, sample_file)
  if (file.exists(file_path)) {
    file.remove(file_path)
  }
  
  non_exist <- find_nonexist_files(downloader, sample_name)
  expect_equal(non_exist, sample_file)
})

test_that("show method prints summary", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  
  expect_output(show(downloader), "EpochDownloader object")
  expect_output(show(downloader), downloader@id)
})

test_that("EpochDownloader rejects invalid Hugging Face repository format", {

  testthat::local_mocked_bindings(

    EpochRepos = function(verbose = TRUE) {
      list(
        fragility = list(
          repo = "UTMBuser/Multi_Center_Base",
          tag = "main"
        )
      )
    },

    .package = "Epoch"
  )

  expect_error(
    EpochDownloader(
      "fakeid",
      verbose = FALSE
    ),
    "Invalid Hugging Face repository ID format"
  )
})


test_that("EpochDownloader gives custom error for inaccessible Hugging Face repository", {

  testthat::local_mocked_bindings(

    EpochRepos = function(verbose = TRUE) {
      list(
        fragility = list(
          repo = "UTMBuser/Multi_Center_Base",
          tag = "main"
        )
      )
    },

    .hf_read_data_names = function(repo, tag = "main") {
      stop("HTTP 403: Forbidden", call. = FALSE)
    },

    .package = "Epoch"
  )

  expect_error(
    EpochDownloader(
      "owner/private_repo",
      verbose = FALSE
    ),
    "do not have permission"
  )
})

test_that("EpochDownloader rethrows non-404 Hugging Face errors", {

  testthat::local_mocked_bindings(

    EpochRepos = function(verbose = TRUE) {
      list(
        fragility = list(
          repo = "UTMBuser/Multi_Center_Base",
          tag = "main"
        )
      )
    },

    .hf_read_data_names = function(repo, tag = "main") {
      stop("HTTP error 500", call. = FALSE)
    },

    .package = "Epoch"
  )

  expect_error(
    EpochDownloader(
      "owner/test_repo",
      verbose = FALSE
    ),
    "HTTP error 500"
  )
})

test_that("[ indexing rejects non-whole number", {
  #downloader <- EpochDownloader(id = test_id, verbose = FALSE)
  
  expect_error(downloader[1.5], "must be a whole number")
  expect_error(downloader[[integer(0)]], "`\\[\\[` expects a single index")
  expect_error(downloader[9999], "out of bounds")
  expect_no_error(downloader[1])
})

test_that("[[ enforces length 1", {

  valid_names <- names(downloader)

  expect_true(length(valid_names) >= 2)

  expect_error(
    downloader[[valid_names[1:2]]],
    "\\[\\[.*single index"
  )
})

test_that("load_single_file() error handler", {
  tf <- tempfile(fileext = ".rds")
  writeLines("not an RDS", tf)
  expect_error(load_single_file(tf), "Error loading file")
  expect_false(file.exists(tf))  # deletion path covered
})

test_that("EpochDownloader uses only the first element of id vector (nickname mapping)", {

  testthat::local_mocked_bindings(

    EpochRepos = function(verbose = TRUE) {
      list(
        fragility = list(
          repo = "owner/fragility_repo",
          tag = "main"
        ),
        other = list(
          repo = "owner/other_repo",
          tag = "main"
        )
      )
    },

    .hf_read_data_names = function(repo, tag = "main") {

      # Must resolve the FIRST alias only
      expect_equal(repo, "owner/fragility_repo")
      expect_equal(tag, "main")

      c("a.rds")
    },

    .package = "Epoch"
  )

  dl <- EpochDownloader(
    id = c("Fragility", "Other"),
    progress = FALSE,
    verbose = FALSE,
    path = tempdir()
  )

  expect_s4_class(dl, "EpochDownloader")

  # Canonical configured project name
  expect_equal(dl@id, "fragility")

  # Resolved full Hugging Face repository
  expect_equal(
    dl@repo,
    "owner/fragility_repo"
  )

  expect_equal(
    names(dl),
    "a"
  )
})


test_that("EpochDownloader uses first element of direct repository ID vector", {

  testthat::local_mocked_bindings(

    # No configured aliases
    EpochRepos = function(verbose = TRUE) {
      list()
    },

    .hf_read_data_names = function(repo, tag = "main") {

      # Must receive ONLY the first repository ID
      expect_equal(
        repo,
        "owner/first_repo"
      )

      expect_equal(
        tag,
        "main"
      )

      c("a.rds")
    },

    .package = "Epoch"
  )

  dl <- EpochDownloader(
    id = c(
      "owner/first_repo",
      "owner/second_repo"
    ),
    progress = FALSE,
    verbose = FALSE,
    path = tempdir()
  )

  expect_s4_class(
    dl,
    "EpochDownloader"
  )

  expect_equal(
    dl@repo,
    "owner/first_repo"
  )

  expect_equal(
    names(dl),
    "a"
  )
})

test_that("[ rejects non-numeric/non-character indices with a clear error", {

  # Logical index -> not allowed by our S4 method (triggers the else branch)
  expect_error(
    downloader[TRUE],
    regexp = "Index must be integer positions or character names\\."
  )
  
  # Factor index -> also neither numeric nor character
  expect_error(
    downloader[factor("a")],
    regexp = "Index must be integer positions or character names\\."
  )
  
  # NULL index -> neither numeric nor character
  expect_error(
    downloader[NULL],
    regexp = "Index must be integer positions or character names\\."
  )
  
  # List index -> neither numeric nor character
  expect_error(
    downloader[list(1)],
    regexp = "Index must be integer positions or character names\\."
  )
})

