
##############################
## Utils
##############################

# Read the official list of downloadable files from Hugging Face
.hf_read_data_names <- function(repo, tag = "main") {

    url <- glue::glue(
        "https://huggingface.co/datasets/{repo}/resolve/{tag}/data_names"
    )

    file_names <- readLines(url, warn = FALSE)

    # basic cleanup
    file_names <- trimws(file_names)
    file_names <- file_names[nzchar(file_names)]

    file_names
}


# Download one dataset file from Hugging Face
.hf_download_file <- function(
    repo,
    file_name,
    tag = "main",
    dest_dir = ".",
    progress = TRUE
) {

    if (!dir.exists(dest_dir)) {
        dir.create(dest_dir, recursive = TRUE)
    }

    url <- glue::glue(
        "https://huggingface.co/datasets/{repo}/resolve/{tag}/data/{file_name}"
    )

    dest_file <- file.path(dest_dir, file_name)

    curl::curl_download(
        url = url,
        destfile = dest_file,
        quiet = !progress,
        handle = curl::new_handle(
            ssl_options = 2L
        )
    )

    invisible(dest_file)
}

load_single_file <- function(file_path) {
    tryCatch(
        {
            args <- readRDS(file_path)
            do.call(Epoch, args)
        },
        error = function(e) {
            file.remove(file_path)
            stop(paste("Error loading file:", file_path, "\n", e$message))
        }
    )
}


# get the file names from the data names
get_file_names <- function(x, i) {
    dataNames <- x@dataNames
    files <- x@files
    idx <- sapply(i, function(name) which(dataNames == name))
    files$name[idx]
}

# get the nonexist file path
find_nonexist_files <- function(x, i) {
    file_names <- get_file_names(x, i)
    tmp_folder <- x@tmp_folder

    ## list all the files in the tmp folder
    tmp_files <- list.files(tmp_folder, full.names = FALSE)
    non_exist_names <- file_names[!file_names %in% tmp_files]
    non_exist_names
}

download_to_tmp_folder <- function(x, file_names) {

    if (length(file_names) == 0L) {
        return(invisible(NULL))
    }

    for (file_name in file_names) {

        .hf_download_file(
            repo = x@repo,
            file_name = file_name,
            tag = x@tag,
            dest_dir = x@tmp_folder,
            progress = x@progress
        )
    }

    invisible(NULL)
}

##############################
## class
##############################
#' EpochDownloader
#'
#' @description
#' `EpochDownloader` is a class that allows
#' downloading and accessing Epoch datasets from a configured repository.
#'
#' @slot id The configured project name.
#' @slot repo The Hugging Face dataset repository.
#' @slot tag The repository revision or tag used for downloading.
#' @slot files The downloadable dataset files.
#' @slot dataNames The user-facing dataset names.
#' @slot tmp_folder The temporary folder where the files are downloaded.
#' @slot progress Logical indicating whether to show progress during download.
#'
#' @family Epoch downloader


.EpochDownloader <- setClass(
    "EpochDownloader",
    slots = list(
        id = "character",
        repo = "character",
        tag = "character",
        files = "ANY",
        dataNames = "character",
        tmp_folder = "character",
        progress = "logical"
    )
)

##############################
## functions
##############################
#' EpochDownloader constructor
#'
#' @param id Name of a configured iEEG project, case insensitive.
#' Check available projects using `EpochRepos()`.
#' @param path The path to the temporary folder where the files will be downloaded.
#' @param progress Logical indicating whether to show progress during download.
#' @param verbose Logical indicating whether to show messages
#'
#' @return `EpochDownloader`: An `EpochDownloader` object.
#' @rdname EpochDownloader-method
#' @examples
#' \donttest{
#'  # list all available projects
#'  EpochRepos()
#'
#'  # downloader for the fragility data
#'  dl <- EpochDownloader(id = "fragility")
#'
#'  # list all Epoch objects in the downloader
#'  names(dl)
#'
#'  # download the first Epoch object
#'  dl[1]
#'  # equivalent to (index by name)
#'  dl[names(dl)[1]]
#'
#'  # download the multiple Epoch objects
#'
#'  dl[c(1, 2)]
#'  # equivalent to (index by name)
#'  dl[names(dl)[c(1, 2)]]
#' }
#'
#' @export
EpochDownloader <- function(
    id = NULL,
    progress = TRUE,
    verbose = FALSE,
    path = NULL
) {

    # Handle id parameter
    if (length(id) > 1) {
        id <- id[1]
    }

    project_list <- EpochRepos(verbose = verbose)

# Default to first configured project
if (is.null(id)) {
    id <- names(project_list)[1]
}

# Only use first element if a vector was supplied
if (length(id) > 1) {
    id <- id[1]
}

project_names <- names(project_list)
project_names_lower <- tolower(project_names)
id_lower <- tolower(id)

if (id_lower %in% project_names_lower) {

    # Case 1: configured alias, e.g. "fragility"
    project_name <- project_names[
        match(id_lower, project_names_lower)
    ]

    config <- project_list[[project_name]]

    repo <- config$repo
    tag <- config$tag

} else if (
    grepl(
        "^[A-Za-z0-9._-]+/[A-Za-z0-9._-]+$",
        id
    )
) {

    # Case 2: direct Hugging Face repository ID
    project_name <- id
    repo <- id
    tag <- "main"

} else {

    # Case 3: neither configured alias nor valid HF repo ID
    stop(
        paste0(
            "Invalid Hugging Face repository ID format. ",
            "Expected a configured project name or 'owner/repository'."
        ),
        call. = FALSE
    )
}


    # Read official file manifest from Hugging Face
  file_names <- tryCatch(
    {
        .hf_read_data_names(
            repo = repo,
            tag = tag
        )
    },
    error = function(e) {

        msg <- conditionMessage(e)

        # Valid repository format, but repository does not exist
        if (grepl(
            "404|not found",
            msg,
            ignore.case = TRUE
        )) {
            stop(
                "The Hugging Face repository does not exist.",
                call. = FALSE
            )
        }

        # Repository exists but access is denied
        if (grepl(
            "401|403|unauthorized|forbidden",
            msg,
            ignore.case = TRUE
        )) {
            stop(
                "You do not have permission to access the Hugging Face repository.",
                call. = FALSE
            )
        }

        # Network, server, or other unexpected HF errors
        stop(
            msg,
            call. = FALSE
        )
    }
)

    # Keep only RDS files
    file_names <- file_names[
        grepl("\\.rds$", file_names, ignore.case = TRUE)
    ]

    # Build a simple file table compatible with existing helper functions
    files <- data.frame(
        name = file_names,
        stringsAsFactors = FALSE
    )

    # User-facing dataset names do not include .rds
    dataNames <- gsub(
        "\\.rds$",
        "",
        file_names,
        ignore.case = TRUE
    )

    # Temporary download folder
    if (is.null(path)) {
        safe_repo_name <- gsub("[^A-Za-z0-9_-]", "_", repo)
        path <- file.path(tempdir(), safe_repo_name)
    }

    if (!dir.exists(path)) {
        dir.create(
            path,
            recursive = TRUE
        )
    }

    .EpochDownloader(
        id = project_name,
        repo = repo,
        tag = tag,
        files = files,
        dataNames = dataNames,
        tmp_folder = path,
        progress = progress
    )
}

#' EpochDownloader Methods
#'
#' @param x An `EpochDownloader` object.
#'
#' @return `names`: A character vector of file names.
#' @rdname EpochDownloader-method
#' @export
setMethod(
    "names", "EpochDownloader",
    function(x) {
        x@dataNames
    }
)


#' @param i Index or name of the files to be accessed.
#'
#' @return `[`: A named list of `Epoch` objects. The names are the dataset names.
#' @rdname EpochDownloader-method
#' @export
setMethod(
    "[", "EpochDownloader",
    function(x, i) {
        dataNames <- x@dataNames
        if (is.numeric(i)) {
            if (!all(isWholeNumber(i))) {
                stop("Index must be a whole number")
            }
            if(max(i) > length(dataNames)) {
                stop(paste("Index out of bounds. The maximum index is", length(dataNames)))
            }
            i <- dataNames[i]
        } else if (is.character(i)) {
          # pass
        } else {
          stop("Index must be integer positions or character names.", call. = FALSE)
        }

        non_exist_names <- i[!i %in% dataNames]
        if (length(non_exist_names) > 0) {
            stop(paste("The following data do not exist:", paste(non_exist_names, collapse = ", ")))
        }

        # file_names <- get_file_names(x, i)
        non_exist_file_names <- find_nonexist_files(x, i)
        non_exist_file_names <- unique(non_exist_file_names)
        download_to_tmp_folder(x, non_exist_file_names)

        file_names <- get_file_names(x, i)
        file_paths <- file.path(x@tmp_folder, file_names)
        names(file_paths) <- i
        lapply(
            file_paths,
            load_single_file
        )
    }
)



#' @param name The name of the file to be accessed.
#' @return `$`: A single `Epoch` object.
#' @rdname EpochDownloader-method
#' @export
setMethod(
    "$", "EpochDownloader",
    function(x, name) {
        x[name][[1]]
    }
)


#' @return `[[`: A single `Epoch` object.
#' @rdname EpochDownloader-method
#' @export
setMethod(
    "[[", "EpochDownloader",
    function(x, i) {
        if (length(i) != 1L) stop("`[[` expects a single index or name.", call. = FALSE)
        x[i][[1]]
    }
)


#' @param object An `EpochDownloader` object.
#' @return `show`: Prints a summary of the `EpochDownloader` object.
#' @rdname EpochDownloader-method
#' @export
setMethod(
    "show", "EpochDownloader",
    function(object) {
        n_show <- min(5, length(object))
        cat("EpochDownloader object\n")
        cat("  - ID:", object@id, "\n")
        cat("  - Number of files:", nrow(object@files), "\n")
        cat(glue("  - Files: {paste(names(object)[1:n_show], collapse = ', ')}"))
        if (length(object) > n_show) {
            cat(glue("...({length(object) - n_show} more)"))
        }
        cat("\n")
        cat("Use $, [, or [[ to access the Epoch Data; Use wiki() to open the project wiki in your browser\n")
    }
)


#' @return `length`: Returns the number of files in the `EpochDownloader` object.
#' @rdname EpochDownloader-method
#' @export
setMethod(
    "length", "EpochDownloader",
    function(x) {
        length(x@dataNames)
    }
)

#' @rdname EpochDownloader-method
#' @export
setGeneric("wiki", function(x, ...) standardGeneric("wiki"))

#' @param x An `EpochDownloader` object.
#' @param ... Not used, for future extensibility
#' @return `wiki`: Opens the wiki page in the default browser
#' @rdname EpochDownloader-method
#' @export
setMethod(
    "wiki", "EpochDownloader",

    function(x) {

        repo_url <- paste0(
            "https://huggingface.co/datasets/",
            x@repo
        )

        utils::browseURL(repo_url)

        invisible(repo_url)
    }
)