#' Validate MAGMA execution backend
#'
#' Normalizes and validates the \code{backend} argument used to select between
#' the standard MAGMA executable (\code{"magma"}) and the clean-room cached
#' backend (\code{"magma_cache"}).
#'
#' @param backend Character string specifying the backend:
#' \code{"magma"} (default) or \code{"magma_cache"} (alias \code{"magma-cache"}).
#' @return Normalized character string (\code{"magma"} or \code{"magma_cache"}).
#' @keywords internal
check_backend <- function(backend = c("magma", "magma_cache")) {
    if (is.null(backend) || length(backend) == 0) {
        return("magma")
    }
    val <- tolower(as.character(backend)[1])
    if (identical(val, "magma-cache")) {
        val <- "magma_cache"
    }
    match.arg(val, choices = c("magma", "magma_cache"))
}

#' Format optional thread flag for magma-cache
#'
#' @param threads Optional positive integer number of threads.
#' @return Character scalar (\code{"--threads N"} or \code{""}).
#' @keywords internal
magma_cache_threads_flag <- function(threads = NULL) {
    if (is.null(threads) || length(threads) == 0 || is.na(threads[1])) {
        return("")
    }
    n <- suppressWarnings(as.integer(threads[1]))
    if (is.na(n) || n < 1L) {
        stopper("`threads` must be a positive integer when provided.")
    }
    sprintf("--threads %d", n)
}

#' Locate the local magma-cache executable
#'
#' Searches for an installed \code{magma-cache} binary in the following order:
#' \enumerate{
#'   \item Explicit \code{magma_cache_bin} path if supplied.
#'   \item \code{MAGMA_CACHE_BIN} environment variable.
#'   \item \code{magma-cache} on system \code{PATH}.
#'   \item Package installation directory (\code{dest_dir/magma-cache/magma-cache}).
#' }
#'
#' @param magma_cache_bin Optional explicit path to a \code{magma-cache} binary.
#' @param dest_dir Installation directory searched as fallback.
#' @param check_exists If \code{TRUE}, stop with an informative error when no
#' executable is found.
#' @param verbose Print diagnostic messages.
#' @return Normalized path to the \code{magma-cache} executable, or \code{NULL}
#' when not found and \code{check_exists = FALSE}.
#' @export
#' @examples
#' magma_cache_executable()
magma_cache_executable <- function(magma_cache_bin = NULL,
                                   dest_dir = find_install_dir(verbose = FALSE),
                                   check_exists = FALSE,
                                   verbose = FALSE) {
    exe_name <- if (get_os() == "Windows") "magma-cache.exe" else "magma-cache"
    candidates <- character()

    if (!is.null(magma_cache_bin) && nzchar(as.character(magma_cache_bin)[1])) {
        candidates <- c(candidates, as.character(magma_cache_bin)[1])
    }
    env_bin <- Sys.getenv("MAGMA_CACHE_BIN", unset = "")
    if (nzchar(env_bin)) {
        candidates <- c(candidates, env_bin)
    }
    path_bin <- unname(Sys.which(exe_name))
    if (nzchar(path_bin)) {
        candidates <- c(candidates, path_bin)
    }
    if (!is.null(dest_dir) && nzchar(dest_dir)) {
        candidates <- c(
            candidates,
            file.path(dest_dir, "magma-cache", exe_name),
            file.path(dest_dir, exe_name)
        )
    }

    for (cand in unique(candidates)) {
        if (file.exists(cand) && !dir.exists(cand)) {
            resolved <- normalizePath(cand, winslash = "/", mustWork = FALSE)
            messager("Using magma-cache executable:", resolved, v = verbose)
            return(resolved)
        }
    }

    if (isTRUE(check_exists)) {
        stopper(
            "Cannot find `magma-cache` executable. Install it with ",
            "`magma_cache_install()`, add `magma-cache` to PATH, or set ",
            "`MAGMA_CACHE_BIN` / `magma_cache_bin`."
        )
    }
    return(NULL)
}

#' Check that magma-cache is installed and executable
#'
#' @param magma_cache_bin Optional explicit path to \code{magma-cache}.
#' @param dest_dir Installation directory searched as fallback.
#' @param verbose Print diagnostic messages.
#' @return Normalized path to the \code{magma-cache} executable.
#' @keywords internal
magma_cache_check <- function(magma_cache_bin = NULL,
                              dest_dir = find_install_dir(verbose = FALSE),
                              verbose = TRUE) {
    magma_cache_executable(
        magma_cache_bin = magma_cache_bin,
        dest_dir = dest_dir,
        check_exists = TRUE,
        verbose = verbose
    )
}

#' Install the clean-room MIT magma-cache binary from source
#'
#' Downloads the source archive from \code{neurogenomics/magma-cache} (or a
#' custom GitHub repository/ref) and compiles \code{magma-cache} into the
#' package installation directory using \code{make}.
#'
#' @param dest_dir Folder in which to install \code{magma-cache}.
#' @param repo GitHub repository in \code{"owner/repo"} format
#' (default: \code{"neurogenomics/magma-cache"}).
#' @param ref Git branch, tag, or commit ref to download (default: \code{"main"}).
#' @param force If \code{TRUE}, rebuild even if \code{magma-cache} is already
#' installed.
#' @param make_args Optional character vector of extra arguments passed to
#' \code{make} (e.g. \code{'BLAS_LIBS="-lopenblas -lm"'}).
#' @param verbose Print installation progress messages.
#' @return Normalized path to the installed \code{magma-cache} executable.
#' @export
#' @importFrom utils download.file untar
#' @examples
#' \dontrun{
#' bin <- magma_cache_install()
#' }
magma_cache_install <- function(dest_dir = find_install_dir(),
                                repo = "neurogenomics/magma-cache",
                                ref = "main",
                                force = FALSE,
                                make_args = character(),
                                verbose = TRUE) {
    install_root <- file.path(dest_dir, "magma-cache")
    exe_name <- if (get_os() == "Windows") "magma-cache.exe" else "magma-cache"
    target_bin <- file.path(install_root, exe_name)

    if (file.exists(target_bin) && !isTRUE(force)) {
        messager("magma-cache already installed at:", target_bin, v = verbose)
        return(normalizePath(target_bin, winslash = "/", mustWork = FALSE))
    }

    make_bin <- unname(Sys.which("make"))
    if (!nzchar(make_bin)) {
        stopper(
            "`make` is required to build `magma-cache` from source. ",
            "Alternatively, install a prebuilt binary and set `MAGMA_CACHE_BIN`."
        )
    }

    dir.create(install_root, showWarnings = FALSE, recursive = TRUE)
    tmp_dir <- tempfile("magma_cache_build_")
    dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

    archive_url <- sprintf(
        "https://github.com/%s/archive/%s.tar.gz",
        repo, ref
    )
    tarball <- file.path(tmp_dir, "magma-cache.tar.gz")
    messager("Downloading magma-cache source from:", archive_url, v = verbose)
    dl_status <- utils::download.file(
        url = archive_url,
        destfile = tarball,
        mode = "wb",
        quiet = !isTRUE(verbose)
    )
    if (!identical(dl_status, 0L) || !file.exists(tarball)) {
        stopper("Failed to download magma-cache source archive from: ", archive_url)
    }

    utils::untar(tarball, exdir = tmp_dir)
    extracted <- list.dirs(tmp_dir, full.names = TRUE, recursive = FALSE)
    src_dir <- extracted[file.exists(file.path(extracted, "Makefile"))][1]
    if (is.na(src_dir) || !nzchar(src_dir)) {
        stopper("Could not locate Makefile inside downloaded magma-cache archive.")
    }

    messager("Building magma-cache in:", src_dir, v = verbose)
    old_wd <- getwd()
    on.exit(setwd(old_wd), add = TRUE)
    setwd(src_dir)
    status <- system2(make_bin, args = c("-j", make_args))
    built_bin <- file.path(src_dir, exe_name)
    if (!identical(status, 0L) || !file.exists(built_bin)) {
        stopper(
            "Building `magma-cache` failed (exit status ", status, "). ",
            "Ensure a C++20 compiler and BLAS/LAPACK headers are available."
        )
    }

    file.copy(built_bin, target_bin, overwrite = TRUE)
    set_permissions(path = target_bin, verbose = verbose)
    messager("Installed magma-cache at:", target_bin, v = verbose)
    normalizePath(target_bin, winslash = "/", mustWork = FALSE)
}

#' Run magma-cache command
#'
#' Executes a command against the discovered \code{magma-cache} binary.
#'
#' @param cmd Command string (with or without leading \code{"magma"} /
#' \code{"magma-cache"}) or character vector of arguments.
#' @param magma_cache_bin Optional explicit path to \code{magma-cache}.
#' @param verbose Print the executed command.
#' @return Integer exit status (0 on success); stops on non-zero exit status.
#' @export
#' @examples
#' \dontrun{
#' magma_cache_run("--help")
#' }
magma_cache_run <- function(cmd = NULL,
                            magma_cache_bin = NULL,
                            verbose = FALSE) {
    bin_x <- magma_cache_executable(
        magma_cache_bin = magma_cache_bin,
        check_exists = TRUE,
        verbose = verbose
    )
    if (length(cmd) > 1L) {
        cmd <- paste(cmd, collapse = " ")
    }
    cmd_clean <- gsub("^\\s*(magma-cache|magma)\\s+", "", as.character(cmd))
    cmd_full <- paste(shQuote(bin_x), cmd_clean)
    if (isTRUE(verbose)) {
        message_cmd(paste("magma-cache", cmd_clean))
    }
    if (get_os() == "Windows") {
        status <- shell(gsub("'", "", cmd_full))
    } else {
        status <- system(cmd_full)
    }
    if (!identical(as.integer(status), 0L)) {
        stopper("magma-cache exited with non-zero status: ", status)
    }
    invisible(status)
}
