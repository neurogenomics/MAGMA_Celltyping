test_that("check_backend and magma_cache_threads_flag validate inputs", {
    expect_equal(MAGMA.Celltyping:::check_backend(), "magma")
    expect_equal(MAGMA.Celltyping:::check_backend("magma"), "magma")
    expect_equal(MAGMA.Celltyping:::check_backend("magma_cache"), "magma_cache")
    expect_equal(MAGMA.Celltyping:::check_backend("magma-cache"), "magma_cache")
    expect_equal(MAGMA.Celltyping:::check_backend("MAGMA_CACHE"), "magma_cache")
    expect_error(MAGMA.Celltyping:::check_backend("invalid_backend"))

    expect_equal(MAGMA.Celltyping:::magma_cache_threads_flag(NULL), "")
    expect_equal(MAGMA.Celltyping:::magma_cache_threads_flag(NA), "")
    expect_equal(MAGMA.Celltyping:::magma_cache_threads_flag(4), "--threads 4")
    expect_error(MAGMA.Celltyping:::magma_cache_threads_flag(0))
    expect_error(MAGMA.Celltyping:::magma_cache_threads_flag(-2))
    expect_error(MAGMA.Celltyping:::magma_cache_threads_flag("abc"))
})

test_that("magma_cache_executable resolves explicit path, env var, and cache dir", {
    tmp_dir <- tempfile("mc_exec_test_")
    dir.create(file.path(tmp_dir, "magma-cache"), recursive = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

    exe_name <- if (MAGMA.Celltyping:::get_os() == "Windows") "magma-cache.exe" else "magma-cache"
    fake_bin1 <- file.path(tmp_dir, "custom_bin")
    fake_bin2 <- file.path(tmp_dir, "env_bin")
    fake_bin3 <- file.path(tmp_dir, "magma-cache", exe_name)
    writeLines("#!/bin/sh\nexit 0", fake_bin1)
    writeLines("#!/bin/sh\nexit 0", fake_bin2)
    writeLines("#!/bin/sh\nexit 0", fake_bin3)

    old_env <- Sys.getenv("MAGMA_CACHE_BIN", unset = NA_character_)
    on.exit({
        if (is.na(old_env)) Sys.unsetenv("MAGMA_CACHE_BIN")
        else Sys.setenv(MAGMA_CACHE_BIN = old_env)
    }, add = TRUE)

    # Explicit path wins over env var and cache dir
    Sys.setenv(MAGMA_CACHE_BIN = fake_bin2)
    expect_equal(
        magma_cache_executable(magma_cache_bin = fake_bin1, dest_dir = tmp_dir),
        normalizePath(fake_bin1, winslash = "/", mustWork = FALSE)
    )

    # Env var wins over cache dir
    expect_equal(
        magma_cache_executable(dest_dir = tmp_dir),
        normalizePath(fake_bin2, winslash = "/", mustWork = FALSE)
    )

    # Cache dir fallback works when env var unset (unless PATH has magma-cache)
    Sys.unsetenv("MAGMA_CACHE_BIN")
    if (!nzchar(Sys.which(exe_name))) {
        expect_equal(
            magma_cache_executable(dest_dir = tmp_dir),
            normalizePath(fake_bin3, winslash = "/", mustWork = FALSE)
        )
        empty_dir <- tempfile("mc_empty_")
        dir.create(empty_dir)
        on.exit(unlink(empty_dir, recursive = TRUE, force = TRUE), add = TRUE)
        expect_null(magma_cache_executable(dest_dir = empty_dir, check_exists = FALSE))
        expect_error(magma_cache_executable(dest_dir = empty_dir, check_exists = TRUE))
    }
})

test_that("magma_cache_run executes mock executable and catches non-zero exit", {
    skip_on_os("windows")
    tmp_dir <- tempfile("mc_run_test_")
    dir.create(tmp_dir, recursive = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

    log_file <- file.path(tmp_dir, "args.txt")
    ok_bin <- file.path(tmp_dir, "mock-magma-cache")
    writeLines(c(
        "#!/bin/sh",
        sprintf("echo \"$@\" > '%s'", log_file),
        "exit 0"
    ), ok_bin)
    Sys.chmod(ok_bin, "0755")

    res <- magma_cache_run(
        cmd = "magma --gene-results foo.genes.raw --threads 4",
        magma_cache_bin = ok_bin
    )
    expect_equal(res, 0L)
    logged <- readLines(log_file)
    expect_equal(logged, "--gene-results foo.genes.raw --threads 4")

    fail_bin <- file.path(tmp_dir, "mock-fail")
    writeLines(c("#!/bin/sh", "exit 2"), fail_bin)
    Sys.chmod(fail_bin, "0755")
    expect_error(
        magma_cache_run(cmd = "--help", magma_cache_bin = fail_bin),
        "non-zero status"
    )
})

test_that("map_snps_to_genes and calculate_celltype_associations keep default backend = magma", {
    expect_equal(eval(formals(map_snps_to_genes)$backend), c("magma", "magma_cache"))
    expect_null(formals(map_snps_to_genes)$ld_cache)
    expect_null(formals(map_snps_to_genes)$threads)
    expect_null(formals(map_snps_to_genes)$magma_cache_bin)

    expect_equal(eval(formals(calculate_celltype_associations)$backend), c("magma", "magma_cache"))
    expect_null(formals(calculate_celltype_associations)$gsa_cache)
    expect_null(formals(calculate_celltype_associations)$threads)
    expect_null(formals(calculate_celltype_associations)$magma_cache_bin)

    expect_equal(eval(formals(celltype_associations_pipeline)$backend), c("magma", "magma_cache"))
    expect_null(formals(celltype_associations_pipeline)$gsa_cache)
    expect_null(formals(celltype_associations_pipeline)$threads)
    expect_null(formals(celltype_associations_pipeline)$magma_cache_bin)
})

test_that("magma_cache_install returns existing binary when force = FALSE", {
    tmp_dir <- tempfile("mc_inst_test_")
    dir.create(file.path(tmp_dir, "magma-cache"), recursive = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

    exe_name <- if (MAGMA.Celltyping:::get_os() == "Windows") "magma-cache.exe" else "magma-cache"
    existing <- file.path(tmp_dir, "magma-cache", exe_name)
    writeLines("#!/bin/sh\nexit 0", existing)

    out <- magma_cache_install(dest_dir = tmp_dir, force = FALSE, verbose = FALSE)
    expect_equal(out, normalizePath(existing, winslash = "/", mustWork = FALSE))
})
