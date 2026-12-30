#' Map SNPs to their nearby genes
#'
#' Make two external calls to MAGMA. First use it to annotate SNPs
#'  onto their neighbouring genes. Second, use it to calculate
#'  the gene level trait association.
#'
#' @param path_formatted Filepath of the summary statistics file
#' (which is expected to already be in the required format).
#' Can be uncompressed or compressed (".gz" or ".bgz").
#' @param genome_build The build of the reference genome
#'  (\code{"GRCh37"} or \code{"GRCh38"}).
#' If \code{NULL}, it will be inferred with
#' \link[MungeSumstats]{get_genome_build}.
#' @param upstream_kb How many kilobases (kb) upstream of the gene
#'  should SNPs be included?
#' @param downstream_kb How many kilobases (kb) downstream of the gene
#' should SNPs be included?
#' @param N What is the N number for this GWAS? That is cases + controls.
#' @param genome_ref_path Path to the folder containing the 1000
#' genomes reference (downloaded with \link[MAGMA.Celltyping]{get_genome_ref}).
#' @param genes_only The \emph{.genes.raw} file is the intermediary file 
#' that serves as  the input for subsequent gene-level analyses. 
#'  To perform only a gene analysis, with no subsequent gene-set analysis,
#'  the \code{--genes-only} flag can be added (\code{TRUE}). 
#'  This suppresses the creation of the \emph{.genes.raw} file, 
#'  and significantly reduces the running time and memory required.
#' @param duplicate The duplicate modifier can be used to specify the desired
#'  behaviour for dealing with duplicate SNPs in the file, and can be set to 
#'  one of four values: 'drop', 'first', 'last', and 'error'. When set to 
#'  'drop', the corresponding SNP is removed from the analysis entirely. 
#'  When set to 'first' or 'last', either the first or the last entry for
#'   that SNPs in the file is used. When set to 'error', the program terminates 
#'   if encountering any duplicate SNPs. The default mode is 'duplicate=drop'. 
#'   Note that SNPs are only checked for duplication if they are present in 
#'   the genotype data, and if they have a non-missing pvalue 
#'   (and sample size, if ncol is set). When synonymous SNP IDs have been 
#'   loaded, different SNP IDs referring to the same SNP are considered 
#'   duplicates as well. Unless duplicate is set to 'error', a list of 
#'   duplicate SNPs will be written to the supplementary log file.
#' @param synonym_dup When loading SNP ID synonyms, MAGMA may detect SNP IDs 
#' in the genotype data that are synonyms of each other. The synonym-dup
#'  modifier for the --bfile flag can be used to specify the desired behaviour 
#'  for dealing with such SNPs. This modifier can be set to one of four values:
#'   'drop', 'drop-dup', 'skip', 'skip-dup' and 'error'. When set to 'drop', 
#'   SNPs that have multiple synonyms in the data are removed from the analysis.
#'    Conversely, when set to 'skip' the SNPs are left in the data and the 
#'    synonym entry in the synonym file is skipped. When set to 'drop-dup', 
#'    for each synonym entry only the first listed in the synonym file is 
#'    retained; for subsequent SNP IDs in the same entry that are found in 
#'    the data are removed, and their IDs are mapped as synonyms to the first
#'     SNP. When set to 'skipdup' the genotype data for all synonymous SNPs 
#'     is retained; SNP IDs not found in the data are mapped to the first SNP
#'      in the synonym entry that is. Finally, when set to 'error', the program
#'       will simply terminate when encountering synonymous SNPs in the data. 
#'       The default mode is 'synonym-dup=skip'. Unless synonym-dup is set to 
#'       error, a list of synonymous SNPs in the data will be written to the 
#'       supplementary log file.
#' @param force_new Set to \code{TRUE} to
#' rerun \code{MAGMA} even if the output files already exist.
#'  (Default: \code{FALSE}).
#' @param backend Execution backend: \code{"magma"} (default, official MAGMA
#' binary) or \code{"magma_cache"} (clean-room MIT cached engine from
#' \code{neurogenomics/magma-cache}).
#' @param ld_cache Optional path to a reusable \code{.mldc} LD reference cache
#' file (used when \code{backend = "magma_cache"}). If the file does not yet
#' exist, it is built once automatically and reused on subsequent calls.
#' @param threads Optional positive integer number of CPU threads (used when
#' \code{backend = "magma_cache"}).
#' @param magma_cache_bin Optional explicit path to the \code{magma-cache}
#' executable (overrides \code{MAGMA_CACHE_BIN} and \code{PATH} lookup).
#' @inheritParams get_genome_ref
#' @inheritParams celltype_associations_pipeline
#'
#' @returns Path to the genes.out file.
#' 
#' @export
#' @importFrom MungeSumstats get_genome_builds
#' @importFrom tools R_user_dir
#' @examples
#' \dontrun{
#' path_formatted <- MAGMA.Celltyping::get_example_gwas()
#' genesOutPath <- MAGMA.Celltyping::map_snps_to_genes(
#'     path_formatted = path_formatted,
#'     genome_build = "hg19",
#'     N = 5000)
#' } 
map_snps_to_genes <- function(path_formatted,
                              genome_build = NULL,
                              upstream_kb = 35,
                              downstream_kb = 10,
                              N = NULL,
                              duplicate = c("drop","first","last","error"),
                              synonym_dup = c("skip","skip-dup",
                                              "drop","drop-dup","error"),
                              genome_ref_path = NULL,
                              population = "eur",
                              genes_only = FALSE,
                              storage_dir = tools::R_user_dir(
                                  "MAGMA.Celltyping",
                                  which="cache"), 
                              force_new = FALSE,
                              version = NULL,
                              verbose = TRUE,
                              backend = c("magma", "magma_cache"),
                              ld_cache = NULL,
                              threads = NULL,
                              magma_cache_bin = NULL) {
  # devoptera::args2vars(map_snps_to_genes)

  backend <- check_backend(backend)
  #### Check MAGMA / magma-cache installation ####
  if (identical(backend, "magma_cache")) {
      magma_cache_x <- magma_cache_check(
          magma_cache_bin = magma_cache_bin,
          verbose = verbose
      )
      threads_flag <- magma_cache_threads_flag(threads)
  } else {
      magma_check(version = version, 
                  verbose = verbose)
  }
  #### Check duplicate args ####
  duplicate <- check_duplicate(duplicate=duplicate)
  synonym_dup <- check_synonym_dup(synonym_dup=synonym_dup)
  use_warm_ld_cache <- identical(backend, "magma_cache") &&
      !is.null(ld_cache) && nzchar(ld_cache) && file.exists(ld_cache)
  #### Download  1000 Genomes reference panel ####
  if (!use_warm_ld_cache) {
      genome_ref_path <- get_genome_ref(genome_ref_path = genome_ref_path,
                                        storage_dir = storage_dir,
                                        population = population,
                                        verbose = verbose)
  }
  path_formatted <- fix_path(path_formatted)
  magmaPaths <- get_magma_paths(
      gwas_sumstats_path = path_formatted,
      upstream_kb = upstream_kb,
      downstream_kb = downstream_kb
  )
  #### Create MAGMA output file paths ####
  outPath <- fix_path(magmaPaths$filePathPrefix)
  genes_annot <- paste0(outPath,".genes.annot")
  genes_out <- paste0(outPath,".genes.out")
  #### Check for existing files ####
  has_existing <- if (use_warm_ld_cache) {
      file.exists(genes_out)
  } else {
      file.exists(genes_annot) & file.exists(genes_out)
  }
  if (has_existing & (force_new == FALSE)) {
      message("Precomputed file detected: ", genes_out)
      return(genes_out)
  }
  dir.create(dirname(genes_out), showWarnings = FALSE, recursive = TRUE)
  #### MAGMA requires files to be decompressed #####
  path_formatted <- decompress(path_formatted = path_formatted, 
                               storage_dir = tempdir(),
                               verbose = verbose)
  # Check whether there is an N column in the sumstats file
  # (if it wasn't provided as an argument)
  n_arg <- check_n(path_formatted = path_formatted, 
                   N = N) 
  if (!use_warm_ld_cache) {
      #### Get genome build ####
      if (is.null(genome_build)) {
          genome_build <-
              MungeSumstats::get_genome_builds(sumstats_list = path_formatted,
                                               names_from_paths = TRUE)
      }
      #### Determine which genome build it uses & get path to gene loc file ####
      genomeLocFile <- check_genomeLocFile(genome_build = genome_build,
                                           path_formatted = path_formatted,
                                           storage_dir = storage_dir)
      #### Create genes.annot ####
      message_parallel("\n==== MAGMA Step 1: Generate genes.annot file ====\n")
      magma_cmd <- sprintf(
          paste("magma",
                "--annotate window=%s,%s",
                "--snp-loc '%s'",
                "--gene-loc '%s'",
                "--out '%s'"),
          upstream_kb, 
          downstream_kb, 
          path_formatted, 
          genomeLocFile, 
          outPath
      )
      #### Run MAGMA command ####
      if (identical(backend, "magma_cache")) {
          magma_cache_run(cmd = magma_cmd,
                          magma_cache_bin = magma_cache_x,
                          verbose = verbose)
      } else {
          magma_run(cmd = magma_cmd, 
                    version = version)
      }
  }
  #### Create genes.out ####
  message_parallel("\n==== MAGMA Step 2: Generate genes.out ====\n")
  if (identical(backend, "magma_cache")) {
      if (!is.null(ld_cache) && nzchar(ld_cache)) {
          ld_cache_path <- fix_path(ld_cache)
          if (!file.exists(ld_cache_path)) {
              dir.create(dirname(ld_cache_path), showWarnings = FALSE, recursive = TRUE)
              build_cmd <- trimws(paste(
                  "magma-cache",
                  sprintf("--build-ld-cache '%s'", ld_cache_path),
                  sprintf("--bfile '%s'", genome_ref_path),
                  paste0("synonym-dup=", shQuote(synonym_dup)),
                  sprintf("--gene-annot '%s.genes.annot'", magmaPaths$filePathPrefix),
                  threads_flag
              ))
              magma_cache_run(cmd = build_cmd,
                              magma_cache_bin = magma_cache_x,
                              verbose = verbose)
          }
          magma_cmd <- trimws(paste(
              "magma-cache",
              sprintf("--ld-cache '%s'", ld_cache_path),
              sprintf("--pval '%s' %s", path_formatted, n_arg),
              paste0("duplicate=", shQuote(duplicate)),
              if (isTRUE(genes_only)) "--genes-only" else "",
              threads_flag,
              sprintf("--out '%s'", outPath)
          ))
      } else {
          magma_cmd <- trimws(paste(
              "magma-cache",
              sprintf("--bfile '%s'", genome_ref_path),
              paste0("synonym-dup=", shQuote(synonym_dup)),
              sprintf("--pval '%s' %s", path_formatted, n_arg),
              paste0("duplicate=", shQuote(duplicate)),
              if (isTRUE(genes_only)) "--genes-only" else "",
              sprintf("--gene-annot '%s.genes.annot'", magmaPaths$filePathPrefix),
              threads_flag,
              sprintf("--out '%s'", outPath)
          ))
      }
      magma_cache_run(cmd = magma_cmd,
                      magma_cache_bin = magma_cache_x,
                      verbose = verbose)
  } else {
      magma_cmd <- sprintf(
          paste("magma",
                "--bfile '%s'",paste0("synonym-dup=",shQuote(synonym_dup)),
                "--pval '%s' %s",paste0("duplicate=",shQuote(duplicate)),
                if(isTRUE(genes_only)) "--genes-only" else NULL,
                "--gene-annot '%s.genes.annot'",
                "--out '%s'"
                ),
          genome_ref_path, 
          path_formatted,n_arg,
          magmaPaths$filePathPrefix,
          outPath
      )
      #### Run MAGMA command ####
      magma_run(cmd = magma_cmd, 
                version = version)
  }
  # Return path to genes.out file
  return(genes_out)
}

map.snps.to.genes <- function(...){
    .Deprecated("map_snps_to_genes")
    map_snps_to_genes(...)
}
