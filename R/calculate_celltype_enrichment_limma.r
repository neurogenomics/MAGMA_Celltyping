#' Calculate celltype enrichment
#'
#' Calculate celltype enrichments without MAGMA
#' using adjusted MAGMA Z-statistic from .genes.out files.
#'
#' @param magmaAdjZ Output from
#'  \link[MAGMA.Celltyping]{adjust_zstat_in_genesOut}.
#' @param thresh A threshold on low specificity values (used to drop genes).
#' @param annotLevel Level within the \code{ctd} to use.
#' @param celltypes Cell types to conduct tests for. Defaults to all cell types
#' available in selected \code{ctd} level.
#' @param return_all Return a list of both the processed 
#' data input and the enrichment results (Default).
#'  If \code{FALSE}, will only return enrichment results.
#' @param ... Additional arguments passed to \link[EWCE]{standardise_ctd}.
#' @inheritParams calculate_celltype_associations
#'
#' @examples
#' ctd <- ewceData::ctd()
#'
#' # The package stores an example genesOut file, so save this to a tempfile
#' myGenesOut <- MAGMA.Celltyping::import_magma_files(
#'     ids = c("ieu-a-298"),
#'     file_types = ".genes.out",
#'     return_dir = FALSE)
#'     
#' #### Get adjust gene z-scores ####    
#' magmaAdjZ <- MAGMA.Celltyping::adjust_zstat_in_genesOut(
#'     ctd = ctd,
#'     magma_GenesOut_file = myGenesOut)
#'     
#' #### Get cell type enrichment ####
#' ps <- MAGMA.Celltyping::calculate_celltype_enrichment_limma(
#'     magmaAdjZ = magmaAdjZ,
#'     ctd = ctd)
#' @export
#' @importFrom dplyr mutate rename filter
#' @importFrom methods is
#' @importFrom limma lmFit eBayes topTable
#' @importFrom stats quantile setNames 
#' @importFrom data.table rbindlist
#' @importFrom EWCE fix_celltype_names standardise_ctd
calculate_celltype_enrichment_limma <- function(
    magmaAdjZ,
    ctd, 
    ctd_species = infer_ctd_species(ctd = ctd),
    annotLevel = 1,
    prepare_ctd = TRUE,
    thresh = 0.0001,
    celltypes = NULL,
    return_all = FALSE,
    verbose = TRUE,
    ...) {
    
    #### Avoid confusing checks ####
    hgnc.symbol <- human.symbol <- percentile <- NULL; 
    Celltype_id <- NULL;
    
    #### Check hgnc_symbol are present ####
    if (!"hgnc_symbol" %in% colnames(magmaAdjZ)) {
        if("hgnc.symbol" %in% colnames(magmaAdjZ)){
            magmaAdjZ <- magmaAdjZ |>
                dplyr::rename(hgnc_symbol = hgnc.symbol)
        } else if ("human.symbol" %in% colnames(magmaAdjZ)){
            magmaAdjZ <- magmaAdjZ |>
                dplyr::rename(hgnc_symbol = human.symbol)
        }else {
            stopper("Could not find hgnc_symbol or hgnc.symbol column ",
                    "in magmaAdjZ.")
        } 
    }
    #### Standardise CTD ####
    og_colnames <- colnames(ctd[[annotLevel]]$specificity)
    if(prepare_ctd){
        output_species <- "human"
        ctd <- EWCE::standardise_ctd(ctd = ctd,
                                     dataset = "CTD",
                                     input_species = ctd_species,
                                     output_species = output_species,
                                     verbose = verbose,
                                     ...)
        ctd_species <- output_species
    }
    #### Get names of all cell types ####
    #### Ensure cell-type names are processed
    ## the same as in the MAGMA.Celltyping pipeline
    messager("Preparing specificity matrix.", v = verbose)
    spec <- ctd[[annotLevel]]$specificity 
    if(methods::is(spec,"data.frame")){
        spec <- as.matrix(spec)
    } 
    allCellTypes <- EWCE::fix_celltype_names(colnames(spec))
    celltype_dict <- stats::setNames(og_colnames, allCellTypes)
    #### Select a subset of cell types to test####
    if ((length(celltypes)>0) &&
        (as.logical(!all(is.na(celltypes)))) ) {
        celltypes <- EWCE::fix_celltype_names(celltypes = celltypes) 
        allCellTypes <- allCellTypes[allCellTypes %in% celltypes]
        messager(length(allCellTypes), "cell-types selected.", v = verbose) 
        if(length(allCellTypes)==0) {
            stop("Cannot find any of the specified celltypes.")
        }
    } 
    #### Initialise variables ####
    ps <- coef <- rep(0, length(allCellTypes))
    names(ps) <- names(coef) <- allCellTypes
    hgnc_all <- magmaAdjZ$hgnc_symbol
    spec_idx <- match(hgnc_all, rownames(spec))
    has_dup_sym <- anyDuplicated(hgnc_all) > 0L
    magma_non_sym_cols <- setdiff(colnames(magmaAdjZ), "hgnc_symbol")
    probs_dec <- seq(from = 0, to = 1, by = 0.1)
    #### Loop over each celltype testing for enrichment ####
    count <- 0; res_all <- if (return_all) vector("list", length(allCellTypes)) else NULL
    input_all <- if (return_all) vector("list", length(allCellTypes)) else NULL
    if (return_all) names(res_all) <- names(input_all) <- allCellTypes
    for (ct1 in allCellTypes) {
        count <- count + 1
        messager("Running enrichment tests:",ct1,v=verbose)
        props_all <- spec[spec_idx, ct1]
        keep <- which(props_all > thresh)
        props <- props_all[keep]
        #### Determine which expression decile genes fall into ####
        quantiles <- stats::quantile(props, probs = probs_dec)
        perc <- as.numeric(cut(props, quantiles, include.lowest = TRUE))
        perc[is.na(perc)] <- 0
        #### Join decile groups with MAGMA zscores ####
        if (!has_dup_sym) {
            magma_with_ct1 <- data.frame(
                hgnc_symbol = hgnc_all[keep],
                proportion = props,
                percentile = perc,
                stringsAsFactors = FALSE
            )
            magma_with_ct1 <- cbind(
                magma_with_ct1,
                magmaAdjZ[keep, magma_non_sym_cols, drop = FALSE]
            )
            if (return_all) {
                magma_with_ct1 <- magma_with_ct1[
                    order(magma_with_ct1$hgnc_symbol), , drop = FALSE
                ]
                rownames(magma_with_ct1) <- NULL
                input_all[[ct1]] <- magma_with_ct1
            } else {
                rownames(magma_with_ct1) <- NULL
            }
        } else {
            geneGroups <- data.frame(
                hgnc_symbol = hgnc_all[keep],
                proportion = props,
                percentile = perc
            )
            magma_with_ct1 <- geneGroups |>
                merge(magmaAdjZ, by = "hgnc_symbol") |>
                dplyr::filter(percentile >= 0)
            if (return_all) {
                input_all[[ct1]] <- magma_with_ct1
            }
        }
        #### Fit a linear model and get p-value and coefficient (slope) ####
        expMat <- matrix(0, nrow = 1, ncol = dim(magma_with_ct1)[1])
        expMat[1, ] <- magma_with_ct1$ADJ_ZSTAT
        rownames(expMat) <- c("actual")
        colnames(expMat) <- magma_with_ct1$hgnc_symbol
        dmat <- stats::model.matrix(~ magma_with_ct1$percentile)
        fit <- limma::lmFit(expMat, dmat)
        fit2 <- limma::eBayes(fit)
        res <- limma::topTable(fit2, number = 1)
        res[res$logFC < 0, "P.Value"] <- 1
        res[res$logFC >= 0, "P.Value"] <- res[res$logFC >= 0, "P.Value"] / 2
        #### Convert p-value to one-sided ####
        ps[count] <- res$P.Value 
        if (return_all) {
            res_all[[ct1]] <- res
        }
    } 

    if (return_all) {
        #### res df ####
        ## Add columns to differentiation original cell type names
        ## from standardized cell type names.
        res_all_df <- data.table::rbindlist(res_all, 
                                            use.names = TRUE,
                                            idcol = "Celltype_id") |>
            dplyr::mutate(Celltype = celltype_dict[Celltype_id],
                          ctd_level = annotLevel,
                          .after = 1) 
        #### input df ####
        input_all_df <- data.table::rbindlist(input_all,
                                              use.names = TRUE,
                                              idcol = "Celltype_id") |>
            dplyr::rename(
                specificity_proportion = dplyr::all_of("proportion"),
                specificity_decile = dplyr::all_of("percentile")) |>
            dplyr::mutate(Celltype = celltype_dict[Celltype_id],
                          ctd_level = annotLevel,
                          .after = 1) 

        return(list(
            input = input_all_df,
            results = res_all_df
        ))
    } else {
        return(ps)
    }
}
