test_that("optimised limma prep matches merge-based reference exactly", {
    set.seed(123)
    ng <- 500
    nc <- 10
    syms <- paste0("G", seq_len(ng))
    spec <- matrix(abs(rnorm(ng * nc)) * 0.01, nrow = ng, ncol = nc)
    rownames(spec) <- syms
    colnames(spec) <- paste0("CT", seq_len(nc))
    thresh <- 0.0001
    probs_dec <- seq(0, 1, by = 0.1)

    #### 1. Unique symbols (calculate_celltype_enrichment_limma fast path) ####
    magmaAdjZ <- data.frame(
        entrez = seq_len(ng),
        hgnc_symbol = sample(syms),
        ADJ_ZSTAT = rnorm(ng),
        stringsAsFactors = FALSE
    )
    spec_idx <- match(magmaAdjZ$hgnc_symbol, rownames(spec))
    non_sym <- setdiff(colnames(magmaAdjZ), "hgnc_symbol")

    for (ct1 in colnames(spec)) {
        ## Baseline
        hgncS <- magmaAdjZ$hgnc_symbol
        props <- spec[hgncS, ct1]
        hgncS <- hgncS[props > thresh]
        props <- props[props > thresh]
        q_ref <- stats::quantile(props[props > thresh], probs = probs_dec)
        perc_ref <- as.numeric(cut(props, q_ref, include.lowest = TRUE))
        perc_ref[is.na(perc_ref)] <- 0
        gg <- data.frame(hgnc_symbol = hgncS, proportion = props, percentile = perc_ref)
        ref_df <- merge(gg, magmaAdjZ, by = "hgnc_symbol")
        ref_df <- ref_df[ref_df$percentile >= 0, ]
        rownames(ref_df) <- NULL

        ## Optimised
        props_all <- spec[spec_idx, ct1]
        keep <- which(props_all > thresh)
        props_c <- props_all[keep]
        q_c <- stats::quantile(props_c, probs = probs_dec)
        perc_c <- as.numeric(cut(props_c, q_c, include.lowest = TRUE))
        perc_c[is.na(perc_c)] <- 0
        cand_df <- cbind(
            data.frame(
                hgnc_symbol = magmaAdjZ$hgnc_symbol[keep],
                proportion = props_c,
                percentile = perc_c,
                stringsAsFactors = FALSE
            ),
            magmaAdjZ[keep, non_sym, drop = FALSE]
        )
        cand_df <- cand_df[order(cand_df$hgnc_symbol), , drop = FALSE]
        rownames(cand_df) <- NULL

        expect_identical(cand_df, ref_df)
    }

    #### 2. Melted multi-row symbols (conditional limma fast path) ####
    magma_cond <- rbind(
        data.frame(entrez = seq_len(ng), hgnc_symbol = syms,
                   variable = "ADJ_ZSTAT.x", value = rnorm(ng), stringsAsFactors = FALSE),
        data.frame(entrez = seq_len(ng), hgnc_symbol = syms,
                   variable = "ADJ_ZSTAT.y", value = rnorm(ng), stringsAsFactors = FALSE),
        data.frame(entrez = seq_len(ng), hgnc_symbol = syms,
                   variable = "ADJ_original", value = rnorm(ng), stringsAsFactors = FALSE)
    )
    spec_idx_c <- match(magma_cond$hgnc_symbol, rownames(spec))
    non_sym_c <- setdiff(colnames(magma_cond), "hgnc_symbol")

    for (ct1 in colnames(spec)) {
        ## Baseline
        hgncS <- magma_cond$hgnc_symbol
        props <- spec[hgncS, ct1]
        hgncS <- hgncS[props > thresh]
        props <- props[props > thresh]
        q_ref <- stats::quantile(props[props > thresh], probs = probs_dec)
        perc_ref <- as.numeric(cut(props, q_ref, include.lowest = TRUE))
        perc_ref[is.na(perc_ref)] <- 0
        gg <- data.frame(
            hgnc_symbol = hgncS, proportion = props, percentile = perc_ref,
            stringsAsFactors = FALSE, check.rows = FALSE, check.names = FALSE
        )
        ref_u <- unique(merge(gg, magma_cond, by = "hgnc_symbol"))
        ref_u <- ref_u[ref_u$percentile >= 0, ]
        ref_u <- ref_u[order(ref_u$hgnc_symbol, ref_u$variable), , drop = FALSE]
        rownames(ref_u) <- NULL

        ## Optimised
        props_all <- spec[spec_idx_c, ct1]
        keep <- which(props_all > thresh)
        props_c <- props_all[keep]
        q_c <- stats::quantile(props_c, probs = probs_dec)
        perc_c <- as.numeric(cut(props_c, q_c, include.lowest = TRUE))
        perc_c[is.na(perc_c)] <- 0
        cand_df <- cbind(
            data.frame(
                hgnc_symbol = magma_cond$hgnc_symbol[keep],
                proportion = props_c,
                percentile = perc_c,
                stringsAsFactors = FALSE, check.rows = FALSE, check.names = FALSE
            ),
            magma_cond[keep, non_sym_c, drop = FALSE]
        )
        cand_u <- unique(cand_df)
        cand_u <- cand_u[order(cand_u$hgnc_symbol, cand_u$variable), , drop = FALSE]
        rownames(cand_u) <- NULL

        expect_identical(cand_u, ref_u)
    }
})
