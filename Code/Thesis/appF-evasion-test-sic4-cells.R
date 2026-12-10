## PRODUCT: Thesis/tables/appF-evasion-test-sic4-cells.png := test for overreporting within 4-digit cells (per-cell test)
## Reads:   Code/Products/1710-test-sic4.RData -> res, level "cell" (Code/Deconvolution/1710-test-sic4.R): 1510's test
##          inside each 4-digit cell of the 20 tested industries with >= 15 corporate and >= 15 unincorporated plants;
##          sharp region chi2_1 and the (plant, legal form) bootstrap, B = 2000; variance condition B = 999.
## Not yet in the text (Hans, 2026-12-10).
source("Code/Thesis/001-setup.R"); source("Code/Thesis/ch04-test-helpers.R")
load(file.path(PRODUCTS_DIR, "1710-test-sic4.RData"))   # res

d3 <- res %>% filter(level == "3-digit") %>% transmute(sic_3, mu3 = mu_hat)
d <- res %>% filter(level == "cell") %>% left_join(d3, by = "sic_3") %>% left_join(cell_names, by = "sic_4") %>% arrange(sic_4)
stopifnot(nrow(d) == 23, !anyNA(d$cell_name))
tbl <- d %>% transmute(Cell = paste(sic_4, cell_name), `Plants` = sprintf("%d / %d", corp_pl, unc_pl),
                       `3-digit $\\hat\\mu$` = sprintf("$%.3f$", mu3),
                       `Sharp` = fmt_mu_region(mu_hat, sharp_lo, sharp_hi), `Bootstrap` = fmt_boot(boot_lo, boot_hi, boot_p_one),
                       `Variance ratio` = sprintf("$%.2f$ ($%.2f$)", var_ratio, var_share_ge1))
print(tbl, n = Inf)
tt_obj <- tt(tbl, align = "lccccc", width = c(3.4, 1.1, 1, 2.3, 2, 1.3),
             notes = paste0(
                 "4-digit cells (ISIC Rev. 2) of the 20 tested industries with at least 15 corporate and 15 unincorporated plants; ",
                 "firms assigned by each year's code. Plants: corporations / unincorporated firms. 3-digit $\\hat\\mu$: the estimate ",
                 "of the main text for the cell's industry. Sharp and Bootstrap: as in the main 4-digit table, with the cell's ",
                 "corporations as the benchmark (the bootstrap intervals are two-sided, so a one-sided rejection can coexist with an interval that includes zero). Variance ratio: $\\widehat{\\mathrm{Var}}(\\mathcal V_{it}\\mid\\text{unincorporated})/",
                 "\\widehat{\\mathrm{Var}}(\\mathcal V_{it}\\mid\\text{corporation})$, which the model bounds below by 1; in parentheses, ",
                 "the share of 999 (plant, legal form) bootstrap replications with a ratio of at least 1.")) %>%
    style_tt(i = "notes", fontsize = 0.8)
render_thesis_table(tt_obj, "appF-evasion-test-sic4-cells")
