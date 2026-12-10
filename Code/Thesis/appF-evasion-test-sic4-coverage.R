## PRODUCT: Thesis/tables/appF-evasion-test-sic4-coverage.png := sample of the pooled 4-digit test by industry
## Reads:   Code/Products/1710-test-sic4.RData -> res, level "pooled" (Code/Deconvolution/1710-test-sic4.R).
## Not yet in the text (Hans, 2026-12-10).
source("Code/Thesis/001-setup.R"); source("Code/Thesis/ch04-test-helpers.R")
load(file.path(PRODUCTS_DIR, "1710-test-sic4.RData"))   # res

d <- res %>% filter(level == "pooled") %>% mutate(sic_3 = as.character(sic_3)) %>% left_join(test_names, by = "sic_3") %>% arrange(sic_3)
stopifnot(nrow(d) == 20, !anyNA(d$name))
tbl <- d %>% transmute(Industry = paste(sic_3, name), Cells = as.character(n_cells), `4-digit codes` = cells,
                       `Corp.` = as.character(corp_pl), `Corp., fewest in a cell` = as.character(min_corp_pl_cell),
                       `Uninc.` = as.character(unc_pl),
                       `Corp. ` = sprintf("%.0f", 100 * share_corp_kept),
                       `Uninc. ` = sprintf("%.0f", 100 * share_unc_kept))
print(tbl, n = Inf)
tt_obj <- tt(tbl, align = "lccccccc", width = c(2.9, 0.6, 2.9, 0.8, 1.2, 0.8, 0.8, 0.8),
             notes = paste0(
                 "Sample of the pooled test with 4-digit benchmarks: cells with at least 15 corporate and 15 unincorporated ",
                 "firm-years; firms in other cells are dropped. Corp., fewest in a cell: corporate plants in the cell with the fewest. ",
                 "Firm-years kept: share of the industry's firm-years in the 3-digit test that enter the pooled test.")) %>%
    group_tt(j = list(" " = 1:3, "Plants" = 4:6, "Firm-years kept (\\%)" = 7:8)) %>%
    style_tt(i = "notes", fontsize = 0.8)
render_thesis_table(tt_obj, "appF-evasion-test-sic4-coverage")
