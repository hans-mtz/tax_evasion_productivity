## PRODUCT: Thesis/tables/ch04-evasion-test-sic4.png := robustness of the test for overreporting to 4-digit benchmarks
##          (pooled test): 3-digit test (sharp region, bootstrap) next to the pooled test with one benchmark per 4-digit cell.
## Reads:   Code/Products/1710-test-sic4.RData -> res (Code/Deconvolution/1710-test-sic4.R): level "3-digit" (reproduces
##          1510's net-share sharp regions) and level "pooled" (cells with >= 15 corporate and >= 15 unincorporated
##          firm-years; one mu per industry; sharp region chi2_1, benchmarks taken as true).
##          Code/Products/1514-boot-test-fixed.RData -> out_boot: the 3-digit bootstrap already reported in appendix F.
## Not yet in the text (Hans, 2026-12-10).
source("Code/Thesis/001-setup.R"); source("Code/Thesis/ch04-test-helpers.R")
load(file.path(PRODUCTS_DIR, "1710-test-sic4.RData"))      # res
load(file.path(PRODUCTS_DIR, "1514-boot-test-fixed.RData")) # out_boot

b3 <- out_boot %>% filter(share == "s_net") %>% transmute(sic_3 = as.character(sic_3), b_lo = lo, b_hi = hi, b_p = p_one)
d3 <- res %>% filter(level == "3-digit") %>% transmute(sic_3 = as.character(sic_3), mu3 = mu_hat, lo3 = sharp_lo, hi3 = sharp_hi)
dp <- res %>% filter(level == "pooled") %>%
    transmute(sic_3 = as.character(sic_3), mup = mu_hat, lop = sharp_lo, hip = sharp_hi, pb_lo = boot_lo, pb_hi = boot_hi, pb_p = boot_p_one, n_cells)
d <- d3 %>% left_join(b3, by = "sic_3") %>% left_join(dp, by = "sic_3") %>% left_join(test_names, by = "sic_3") %>% arrange(sic_3)
stopifnot(nrow(d) == 20, !anyNA(d$name), !anyNA(d$mup), !anyNA(d$b_p))
tbl <- d %>% transmute(Industry = paste(sic_3, name),
                       `Sharp` = fmt_mu_region(mu3, lo3, hi3), `Bootstrap` = fmt_boot(b_lo, b_hi, b_p),
                       `Cells` = as.character(n_cells),
                       `Sharp ` = fmt_mu_region(mup, lop, hip), `Bootstrap ` = fmt_boot(pb_lo, pb_hi, pb_p))
print(tbl, n = Inf)
tt_obj <- tt(tbl, align = "lccccc", width = c(2.7, 2.35, 2.05, 0.55, 2.35, 2.05),
             notes = paste0(
                 "Sharp: $\\hat\\mu$ and the 95\\% test-inversion region for $\\mu=E[\\mathcal V_{it}]$ (", "$\\chi^2_{1,0.95}=3.84$), ",
                 "taking the corporations' mean log materials share (net of sales taxes) as the true benchmark; plant-clustered, ",
                 "efficiently weighted moments; grid $\\mu\\in[0,1]$. $(\\,\\cdot\\,,\\ b]$: $\\mu=0$ is not rejected. $\\dagger$ Empty region ",
                 "($\\hat\\mu<0$). Bootstrap: basic (pivotal) 95\\% confidence interval, 2,000 replications, (plant, legal form) ",
                 "clusters resampled separately within corporations and unincorporated firms, benchmarks re-estimated in every ",
                 "replication; *, **, *** one-sided significance at the 10\\%, 5\\%, 1\\% levels (the intervals are two-sided, so a one-sided rejection can coexist with an interval that includes zero). 3-digit benchmark: the test of ",
                 "the main text. 4-digit benchmarks: each unincorporated firm is compared with the corporations of its own 4-digit ",
                 "industry (cells with at least 15 corporate and 15 unincorporated firm-years; firms in other cells dropped), with one ",
                 "$\\mu$ per 3-digit industry; Cells: number of 4-digit cells. Firms are assigned to cells by each year's code.")) %>%
    group_tt(j = list(" " = 1, "3-digit benchmark" = 2:3, "4-digit benchmarks (pooled)" = 4:6)) %>%
    style_tt(fontsize = 0.85) %>% style_tt(i = "notes", fontsize = 0.75)
render_thesis_table(tt_obj, "ch04-evasion-test-sic4")
