## PRODUCT: Code/Products/1710-test-sic4-{cells,pooled}.csv, Code/Products/1710-test-sic4.RData := robustness of the
## test for overreporting to the same-technology assumption (Hans, 2026-12-10): 4-digit instead of 3-digit benchmarks.
## Two checks, each with the rule its statistic needs (Research-log 2026-12-10):
##   (1) PER-CELL test: 1510's test inside each 4-digit cell of the 20 tested industries with >= 15 corporate PLANTS and
##       >= 15 unincorporated PLANTS (the statistic is computed within the cell, so the cell's plants are its clusters).
##   (2) POOLED test: one mu per 3-digit industry, each unincorporated firm measured against the corporations of its own
##       4-digit cell. Cells enter with >= 15 corporate FIRM-YEARS and >= 15 unincorporated FIRM-YEARS (the statistic pools
##       unincorporated plants over the industry, so a cell only needs both sides observed); rows in other cells dropped.
##       Moments per plant-year i: g_c = 1{corp, cell c}(s - lnD_c) for each entering cell, g_u = 1{uninc}(s - lnD_c(i) - mu).
## Inference, as 1510 (headline) and 1514 (bootstrap robustness):
##   - lnD (lnD_c) = mean net log share of the (cell's) corporations, taken as the truth; grid mu in [0, 1] by 0.001;
##     plant-clustered CENTRED Omega re-estimated at each mu; sharp set chi2_1 (the corporate moments are zero at lnD-hat),
##     conservative set chi2_q, q = number of non-degenerate moments (2 for one cell). Degenerate columns (a cell whose
##     corporate moment is identically zero, e.g. one corporate row) are dropped before inverting Omega.
##   - Bootstrap (B = 2000): resample (plant, legal form) clusters with replacement within legal form (1514's fixed unit);
##     the pooled test stratifies by (legal form, the cluster's modal entering cell) so every cell keeps its benchmark.
##     lnD (lnD_c) re-estimated in each replicate. Basic (pivotal) 95% CI and 1514's one-sided p = P(mu* - mu_hat >= mu_hat).
##   - Variance condition per cell (audit-313/09): Var(s | uninc) / Var(s | corp), (plant, legal form) bootstrap, B = 999,
##     share of replications >= 1 (fails if < 5 percent).
## A 3-digit row per industry is computed with the same functions (check: reproduces 1510's net-share mu_hat and sets).
## Sample: 1510's (finite y, k, l, m; net share > 5 percent; codes 6-9 dropped; top 20); cells by the YEAR's 4-digit code.
library(tidyverse); library(parallel)
setwd("/Users/hans/Github/Tax_Evasion_Productivity")
load("Code/Products/colombia_data.RData"); load("Code/Products/global_vars.RData")
threshold_cut <- 0.05; B <- 2000; B_var <- 999; min_pl <- 15; min_fy <- 15
grid_mu <- seq(0, 1, by = 0.001)
mc_cores <- max(1, parallel::detectCores() - 2)

base <- colombia_data_frame %>% ungroup() %>%
    filter(is.finite(y), is.finite(k), is.finite(l), is.finite(m), sic_3 %in% top_20_inds$sic_3,
           !juridical_organization %in% 6:9) %>%
    mutate(corp = juridical_organization == 3,
           t1 = sales_tax_rate_sales * nom_sales, t2 = sales_tax_rate_purchases * nom_mats,
           s = suppressWarnings(log((nom_mats - t2) / (nom_gross_output - t1)))) %>%
    filter(is.finite(s), s > log(threshold_cut)) %>%
    transmute(sic_3, sic_4, plant, year, corp, s, cl = paste(plant, corp))

## TS(mu) = n gbar' Omega^-1 gbar, plant-clustered, centred; g = n x q moment matrix at mu
ts_G <- function(g, plant) {
    g <- g[, colSums(abs(g)) > 1e-12, drop = FALSE]
    n <- nrow(g); gb <- colMeans(g)
    S <- rowsum(g, plant); S <- S - outer(as.vector(table(plant)[rownames(S)]), gb)
    list(TS = drop(n * t(gb) %*% solve(crossprod(S) / n, gb)), q = ncol(g))
}
region <- function(TS, crit) {
    p <- grid_mu[TS <= crit]
    if (!length(p)) return(c(lo = NA, hi = NA, open = NA))
    c(lo = min(p), hi = max(p), open = min(p) == 0)
}
## moments for a set of rows with cell-specific benchmarks (one cell = 1510's test)
moments <- function(d, mu) {
    lnD <- tapply(d$s[d$corp], d$cell[d$corp], mean)[as.character(d$cell)]
    cells <- sort(unique(d$cell[d$corp]))
    G <- sapply(cells, \(cc) (d$corp & d$cell == cc) * (d$s - lnD))
    cbind(matrix(G, nrow = nrow(d)), (!d$corp) * (d$s - lnD - mu))
}
mu_of <- function(d) {
    lnD <- tapply(d$s[d$corp], d$cell[d$corp], mean)[as.character(d$cell[!d$corp])]
    ok <- !is.na(lnD)
    c(mu = mean(d$s[!d$corp][ok] - lnD[ok]), dropped = sum(!ok))
}
## bootstrap: (plant, legal form) clusters resampled within strata
boot_mu <- function(d, strata) {
    idx <- split(seq_len(nrow(d)), d$cl)
    st <- strata[names(idx)]
    by_st <- split(names(idx), st)
    reps <- replicate(B, {
        pick <- unlist(lapply(by_st, \(v) sample(v, length(v), replace = TRUE)), use.names = FALSE)
        mu_of(d[unlist(idx[pick], use.names = FALSE), ])
    })
    list(mu = reps["mu", ], dropped = mean(reps["dropped", ] > 0))
}
var_ratio <- function(d) {
    r0 <- var(d$s[!d$corp]) / var(d$s[d$corp])
    idx <- split(seq_len(nrow(d)), d$cl); grp <- tapply(d$corp, d$cl, first)
    cc <- names(idx)[grp[names(idx)]]; cu <- names(idx)[!grp[names(idx)]]
    rb <- replicate(B_var, {
        ic <- unlist(idx[sample(cc, length(cc), TRUE)], use.names = FALSE)
        iu <- unlist(idx[sample(cu, length(cu), TRUE)], use.names = FALSE)
        var(d$s[iu]) / var(d$s[ic])
    })
    c(var_ratio = r0, var_lo = quantile(rb, .025, names = FALSE), var_hi = quantile(rb, .975, names = FALSE),
      var_share_ge1 = mean(rb >= 1))
}
## one test: d = rows with a `cell` column; modal = cluster -> stratum label (legal form x cell)
run_test <- function(d, seed, with_var) {
    set.seed(seed)
    mh <- mu_of(d)[["mu"]]
    tsl <- lapply(grid_mu, \(mu) ts_G(moments(d, mu), d$plant))
    TS <- sapply(tsl, `[[`, "TS"); q <- tsl[[1]]$q
    sh <- region(TS, qchisq(.95, 1)); co <- region(TS, qchisq(.95, q))
    cl_cell <- d %>% count(cl, cell) %>% group_by(cl) %>% slice_max(n, n = 1, with_ties = FALSE) %>% ungroup()
    strata <- setNames(paste(sub(".* ", "", cl_cell$cl), cl_cell$cell), cl_cell$cl)
    bt <- boot_mu(d, strata)
    out <- tibble(n_cells = length(unique(d$cell[d$corp])), cells = paste(sort(unique(d$cell)), collapse = " "),
                  corp_pl = n_distinct(d$plant[d$corp]), corp_fy = sum(d$corp),
                  unc_pl = n_distinct(d$plant[!d$corp]), unc_fy = sum(!d$corp),
                  min_corp_pl_cell = min(tapply(d$plant[d$corp], d$cell[d$corp], n_distinct)),
                  mu_hat = mh, TS0 = TS[1], p0_sharp = 1 - pchisq(TS[1], 1), q = q,
                  sharp_lo = sh[["lo"]], sharp_hi = sh[["hi"]], sharp_open = as.logical(sh[["open"]]),
                  cons_lo = co[["lo"]], cons_hi = co[["hi"]], cons_open = as.logical(co[["open"]]),
                  hits_top = isTRUE(sh[["hi"]] == 1) || isTRUE(co[["hi"]] == 1),
                  boot_mean = mean(bt$mu), boot_sd = sd(bt$mu),
                  boot_lo = 2 * mh - quantile(bt$mu, .975, names = FALSE),
                  boot_hi = 2 * mh - quantile(bt$mu, .025, names = FALSE),
                  boot_p_one = mean(bt$mu - mh >= mh), boot_share_dropped = bt$dropped)
    if (with_var) out <- bind_cols(out, as_tibble(as.list(var_ratio(d))))
    out
}

## ---- jobs ------------------------------------------------------------------------------------------------
c4 <- base %>% group_by(sic_3, sic_4) %>%
    summarise(pc = n_distinct(plant[corp]), pu = n_distinct(plant[!corp]), fc = sum(corp), fu = sum(!corp), .groups = "drop")
cells_1 <- c4 %>% filter(pc >= min_pl, pu >= min_pl)
cells_2 <- c4 %>% filter(fc >= min_fy, fu >= min_fy)
cat(sprintf("Rule 1 (>= %d plants each side): %d cells in %d industries | Rule 2 (>= %d firm-years each side): %d cells in %d industries\n",
            min_pl, nrow(cells_1), n_distinct(cells_1$sic_3), min_fy, nrow(cells_2), n_distinct(cells_2$sic_3)))

jobs <- c(
    lapply(top_20_inds$sic_3, \(j) list(level = "3-digit", sic_3 = j, sic_4 = NA,
        d = base %>% filter(sic_3 == j) %>% mutate(cell = sic_3), var = TRUE)),
    lapply(seq_len(nrow(cells_1)), \(r) list(level = "cell", sic_3 = cells_1$sic_3[r], sic_4 = cells_1$sic_4[r],
        d = base %>% filter(sic_4 == cells_1$sic_4[r]) %>% mutate(cell = sic_4), var = TRUE)),
    lapply(unique(cells_2$sic_3), \(j) list(level = "pooled", sic_3 = j, sic_4 = NA,
        d = base %>% filter(sic_3 == j, sic_4 %in% cells_2$sic_4[cells_2$sic_3 == j]) %>% mutate(cell = sic_4), var = FALSE)))
res <- mcmapply(\(jb, seed) bind_cols(tibble(level = jb$level, sic_3 = jb$sic_3, sic_4 = jb$sic_4), run_test(jb$d, seed, jb$var)),
                jobs, seq_along(jobs) + 17100, SIMPLIFY = FALSE, mc.cores = mc_cores)
failed <- sapply(res, inherits, "try-error")
if (any(failed)) { print(res[failed]); stop(sum(failed), " job(s) failed") }
res <- bind_rows(res)
if (any(res$hits_top)) warning("a set reaches mu = 1 (top of the grid): ", paste(res$level[res$hits_top], res$sic_3[res$hits_top], res$sic_4[res$hits_top], collapse = "; "))

## coverage of the pooled test: share of the industry's unincorporated firm-years kept
cov <- base %>% group_by(sic_3) %>% summarise(unc_fy_all = sum(!corp), corp_fy_all = sum(corp), .groups = "drop")
res <- res %>% left_join(cov, by = "sic_3") %>%
    mutate(share_unc_kept = unc_fy / unc_fy_all, share_corp_kept = corp_fy / corp_fy_all) %>% select(-unc_fy_all, -corp_fy_all)

## check against 1510 (net share): 3-digit rows must reproduce mu_hat and the sharp/conservative sets
chk <- read.csv("Code/Products/1510-test-inversion.csv", colClasses = c(sic_3 = "character")) %>% filter(share == "s_net")
cmp <- res %>% filter(level == "3-digit") %>% mutate(sic_3 = as.character(sic_3)) %>%
    select(sic_3, mu_hat, TS0, sharp_lo, sharp_hi, cons_lo, cons_hi) %>%
    left_join(chk %>% select(sic_3, mu_1510 = mu_hat, TS0_1510 = TS0, sh_lo, sh_hi, lo, hi), by = "sic_3")
same <- \(a, b) mapply(identical, round(a, 3), round(b, 3))
ok_b <- same(cmp$cons_lo, cmp$lo) & same(cmp$cons_hi, cmp$hi) & same(cmp$sharp_lo, cmp$sh_lo) & same(cmp$sharp_hi, cmp$sh_hi)
cat(sprintf("Check vs 1510: max |mu_hat diff| = %.2e, max |TS0 diff| = %.2e; sets differ in %d industries\n",
            max(abs(cmp$mu_hat - cmp$mu_1510)), max(abs(cmp$TS0 - cmp$TS0_1510)), sum(!ok_b)))
stopifnot(max(abs(cmp$mu_hat - cmp$mu_1510)) < 1e-10, max(abs(cmp$TS0 - cmp$TS0_1510)) < 1e-8, all(ok_b))

write.csv(res %>% filter(level != "pooled"), "Code/Products/1710-test-sic4-cells.csv", row.names = FALSE)
write.csv(res %>% filter(level != "cell"), "Code/Products/1710-test-sic4-pooled.csv", row.names = FALSE)
save(res, cells_1, cells_2, cmp, file = "Code/Products/1710-test-sic4.RData")
options(width = 250)
print(res %>% select(level, sic_3, sic_4, n_cells, corp_pl, unc_pl, min_corp_pl_cell, mu_hat, TS0, sharp_lo, sharp_hi,
                     cons_lo, cons_hi, boot_lo, boot_hi, boot_p_one, var_ratio, var_share_ge1, share_unc_kept) %>%
          mutate(across(where(is.numeric), \(x) round(x, 3))), n = Inf)
cat("Saved: Code/Products/1710-test-sic4-{cells,pooled}.csv, 1710-test-sic4.RData\n")
