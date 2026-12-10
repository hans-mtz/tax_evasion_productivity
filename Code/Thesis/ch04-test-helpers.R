## Shared by the ch. 4 / appendix test tables (ch04-evasion-test.R, appF-evasion-test-*.R): industry labels and formats.
## Short ISIC Rev. 2 industry names (ciiu_3's own descriptions are long, repeat "Food manufacturing" for 311 and 312,
## and carry a typo for 369).
test_names <- tribble(
    ~sic_3, ~name,
    "311", "Food products", "312", "Other food products", "313", "Beverages",
    "321", "Textiles", "322", "Wearing apparel", "323", "Leather products",
    "324", "Footwear", "331", "Wood products", "332", "Furniture",
    "341", "Paper products", "342", "Printing and publishing", "351", "Industrial chemicals",
    "352", "Other chemicals", "356", "Plastic products", "369", "Non-metallic minerals",
    "381", "Metal products", "382", "Non-electrical machinery", "383", "Electrical machinery",
    "384", "Transport equipment", "390", "Other manufacturing"
)
## Test-inversion region on the grid mu in [0, 1]: open lower end when mu = 0 passes; dagger when nothing passes
fmt_region <- function(lo, hi) ifelse(is.na(lo), "$\\dagger$",
                                      ifelse(lo == 0, sprintf("$(\\,\\cdot\\,,\\ %.3f]$", hi), sprintf("$[%.3f,\\ %.3f]$", lo, hi)))
test_inv_note <- function(chi, df) paste0(
    "$\\hat\\mu$: mean of $\\mathcal V_{it}=\\ln(\\rho_tM^*_{it}/P_tY_{it})-\\ln\\hat D$, with the ",
    "log materials share net of sales taxes and $\\ln\\hat D$ the mean among corporations. 95\\% test-inversion region for ",
    "$\\mu=E[\\mathcal V_{it}]$ over the grid $\\mu\\in[0,1]$ (under the model $\\mu\\ge0$), taking $\\ln\\hat D$ as the true value; ",
    "plant-clustered, efficiently weighted moments; ", chi, " critical value (", df, "). ",
    "Where the region excludes 0, the test rejects no overreporting. $(\\,\\cdot\\,,\\ b]$: $\\mu=0$ is not rejected. ",
    "$\\dagger$ Empty region: every $\\mu\\in[0,1]$ is rejected.")
## 4-digit robustness (1710-test-sic4.R): estimate and sharp region in one cell; bootstrap CI with one-sided stars
fmt_mu_region <- function(mu, lo, hi) paste(sprintf("$%.3f$", mu), fmt_region(lo, hi))
boot_stars <- function(p) dplyr::case_when(p < .01 ~ "***", p < .05 ~ "**", p < .1 ~ "*", TRUE ~ "")
fmt_boot <- function(lo, hi, p) paste0(sprintf("$[%.3f,\\ %.3f]$", lo, hi), boot_stars(p))
## Short ISIC Rev. 2 names of the 4-digit cells that enter the per-cell test (Data/Colombia/ciiu-rev2-en.csv, shortened)
cell_names <- tribble(
    ~sic_4, ~cell_name,
    3111, "Meat", 3112, "Dairy products", 3115, "Oils and fats", 3116, "Grain mill products",
    3121, "Food products n.e.c.", 3122, "Prepared animal feeds", 3134, "Soft drinks",
    3211, "Spinning, weaving, finishing", 3213, "Knitting mills", 3220, "Wearing apparel",
    3412, "Paper containers and boxes", 3420, "Printing and publishing", 3511, "Basic industrial chemicals",
    3522, "Drugs and medicines", 3523, "Soap and cosmetics", 3529, "Chemical products n.e.c.",
    3560, "Plastic products", 3699, "Non-metallic mineral products n.e.c.", 3813, "Structural metal products",
    3819, "Fabricated metal products n.e.c.", 3831, "Electrical industrial machinery",
    3839, "Electrical apparatus n.e.c.", 3843, "Motor vehicles"
)
