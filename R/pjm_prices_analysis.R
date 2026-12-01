# =============================================================================
#  Did the PJM capacity price spike reach household electricity prices?
#  ENGS 93 term project - Stellar Statisticians
#
#  HOW TO RUN: put the input files in data/ (see data/README.md), set the working
#  directory to the repository root, and source this file. Everything printed also
#  goes to output/results.txt; figures are saved as PNGs in output/.
#
#  PART A  data cleaning      -> table d, one row per state
#  PART B  descriptive statistics and figures
#  PART C  statistical inference (H1 and H2)
#  PART D  checking assumptions (residuals, normal probability plot, outliers)
#  PART E  robustness (year-by-year, placebo, leave-one-state-out, judgment calls)
# =============================================================================

# One-time install (uncomment, run once, re-comment):
# install.packages(c("readxl", "dplyr", "tidyr"))
suppressPackageStartupMessages({ library(readxl); library(dplyr); library(tidyr) })

# ---- FILE PATHS ---------------------------------------------------------------
# Run from the repository root. See data/README.md for where to download each file.
dl       <- "data"
f_prices <- file.path(dl, "sales_revenue.xlsx")                     # EIA-861M monthly, by state
f_ann    <- file.path(dl, "Sales_Ult_Cust_2024.xlsx")               # EIA-861 annual 2024 (grid operator codes)
f_epri   <- file.path(dl, "epri_dc_capacity_by_state.csv")          # EPRI data-center MW by state
f_dd     <- file.path(dl, "degree_days_by_state_delivery_year.csv") # NOAA nClimDiv degree days, by delivery year
f_gen    <- file.path(dl, "annual_generation_state.xlsx")           # EIA generation by state and fuel
outdir   <- "output"
for (f in c(f_prices, f_ann, f_epri, f_dd, f_gen)) if (!file.exists(f)) stop("File not found: ", f)
dir.create(outdir, showWarnings = FALSE)

# Colours used in every figure
col_pjm <- "#2a78d6"; col_part <- "#8a8984"; col_non <- "#eb6834"; ink <- "#52514e"


# #############################################################################
#  PART A: DATA CLEANING  ->  table `d`, one row per state
# #############################################################################
# Delivery year (DY) = June-May, labelled by the June year (DY2025 = Jun 2025-May 2026).
# PJM's capacity price changes every June 1, so this lines the data up with it.

# A1. Monthly residential revenue and sales by state ------------------------------
h <- suppressWarnings(read_excel(f_prices, sheet = "Monthly-States", skip = 3,
                                 col_names = FALSE, .name_repair = "unique_quiet"))
h <- h[, c(1, 2, 3, 5, 6, 9, 10, 22)]
names(h) <- c("year", "month", "state", "res_rev", "res_mwh", "com_rev", "com_mwh", "total_mwh")
h <- h %>%
  mutate(year = suppressWarnings(as.numeric(year)), month = as.numeric(month),
         res_rev = as.numeric(res_rev), res_mwh = as.numeric(res_mwh),
         com_rev = as.numeric(com_rev), com_mwh = as.numeric(com_mwh), total_mwh = as.numeric(total_mwh)) %>%
  filter(!is.na(year), !state %in% c("AK", "HI")) %>%
  mutate(dy = ifelse(month >= 6, year, year - 1),
         price = 100 * res_rev / res_mwh)                    # cents per kWh that month

# Average price per delivery year = total revenue / total kWh (cents/kWh)
price <- h %>% filter(dy >= 2021, dy <= 2025) %>%
  group_by(state, dy) %>%
  summarise(months = n(), price = 100 * sum(res_rev) / sum(res_mwh), .groups = "drop") %>%
  filter(months == 12) %>%                                   # complete delivery years only
  select(state, dy, price) %>%
  pivot_wider(names_from = dy, values_from = price, names_prefix = "p")   # p2021 ... p2025

# Year-over-year % change (log points: 100 * ln(new/old), which is close to the % change)
price <- price %>%
  mutate(chg22 = 100 * log(p2022 / p2021), chg23 = 100 * log(p2023 / p2022),
         chg24 = 100 * log(p2024 / p2023), chg25 = 100 * log(p2025 / p2024))

# Commercial price, the same way. EIA's reporting instructions put data centers in the commercial class.
com <- h %>% filter(dy >= 2022, dy <= 2025) %>%
  group_by(state, dy) %>%
  summarise(price = 100 * sum(com_rev) / sum(com_mwh), .groups = "drop") %>%
  pivot_wider(names_from = dy, values_from = price, names_prefix = "c") %>%   # c2022 ... c2025
  mutate(com_chg23 = 100 * log(c2023 / c2022), com_chg24 = 100 * log(c2024 / c2023),
         com_chg25 = 100 * log(c2025 / c2024))

# Each state's average total load in 2021 (MW), used to scale data-center MW
load21 <- h %>% filter(year == 2021) %>% group_by(state) %>% summarise(load_mw = sum(total_mwh) / 8760)

# A2. PJM share of each state's residential sales (2024 annual file) ---------------
a <- suppressWarnings(read_excel(f_ann, sheet = "States", skip = 3, col_names = FALSE,
                                 .name_repair = "unique_quiet"))[, 1:11]
names(a) <- c("yr", "num", "name", "part", "stype", "dtype", "state", "own", "ba", "rrev", "rmwh")
pjm <- a %>%
  filter(yr == 2024, part %in% c("A", "C")) %>%          # A = bundled, C = delivery-only (each household once)
  mutate(rmwh = suppressWarnings(as.numeric(rmwh))) %>%
  group_by(state) %>%
  summarise(pjm_share = sum(rmwh[ba == "PJM"], na.rm = TRUE) / sum(rmwh, na.rm = TRUE),
            main_ba = names(which.max(tapply(rmwh, ba, sum, na.rm = TRUE))), .groups = "drop")
rto <- c(PJM = "PJM", MISO = "MISO", SWPP = "SPP", ERCO = "ERCOT", ISNE = "ISO-NE", NYIS = "NYISO", CISO = "CAISO")
pjm$market <- ifelse(pjm$main_ba %in% names(rto), rto[pjm$main_ba], "Non-RTO")

# A3. Data-center MW added each calendar year (EPRI) --------------------------------
e <- read.csv(f_epri, check.names = FALSE)
dc <- data.frame(state = e$State,
                 dc_add_2022 = e$`2022` - e$`2021`,           # pairs with the DY2023 price change
                 dc_add_2023 = e$`2023` - e$`2022`,           # pairs with DY2024
                 dc_add_2024 = e$`2024 Medium` - e$`2023`,    # pairs with DY2025
                 dc_add_2024_low  = e$`2024 Low`  - e$`2023`, # EPRI's low and high 2024 estimates,
                 dc_add_2024_high = e$`2024 High` - e$`2023`) # used only in the robustness table

# A4. Weather: % change in heating and cooling degree days by delivery year ----------
ddw <- read.csv(f_dd, check.names = FALSE)
names(ddw)[1] <- "state"
w <- data.frame(state = ddw$state)
for (k in c("hdd", "cdd")) {
  for (y in 2021:2025) w[[paste0(k, "_chg", substr(y, 3, 4))]] <-
    100 * log(ddw[[paste0(k, "_dy", y)]] / ddw[[paste0(k, "_dy", y - 1)]])
}

# A5. Gas share of generation, 2021-2024 --------------------------------------------
# States in a regional market get that market's mix; other states get their own.
g <- suppressWarnings(read_excel(f_gen, sheet = 1, skip = 1))
names(g) <- c("year", "state", "producer", "source", "mwh")
g <- g %>% filter(producer == "Total Electric Power Industry", source %in% c("Natural Gas", "Total"),
                  year >= 2021, year <= 2024) %>%
  group_by(state, source) %>% summarise(mwh = sum(as.numeric(mwh), na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = source, values_from = mwh) %>%
  rename(gas = `Natural Gas`, total = Total) %>%
  left_join(select(pjm, state, market), by = "state")
gas_mkt <- g %>% filter(market != "Non-RTO") %>% group_by(market) %>%
  summarise(gas_share_mkt = sum(gas) / sum(total), .groups = "drop")
gas <- g %>% left_join(gas_mkt, by = "market") %>%
  mutate(gas_instate = gas / total,
         gas_share = ifelse(market == "Non-RTO", gas_instate, gas_share_mkt)) %>%
  select(state, gas_share, gas_instate)

# A6. Put it together: one row per state ----------------------------------------------
pjm_core <- c("DE", "DC", "MD", "NJ", "OH", "PA", "VA", "WV")
d <- price %>%
  inner_join(pjm, by = "state") %>% inner_join(dc, by = "state") %>%
  inner_join(w, by = "state") %>% inner_join(gas, by = "state") %>% inner_join(load21, by = "state") %>%
  inner_join(com, by = "state") %>%
  mutate(
    # SECOND OUTCOME: did households' prices rise more or less than commercial customers' prices?
    res_minus_com_23 = chg23 - com_chg23, res_minus_com_24 = chg24 - com_chg24,
    res_minus_com_25 = chg25 - com_chg25,
    group = ifelse(state %in% pjm_core, "PJM", ifelse(pjm_share > 0.01, "Partly PJM", "Non-PJM")),
    # Data-center MW added the previous calendar year, as % of the state's load
    dc_growth_23 = 100 * dc_add_2022 / load_mw,
    dc_growth_24 = 100 * dc_add_2023 / load_mw,
    dc_growth    = 100 * dc_add_2024 / load_mw,               # H2 predictor (pairs with DY2025)
    dc_growth_low = 100 * dc_add_2024_low / load_mw, dc_growth_high = 100 * dc_add_2024_high / load_mw,
    # MAIN OUTCOME: how much FASTER the state's price grew in 2025/26 than in its own previous two years
    extra_chg = chg25 - (chg23 + chg24) / 2,
    hdd_extra = hdd_chg25 - (hdd_chg23 + hdd_chg24) / 2,      # weather put on the same footing
    cdd_extra = cdd_chg25 - (cdd_chg23 + cdd_chg24) / 2,
    start_price = log(p2024),
    # Same quantities one year earlier, for the PLACEBO test (no capacity price jump that year)
    extra_chg_pl = chg24 - (chg22 + chg23) / 2,
    hdd_extra_pl = hdd_chg24 - (hdd_chg22 + hdd_chg23) / 2,
    cdd_extra_pl = cdd_chg24 - (cdd_chg22 + cdd_chg23) / 2,
    # Alternative baseline (three previous years) for the robustness table
    extra_chg_3yr = chg25 - (chg22 + chg23 + chg24) / 3,
    hdd_extra_3yr = hdd_chg25 - (hdd_chg22 + hdd_chg23 + hdd_chg24) / 3,
    cdd_extra_3yr = cdd_chg25 - (cdd_chg22 + cdd_chg23 + cdd_chg24) / 3)
d <- as.data.frame(d)
d$group <- factor(d$group, levels = c("Non-PJM", "Partly PJM", "PJM"))
d$col <- c(col_non, col_part, col_pjm)[as.integer(d$group)]

# Checks on the cleaned table (the script stops here if something is off)
model_vars <- c("extra_chg", "chg25", "pjm_share", "dc_growth", "hdd_extra", "cdd_extra", "gas_share")
stopifnot(nrow(d) == 49, !anyDuplicated(d$state), !anyNA(d[, model_vars]))
write.csv(d[, names(d) != "col"], file.path(outdir, "state_table.csv"), row.names = FALSE)

sink(file.path(outdir, "results.txt"), split = TRUE)   # everything below also goes to results.txt
cat("Rows (states):", nrow(d), "  PJM:", sum(d$group == "PJM"), "  Partly PJM:", sum(d$group == "Partly PJM"),
    "  Non-PJM:", sum(d$group == "Non-PJM"), "\n")
cat("Hand check, Maryland: price 2024/25 =", round(d$p2024[d$state == "MD"], 2), "c/kWh, 2025/26 =",
    round(d$p2025[d$state == "MD"], 2), "c/kWh, change =", round(d$chg25[d$state == "MD"], 1), "log points\n")


# #############################################################################
#  PART B: DESCRIPTIVE STATISTICS
# #############################################################################
cat("\n===== B1. Average price change (%) by group and year =====\n")
desc <- aggregate(cbind(chg22, chg23, chg24, chg25, extra_chg) ~ group, data = d, FUN = mean)
desc$n <- as.vector(table(d$group))
print(desc, digits = 3, row.names = FALSE)
cat("Standard deviation of the 2025/26 change by group:\n")
print(round(tapply(d$chg25, d$group, sd), 2))

# Figure 1: each state's price change, by year and group
png(file.path(outdir, "fig1_price_change_by_year.png"), width = 1500, height = 900, res = 160)
par(mar = c(4, 4.5, 3, 1))
yrs <- c("chg23", "chg24", "chg25"); labs <- c("2023/24", "2024/25", "2025/26")
plot(NA, xlim = c(0.5, 3.5), ylim = range(d[, yrs]), xaxt = "n", xlab = "Delivery year (vs the year before)",
     ylab = "% change in residential price", main = "Each state's price change, by year")
axis(1, at = 1:3, labels = labs); abline(h = 0, col = ink)
set.seed(1)
for (i in 1:3) for (gi in 1:3) {
  rows <- as.integer(d$group) == gi
  x <- i + (gi - 2) * 0.25
  points(x + runif(sum(rows), -0.07, 0.07), d[rows, yrs[i]], pch = 19, col = d$col[rows], cex = 0.9)
  segments(x - 0.1, mean(d[rows, yrs[i]]), x + 0.1, mean(d[rows, yrs[i]]), lwd = 3)   # group mean
}
legend("topleft", levels(d$group), col = c(col_non, col_part, col_pjm), pch = 19, bty = "n")
mtext("Each dot is one state; black bars are group means", side = 3, line = 0.2, cex = 0.8, col = ink)
dev.off()

# Figure 2: timing. Monthly price vs the same month a year earlier, averaged over the states in each group
m <- h %>% filter(year >= 2022) %>% arrange(state, year, month) %>%
  group_by(state, month) %>% mutate(yoy = 100 * log(price / lag(price))) %>% ungroup() %>%
  filter(!is.na(yoy)) %>% mutate(date = as.Date(sprintf("%d-%02d-01", year, month)))
timing <- m %>% filter(state %in% d$state[d$group != "Partly PJM"]) %>%
  mutate(group = ifelse(state %in% pjm_core, "PJM", "Non-PJM")) %>%
  group_by(date, group) %>% summarise(yoy = mean(yoy), .groups = "drop") %>%
  pivot_wider(names_from = group, values_from = yoy) %>% as.data.frame()
png(file.path(outdir, "fig2_timing_monthly.png"), width = 1500, height = 850, res = 160)
par(mar = c(4, 4.5, 3, 1))
plot(timing$date, timing$PJM, type = "l", lwd = 2.5, col = col_pjm, ylim = range(timing[, c("PJM", "Non-PJM")]),
     xlab = "Month", ylab = "% change vs same month a year earlier",
     main = "YoY change in residential electricity price, PJM vs non-PJM states\n(before and after the June 2025 rate reset)")
lines(timing$date, timing$`Non-PJM`, lwd = 2.5, col = col_non)
abline(v = as.Date("2025-06-01"), lty = 2, col = ink); abline(h = 0, col = ink)
text(as.Date("2025-06-01"), min(timing[, c("PJM", "Non-PJM")]), "June 2025: new capacity price starts", pos = 2, cex = 0.8, col = ink)
legend("topleft", c("PJM (8 states)", "Non-PJM (35 states)"), col = c(col_pjm, col_non), lwd = 2.5, bty = "n")
dev.off()

cat("\n===== B2. Timing: each PJM state's price vs the same month a year earlier (%) =====\n")
tab <- m %>% filter(state %in% pjm_core, date >= as.Date("2025-03-01"), date <= as.Date("2025-10-01")) %>%
  mutate(mon = format(date, "%b%y"), yoy = round(yoy, 1)) %>% select(state, mon, yoy) %>%
  pivot_wider(names_from = mon, values_from = yoy)
print(as.data.frame(tab), row.names = FALSE)


# #############################################################################
#  PART C: STATISTICAL INFERENCE
# #############################################################################
# Hypotheses (two-sided, fixed in advance), tested in one multiple regression:
#   H1: beta(pjm_share) = 0 vs not 0  -> did PJM states' price growth speed up more than other states'?
#   H2: beta(dc_growth) = 0 vs not 0  -> did states adding more data-center load speed up more?
# Sections C6 (raw 2025/26 gap) and C8 (residential vs commercial) are companion analyses.
# Two hypotheses -> Bonferroni: compare each p-value with 0.05/2 = 0.025 (same as doubling p),
# and report 97.5% confidence intervals alongside the usual 95% ones.

# C1. Two-sample t test: the 8 PJM states vs the 35 non-PJM states ---------------------
cat("\n===== C1. Welch two-sample t tests, PJM (8) vs non-PJM (35) =====\n")
two <- d[d$group != "Partly PJM", ]; two$group <- droplevels(two$group)
cat("(a) 2025/26 price change:\n");               print(t.test(chg25 ~ group, data = two))
cat("(b) extra growth vs the state's own trend:\n"); print(t.test(extra_chg ~ group, data = two))

# C2. Simple linear regressions (Lecture 8A) --------------------------------------------
cat("\n===== C2. Simple linear regressions on the main outcome =====\n")
slr_pjm <- lm(extra_chg ~ pjm_share, data = d)
slr_dc  <- lm(extra_chg ~ dc_growth, data = d)
print(round(summary(slr_pjm)$coefficients, 3)); print(round(summary(slr_dc)$coefficients, 3))

png(file.path(outdir, "fig3_scatterplots.png"), width = 1500, height = 700, res = 150)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
plot(d$pjm_share, d$extra_chg, pch = 19, col = d$col, xlab = "PJM share of the state's residential sales",
     ylab = "Extra price growth in 2025/26 (pts)", main = "H1: PJM share")
abline(slr_pjm); abline(h = 0, lty = 2)
core <- d$group == "PJM"
text(d$pjm_share[core], d$extra_chg[core], d$state[core], pos = ifelse(d$state[core] == "VA", 1, 2), cex = 0.7)
legend("top", levels(d$group), col = c(col_non, col_part, col_pjm), pch = 19, bty = "n", cex = 0.8)
plot(d$dc_growth, d$extra_chg, pch = 19, col = d$col, xlab = "Data-center MW added in 2024 (% of state load)",
     ylab = "Extra price growth in 2025/26 (pts)", main = "H2: data-center growth")
abline(slr_dc); abline(h = 0, lty = 2)
big <- d$dc_growth > 7 | abs(d$extra_chg) > 12
text(d$dc_growth[big], d$extra_chg[big], d$state[big], pos = ifelse(d$dc_growth[big] > 18, 2, 4), cex = 0.7)
dev.off()

# C3. Collinearity check (Lecture 8B) ------------------------------------------------------
cat("\n===== C3. Correlations between predictors =====\n")
predictors <- d[, c("pjm_share", "dc_growth", "hdd_extra", "cdd_extra", "gas_share")]
print(round(cor(predictors), 2))
cat("(Values near +1 or -1 would mean collinearity.)\n")

# C4. The main multiple regression -------------------------------------------------------
cat("\n===== C4. MAIN MODEL: extra growth in 2025/26 =====\n")
main <- lm(extra_chg ~ pjm_share + dc_growth + hdd_extra + cdd_extra + gas_share, data = d)
print(summary(main))                               # coefficients, t tests, R-squared, overall F test
cat("95% confidence intervals:\n");                              print(round(confint(main), 2))
cat("97.5% confidence intervals (Bonferroni, 2 hypotheses):\n"); print(round(confint(main, level = 1 - 0.05 / 2), 2))

# C5. H1 and H2 with Bonferroni -------------------------------------------------------------
cat("\n===== C5. H1 and H2 =====\n")
co <- summary(main)$coefficients; ci <- confint(main)
tests <- data.frame(hypothesis = c("H1: PJM share", "H2: data-center growth"),
                    estimate = co[c("pjm_share", "dc_growth"), "Estimate"],
                    std_error = co[c("pjm_share", "dc_growth"), "Std. Error"],
                    ci95_low = ci[c("pjm_share", "dc_growth"), 1], ci95_high = ci[c("pjm_share", "dc_growth"), 2],
                    p_value = co[c("pjm_share", "dc_growth"), "Pr(>|t|)"])
tests$bonferroni_p <- pmin(tests$p_value * 2, 1)
tests$significant  <- tests$bonferroni_p < 0.05
print(tests, digits = 3, row.names = FALSE)
write.csv(tests, file.path(outdir, "hypothesis_tests.csv"), row.names = FALSE)

# How big would the PJM effect have had to be for this test to call it significant?
se_h1 <- co["pjm_share", "Std. Error"]; df <- main$df.residual
cat(sprintf("\nSmallest PJM effect this test could call significant: %.1f pts at alpha = 0.05, %.1f pts with Bonferroni.\n",
            qt(0.975, df) * se_h1, qt(1 - 0.025 / 2, df) * se_h1))
cat("(= critical t value x standard error. Anything smaller would come out 'not significant' even if real.)\n")

# C6. The raw gap: the same model on the 2025/26 price change itself ---------------------------
cat("\n===== C6. COMPANION MODEL: 2025/26 price change, without subtracting each state's trend =====\n")
raw <- lm(chg25 ~ pjm_share + dc_growth + hdd_chg25 + cdd_chg25 + gas_share, data = d)
print(round(summary(raw)$coefficients, 3))
cat("95% confidence intervals:\n"); print(round(confint(raw)[c("pjm_share", "dc_growth"), ], 2))
cat("This answers a different question from C4: 'how much faster than other states did PJM prices grow\n",
    "in 2025/26?' C4 asks how much of that is NEW relative to each state's previous two years.\n")

# C7. Reduced vs full model F test (Lecture 8B, slides 30-33) -----------------------------------
cat("\n===== C7. Are the three controls needed? Reduced vs full F test =====\n")
reduced <- lm(extra_chg ~ pjm_share + dc_growth, data = d)
SSE_full <- sum(residuals(main)^2); SSE_reduced <- sum(residuals(reduced)^2)
n <- nrow(d); p <- 5; k <- 2
F_stat <- ((SSE_reduced - SSE_full) / (p - k)) / (SSE_full / (n - p - 1))
cat(sprintf("SSE reduced = %.1f, SSE full = %.1f, F = %.3f on (%d, %d) df, p = %.3f\n",
            SSE_reduced, SSE_full, F_stat, p - k, n - p - 1, pf(F_stat, p - k, n - p - 1, lower.tail = FALSE)))
print(anova(reduced, main))                        # same F and p, computed by R
cat("Reduced model coefficients:\n"); print(round(summary(reduced)$coefficients, 3))

# C8. Second outcome: residential vs commercial price change ------------------------------------
# Same model as C6, run on (a) the commercial price change and (b) residential minus commercial.
# A positive PJM coefficient in (b) would mean households' prices rose MORE than commercial prices.
cat("\n===== C8. Residential vs commercial price change, 2025/26 =====\n")
cat("Average % change by group:\n")
print(aggregate(cbind(chg25, com_chg25, res_minus_com_25) ~ group, data = d, FUN = function(x) round(mean(x), 2)), row.names = FALSE)
cat("\nWelch t tests on the residential-minus-commercial gap, PJM (8) vs non-PJM (35):\n")
# 'two' (PJM and non-PJM states only, partly-PJM dropped) was created in Section C1

for (v in c("res_minus_com_23", "res_minus_com_24", "res_minus_com_25")) {
  tt <- t.test(as.formula(paste(v, "~ group")), data = two)
  # t.test reports Non-PJM minus PJM, so flip the sign to get PJM minus Non-PJM
  cat(sprintf("  %s: Non-PJM %.2f, PJM %.2f, PJM minus Non-PJM %+.2f [%.2f, %.2f], p = %.3f\n",
              v, tt$estimate[1], tt$estimate[2], tt$estimate[2] - tt$estimate[1],
              -tt$conf.int[2], -tt$conf.int[1], tt$p.value))
}
cat("\n----- Residential minus commercial gap, 2025/26: simple tests -----\n")
cat("(1) Welch t test, PJM (8) vs non-PJM (35):\n")
print(t.test(res_minus_com_25 ~ group, data = two))

cat("(2) Simple regression on PJM share:\n")
gap_slr_pjm <- lm(res_minus_com_25 ~ pjm_share, data = d)
print(round(summary(gap_slr_pjm)$coefficients, 3))
print(round(confint(gap_slr_pjm), 2))

cat("(3) Simple regression on data-center growth:\n")
gap_slr_dc <- lm(res_minus_com_25 ~ dc_growth, data = d)
print(round(summary(gap_slr_dc)$coefficients, 3))
print(round(confint(gap_slr_dc), 2))
com_model <- lm(com_chg25 ~ pjm_share + dc_growth + hdd_chg25 + cdd_chg25 + gas_share, data = d)
gap_model <- lm(res_minus_com_25 ~ pjm_share + dc_growth + hdd_extra + cdd_extra + gas_share, data = d)
cat("\n(a) Commercial price change:\n");           print(round(summary(com_model)$coefficients, 3))
cat("95% CI:\n"); print(round(confint(com_model)[c("pjm_share", "dc_growth"), ], 2))
cat("\n(b) Residential minus commercial change:\n"); print(round(summary(gap_model)$coefficients, 3))
cat("95% CI:\n"); print(round(confint(gap_model)[c("pjm_share", "dc_growth"), ], 2))
cat("\nSame gap in the two earlier years (PJM coefficient, for comparison):\n")
for (y in 23:24) {
  dcv <- c("dc_growth_23", "dc_growth_24")[y - 22]
  fit <- lm(as.formula(sprintf("res_minus_com_%d ~ pjm_share + %s + hdd_chg%d + cdd_chg%d + gas_share", y, dcv, y, y)), data = d)
  cat(sprintf("  20%d/%d: %+.2f [%.2f, %.2f] p = %.3f\n", y, y + 1, coef(fit)["pjm_share"],
              confint(fit)["pjm_share", 1], confint(fit)["pjm_share", 2], summary(fit)$coefficients["pjm_share", 4]))
}
cat("Standardized residuals outside [-2, 2] in model (b):\n")
gs <- residuals(gap_model) / summary(gap_model)$sigma
print(data.frame(state = d$state, std_resid = round(gs, 2), res = round(d$chg25, 1), com = round(d$com_chg25, 1))[abs(gs) > 2, ], row.names = FALSE)


# #############################################################################
#  PART D: CHECKING ASSUMPTIONS (Lectures 8A and 8B)
# #############################################################################
cat("\n===== D1. Residuals of the main model =====\n")
res   <- residuals(main)
yhat  <- fitted(main)
d_std <- res / summary(main)$sigma                 # standardized residuals (Lecture 8A)
out   <- abs(d_std) > 2
cat("States with standardized residual outside [-2, 2]:\n")
print(data.frame(state = d$state, group = d$group, std_resid = round(d_std, 2), chg22 = round(d$chg22, 1),
                 chg23 = round(d$chg23, 1), chg24 = round(d$chg24, 1), chg25 = round(d$chg25, 1),
                 extra_chg = round(d$extra_chg, 1))[out, ], row.names = FALSE)

png(file.path(outdir, "fig4_assumption_checks.png"), width = 1700, height = 1700, res = 150)
par(mfrow = c(3, 3), mar = c(4.5, 4.5, 3, 1))
lab_out <- function(x, y) if (any(out))      # label flagged states, on the side with more room
  text(x[out], y[out], d$state[out], pos = ifelse(x[out] > mean(range(x)), 2, 4), cex = 0.8)
plot(yhat, res, pch = 19, col = d$col, xlab = "Fitted values", ylab = "Residuals", main = "Residuals vs fitted")
abline(h = 0, lty = 2); lab_out(yhat, res)
qq <- qqnorm(res, pch = 19, col = d$col, main = "Normal probability plot"); qqline(res); lab_out(qq$x, qq$y)
plot(d_std, pch = 19, col = d$col, xlab = "State (alphabetical order)", ylab = "Standardized residual",
     main = "Standardized residuals"); abline(h = c(-2, 2), lty = 2); lab_out(seq_along(d_std), d_std)
for (v in names(predictors)) {                     # residuals vs each predictor
  plot(d[[v]], res, pch = 19, col = d$col, xlab = v, ylab = "Residuals", main = paste("Residuals vs", v))
  abline(h = 0, lty = 2); lab_out(d[[v]], res)
}
boxplot(res ~ d$market, las = 2, xlab = "", ylab = "Residuals", main = "Residuals by regional market", cex.axis = 0.8)
abline(h = 0, lty = 2)                             # independence: do neighbours share the same error?
dev.off()

# D2. A note on outliers (Lecture 8A): they are real data, not recording errors, so they stay in
#     the main model. Here we only show how much the answer depends on them.
cat("\n===== D2. Main model refitted without the flagged states =====\n")
show <- function(label, model, h1 = "pjm_share", h2 = "dc_growth") {
  cf <- summary(model)$coefficients; ci <- confint(model)
  cat(sprintf("%-44s n=%d | H1 %+5.2f [%5.2f, %5.2f] p=%.3f | H2 %+6.3f [%5.2f, %5.2f] p=%.3f\n", label, nobs(model),
              cf[h1, 1], ci[h1, 1], ci[h1, 2], cf[h1, 4], cf[h2, 1], ci[h2, 1], ci[h2, 2], cf[h2, 4]))
}
show("Main model, all 49 states", main)
for (s in d$state[out]) show(paste("  without", s), lm(formula(main), data = d[d$state != s, ]))
if (sum(out) > 1) show("  without all flagged states", lm(formula(main), data = d[!out, ]))


# #############################################################################
#  PART E: ROBUSTNESS
# #############################################################################
# E1. PJM gap in each year separately (same form of model, one regression per year) ------------
cat("\n===== E1. PJM gap by year: % change ~ pjm_share + data-center growth + weather + gas share =====\n")
by_year <- data.frame()
for (y in 23:25) {
  dcv <- c("dc_growth_23", "dc_growth_24", "dc_growth")[y - 22]
  f <- as.formula(sprintf("chg%d ~ pjm_share + %s + hdd_chg%d + cdd_chg%d + gas_share", y, dcv, y, y))
  fit <- lm(f, data = d)
  by_year <- rbind(by_year, data.frame(year = sprintf("20%d/%d", y, y + 1),
                   pjm_gap = coef(fit)["pjm_share"], low = confint(fit)["pjm_share", 1],
                   high = confint(fit)["pjm_share", 2], p = summary(fit)$coefficients["pjm_share", 4]))
}
print(by_year, digits = 3, row.names = FALSE)
png(file.path(outdir, "fig5_pjm_gap_by_year.png"), width = 1300, height = 850, res = 160)
par(mar = c(4, 4.5, 3, 1))
plot(1:3, by_year$pjm_gap, pch = 19, cex = 1.6, col = col_pjm, xlim = c(0.5, 3.5), ylim = range(c(by_year$low, by_year$high, 0)),
     xaxt = "n", xlab = "Delivery year (vs the year before)", ylab = "Percentage points",
     main = "PJM gap: price growth in a fully-PJM state minus a non-PJM state")
axis(1, at = 1:3, labels = by_year$year); abline(h = 0, col = ink)
arrows(1:3, by_year$low, 1:3, by_year$high, angle = 90, code = 3, length = 0.06, lwd = 2, col = col_pjm)
text(1:3, by_year$pjm_gap, sprintf("%+.1f", by_year$pjm_gap), pos = 4, offset = 0.8)
mtext("Points = estimates, bars = 95% confidence intervals. Same controls each year", side = 3, line = 0.2, cex = 0.8, col = ink)
dev.off()

# E2. Placebo: the main model one year earlier, when there was no capacity price jump -----------
cat("\n===== E2. Placebo: main model shifted back one year (2024/25) =====\n")
placebo <- lm(extra_chg_pl ~ pjm_share + dc_growth_24 + hdd_extra_pl + cdd_extra_pl + gas_share, data = d)
print(round(summary(placebo)$coefficients, 3))
cat("If the 2025/26 PJM estimate reflects the capacity price, the PJM coefficient here should be near zero.\n")

# E3. Leave one state out: refit the main model 49 times --------------------------------------
cat("\n===== E3. Leave-one-state-out: H1 estimate when each state is dropped =====\n")
loo <- data.frame(state = d$state, group = d$group, H1 = NA, H1_p = NA, H2 = NA, H2_p = NA)
for (i in 1:nrow(d)) {
  fit <- lm(formula(main), data = d[-i, ])
  loo[i, c("H1", "H1_p")] <- summary(fit)$coefficients["pjm_share", c(1, 4)]
  loo[i, c("H2", "H2_p")] <- summary(fit)$coefficients["dc_growth", c(1, 4)]
}
loo$H1_shift <- loo$H1 - coef(main)["pjm_share"]
cat(sprintf("All 49 states: H1 = %+.2f. Range when one state is dropped: %+.2f to %+.2f\n",
            coef(main)["pjm_share"], min(loo$H1), max(loo$H1)))
cat("The six states that move H1 the most:\n")
print(loo[order(-abs(loo$H1_shift)), ][1:6, c("state", "group", "H1", "H1_p", "H1_shift")], digits = 3, row.names = FALSE)
cat(sprintf("H2 = %+.3f. Range when one state is dropped: %+.3f (without %s) to %+.3f (without %s)\n", coef(main)["dc_growth"],
            min(loo$H2), loo$state[which.min(loo$H2)], max(loo$H2), loo$state[which.max(loo$H2)]))
write.csv(loo, file.path(outdir, "leave_one_out.csv"), row.names = FALSE)

png(file.path(outdir, "fig6_leave_one_out.png"), width = 1500, height = 850, res = 160)
par(mar = c(4, 4.5, 3, 1))
o <- order(loo$H1)
plot(seq_along(o), loo$H1[o], pch = 19, col = d$col[o], ylim = range(c(loo$H1, 0)), xaxt = "n",
     xlab = "State left out (sorted)", ylab = "H1 estimate (pts)", main = "Leave-one-state-out: PJM estimate with each state dropped")
abline(h = coef(main)["pjm_share"], lty = 2, col = col_pjm); abline(h = 0, col = ink)
far <- which(rank(-abs(loo$H1_shift[o])) <= 6)                  # label the six biggest movers
text(far, loo$H1[o][far], loo$state[o][far], pos = ifelse(far > 40, 2, ifelse(far %% 2 == 1, 1, 3)), cex = 0.8)
legend("topleft", c(levels(d$group), "All 49 states"), col = c(col_non, col_part, col_pjm, col_pjm),
       pch = c(19, 19, 19, NA), lty = c(NA, NA, NA, 2), bty = "n", cex = 0.8)
dev.off()

# E4. Judgment calls: does the answer change under other reasonable choices? --------------------
cat("\n===== E4. H1 and H2 under other reasonable choices (95% CIs) =====\n")
show("Main model", main)
show("No controls (PJM share + DC growth only)", reduced)
show("Add starting price, log(p2024)", update(main, . ~ . + start_price))
show("Gas share measured in-state for every state", update(main, . ~ . - gas_share + gas_instate))
show("PJM as yes/no (8 core states)", lm(extra_chg ~ I(group == "PJM") + dc_growth + hdd_extra + cdd_extra + gas_share, data = d),
     h1 = 'I(group == "PJM")TRUE')
show("Drop the 6 partly-PJM states", lm(formula(main), data = d[d$group != "Partly PJM", ]))
show("Baseline = previous THREE years", lm(extra_chg_3yr ~ pjm_share + dc_growth + hdd_extra_3yr + cdd_extra_3yr + gas_share, data = d))
show("EPRI low estimate for 2024", update(main, . ~ . - dc_growth + dc_growth_low), h2 = "dc_growth_low")
show("EPRI high estimate for 2024", update(main, . ~ . - dc_growth + dc_growth_high), h2 = "dc_growth_high")
show("Without Oregon (largest DC growth)", lm(formula(main), data = d[d$state != "OR", ]))
show("Raw 2025/26 change (model C6)", raw)

sink()
cat("\nDone. Results and figures in", outdir, "\n")

