# 02: Baseline models, robustness checks, plot
# Input : data/processed/ekc_panel.csv   Output: output/tables/*.csv, output/figures/ekc_plot.png
source("code/00_utils.R"); ensure_dirs()
D <- read.csv("data/processed/ekc_panel.csv", stringsAsFactors = FALSE)

run_model <- function(dep, year_fe, d = D) {
  f <- if (year_fe) paste(dep, "~ ly + ly2 + factor(state) + factor(year)")
       else         paste(dep, "~ ly + ly2 + factor(state)")
  lm(as.formula(f), data = d)
}

# one row per model: coefficients, clustered s.e., p-values, turning point
model_row <- function(label, m, d) {
  r <- cluster_tab(m, d$state, c("ly", "ly2"))
  b1 <- r["ly", "coef"]; b2 <- r["ly2", "coef"]
  tp <- if (b2 < 0) exp(-b1 / (2 * b2)) else NA_real_   # only defined if the curve is concave
  data.frame(model = label,
             b1 = b1, se_b1 = r["ly", "se"], p_b1 = r["ly", "p"],
             b2 = b2, se_b2 = r["ly2", "se"], p_b2 = r["ly2", "p"],
             turning_point = tp, max_income = max(d$inc),
             inside_data = !is.na(tp) && tp >= min(d$inc) && tp <= max(d$inc))
}

# ---- Table 1: baseline ---------------------------------------------------
models <- list("All energy, state FE"      = run_model("lpc",  FALSE),
               "All energy, +year FE"      = run_model("lpc",  TRUE),
               "No power plants, state FE" = run_model("lpcx", FALSE),
               "No power plants, +year FE" = run_model("lpcx", TRUE))
tab1 <- do.call(rbind, lapply(names(models), function(n) model_row(n, models[[n]], D)))
cat("\n== Table 1: baseline ==\n"); print(tab1, digits = 4, row.names = FALSE)
write.csv(tab1, "output/tables/table1_baseline.csv", row.names = FALSE)

# ---- Linear elasticity and elasticity at income levels ---------------------
lin1 <- lm(lpc ~ ly + factor(state), D)
lin2 <- lm(lpc ~ ly + factor(state) + factor(year), D)
cat("\n== Linear elasticity, state FE ==\n");        print(round(cluster_tab(lin1, D$state, "ly"), 4))
cat("\n== Linear elasticity, state + year FE ==\n"); print(round(cluster_tab(lin2, D$state, "ly"), 4))
b <- coef(models[[1]])
inc_levels <- c(20000, 50000, 100000, 300000)
el <- data.frame(income = inc_levels,
                 elasticity = round(unname(b["ly"]) + 2 * unname(b["ly2"]) * log(inc_levels), 3))
cat("\n== Elasticity at income levels (model 1) ==\n"); print(el)
write.csv(el, "output/tables/elasticity_by_income.csv", row.names = FALSE)

# ---- Table 2: different samples, lag, cubic ----------------------------------
uts   <- c("Andaman and Nicobar Island", "Chandigarh", "Puducherry", "Delhi")
small <- c(uts, "Goa", "Sikkim", "Mizoram", "Nagaland", "Manipur",
           "Arunachal Pradesh", "Meghalaya", "Tripura")
sub_rows <- list()
for (lab in c("All states", "Drop UTs and Delhi", "Drop UTs, Delhi, small/NE")) {
  d <- switch(lab, "All states" = D,
              "Drop UTs and Delhi" = filter(D, !state %in% uts),
              filter(D, !state %in% small))
  for (fe in c(FALSE, TRUE)) {
    r <- model_row(paste(lab, "| year FE =", fe), run_model("lpc", fe, d), d)
    r$states <- n_distinct(d$state); sub_rows[[length(sub_rows) + 1]] <- r
  }
}
tab2 <- do.call(rbind, sub_rows)
cat("\n== Table 2: different samples ==\n"); print(tab2[, c("model", "states", "b2", "p_b2")], digits = 3, row.names = FALSE)
write.csv(tab2, "output/tables/table2_samples.csv", row.names = FALSE)

Dl <- D %>% arrange(state, year) %>% group_by(state) %>%
  mutate(ly_l = lag(ly)) %>% ungroup() %>% filter(!is.na(ly_l)) %>% mutate(ly2_l = ly_l^2)
m_lag <- lm(lpc ~ ly_l + ly2_l + factor(state), Dl)
cat("\n== Lagged income ==\n"); print(round(cluster_tab(m_lag, Dl$state, c("ly_l", "ly2_l")), 4))

D$lyc <- D$ly - mean(D$ly)                                  # centred income for the cubic
m_cub <- lm(lpc ~ lyc + I(lyc^2) + I(lyc^3) + factor(state), D)
cat("\n== Cubic (income centred) ==\n"); print(round(cluster_tab(m_cub, D$state, c("lyc", "I(lyc^2)", "I(lyc^3)")), 4))

# ---- Figure 1 ------------------------------------------------------------------
png("output/figures/ekc_plot.png", width = 1000, height = 700, res = 120)
plot(D$ly, D$lpc, pch = 19, col = rgb(0, 0, 0, 0.35),
     xlab = "log income per person (Rs, 2011-12 prices)",
     ylab = "log energy CO2 per person (tonnes)")
cf <- coef(models[[1]]); xs <- seq(min(D$ly), max(D$ly), length.out = 100)
a <- mean(D$lpc) - cf["ly"] * mean(D$ly) - cf["ly2"] * mean(D$ly2)
lines(xs, a + cf["ly"] * xs + cf["ly2"] * xs^2, lwd = 3, col = "red")
dev.off()
