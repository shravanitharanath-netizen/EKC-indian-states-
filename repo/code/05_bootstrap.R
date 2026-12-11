# 05: State-cluster bootstrap for the quadratic and the turning point
# Resamples whole states with replacement (B = 1000, seed 123).
source("code/00_utils.R"); ensure_dirs()
D <- read.csv("data/processed/ekc_panel.csv", stringsAsFactors = FALSE)

set.seed(123)
B <- 1000
states_all <- unique(D$state)
G <- length(states_all)
lo <- min(D$inc); hi <- max(D$inc)
D_split <- split(D, D$state)

boot_once <- function(year_fe) {
  pick <- sample(states_all, G, replace = TRUE)
  d <- bind_rows(lapply(seq_along(pick), function(k) {
    x <- D_split[[pick[k]]]; x$id <- k; x               # duplicated states get distinct ids
  }))
  f <- if (year_fe) lpc ~ ly + ly2 + factor(id) + factor(year) else lpc ~ ly + ly2 + factor(id)
  cf <- coef(lm(f, d))
  c(b1 = unname(cf["ly"]), b2 = unname(cf["ly2"]))
}

run_boot <- function(year_fe, label) {
  R <- as.data.frame(t(replicate(B, boot_once(year_fe))))
  R$tp    <- ifelse(R$b2 < 0, exp(-R$b1 / (2 * R$b2)), NA)
  R$el50  <- R$b1 + 2 * R$b2 * log(50000)
  R$el300 <- R$b1 + 2 * R$b2 * log(300000)
  place <- ifelse(R$b2 >= 0, "no turning point (squared term >= 0)",
           ifelse(R$tp > hi, "turning point above the data range",
           ifelse(R$tp < lo, "turning point below the data range",
                             "turning point inside the data range")))
  q <- function(x) round(quantile(x, c(0.025, 0.975)), 3)
  cat("\n=====", label, "=====\n")
  cat("Share of draws with squared term below zero:", round(mean(R$b2 < 0), 3), "\n")
  print(round(prop.table(table(place)), 3))
  cat("95% interval, squared term:               ", q(R$b2), "\n")
  cat("95% interval, elasticity at Rs 50,000:    ", q(R$el50), "\n")
  cat("95% interval, elasticity at Rs 3,00,000:  ", q(R$el300), "\n")
  cat("Share of draws with elasticity at Rs 3,00,000 below zero:", round(mean(R$el300 < 0), 3), "\n")
  invisible(R)
}

bs1 <- run_boot(FALSE, "Bootstrap: all energy, state FE")
bs2 <- run_boot(TRUE,  "Bootstrap: all energy, state + year FE")
