# 04: LMDI decomposition of the 2005-2018 change in CO2 by state
# CO2 = POP x (Y/POP) x (CO2/Y); additive log-mean Divisia; end points only.
source("code/00_utils.R"); ensure_dirs()
D <- read.csv("data/processed/ekc_panel.csv", stringsAsFactors = FALSE)
D$Y <- D$inc * D$pop                                   # total real income

lmdi <- function(cvar) {
  a <- D %>% filter(year == 2005) %>% arrange(state)
  b <- D %>% filter(year == 2018) %>% arrange(state)
  C0 <- a[[cvar]]; CT <- b[[cvar]]
  L <- (CT - C0) / (log(CT) - log(C0))                 # logarithmic-mean weight
  data.frame(state = a$state,
             C2005 = C0 / 1e6, C2018 = CT / 1e6, change = (CT - C0) / 1e6,   # million tonnes
             population        = L * log(b$pop / a$pop) / 1e6,
             income_per_person = L * log(b$inc / a$inc) / 1e6,
             intensity         = L * log((CT / b$Y) / (C0 / a$Y)) / 1e6)     # CO2 per rupee of income
}
inc05 <- D %>% filter(year == 2005) %>% select(state, inc)
low_states <- inc05$state[inc05$inc <= median(inc05$inc)]

for (v in c("co2", "co2x")) {
  res <- lmdi(v)
  stopifnot(max(abs(res$population + res$income_per_person + res$intensity - res$change)) < 1e-6)
  res$group <- ifelse(res$state %in% low_states, "low-income half", "high-income half")
  cat("\n== Table 6: LMDI,", ifelse(v == "co2", "all energy CO2", "excluding public electricity"),
      "(million tonnes, 2005 to 2018) ==\n")
  print(as.data.frame(res %>% summarise(across(c(C2005, C2018, change, population, income_per_person, intensity),
                                               ~ round(sum(.x), 1)))), row.names = FALSE)
  print(as.data.frame(res %>% group_by(group) %>%
          summarise(across(c(change, population, income_per_person, intensity), ~ round(sum(.x), 1)),
                    .groups = "drop")), row.names = FALSE)
  cat("States where CO2 per rupee of income fell:", sum(res$intensity < 0), "of", nrow(res), "\n")
  if (v == "co2")
    print(as.data.frame(res %>% arrange(change) %>% mutate(across(where(is.numeric), ~ round(.x, 1)))), row.names = FALSE)
  write.csv(res, paste0("output/tables/lmdi_by_state_", v, ".csv"), row.names = FALSE)
}
