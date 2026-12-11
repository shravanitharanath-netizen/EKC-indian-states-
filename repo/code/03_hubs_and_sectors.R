# 03: Generation hubs vs other states; source-by-source quadratics (exploratory)
# Input : data/processed/ekc_panel.csv, data/processed/sector_emissions.csv
source("code/00_utils.R"); ensure_dirs()
D   <- read.csv("data/processed/ekc_panel.csv", stringsAsFactors = FALSE)
sec <- read.csv("data/processed/sector_emissions.csv", stringsAsFactors = FALSE)

# ---- Table 4: sectors (zero-emission observations dropped, so samples differ) ----
out <- list()
for (s in c("Public Electricity Generation", "Captive Power Plants", "Industries",
            "Transport", "Residential", "Agriculture", "Commercial")) {
  d <- D %>% inner_join(filter(sec, sector == s) %>% select(state, year, sv), by = c("state", "year")) %>%
    filter(sv > 0) %>% mutate(ls = log(sv / pop))
  m <- lm(ls ~ ly + ly2 + factor(state), d)
  r <- cluster_tab(m, d$state, c("ly", "ly2"))
  tp <- exp(-r["ly", "coef"] / (2 * r["ly2", "coef"]))
  out[[s]] <- data.frame(sector = s, n = nrow(d), b2 = round(r["ly2", "coef"], 3),
                         p = round(r["ly2", "p"], 3), turning_point = round(tp),
                         inside_data = r["ly2", "coef"] < 0 && tp >= min(d$inc) && tp <= max(d$inc))
}
tab4 <- do.call(rbind, out)
cat("\n== Table 4: sectors (7 tests; Bonferroni threshold about 0.007) ==\n"); print(tab4, row.names = FALSE)
write.csv(tab4, "output/tables/table4_sectors.csv", row.names = FALSE)

# ---- Hub classification: median split of the 2005 public-electricity share ----
pe05  <- sec %>% filter(sector == "Public Electricity Generation", year == 2005) %>% select(state, pe = sv)
tot05 <- sec %>% filter(year == 2005) %>% group_by(state) %>% summarise(tot = sum(sv), .groups = "drop")
share <- tot05 %>% left_join(pe05, by = "state") %>%
  mutate(share = ifelse(is.na(pe), 0, pe) / tot) %>% filter(state %in% D$state) %>% select(state, share)
cut_val <- median(share$share)
hubs <- share %>% mutate(hub = as.integer(share >= cut_val))
cat("\nMedian 2005 electricity share:", round(cut_val, 3), " Hub states:", sum(hubs$hub), "of", nrow(hubs), "\n")
print(as.data.frame(arrange(hubs, desc(share))), row.names = FALSE)
write.csv(arrange(hubs, desc(share)), "output/tables/hub_classification.csv", row.names = FALSE)

D2 <- D %>% left_join(select(hubs, state, hub), by = "state") %>%
  mutate(hub_ly = hub * ly, hub_ly2 = hub * ly2)

cat("\n== Table 5a: do hubs and non-hubs differ? (interaction test) ==\n")
for (fe in c(FALSE, TRUE)) {
  f <- if (fe) lpc ~ ly + ly2 + hub_ly + hub_ly2 + factor(state) + factor(year)
       else    lpc ~ ly + ly2 + hub_ly + hub_ly2 + factor(state)
  m  <- lm(f, D2)
  tb <- cluster_tab(m, D2$state, c("hub_ly", "hub_ly2"))
  jt <- joint_test(m, D2$state, c("hub_ly", "hub_ly2"))
  cat(sprintf("yearFE=%-5s hub_ly=%6.3f (p=%.2f)  hub_ly2=%6.3f (p=%.2f)  joint test p=%.3f\n",
              fe, tb["hub_ly", "coef"], tb["hub_ly", "p"], tb["hub_ly2", "coef"], tb["hub_ly2", "p"], jt["p"]))
}

cat("\n== Table 5b: separate quadratics ==\n")
split_run <- function(d, label) {
  for (fe in c(FALSE, TRUE)) {
    f <- if (fe) lpc ~ ly + ly2 + factor(state) + factor(year) else lpc ~ ly + ly2 + factor(state)
    m <- lm(f, d); r <- cluster_tab(m, d$state, c("ly", "ly2"))
    tp <- exp(-r["ly", "coef"] / (2 * r["ly2", "coef"]))
    inside <- r["ly2", "coef"] < 0 && tp >= min(d$inc) && tp <= max(d$inc)
    cat(sprintf("%-9s yearFE=%-5s states=%2d  ly2=%7.3f (p=%.3f)  turning point=%.0f  inside data=%s  (max income %.0f)\n",
                label, fe, n_distinct(d$state), r["ly2", "coef"], r["ly2", "p"], tp, inside, max(d$inc)))
  }
}
split_run(filter(D2, hub == 1), "Hubs")
split_run(filter(D2, hub == 0), "Non-hubs")
