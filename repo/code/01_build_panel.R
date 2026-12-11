# 01: Build the state panel (energy CO2 + income + derived population)
# Input : data/raw/  (3 files; see data/README.md)
# Output: data/processed/ekc_panel.csv, data/processed/sector_emissions.csv
source("code/00_utils.R"); ensure_dirs()

raw <- "data/raw"
f_ghgpi <- find_file(raw, "^GHGPI-Consolidated.*\\.xlsx$")
f_pc    <- find_file(raw, "^10T_.*\\.xlsx$")   # RBI: NSDP per person, constant prices
f_nsdp  <- find_file(raw, "^6T_.*\\.xlsx$")    # RBI: NSDP, constant prices
cat("Using:\n", f_ghgpi, "\n", f_pc, "\n", f_nsdp, "\n")

# ---- RBI tables -> long format ------------------------------------------
# readxl drops empty leading columns, so the label column is searched for.
read_rbi <- function(path) {
  out <- list()
  for (s in excel_sheets(path)) {
    d <- suppressMessages(read_excel(path, sheet = s, col_names = FALSE, col_types = "text"))
    lab_col <- NA; hdr <- NA
    for (j in seq_len(ncol(d))) {
      txt <- ifelse(is.na(d[[j]]), "", trimws(d[[j]]))
      hit <- which(grepl("State / Union", txt) | txt == "Year")
      if (length(hit) > 0) { lab_col <- j; hdr <- hit[1]; break }
    }
    if (is.na(hdr)) next
    lab <- trimws(d[[lab_col]])
    vcols <- (lab_col + 1):ncol(d)
    states <- trimws(unlist(d[hdr, vcols]))
    base <- NA_character_
    for (i in (hdr + 1):nrow(d)) {
      l <- lab[i]
      if (is.na(l)) next
      if (grepl("Base", l)) {
        base <- str_match(l, "Base\\s*(?:Year)?\\s*:\\s*([0-9-]+)")[, 2]
        next
      }
      if (grepl("^\\d{4}-\\d{2}$", l)) {
        vals <- suppressWarnings(as.numeric(unlist(d[i, vcols])))
        out[[length(out) + 1]] <- tibble(state = states, base = base, fy = l, val = vals)
      }
    }
  }
  bind_rows(out) %>% filter(!is.na(state), state != "")
}
pc <- read_rbi(f_pc); ns <- read_rbi(f_nsdp)
fix_names <- function(x) {
  x <- str_replace_all(x, "Andaman & Nicobar Islands", "Andaman and Nicobar Island")
  str_replace_all(x, "Jammu & Kashmir", "Jammu and Kashmir")
}
pc$state <- fix_names(pc$state); ns$state <- fix_names(ns$state)

# ---- GHG Platform India: energy CO2 -------------------------------------
g <- read_excel(f_ghgpi, sheet = "Sheet1", guess_max = 40000)
yrs <- as.character(2005:2018)
co2 <- g %>% filter(Gas == "CO2 (t)")

sum_by_state <- function(df, name) {
  df %>% group_by(State) %>%
    summarise(across(all_of(yrs), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
    pivot_longer(all_of(yrs), names_to = "year", values_to = name) %>%
    mutate(year = as.integer(year)) %>% rename(state = State)
}
co2_all <- sum_by_state(co2, "co2")                                    # all energy CO2 (t)
co2_ex  <- sum_by_state(filter(co2, `Level 3` != "Public Electricity Generation"), "co2x")

# sector-level emissions (used for sector regressions and hub classification)
sec <- co2 %>% group_by(State, `Level 3`) %>%
  summarise(across(all_of(yrs), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  pivot_longer(all_of(yrs), names_to = "year", values_to = "sv") %>%
  mutate(year = as.integer(year)) %>% rename(state = State, sector = `Level 3`)
write.csv(sec, "data/processed/sector_emissions.csv", row.names = FALSE)

# ---- Link the two RBI income bases (2004-05 and 2011-12) at 2011-12 ------
get <- function(d, b) d %>% filter(base == b) %>% select(state, fy, val)
pc_old <- get(pc, "2004-05"); pc_new <- get(pc, "2011-12")
ns_old <- get(ns, "2004-05"); ns_new <- get(ns, "2011-12")
link <- inner_join(
  filter(pc_old, fy == "2011-12") %>% rename(old = val) %>% select(state, old),
  filter(pc_new, fy == "2011-12") %>% rename(new = val) %>% select(state, new),
  by = "state") %>% mutate(f = new / old) %>% select(state, f)

panel <- expand_grid(state = unique(link$state), year = 2005:2018) %>%
  mutate(fy = fy_label(year)) %>%
  left_join(link, by = "state") %>%
  left_join(rename(pc_old, pc_o = val), by = c("state", "fy")) %>%
  left_join(rename(pc_new, pc_n = val), by = c("state", "fy")) %>%
  left_join(rename(ns_old, ns_o = val), by = c("state", "fy")) %>%
  left_join(rename(ns_new, ns_n = val), by = c("state", "fy")) %>%
  mutate(inc = if_else(year <= 2010, pc_o * f, pc_n),                       # Rs per person, 2011-12 prices
         pop = if_else(year <= 2010, ns_o * 1e7 / pc_o, ns_n * 1e7 / pc_n)) %>% # people = NSDP / NSDP per person
  select(state, year, inc, pop)

# ---- Merge; drop AP, Telangana, Offshore (source mismatch) --------------
D <- panel %>%
  inner_join(co2_all, by = c("state", "year")) %>%
  inner_join(co2_ex,  by = c("state", "year")) %>%
  filter(!state %in% c("Andhra Pradesh", "Telangana", "Offshore", "All-India per capita NNI")) %>%
  filter(!is.na(inc), !is.na(pop), co2 > 0, co2x > 0) %>%
  mutate(lpc = log(co2 / pop), lpcx = log(co2x / pop), ly = log(inc), ly2 = ly^2)

cat("States:", n_distinct(D$state), " Rows:", nrow(D), "\n")
cat("Income range (Rs, 2011-12 prices):", round(min(D$inc)), "to", round(max(D$inc)), "\n")
stopifnot(n_distinct(D$state) == 31, nrow(D) == 434)   # expected panel size
print(D %>% filter(year == 2011, state %in% c("Uttar Pradesh", "Kerala", "Bihar")) %>%
        select(state, pop))                            # compare with Census 2011
write.csv(D, "data/processed/ekc_panel.csv", row.names = FALSE)
