# Helper functions shared by all scripts. Run scripts from the repository root.
suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(stringr)
})

ensure_dirs <- function() {
  for (d in c("data/processed", "output/tables", "output/figures"))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

find_file <- function(dir, pattern) {
  x <- list.files(dir, pattern = pattern, full.names = TRUE, ignore.case = TRUE)
  if (length(x) == 0)
    stop("No file matching ", pattern, " in ", dir, ". See data/README.md.")
  x[1]
}

# fiscal-year label: 2005 -> "2005-06"
fy_label <- function(y) sprintf("%d-%02d", y, (y + 1) %% 100)

# Variance matrix clustered by state (CR1 small-sample correction)
cluster_vcov <- function(m, cluster) {
  X <- model.matrix(m); u <- resid(m)
  N <- nrow(X); K <- m$rank; G <- length(unique(cluster))
  bread <- solve(crossprod(X))
  meat <- Reduce(`+`, lapply(split(seq_len(N), cluster), function(i) {
    s <- crossprod(X[i, , drop = FALSE], u[i]); s %*% t(s)
  }))
  V <- (G / (G - 1)) * ((N - 1) / (N - K)) * bread %*% meat %*% t(bread)
  list(b = coef(m), V = V, G = G)
}

# Coefficient, clustered s.e. and p-value (t with G-1 df) for chosen terms
cluster_tab <- function(m, cluster, terms) {
  cv <- cluster_vcov(m, cluster)
  b <- cv$b; se <- sqrt(diag(cv$V))
  p <- 2 * pt(abs(b / se), df = cv$G - 1, lower.tail = FALSE)
  data.frame(coef = b, se = se, p = p)[terms, , drop = FALSE]
}

# Joint F test that several coefficients are zero (cluster-robust)
joint_test <- function(m, cluster, terms) {
  cv <- cluster_vcov(m, cluster)
  b <- cv$b[terms]; V <- cv$V[terms, terms]
  Fstat <- as.numeric(t(b) %*% solve(V) %*% b) / length(terms)
  c(F = Fstat, p = pf(Fstat, length(terms), cv$G - 1, lower.tail = FALSE))
}
