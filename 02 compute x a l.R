# ============================================================
# 02_compute_x_A_L.R
# Technical coefficients A and Leontief inverse L, from GLORIA's data
# as published (no adjustment). Guilhoto (2011), eq. 3.5-3.7, p. 16.
# Run after 01. Peak memory about 16 GB.
# ============================================================

out.path <- "~/work/results/"


# ---- 1. Technical coefficients: a_ij = z_ij / x_j ----------------
stopifnot(all(labels$IO[x <= 0, 1] == "DYE"))   # x = 0 only for DYE (empty region)
x_inv <- ifelse(x > 0, 1 / x, 0)

A <- sweep(IO, 2, x_inv, "*")                   # each column divided by the buyer's output
rm(IO); gc()
stopifnot(min(A) >= 0)

# Columns of A that sum to 1 or more (zero or negative value added).
# Described, not changed.
high <- data.frame(ctr = labels$IO[, 1], sector = labels$IO[, 3], group = group_IO,
                   colsum = colSums(A), output = x)
high <- high[high$colsum >= 1, ]
table(high$group)
high[high$group %in% c("Mercosur", "EU"), ]
summary(high$output / 1e3)                      # million US$


# ---- 2. Leontief inverse: L = (I - A)^-1 -------------------------
L <- -A
diag(L) <- diag(L) + 1                          # I - A, without a separate identity matrix
L <- solve(L)
gc()

c(min_L = min(L), min_diag = min(diag(L)), max_L = max(L))
stopifnot(min(L) > -1e-8, min(diag(L)) > 1 - 1e-8)

# L times final demand must give back x (up to the rounding of GLORIA's x)
x_L <- as.vector(L %*% rowSums(FD))
quantile(abs(x_L - x) / pmax(x, 1), c(0.5, 0.99, 1))


# ---- 3. Save ---------------------------------------------------
# In ~/work/results/, outside the git repository; never in the bucket.
saveRDS(x, paste0(out.path, "x_2019.rds"))
saveRDS(A, paste0(out.path, "A_2019.rds"))
saveRDS(L, paste0(out.path, "L_2019.rds"))