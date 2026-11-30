# ============================================================
# 02_compute_x_A_L.R
# Output (x), technical coefficients (A) and Leontief inverse (L),
# with GLORIA's data as published: x is GLORIA's output vector, A = IO / x,
# no adjustment of A (plan, section 2). Luca's suggestions are kept as
# comments for reference; they are used only if L shows problems, and
# only after talking to him (plan, section 9, item 1).
# Run after 01. Peak memory: ~16 GB.
# ============================================================


# ---- 1. Output -------------------------------------------------
x <- X                                            # GLORIA's output (= row sums, rounded)
stopifnot(all(labels$IO[x <= 0, 1] == "DYE"))     # x = 0 only for DYE (extinct region)
x_inv <- ifelse(x > 0, 1 / x, 0)


# ---- 2. Technical coefficients: a_ij = z_ij / x_j ----------------
A <- sweep(IO, 2, x_inv, "*")
io_colsum <- colSums(IO)                          # kept for block 6 (a vector, small)
rm(IO); gc()
stopifnot(min(A) >= 0)

#A <- ifelse(A>=1,0.99,A) #suggestion for maxing A..see if necessary


#####SUGGESTION LUCA FOR DOMESTIC DUMMY --> setting intra-country relations to 0
# ID <- matrix(rep(1,(length(industries)*164)^2),ncol=(length(industries)*164))
# for (i in 1:164) {
#   ID[((i-1)*length(industries)+1):(i*length(industries)),((i-1)*length(industries)+1):(length(industries))] <- 0
# }
# 
# # Domestic dummy for FD
# ID2 <- matrix(rep(0,(120*164*164*6)),ncol=(6*164))
# for (i in 1:164) {
#   ID2[((i-1)*120+1):(i*120),((i-1)*6+1):(i*6)] <- 1
# }


#A further limitation concerns the use of the 2019 table as our structural benchmark, which predates
#the reconfiguration of fossil trade flows that followed the 2022 energy crisis. Although the GLORIA
#release we employ extends beyond that year, the more recent tables are either extrapolated or remain
#distorted due to the effects of the COVID crisis. It is for these reasons that we choose to use 2019 as
#the year with the most reliable data. Consistently with this benchmark, the regional shocks are rationed
#using 2019 production shares.
#
#Tausch, L., Hadji-Lazaro, P., Modica Scala, A., & Santos Carneiro, G. (forthcoming). From transition risks to ecological-economic planning : Heterogeneous capital stranding cascades. Ecological Economics [Under Review].


#suggestion luca for grouping exports into different resource-technolgy intensive goods
# exportvector1 <- c(rep("Land-intensive",times=23), rep("Energy-intensive", times=4), rep("Material-intensive", times=13),rep("Land-intensive", times=16),rep("Labor-intensive", times=3),
#                    rep("Land-intensive", times=2),rep("Energy-intensive", times=2),rep("Capital-intensive", times=5), rep("Technology-intensive", times=1),rep("Capital-intensive", times=3),
#                    rep("Material-intensive", times=12), "Labor-intensive", "Technology-intensive",rep("Capital-intensive",3),rep("Technology-intensive",2), "Labor-intensive", rep("Services",4),
#                    rep("Material-intensive",3),rep("Services",times=10),rep("Technology-intensive",2), rep("Services",2), rep("Technology-intensive",1), rep("Services",6))
# exportvector <- c(rep("Agriculture",times=23), rep("Fossil Fuel extraction", times=4), rep("Mining & Minerals", times=13),
#                   rep("Processed Food", times=16),rep("Manufacturing n.e.c", times=5),rep("Refined Fossil Fuels", times=2),rep("Chemicals", times=9),
#                   rep("Basic Metals", times=12),"Manufacturing n.e.c", rep("Machinery & Equipment",times=6),"Manufacturing n.e.c",
#                   rep("Utilities",times=7),"Trade",rep("Services",times=20))

# ---- 3. Columns of A that sum to 1 or more (no adjustment) ---------
# Just a description: these columns imply zero or negative value added.
# They are NOT changed. If L shows problems in block 4, see plan 9, item 1.
colsum <- colSums(A)
high   <- data.frame(ctr = labels$IO[, 1], sector = labels$IO[, 3], group = group_IO,
                     colsum = colsum, output = x)[colsum >= 1, ]
table(high$group)                                       # old version: 238 columns
high[high$group %in% c("Mercosur", "EU"), ]
summary(high$output / 1e3)                              # million US$: mostly tiny sectors?


# ---- 4. Leontief inverse: L = (I - A)^-1 -------------------------
L <- -A
diag(L) <- diag(L) + 1
L <- solve(L)

#I <- diag(ncol(A))
#L <- solve(I-A) #suggestion Luca
gc()

# Does L without adjustment behave? Look at these BEFORE the check below.
# If any fails: stop here and bring the output (plan 9, item 1).
c(min_L = min(L), n_negative = sum(L < -1e-8), min_diag = min(diag(L)), max_L = max(L))

# Does L reproduce output from final demand? Without adjustment it should
# be exact up to the rounding of GLORIA's x (around 1e-5).
x_L <- as.vector(L %*% rowSums(FD))
quantile(abs(x_L - x) / pmax(x, 1), c(0.5, 0.9, 0.99, 1))

stopifnot(min(L) > -1e-8, min(diag(L)) > 1 - 1e-8)

#VA <- ifelse(VA<0,0,VA) #VA has negative values, so if you face issues it can be because of this, try without but then turn this on if face issues
#xin <- sapply(1:ncol(IO), function(i) {
#  max(IOsum[i] + VA[[i]], IOsum[i]/0.9)
#}) # suggestion Luca for calculating output via VA and IO 

# ---- 5. Save results (optional) --------------------------------
# Saved in the persistent folder of the RStudio service (~/work), OUTSIDE the
# Git repository (~/work/MIP) and not in the shared bucket. A and L take
# ~1–3 GB each on disk; check free space with system("df -h ~/work") first.
save_results <- TRUE
out.path     <- "~/work/results/"

if (save_results) {
  dir.create(out.path, recursive = TRUE, showWarnings = FALSE)
  saveRDS(x,       paste0(out.path, "x_2019.rds"))
  saveRDS(A,       paste0(out.path, "A_2019.rds"))     # IO / x, not adjusted
  # (the old files A_adj_2019.rds and adj_log_2019.rds can be deleted)
  saveRDS(L,       paste0(out.path, "L_2019.rds"))
  saveRDS(exp_dest, paste0(out.path, "exp_dest_2019.rds"))   # from script 01
  saveRDS(x_col,    paste0(out.path, "x_col_2019.rds"))      # input side, for robustness
}


# ---- 6. Optional: compare with the A in the bucket ---------------
# Only a check, nothing is changed. Run once (30/11): in each column the
# bucket A is IO divided by a constant, and that constant is
# max(uses-side output, inputs-side output) in 99.96% of the columns that
# differ (exceptions: tiny sectors in LUX and PRT). Plan 9, item 1.
# Needs memory: L is removed here and reloaded from block 5's file.
compare_bucket_A <- FALSE
if (compare_bucket_A) {
  rm(L); gc()                                         # L is saved; reloaded at the end
  A_b <- as.matrix(read_s3(paste0(io.path, "A_2019.rds")))
  stopifnot(dim(A_b) == dim(A))
  col_diff <- numeric(ncol(A))                        # in chunks: no full difference matrix
  for (s in seq(1, ncol(A), by = 2000)) {
    j <- s:min(s + 1999, ncol(A))
    col_diff[j] <- colSums(abs(A_b[, j] - A[, j]))
  }
  colsum_b <- colSums(A_b)
  differs  <- which(col_diff > 1e-6 * pmax(colsum, 1e-9))
  print(length(differs)); print(table(group_IO[differs]))
  # if bucket A = IO / x_b, then x_b = colSums(IO) / colSums(A_b)
  x_b   <- io_colsum[differs] / colsum_b[differs]
  x_max <- pmax(x_row, x_col)[differs]
  print(c(share_x     = mean(abs(x_b / x[differs]     - 1) < 1e-4),
          share_x_col = mean(abs(x_b / x_col[differs] - 1) < 1e-4),
          share_max   = mean(abs(x_b / x_max          - 1) < 1e-4)))
  # constant factor within each column? (range of the ratio, first 50 columns)
  print(summary(sapply(head(differs, 50), function(j) {
    k <- A[, j] > 0; r <- A_b[k, j] / A[k, j]; max(r) - min(r) })))
  rm(A_b, col_diff); gc()
  L <- readRDS(paste0(out.path, "L_2019.rds"))
}