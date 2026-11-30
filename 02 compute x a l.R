# ============================================================
# 02_compute_x_A_L.R
# Output (x), technical coefficients (A), adjustment of the
# problematic columns of A, and Leontief inverse (L).
# Run after 01. Peak memory: ~16 GB.
# ============================================================


# ---- 1. Output -------------------------------------------------
x <- x_row                                        # use side (row sums)
stopifnot(all(labels$IO[x <= 0, 1] == "DYE"))     # x = 0 only for DYE (extinct region)
x_inv <- ifelse(x > 0, 1 / x, 0)


# ---- 2. Technical coefficients: a_ij = z_ij / x_j ----------------
A <- sweep(IO, 2, x_inv, "*")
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

# ---- 3. Adjustment of columns summing to >= 1 (provisional) ------
# Same logic as Luca's cell.value.adjustment: the whole column is rescaled
# to the mean of the n.ref largest columns of the same sector (in other
# countries) that are below colsum.max.
colsum.max <- 1
n.ref      <- 10

colsum   <- colSums(A)
to_adj   <- which(colsum >= colsum.max)
adj_log  <- data.frame(ctr    = labels$IO[to_adj, 1],
                       sector = labels$IO[to_adj, 3],
                       group  = group_IO[to_adj],
                       before = colsum[to_adj],
                       after  = NA)

for (k in seq_along(to_adj)) {
  j      <- to_adj[k]
  ref    <- colsum[labels$IO[, 3] == labels$IO[j, 3] & colsum < colsum.max]
  target <- mean(head(sort(ref, decreasing = TRUE), n.ref))
  A[, j] <- A[, j] * target / colsum[j]
  adj_log$after[k] <- target
}

stopifnot(max(colSums(A)) < 1)
table(adj_log$group)                                    # 18/11: 238 columns
adj_log[adj_log$group %in% c("Mercosur", "EU"), ]


# ---- 4. Leontief inverse: L = (I - A)^-1 -------------------------
L <- -A
diag(L) <- diag(L) + 1
L <- solve(L)

#I <- diag(ncol(A))
#L <- solve(I-A) #suggestion Luca
gc()

stopifnot(min(L) > -1e-8, min(diag(L)) > 1 - 1e-8)

# Does L reproduce output from final demand? Exact except for sectors
# linked to the adjusted columns; this shows how large the deviation is.
x_L <- as.vector(L %*% rowSums(FD))
quantile(abs(x_L - x) / pmax(x, 1), c(0.5, 0.9, 0.99))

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
  saveRDS(adj_log, paste0(out.path, "adj_log_2019.rds"))
  saveRDS(A,       paste0(out.path, "A_adj_2019.rds"))
  saveRDS(L,       paste0(out.path, "L_2019.rds"))
  saveRDS(exp_dest, paste0(out.path, "exp_dest_2019.rds"))   # from script 01
  saveRDS(x_col,    paste0(out.path, "x_col_2019.rds"))      # input side, for robustness
}