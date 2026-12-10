# ============================================================
# 01_load_data.R
# EEMRIO EU-Mercosur, GLORIA v059, 2019
# Reads the tables, checks them, defines the country groups and
# computes gross exports by destination.
# Money: thousand current US$, basic prices.
# ============================================================

library(aws.s3)
library(data.table)
library(readxl)
# Credentials for the bucket come from the SSP Cloud RStudio service.

bucket      <- "projet-esteem"
io.path     <- "Gloria/matrices/059/global/2019/"
labels.path <- "Gloria/matrices/059/labels/"
out.path    <- "~/work/results/"


# ---- 1. Read ---------------------------------------------------
# The files in the 059 folder end in ".rds" but are CSV, so fread.
read_s3 <- function(file) {
  s3read_using(FUN = fread, encoding = "UTF-8", object = file,
               bucket = bucket, opts = list("region" = ""))
}

IO <- as.matrix(read_s3(paste0(io.path, "IO_2019.rds")))   # intermediate use
FD <- as.matrix(read_s3(paste0(io.path, "FD_2019.rds")))   # final demand
VA <- as.matrix(read_s3(paste0(io.path, "VA_2019.rds")))   # value added
QT <- as.matrix(read_s3(paste0(io.path, "QT_2019.rds")))   # satellite accounts
x  <- as.vector(as.matrix(read_s3(paste0(io.path, "x_2019.rds"))))   # total output

labels <- list()
for (l in c("IO", "FD", "VA", "QT")) {
  labels[[l]] <- as.data.frame(read_s3(paste0(labels.path, "label_", l, ".rds")))
}
regions <- s3read_using(FUN = read_excel, sheet = "Regions",
                        object = paste0(labels.path, "GLORIA_ReadMe_059a.xlsx"),
                        bucket = bucket, opts = list("region" = ""))

sectors <- unique(labels$IO[, 3])   # 120
all.ctr <- unique(labels$IO[, 1])   # 164, in matrix order
n <- length(all.ctr) * length(sectors)


# ---- 2. Checks -------------------------------------------------
stopifnot(identical(all.ctr, regions$Region_acronyms),
          length(sectors) == 120, length(all.ctr) == 164,
          dim(IO) == c(n, n), dim(FD) == c(n, 164 * 6), dim(VA) == c(6, n),
          dim(QT) == c(nrow(labels$QT), n), length(x) == n)

# Output from the uses side (rows) and from the inputs side (columns)
x_row <- rowSums(IO) + rowSums(FD)
x_col <- colSums(IO) + colSums(VA)

# GLORIA's x is the uses side (differences are rounding only)
stopifnot(quantile(abs(x_row - x) / pmax(x, 1), 0.99) < 1e-3)

# The two sides do not match everywhere (median 0.03%, p90 2.9%, p99 50%)
quantile(abs(x_row - x_col) / pmax(x_row, 1), c(0.5, 0.9, 0.99))


# ---- 3. Country groups -----------------------------------------
mercosur <- c("ARG", "BRA", "PRY", "URY")
eu27 <- c("AUT", "BEL", "BGR", "CYP", "CZE", "DEU", "DNK", "ESP", "EST",
          "FIN", "FRA", "GRC", "HRV", "HUN", "IRL", "ITA", "LTU", "LUX",
          "LVA", "MLT", "NLD", "POL", "PRT", "ROU", "SVK", "SVN", "SWE")
stopifnot(c(mercosur, eu27, "CHN", "USA") %in% all.ctr)

group <- setNames(rep("Rest", length(all.ctr)), all.ctr)   # group of each country
group[eu27]     <- "EU"
group[mercosur] <- "Mercosur"
group["CHN"]    <- "China"
group["USA"]    <- "USA"

group_IO <- unname(group[labels$IO[, 1]])   # rows and columns of IO, A, L
group_FD <- unname(group[labels$FD[, 1]])   # columns of FD
table(group_IO) / 120                      # number of countries per group


# ---- 4. Gross exports --------------------------------------------
# Sales of each country-sector to each country, intermediate + final.
# S_IO and S_FD are 0/1 matrices that add up the buyers by country.
S_IO <- sapply(all.ctr, function(cc) as.numeric(labels$IO[, 1] == cc))   # 19,680 x 164
S_FD <- sapply(all.ctr, function(cc) as.numeric(labels$FD[, 1] == cc))   #    984 x 164
sales <- IO %*% S_IO + FD %*% S_FD                                       # 19,680 x 164
stopifnot(abs(rowSums(sales) - x_row) <= 1e-8 * pmax(x_row, 1))

# Exports to all other countries (sales minus sales inside the own country)
own <- rep(seq_along(all.ctr), each = 120)   # column of each row's own country
exports <- x_row - sales[cbind(1:n, own)]

# Sales by group of destination, and the two bilateral export vectors
exp_dest <- sapply(c("EU", "Mercosur", "China", "USA", "Rest"),
                   function(g) rowSums(sales[, group == g, drop = FALSE]))
ex_ME <- exp_dest[, "EU"]       * (group_IO == "Mercosur")   # Mercosur -> EU
ex_EM <- exp_dest[, "Mercosur"] * (group_IO == "EU")         # EU -> Mercosur
c(Mercosur_to_EU = sum(ex_ME), EU_to_Mercosur = sum(ex_EM)) / 1e6   # billion US$

dir.create(out.path, showWarnings = FALSE)
saveRDS(list(exp_dest = exp_dest, exports = exports),
        paste0(out.path, "01_trade_2019.rds"))
rm(sales, S_IO, S_FD); gc()