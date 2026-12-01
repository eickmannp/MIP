# ============================================================
# 03_footprints_TiVA.R
# Part A, steps 1-7b of the plan:
#   1. resource indicators and intensities (q), VA coefficients (v)
#      - materials in total and in the 4 IRP groups (the total is distorted
#        by construction minerals: use the groups; plan 5.6)
#      - agricultural land with and without pasture (cropland only = robustness)
#      - official VA and residual VA, side by side
#      - gases separately (CO2 fossil, CH4, N2O)
#      - primary energy (TJ, 6 sources, measured at extraction; plan 5.2)
#        and agricultural biodiversity loss (complement of land)
#      GLORIA's data as published: no correction of the satellites (plan,
#      section 2). Known problems (e.g. Brazilian cattle) are limitations;
#      script 05 documents them.
#   2. footprints and TiVA by origin x destination: F = q^ L Y
#   3. balances Mercosur <-> EU and VA/resource ratios (rule A)
#   4. resource and VA content of bilateral gross exports, by
#      exporting sector (q^ L e; input for the decomposition, step 8)
#   5. by Mercosur country (appendix); 5b. EU -> each Mercosur country,
#      for the net balance by country (appendix table)
#   6. save (small files, ~/work/results/)
# Run after 01 and 02 (needs labels, sectors, group_IO, group_FD, FD,
# VA, QT, x, A, L, e_ME, e_EM in memory).
# Money: thousand US$, 2019, basic prices. Physical units: as printed
# in block 1 (from labels$QT).
# Sign convention (Peters et al. 2011): balance > 0 = Mercosur is a net
# exporter of the resource to the EU.
# ============================================================


# ---- 0. Basics -------------------------------------------------
grp   <- c("EU", "Mercosur", "China", "USA", "Rest")
x_inv <- ifelse(x > 0, 1 / x, 0)
merc  <- which(group_IO == "Mercosur")
eu    <- which(group_IO == "EU")
pos   <- function(ctr, sec) which(labels$IO[, 1] == ctr & labels$IO[, 3] == sec)


# ---- 1. Indicators ---------------------------------------------
# QT rows used (plan 5.2). CHECK the printed names and units before
# reading any result: if a block is wrong, fix the row numbers here.
idx <- list(material   = 1:367,      # all material extraction
            mat_bio    = 1:328,      # IRP group: biomass (crops, residues, grazed biomass, wood, fish)
            mat_met    = 329:343,    # IRP group: metal ores
            mat_nmm    = 344:357,    # IRP group: non-metallic minerals (incl. sand, gravel, stone)
            mat_fos    = 358:367,    # IRP group: fossil fuels
            land_agri  = 373:375,    # temporary crops, permanent crops, pasture
            land_crop  = 373:374,    # cropland only (robustness: no pasture allocation issues)
            energy     = 379:384,    # primary energy, TJ, 6 sources, no total row (at extraction, 05b)
            en_coal    = 379,        # coal and peat
            en_oilgas  = 380,        # oil and natural gas
            en_nuclear = 381,        # nuclear
            en_biofuel = 382,        # solid biofuels
            en_capture = 383,        # captured energy (hydro, wind, solar)
            en_heat    = 384,        # heat
            biodiv_agri = 385:387,   # biodiversity loss (PDF), crops and pasture: complement of land
            ghg        = 3169,       # GHG total EDGAR (GWP100 AR5), without land-use change
            co2_fos    = 2147,       # CO2 fossil, total
            ch4        = 2366,       # CH4, total
            n2o        = 2293)       # N2O, total
# Employment (rows 368-369) is out of the paper: the GLORIA split does not
# match IBGE, by sector or by ISIC section (plan 5.6; annex C, script 05b).

labels$QT[c(1, 367, 373:375, 379:387, 2147, 2293, 2366, 3169), ]   # names and units: check
labels$QT[c(328, 329, 343, 344, 357, 358), 3]             # borders of the IRP groups: check
sapply(idx, function(i) paste(unique(labels$QT[i, ncol(labels$QT)]), collapse = " / "))  # one unit per block?

R <- t(sapply(idx, function(i) colSums(QT[i, , drop = FALSE])))   # indicators x 19,680
stopifnot(abs(colSums(R[c("mat_bio", "mat_met", "mat_nmm", "mat_fos"), ]) - R["material", ]) <=
            1e-6 * pmax(R["material", ], 1))           # the 4 groups add up to the total
en_src <- c("en_coal", "en_oilgas", "en_nuclear", "en_biofuel", "en_capture", "en_heat")
stopifnot(abs(colSums(R[en_src, ]) - R["energy", ]) <= 1e-6 * pmax(R["energy", ], 1))   # sources = energy

# -- 1c. Intensities and VA coefficients ---------------------------
q <- sweep(R, 2, x_inv, "*")                    # resource per thousand US$ of output

V <- rbind(va_off = colSums(VA) * x_inv,        # official VA (matrix VA)
           va_res = ifelse(x > 0, 1 - colSums(A), 0))   # residual VA (x minus inputs)
# With A not adjusted, residual VA is negative where a column of A sums to
# more than 1 (see 02, block 3). How many, and how much output:
c(n_negative = sum(V["va_res", ] < 0),
  output_share = sum(x[V["va_res", ] < 0]) / sum(x),
  in_Mercosur = sum(V["va_res", ] < 0 & group_IO == "Mercosur"),
  in_EU = sum(V["va_res", ] < 0 & group_IO == "EU"))

# How far apart are the two VAs? Mercosur sectors with the largest gap
gap <- (V["va_res", ] - V["va_off", ]) * x
o   <- order(abs(gap * (group_IO == "Mercosur")), decreasing = TRUE)[1:10]
data.frame(sector = paste(labels$IO[o, 1], "|", labels$IO[o, 3]),
           va_off = round(V["va_off", o] * x[o] / 1e3),       # million US$
           va_res = round(V["va_res", o] * x[o] / 1e3))


# ---- 2. Footprints and TiVA by origin x destination --------------
# Y: final demand of each destination group (6 categories summed)
S_FD <- sapply(grp, function(g) as.numeric(group_FD == g))   # 984 x 5
Y    <- FD %*% S_FD                                           # 19,680 x 5
LY   <- L %*% Y            # output of each country-sector pulled by each group's final demand

# F_r[i, g] = q_r[i] * LY[i, g]; then sum the rows by origin group
by_origin <- function(M) rowsum(M, group_IO)[grp, ]           # 5 x 5, origin x destination
F  <- lapply(rownames(q), function(r) by_origin(q[r, ] * LY)); names(F)  <- rownames(q)
TV <- lapply(rownames(V), function(r) by_origin(V[r, ] * LY)); names(TV) <- rownames(V)

round(F$land_agri)        # example: origin (rows) x destination (columns)
round(TV$va_off / 1e6)    # TiVA, billion US$

# -- Checks (plan 5.3) ------------------------------------------
# (a) footprints over all destinations = extraction of each origin
#     (exact up to the rounding of GLORIA's x, since A is not adjusted)
chk_a <- sapply(rownames(R), function(r)
  max(abs(rowSums(F[[r]]) - rowsum(R[r, ], group_IO)[grp, ]) / rowsum(R[r, ], group_IO)[grp, ]))
round(chk_a, 4)
# (b) TiVA rows = VA of each origin (official VA)
round(rowSums(TV$va_off) / rowsum(colSums(VA), group_IO)[grp, ] - 1, 4)
# (c) TiVA columns = final demand of each group: exact with residual VA,
#     approximate with official VA
round(colSums(TV$va_res) / colSums(Y) - 1, 6)
round(colSums(TV$va_off) / colSums(Y) - 1, 4)


# ---- 3. Balances and VA/resource ratios (rule A) -----------------
# M->E: extracted in the Mercosur, pulled by EU final demand; E->M: inverse.
res_names <- rownames(q)
balances <- data.frame(
  indicator = res_names,
  unit      = sapply(res_names, function(r)
    labels$QT[idx[[r]][1], ncol(labels$QT)]),
  M_to_EU   = sapply(res_names, function(r) F[[r]]["Mercosur", "EU"]),
  EU_to_M   = sapply(res_names, function(r) F[[r]]["EU", "Mercosur"]))
balances$balance <- balances$M_to_EU - balances$EU_to_M      # > 0: Mercosur net exporter
balances$ratio   <- balances$M_to_EU / balances$EU_to_M      # like the ETT of Muradian et al.
balances

va_flows <- sapply(rownames(V), function(v)
  c(M_to_EU = TV[[v]]["Mercosur", "EU"], EU_to_M = TV[[v]]["EU", "Mercosur"])) / 1e6
va_flows                                                     # billion US$

# Ratios: thousand US$ of VA per unit of resource, each direction
ratios <- do.call(rbind, lapply(rownames(V), function(v)
  data.frame(va = v, indicator = res_names,
             M_to_EU = TV[[v]]["Mercosur", "EU"] / balances$M_to_EU,
             EU_to_M = TV[[v]]["EU", "Mercosur"] / balances$EU_to_M)))
ratios$EU_over_M <- ratios$EU_to_M / ratios$M_to_EU          # H2: expected well above 1
ratios


# ---- 4. Content of bilateral gross exports, by exporting sector ----
# q^ L e with exports as exogenous demand and the global L (Magacho,
# Espagne & Godin 2024). Rule A: resource and VA of the exporting bloc
# ("own"); what comes from other countries is reported apart ("third").
QV <- rbind(q, V)                                            # indicators x 19,680

content <- function(own, e) {
  m_own   <- QV[, own,  drop = FALSE] %*% L[own,  own]       # own-bloc multipliers
  m_third <- QV[, -own, drop = FALSE] %*% L[-own, own]       # third-country multipliers
  out <- data.frame(ctr = labels$IO[own, 1], sector = labels$IO[own, 3],
                    exports = e[own])
  for (r in rownames(QV)) {
    out[[paste0(r, "_own")]]   <- m_own[r, ]   * e[own]
    out[[paste0(r, "_third")]] <- m_third[r, ] * e[own]
  }
  out
}
exp_M <- content(merc, e_ME)          # Mercosur sectors exporting to the EU
exp_E <- content(eu,   e_EM)          # EU sectors exporting to the Mercosur
gc()

# Totals by direction: own and third
tot <- function(d) colSums(d[, -(1:3)])
round(rbind(M_to_EU = tot(exp_M), EU_to_M = tot(exp_E)))

# Share of third-country content in what each bloc sells to the other
third_share <- sapply(rownames(QV), function(r)
  c(M_to_EU = sum(exp_M[[paste0(r, "_third")]]) / sum(exp_M[[paste0(r, "_own")]] + exp_M[[paste0(r, "_third")]]),
    EU_to_M = sum(exp_E[[paste0(r, "_third")]]) / sum(exp_E[[paste0(r, "_own")]] + exp_E[[paste0(r, "_third")]])))
round(third_share, 3)
round(third_share[, c("material", "energy", "en_oilgas", "en_biofuel")], 3)   # energy: third countries (plan 9)

# Top 10 Mercosur exporting sectors by agricultural land, own content
head(exp_M[order(-exp_M$land_agri_own),
           c("ctr", "sector", "exports", "land_agri_own", "va_off_own")], 10)
# ... and by primary energy (oil and gas extraction? sugar and ethanol?)
head(exp_M[order(-exp_M$energy_own),
           c("ctr", "sector", "exports", "energy_own", "en_oilgas_own", "en_biofuel_own")], 10)


# ---- 5. By Mercosur country (appendix) ---------------------------
by_ctr_M <- sapply(c(rownames(q), rownames(V)), function(r)
  rowsum((QV[r, ] * LY[, "EU"])[merc], labels$IO[merc, 1])[, 1])
round(by_ctr_M)                       # extracted in each country, pulled by EU final demand

# -- 5b. The other direction, by Mercosur country -------------------
# EU extraction pulled by the final demand of each Mercosur country.
# Needed for the net balance by country in the appendix table (plan,
# section 2). Can be run alone after blocks 0-1c and the
# first line of block 4 (QV), with L in memory.
if (!exists("QV")) QV <- rbind(q, V)
ctrs_M   <- sort(unique(labels$IO[merc, 1]))                       # ARG BRA PRY URY
Y_ctr    <- FD %*% sapply(ctrs_M, function(cc) as.numeric(labels$FD[, 1] == cc))   # 19,680 x 4
LY_ctr   <- L %*% Y_ctr
by_ctr_E <- sapply(rownames(QV), function(r) colSums((QV[r, ] * LY_ctr)[eu, , drop = FALSE]))
rownames(by_ctr_E) <- ctrs_M          # country x indicator, like by_ctr_M
# Check: the four countries add up to the EU -> Mercosur footprint
if (exists("balances")) stopifnot(abs(colSums(by_ctr_E)[res_names] / balances$EU_to_M - 1) < 1e-6)
round(by_ctr_M[ctrs_M, c("mat_bio", "mat_met", "mat_nmm", "mat_fos")] -
        by_ctr_E[,       c("mat_bio", "mat_met", "mat_nmm", "mat_fos")])   # net, > 0: country is net exporter to the EU
rm(Y_ctr, LY_ctr); gc()


# ---- 6. Save (small files) ---------------------------------------
# Outside the Git repository and never in the bucket.
save_results03 <- TRUE
out.path       <- "~/work/results/"
if (save_results03) {
  dir.create(out.path, recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(idx = idx, F = F, TV = TV, balances = balances, va_flows = va_flows,
               ratios = ratios, exp_M = exp_M, exp_E = exp_E, third_share = third_share,
               by_ctr_M = by_ctr_M),
          paste0(out.path, "03_results_2019.rds"))
  saveRDS(list(by_ctr_M = by_ctr_M, by_ctr_E = by_ctr_E),
          paste0(out.path, "03b_by_country_2019.rds"))
  write.csv(balances, paste0(out.path, "03_balances_2019.csv"), row.names = FALSE)
  write.csv(ratios,   paste0(out.path, "03_ratios_2019.csv"),   row.names = FALSE)
  write.csv(exp_M,    paste0(out.path, "03_exports_content_M_to_EU_2019.csv"), row.names = FALSE)
  write.csv(exp_E,    paste0(out.path, "03_exports_content_EU_to_M_2019.csv"), row.names = FALSE)
}