# ============================================================
# 03_footprints_TiVA.R
# Footprints and trade in value added between Mercosur and EU:
#   C = ê L Y   (Tausch & Althouse 2025, sec. 3.1, p. 6; Lenzen et al.
#                2022, eq. 4, p. 163, write the same as F = q L y)
# Notation as in the papers (Tausch & Althouse 2025): q satellite
# (resource extracted by sector), v value added, e = q / x and
# p = v / x per unit of output, C footprints, B TiVA, ex gross exports.
# 1. indicators, 2. footprints and TiVA by origin and destination,
# 3. balances and VA per unit of resource, 4. resource and VA content
# of bilateral exports by exporting sector, 5. by Mercosur country.
# Satellites as published (no corrections). Balance > 0 means the
# Mercosur is the net exporter (Peters et al. 2011).
# Run after 01 and 02.
# ============================================================

out.path <- "~/work/results/"
grp  <- c("EU", "Mercosur", "China", "USA", "Rest")
merc <- which(group_IO == "Mercosur")
eu   <- which(group_IO == "EU")
x_inv <- ifelse(x > 0, 1 / x, 0)


# ---- 1. Indicators ---------------------------------------------
# Rows of the satellite matrix QT (GLORIA ReadMe 059a, sheet Satellites).
# Material groups as in the UN IRP database (Lenzen et al. 2022, p. 164).
idx <- list(material   = 1:367,     # all material extraction, t
            mat_bio    = 1:328,     # biomass
            mat_met    = 329:343,   # metal ores
            mat_nmm    = 344:357,   # non-metallic minerals (sand, gravel, stone)
            mat_fos    = 358:367,   # fossil fuels
            land_agri  = 373:375,   # annual crops, permanent crops, pasture, 1000 ha
            land_crop  = 373:374,   # cropland only (robustness)
            energy     = 379:384,   # primary energy, TJ (six sources, no total row)
            en_coal    = 379,
            en_oilgas  = 380,
            en_nuclear = 381,
            en_biofuel = 382,
            en_capture = 383,
            en_heat    = 384,
            ghg        = 3169,      # GHG total, EDGAR, kt CO2-eq (no land-use change)
            co2_fos    = 2147,      # fossil CO2, kt
            ch4        = 2366)      # methane, kt

# Check names and units before reading any result
ucol <- ncol(labels$QT)
data.frame(first = sapply(idx, function(i) labels$QT[i[1], 3]),
           last  = sapply(idx, function(i) labels$QT[i[length(i)], 3]),
           unit  = sapply(idx, function(i) paste(unique(labels$QT[i, ucol]), collapse = "/")))

q <- t(sapply(idx, function(i) colSums(QT[i, , drop = FALSE])))   # indicators x 19,680
stopifnot(abs(colSums(q[c("mat_bio", "mat_met", "mat_nmm", "mat_fos"), ]) - q["material", ]) <=
            1e-6 * pmax(q["material", ], 1))
stopifnot(abs(colSums(q[grep("^en_", rownames(q)), ]) - q["energy", ]) <=
            1e-6 * pmax(q["energy", ], 1))

e <- sweep(q, 2, x_inv, "*")                         # resource per thousand US$ of output
p <- rbind(va_off = colSums(VA) * x_inv,             # official value added (VA matrix)
           va_res = ifelse(x > 0, 1 - colSums(A), 0))  # residual: output minus inputs (robustness)


# ---- 2. Footprints and TiVA, origin x destination ----------------
S_FD <- sapply(grp, function(g) as.numeric(group_FD == g))
Y  <- FD %*% S_FD             # final demand of each destination group
LY <- L %*% Y                 # output pulled by each group's final demand

by_origin <- function(M) rowsum(M, group_IO)[grp, ]     # 5 x 5: origin x destination
C  <- lapply(rownames(e), function(r) by_origin(e[r, ] * LY)); names(C)  <- rownames(e)
B <- lapply(rownames(p), function(r) by_origin(p[r, ] * LY)); names(B) <- rownames(p)

# Checks: footprints add up to each group's extraction, TiVA to its VA,
# and (residual VA) each group's final demand
ext <- rowsum(t(q), group_IO)[grp, ]
stopifnot(abs(sapply(rownames(q), function(r) rowSums(C[[r]])) / ext - 1) < 1e-3 | ext == 0)
round(rowSums(B$va_off) / rowsum(colSums(VA), group_IO)[grp, ] - 1, 4)
round(colSums(B$va_res) / colSums(Y) - 1, 6)


# ---- 3. Balances and VA per unit of resource ---------------------
balances <- data.frame(indicator = rownames(e),
                       unit = sapply(idx, function(i) labels$QT[i[1], ucol]),
                       M_to_EU = sapply(C, function(f) f["Mercosur", "EU"]),
                       EU_to_M = sapply(C, function(f) f["EU", "Mercosur"]))
balances$balance <- balances$M_to_EU - balances$EU_to_M
balances$ratio   <- balances$M_to_EU / balances$EU_to_M
balances

va_flows <- sapply(B, function(t) c(M_to_EU = t["Mercosur", "EU"], EU_to_M = t["EU", "Mercosur"]))
va_flows / 1e6                                            # billion US$

# VA generated in the bloc that gives up the resource, per unit of the
# resource extracted there (Dorninger et al. 2021)
ratios <- do.call(rbind, lapply(rownames(p), function(v)
  data.frame(va = v, indicator = balances$indicator,
             M_to_EU = va_flows["M_to_EU", v] / balances$M_to_EU,
             EU_to_M = va_flows["EU_to_M", v] / balances$EU_to_M)))
ratios$EU_over_M <- ratios$EU_to_M / ratios$M_to_EU
ratios


# ---- 4. Content of bilateral exports, by exporting sector --------
# Gross exports as demand on the exporter, with the global L (Magacho,
# Espagne & Godin 2024, sec. 3.3). "own": resource and VA of the
# exporting bloc; "third": from all other countries.
ep <- rbind(e, p)
content <- function(own, ex) {
  m_own   <- ep[, own,  drop = FALSE] %*% L[own,  own]
  m_third <- ep[, -own, drop = FALSE] %*% L[-own, own]
  out <- data.frame(ctr = labels$IO[own, 1], sector = labels$IO[own, 3], exports = ex[own])
  for (r in rownames(ep)) {
    out[[paste0(r, "_own")]]   <- m_own[r, ]   * ex[own]
    out[[paste0(r, "_third")]] <- m_third[r, ] * ex[own]
  }
  out
}
exp_M <- content(merc, ex_ME)          # Mercosur sectors selling to the EU
exp_E <- content(eu,   ex_EM)          # EU sectors selling to the Mercosur

# Share of third countries in the content of each direction
third <- function(d, r) sum(d[[paste0(r, "_third")]]) /
  sum(d[[paste0(r, "_own")]] + d[[paste0(r, "_third")]])
third_share <- sapply(rownames(ep), function(r) c(M_to_EU = third(exp_M, r), EU_to_M = third(exp_E, r)))
round(third_share, 3)


# ---- 5. By Mercosur country (appendix) ---------------------------
ctrs_M <- c("ARG", "BRA", "PRY", "URY")
# Mercosur -> EU: extraction in each country pulled by EU final demand
by_ctr_M <- sapply(rownames(ep), function(r) rowsum((ep[r, ] * LY[, "EU"])[merc], labels$IO[merc, 1])[, 1])
# EU -> each Mercosur country: EU extraction pulled by that country's final demand
LY_ctr   <- L %*% (FD %*% sapply(ctrs_M, function(cc) as.numeric(labels$FD[, 1] == cc)))
by_ctr_E <- t(ep[, eu] %*% LY_ctr[eu, ])
stopifnot(abs(colSums(by_ctr_E)[balances$indicator] / balances$EU_to_M - 1) < 1e-6)
round(by_ctr_M[ctrs_M, c("mat_bio", "mat_met", "land_agri", "energy")] -
        by_ctr_E[ctrs_M, c("mat_bio", "mat_met", "land_agri", "energy")])   # net, > 0: net exporter
rm(LY_ctr); gc()


# ---- 6. Save ---------------------------------------------------
saveRDS(list(idx = idx, C = C, B = B, balances = balances, va_flows = va_flows,
             ratios = ratios, exp_M = exp_M, exp_E = exp_E, third_share = third_share,
             by_ctr_M = by_ctr_M, by_ctr_E = by_ctr_E),
        paste0(out.path, "03_results_2019.rds"))
write.csv(balances, paste0(out.path, "03_balances_2019.csv"), row.names = FALSE)
write.csv(ratios,   paste0(out.path, "03_ratios_2019.csv"),   row.names = FALSE)