# ============================================================
# 05_plausibility_checks.R
# Checks behind the methodological decisions and the appendix of the
# paper ("plausibility checks"), plus one table with every number that
# goes into the text (05_key_numbers_2019.csv).
#   1. construction minerals in the material flows (why materials are
#      read by IRP group; plan 5.6)
#   2. N2O allocation in GLORIA (why N2O is out of the short version)
#   3. GWP used in the GHG total (AR5)
#   4. Brazilian cattle and soy chains; pasture by sector in ARG, URY, BRA
#      (plan 5.1)
#   5. beef/dairy split of the cattle correction: value (rule) vs herd
#   6. value added: iron ore and Brazil's totals, for the comparison with
#      IBGE and OECD TiVA (plan 9, item 3)
#   7. key numbers table
# Run in the same session, after 01, 02, 03 and 04 (needs labels, sectors,
# group_IO, group_FD, FD, VA, QT, x, A, L from 01-02; R, q, V, x_inv, LY,
# balances, ratios, third_share, exp_M, move_cattle, j_cat, j_beef, j_dairy,
# share_beef, pos from 03; dec_tab, dec120, vs_M, vs_E from 04).
# Money: thousand US$, 2019. Nothing here changes the results of 01-04.
# ============================================================

merc <- which(group_IO == "Mercosur"); eu <- which(group_IO == "EU")
bra  <- labels$IO[, 1] == "BRA"; arg <- labels$IO[, 1] == "ARG"; ury <- labels$IO[, 1] == "URY"
key  <- list()                                     # collects the key numbers (block 7)
add  <- function(name, value, unit, source) key[[length(key) + 1]] <<-
  data.frame(name = name, value = value, unit = unit, source = source)


# ---- 1. Construction minerals in the material flows ----------------
# Material extracted in the origin bloc, pulled by the destination's final
# demand, row by row of the QT (367 material rows).
mat_rows <- 1:367
fp_rows <- function(src, dst) as.vector(QT[mat_rows, src] %*% (x_inv[src] * LY[src, dst]))
mat_ME <- fp_rows(merc, "EU"); mat_EM <- fp_rows(eu, "Mercosur")
stopifnot(abs(sum(mat_ME) / balances["material", "M_to_EU"] - 1) < 1e-6)   # same as script 03
top_rows <- function(v) {
  o <- order(-v)[1:8]
  data.frame(row = mat_rows[o], material = labels$QT[mat_rows[o], 3],
             Mt = round(v[o] / 1e6, 1), share = round(v[o] / sum(v), 3))
}
top_rows(mat_ME)          # Mercosur -> EU: which materials
top_rows(mat_EM)          # EU -> Mercosur

sand <- grep("^Sand gravel and crushed rock", labels$QT[mat_rows, 3])   # construction sand and gravel only
labels$QT[mat_rows[sand], 3]                       # check: one row ("... for construction")
stopifnot(length(sand) == 1)
add("Sand and gravel, share of material M->EU", sum(mat_ME[sand]) / sum(mat_ME), "share", "05 block 1")
add("Sand and gravel, share of material EU->M", sum(mat_EM[sand]) / sum(mat_EM), "share", "05 block 1")
add("Non-metallic minerals (IRP), share of material M->EU",
    sum(mat_ME[344:357]) / sum(mat_ME), "share", "05 block 1")

# By sector of origin: how much of the material M->EU comes from Brazilian quarrying
mat_sec <- colSums(QT[mat_rows, merc]) * x_inv[merc] * LY[merc, "EU"]
o <- order(-mat_sec)[1:8]
data.frame(sector = paste(labels$IO[merc[o], 1], "|", labels$IO[merc[o], 3]),
           Mt = round(mat_sec[o] / 1e6, 1), share = round(mat_sec[o] / sum(mat_sec), 3))
j_quarry <- pos("BRA", "Quarrying of stone, sand and clay")
add("BRA quarrying, share of material M->EU", mat_sec[merc == j_quarry] / sum(mat_sec), "share", "05 block 1")


# ---- 2. N2O allocation in GLORIA -----------------------------------
n2o_cat <- 2294:2365                               # the 72 IPCC categories of N2O (2293 = total)
stopifnot(abs(sum(QT[n2o_cat, bra]) / sum(QT[2293, bra]) - 1) < 1e-6)
by_sec <- function(rowv, ctr) {
  v <- QT[rowv, ctr]; o <- order(-v)[1:6]
  data.frame(sector = labels$IO[ctr, 3][o], kt = round(v[o], 1), share = round(v[o] / sum(v), 3))
}
by_sec(2293, bra)                                  # N2O by sector, Brazil
cat_bra <- rowSums(QT[n2o_cat, bra]); o <- order(-cat_bra)[1:6]
data.frame(category = labels$QT[n2o_cat[o], 3], kt = round(cat_bra[o], 1),
           share = round(cat_bra[o] / sum(cat_bra), 3))
row_3C4 <- n2o_cat[grep("3C4", labels$QT[n2o_cat, 3])]
by_sec(row_3C4, bra)                               # managed soils: in the crops, not in cattle
by_sec(row_3C4, arg)                               # same pattern in Argentina
add("N2O 3C4 (managed soils), share of BRA N2O", sum(QT[row_3C4, bra]) / sum(QT[2293, bra]), "share", "05 block 2")
add("N2O 3C4 in BRA soy, share of BRA 3C4",
    QT[row_3C4, pos("BRA", "Growing leguminous crops and oil seeds")] / sum(QT[row_3C4, bra]), "share", "05 block 2")
add("N2O in BRA cattle, share of BRA N2O", QT[2293, j_cat] / sum(QT[2293, bra]), "share", "05 block 2")

# N2O of the Mercosur pulled by EU final demand: how much comes from crops (sectors 1-15)
f_n2o <- (q["n2o", ] * LY[, "EU"])[merc]
crops <- labels$IO[merc, 3] %in% sectors[1:15]
add("N2O M->EU from crop sectors, share", sum(f_n2o[crops]) / sum(f_n2o), "share", "05 block 2")

# GHG without N2O (GWP100 AR5 for N2O = 265)
ghg_noN2O <- c(M_to_EU = balances["ghg", "M_to_EU"] - 265 * balances["n2o", "M_to_EU"],
               EU_to_M = balances["ghg", "EU_to_M"] - 265 * balances["n2o", "EU_to_M"])
ghg_noN2O_corr <- balances["ghg_corr", "M_to_EU"] - 265 * balances["n2o_corr", "M_to_EU"]
round(c(ghg_noN2O / 1e3, ratio = ghg_noN2O[[1]] / ghg_noN2O[[2]],
        ratio_corr = ghg_noN2O_corr / ghg_noN2O[[2]]), 2)          # Mt CO2-eq
add("GHG without N2O, M->EU", ghg_noN2O[["M_to_EU"]] / 1e3, "Mt CO2-eq", "05 block 2")
add("GHG without N2O, EU->M", ghg_noN2O[["EU_to_M"]] / 1e3, "Mt CO2-eq", "05 block 2")
add("GHG without N2O, ratio M->EU / EU->M", ghg_noN2O[[1]] / ghg_noN2O[[2]], "x", "05 block 2")
add("GHG without N2O, ratio, cattle corrected", ghg_noN2O_corr / ghg_noN2O[[2]], "x", "05 block 2")
va_ME <- TV$va_off["Mercosur", "EU"]; va_EM <- TV$va_off["EU", "Mercosur"]
add("VA per t CO2-eq without N2O, EU over Mercosur",
    (va_EM / ghg_noN2O[["EU_to_M"]]) / (va_ME / ghg_noN2O[["M_to_EU"]]), "x", "05 block 2")


# ---- 3. GWP used in the GHG total ----------------------------------
# In agricultural sectors, GHG total minus CO2 is (almost) only CH4 and N2O:
# the regression coefficients are the GWPs (AR5: CH4 28, N2O 265).
agri <- labels$IO[, 3] %in% sectors[1:20] & QT[3169, ] > 0
y   <- QT[3169, agri] - QT[2147, agri]
fit <- lm(y ~ 0 + QT[2366, agri] + QT[2293, agri])
round(coef(fit), 1)
add("Implied GWP CH4", coef(fit)[[1]], "kg CO2-eq/kg", "05 block 3")
add("Implied GWP N2O", coef(fit)[[2]], "kg CO2-eq/kg", "05 block 3")


# ---- 4. Cattle and soy chains; pasture by sector --------------------
# Sales of a country-sector: to each buyer (A[i, j] x_j) and to final demand
sales <- function(i) list(inter = A[i, ] * x, fd = FD[i, ])
fd_ctr <- labels$FD[, 1]
chain <- function(ctr) {
  i <- pos(ctr, sec_cattle); s <- sales(i)
  c(to_final_demand = sum(s$fd) / unname(x[i]),
    of_which_domestic = sum(s$fd[fd_ctr == ctr]) / sum(s$fd),
    to_beef_same_country = unname(s$inter[pos(ctr, sec_beef)]) / x[i])
}
round(sapply(c("BRA", "ARG", "URY"), chain), 3)
add("BRA cattle: share of output sold to final demand", chain("BRA")[["to_final_demand"]], "share", "05 block 4")
add("BRA cattle: share of output sold to BRA beef", chain("BRA")[["to_beef_same_country"]], "share", "05 block 4")
add("ARG cattle: share of output sold to final demand", chain("ARG")[["to_final_demand"]], "share", "05 block 4")

i_soy <- pos("BRA", "Growing leguminous crops and oil seeds"); s <- sales(i_soy)
crush <- labels$IO[, 3] == "Vegetable oils and fats"
veg_prod <- labels$IO[, 3] == "Vegetable products"           # sector 48, food industry
soy <- c(to_BRA_crushers = sum(s$inter[crush & bra]) / x[i_soy],
         to_BRA_veg_products = sum(s$inter[veg_prod & bra]) / x[i_soy],
         to_CHN_crushers = sum(s$inter[crush & labels$IO[, 1] == "CHN"]) / x[i_soy],
         to_CHN_final_demand = sum(s$fd[fd_ctr == "CHN"]) / x[i_soy])
round(soy, 3)
add("BRA soy: share sold to BRA crushers", soy[["to_BRA_crushers"]], "share", "05 block 4")
add("BRA soy: share sold to BRA vegetable products (sector 48)", soy[["to_BRA_veg_products"]], "share", "05 block 4")
add("BRA soy: share sold to BRA processing (crushers + vegetable products)",
    soy[["to_BRA_crushers"]] + soy[["to_BRA_veg_products"]], "share", "05 block 4")
add("BRA soy: share sold to CHN crushers", soy[["to_CHN_crushers"]], "share", "05 block 4")
add("BRA soy: share sold to CHN final demand", soy[["to_CHN_final_demand"]], "share", "05 block 4")

by_sec(375, arg); by_sec(375, ury); by_sec(375, bra)          # pasture (row 375) by sector
add("ARG pasture in sheep and goats, share", QT[375, pos("ARG", "Raising of sheep and goats")] / sum(QT[375, arg]), "share", "05 block 4")
add("URY pasture in sheep and goats, share", QT[375, pos("URY", "Raising of sheep and goats")] / sum(QT[375, ury]), "share", "05 block 4")
add("BRA pasture in cattle, share", QT[375, j_cat] / sum(QT[375, bra]), "share", "05 block 4")


# ---- 5. Beef/dairy split of the cattle correction ------------------
# The rule splits by output value (share_beef, about 0.49); by herd it
# would be about 0.8 for beef (IBGE, PPM 2019; plan 9, item 2). Only for
# the size of the difference: the rule is not changed.
land_ME <- function(v) sum((v * x_inv * LY[, "EU"])[merc])
sb <- share_beef
share_beef <- 0.8
land_herd <- land_ME(move_cattle(R["land_agri", ]))
share_beef <- sb                                    # back to the rule
stopifnot(share_beef == sb)
round(c(original = land_ME(R["land_agri", ]), value_rule = land_ME(R["land_agri_corr", ]),
        herd_80 = land_herd) / 1e3, 1)              # Mha
add("Land M->EU, cattle corrected with herd split 80/20", land_herd / 1e3, "Mha", "05 block 5")
add("Land ratio M->EU / EU->M, herd split 80/20", land_herd / balances["land_agri", "EU_to_M"], "x", "05 block 5")


# ---- 6. Value added: iron ore and Brazil's totals ------------------
j_iron <- pos("BRA", "Iron ores")
round(c(output = x[j_iron], va_official = sum(VA[, j_iron]),
        va_residual = x[j_iron] * (1 - sum(A[, j_iron]))) / 1e6, 1)   # billion US$
add("BRA iron ore: VA/output (official VA)", sum(VA[, j_iron]) / x[j_iron], "share", "05 block 6")
add("BRA iron ore: output", x[j_iron] / 1e6, "bn US$", "05 block 6")
add("BRA total VA", sum(VA[, bra]) / 1e6, "bn US$", "05 block 6")

# Domestic VA in foreign final demand (like OECD TiVA FFD_DVA)
dva_in <- function(ctr, fd_cols) {
  ly <- as.vector(L %*% rowSums(FD[, fd_cols, drop = FALSE]))
  sum((V["va_off", ] * ly)[labels$IO[, 1] == ctr]) / 1e6           # billion US$
}
dva <- c(BRA_world = dva_in("BRA", fd_ctr != "BRA"),
         BRA_EU27  = dva_in("BRA", group_FD == "EU"),
         ARG_EU27  = dva_in("ARG", group_FD == "EU"))
round(dva, 1)
ly_for <- as.vector(L %*% rowSums(FD[, fd_ctr != "BRA"]))
metal  <- bra & labels$IO[, 3] %in% sectors[28:36]
# Compare with OECD TiVA B07 (mining of metal ores, all of sectors 28-36), not with iron ore alone
add("BRA metal ores VA in foreign final demand", sum((V["va_off", ] * ly_for)[metal]) / 1e6, "bn US$", "05 block 6")
add("BRA iron ore VA in foreign final demand", V["va_off", j_iron] * ly_for[j_iron] / 1e6, "bn US$", "05 block 6")
for (k in names(dva)) add(paste("DVA in foreign final demand,", k), dva[[k]], "bn US$", "05 block 6")


# ---- 7. Key numbers table ------------------------------------------
# Every number of the text, with the script that produces it. When writing,
# cite from this file; at the end, check the text against it.
for (r in c("material", "mat_bio", "mat_met", "land_agri", "land_agri_corr", "land_crop",
            "ghg", "ghg_corr", "co2_fos", "ch4", "ch4_corr", "n2o")) {
  add(paste("Footprint M->EU,", r), balances[r, "M_to_EU"], balances[r, "unit"], "03 block 3")
  add(paste("Footprint EU->M,", r), balances[r, "EU_to_M"], balances[r, "unit"], "03 block 3")
  add(paste("Ratio M->EU / EU->M,", r), balances[r, "ratio"], "x", "03 block 3")
  rr <- ratios[ratios$va == "va_off" & ratios$indicator == r, "EU_over_M"]
  add(paste("VA per unit, EU over Mercosur (official VA),", r), rr, "x", "03 block 3")
}
add("VA M->EU (official)", TV$va_off["Mercosur", "EU"] / 1e6, "bn US$", "03 block 3")
add("VA EU->M (official)", TV$va_off["EU", "Mercosur"] / 1e6, "bn US$", "03 block 3")
for (r in c("material", "mat_met", "land_agri"))
  add(paste("Third-country share of content M->EU / EU->M,", r),
      paste(round(third_share[, r], 3), collapse = " / "), "share", "03 block 4")
for (r in rownames(dec_tab)) {
  add(paste("Composition share of the gap, 10 groups,", r), dec_tab[r, "share_composition"], "share", "04 block 3")
  add(paste("Composition share of the gap, 120 sectors,", r), dec120[r, "share_composition"], "share", "04 block 3b")
}
add("Imported inputs in exports M->EU (total)", sum(vs_M$by_sector$imp_total) / sum(vs_M$by_sector$exports), "share", "04 block 4")
add("Imported inputs in exports M->EU (direct)", sum(vs_M$by_sector$imp_direct) / sum(vs_M$by_sector$exports), "share", "04 block 4")
add("Imported inputs in exports EU->M (total)", sum(vs_E$by_sector$imp_total) / sum(vs_E$by_sector$exports), "share", "04 block 4")
add("Imported inputs in exports EU->M (direct)", sum(vs_E$by_sector$imp_direct) / sum(vs_E$by_sector$exports), "share", "04 block 4")

key_numbers <- do.call(rbind, key)
key_numbers$value <- as.character(ifelse(is.na(suppressWarnings(as.numeric(key_numbers$value))),
                                         key_numbers$value,
                                         signif(suppressWarnings(as.numeric(key_numbers$value)), 4)))
key_numbers
write.csv(key_numbers, "~/work/results/05_key_numbers_2019.csv", row.names = FALSE)