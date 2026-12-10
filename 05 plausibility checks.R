# ============================================================
# 05_plausibility_checks.R
# Checks behind the choices in the method (appendix of the papers) and
# the table of every number used in the text (05_key_numbers_2019.csv).
# They document GLORIA's problems; no data are changed.
# Run after 01-04 in the same session.
# ============================================================

out.path <- "~/work/results/"
pos <- function(ctr, sec) which(labels$IO[, 1] == ctr & labels$IO[, 3] == sec)   # position of a country-sector
bra <- labels$IO[, 1] == "BRA"; arg <- labels$IO[, 1] == "ARG"; ury <- labels$IO[, 1] == "URY"
fd_ctr <- labels$FD[, 1]
unit_of <- function(r) labels$QT[idx[[r]][1], ncol(labels$QT)]

# the largest sectors of one QT row in one country
by_sec <- function(row, ctr) {
  v <- QT[row, ctr]; o <- order(-v)[1:6]
  data.frame(sector = labels$IO[ctr, 3][o], value = signif(v[o], 3), share = round(v[o] / sum(v), 3))
}

key <- list()                                       # every number of the text (block 7)
add <- function(name, value, unit, source)
  key[[length(key) + 1]] <<- data.frame(name = name, value = unname(value), unit = unit, source = source)


# ---- 1. Construction minerals in the material flows ----------------
# Material footprint Mercosur -> EU row by row of QT: what is it made of?
mat_ME <- as.vector(QT[1:367, merc] %*% (x_inv[merc] * LY[merc, "EU"]))
mat_EM <- as.vector(QT[1:367, eu]   %*% (x_inv[eu]   * LY[eu, "Mercosur"]))
stopifnot(abs(sum(mat_ME) / balances["material", "M_to_EU"] - 1) < 1e-6)
top <- function(v) { o <- order(-v)[1:8]
data.frame(material = labels$QT[o, 3], Mt = round(v[o] / 1e6, 1), share = round(v[o] / sum(v), 3)) }
top(mat_ME); top(mat_EM)

sand <- grep("^Sand gravel and crushed rock", labels$QT[1:367, 3])
stopifnot(length(sand) == 1)
add("Sand and gravel, share of material M->EU", sum(mat_ME[sand]) / sum(mat_ME), "share", "05 block 1")
add("Sand and gravel, share of material EU->M", sum(mat_EM[sand]) / sum(mat_EM), "share", "05 block 1")
add("Non-metallic minerals, share of material M->EU", sum(mat_ME[344:357]) / sum(mat_ME), "share", "05 block 1")

# By sector of origin: how much comes from Brazilian quarrying
mat_sec <- colSums(QT[1:367, merc]) * x_inv[merc] * LY[merc, "EU"]
add("BRA quarrying, share of material M->EU",
    mat_sec[merc == pos("BRA", "Quarrying of stone, sand and clay")] / sum(mat_sec), "share", "05 block 1")


# ---- 2. N2O: where GLORIA puts it (why it is out) ------------------
n2o_cat <- 2294:2365                                # 72 IPCC categories; 2293 is the total
stopifnot(abs(sum(QT[n2o_cat, bra]) / sum(QT[2293, bra]) - 1) < 1e-6)
row_3C4 <- n2o_cat[grep("3C4", labels$QT[n2o_cat, 3])]   # managed soils (incl. dung and urine on pasture)
by_sec(row_3C4, bra); by_sec(row_3C4, arg)          # in the crops, not in cattle
add("N2O 3C4 (managed soils), share of BRA N2O", sum(QT[row_3C4, bra]) / sum(QT[2293, bra]), "share", "05 block 2")
add("N2O 3C4 in BRA soy, share of BRA 3C4",
    QT[row_3C4, pos("BRA", "Growing leguminous crops and oil seeds")] / sum(QT[row_3C4, bra]), "share", "05 block 2")
add("N2O in BRA cattle, share of BRA N2O",
    QT[2293, pos("BRA", "Raising of cattle")] / sum(QT[2293, bra]), "share", "05 block 2")

# N2O footprint, and GHG without N2O (GWP 265)
f_n2o <- rowsum(QT[2293, ] * x_inv * LY, group_IO)
n2o_ME <- f_n2o["Mercosur", "EU"]; n2o_EM <- f_n2o["EU", "Mercosur"]
crops <- labels$IO[merc, 3] %in% sectors[1:15]
add("N2O M->EU from crop sectors, share",
    sum((QT[2293, ] * x_inv * LY[, "EU"])[merc][crops]) / n2o_ME, "share", "05 block 2")
ghg_ME <- balances["ghg", "M_to_EU"] - 265 * n2o_ME
ghg_EM <- balances["ghg", "EU_to_M"] - 265 * n2o_EM
add("GHG without N2O, M->EU", ghg_ME / 1e3, "Mt CO2-eq", "05 block 2")
add("GHG without N2O, EU->M", ghg_EM / 1e3, "Mt CO2-eq", "05 block 2")
add("GHG without N2O, ratio", ghg_ME / ghg_EM, "x", "05 block 2")


# ---- 3. GWP used in the GHG total ----------------------------------
# In agriculture, GHG minus fossil CO2 is almost only CH4 and N2O, so the
# regression coefficients are the GWPs (AR5: 28 and 265).
agri <- labels$IO[, 3] %in% sectors[1:20] & QT[3169, ] > 0
fit <- lm(QT[3169, agri] - QT[2147, agri] ~ 0 + QT[2366, agri] + QT[2293, agri])
round(coef(fit), 1)
add("Implied GWP CH4", coef(fit)[[1]], "kg CO2-eq/kg", "05 block 3")
add("Implied GWP N2O", coef(fit)[[2]], "kg CO2-eq/kg", "05 block 3")


# ---- 4. Cattle and soy chains; pasture -------------------------------
# Where a country-sector sells: to each buyer (A[i, j] x_j) and to final demand
sales_of <- function(i) list(inter = A[i, ] * x, fd = FD[i, ])
chain <- function(ctr) {
  i <- pos(ctr, "Raising of cattle"); s <- sales_of(i)
  c(to_final_demand = sum(s$fd) / x[i],
    of_which_domestic = sum(s$fd[fd_ctr == ctr]) / sum(s$fd),
    to_beef = unname(s$inter[pos(ctr, "Beef meat")]) / x[i])
}
round(sapply(c("BRA", "ARG", "URY"), chain), 3)
add("BRA cattle: share sold to final demand", chain("BRA")[["to_final_demand"]], "share", "05 block 4")
add("BRA cattle: share sold to BRA beef", chain("BRA")[["to_beef"]], "share", "05 block 4")
add("ARG cattle: share sold to final demand", chain("ARG")[["to_final_demand"]], "share", "05 block 4")

i_soy <- pos("BRA", "Growing leguminous crops and oil seeds"); s <- sales_of(i_soy)
in_ctr <- function(sec, ctr) labels$IO[, 3] == sec & labels$IO[, 1] == ctr
soy <- c(BRA_crushers   = sum(s$inter[in_ctr("Vegetable oils and fats", "BRA")]),
         BRA_vegetables = sum(s$inter[in_ctr("Vegetable products", "BRA")]),
         CHN_crushers   = sum(s$inter[in_ctr("Vegetable oils and fats", "CHN")]),
         CHN_final      = sum(s$fd[fd_ctr == "CHN"])) / x[i_soy]
round(soy, 3)
for (k in names(soy)) add(paste("BRA soy: share sold to", k), soy[[k]], "share", "05 block 4")

by_sec(375, arg); by_sec(375, ury); by_sec(375, bra)          # pasture by sector
add("ARG pasture in sheep and goats, share", QT[375, pos("ARG", "Raising of sheep and goats")] / sum(QT[375, arg]), "share", "05 block 4")
add("URY pasture in sheep and goats, share", QT[375, pos("URY", "Raising of sheep and goats")] / sum(QT[375, ury]), "share", "05 block 4")
add("BRA pasture in cattle, share", QT[375, pos("BRA", "Raising of cattle")] / sum(QT[375, bra]), "share", "05 block 4")


# ---- 5. Primary energy: where GLORIA puts it --------------------------
# Energy is counted at extraction: oil and gas in the extraction sector,
# solid biofuels (row 382) all in forestry
by_sec(380, bra); by_sec(382, bra); by_sec(382, arg)
add("Solid biofuels, share of energy M->EU",
    balances["en_biofuel", "M_to_EU"] / balances["energy", "M_to_EU"], "share", "05 block 5")
add("Oil and gas, share of energy M->EU",
    balances["en_oilgas", "M_to_EU"] / balances["energy", "M_to_EU"], "share", "05 block 5")


# ---- 6. Value added against IBGE and OECD TiVA ----------------------
j_iron <- pos("BRA", "Iron ores")
add("BRA iron ore: output", x[j_iron] / 1e6, "bn US$", "05 block 6")
add("BRA iron ore: VA / output", sum(VA[, j_iron]) / x[j_iron], "share", "05 block 6")
add("BRA total VA", sum(VA[, bra]) / 1e6, "bn US$", "05 block 6")

# Domestic VA in foreign final demand (as OECD TiVA FFD_DVA)
dva_in <- function(ctr, fd_cols) {
  ly <- as.vector(L %*% rowSums(FD[, fd_cols, drop = FALSE]))
  sum((p["va_off", ] * ly)[labels$IO[, 1] == ctr]) / 1e6
}
add("BRA VA in foreign final demand", dva_in("BRA", fd_ctr != "BRA"), "bn US$", "05 block 6")
add("BRA VA in EU27 final demand",    dva_in("BRA", group_FD == "EU"), "bn US$", "05 block 6")
add("ARG VA in EU27 final demand",    dva_in("ARG", group_FD == "EU"), "bn US$", "05 block 6")
# Brazilian metal ores (sectors 28-36) in foreign final demand, against OECD TiVA B07
ly_for <- as.vector(L %*% rowSums(FD[, fd_ctr != "BRA"]))
metal  <- bra & labels$IO[, 3] %in% sectors[28:36]
add("BRA metal ores VA in foreign final demand", sum((p["va_off", ] * ly_for)[metal]) / 1e6, "bn US$", "05 block 6")

# Components of the VA embodied in each direction (who gets the VA; Marta)
va_comp <- sapply(seq_len(nrow(VA)), function(k) {
  f <- rowsum(VA[k, ] * x_inv * LY, group_IO)
  c(M_to_EU = f["Mercosur", "EU"], EU_to_M = f["EU", "Mercosur"]) })
colnames(va_comp) <- labels$VA[, ncol(labels$VA)]
round(100 * va_comp / rowSums(va_comp), 1)          # % of VA in each direction

# The same for Mercosur -> EU by country: where do the taxes on production come from?
va_ctr <- sapply(seq_len(nrow(VA)), function(k)
  rowsum(VA[k, merc] * x_inv[merc] * LY[merc, "EU"], labels$IO[merc, 1])[, 1])
colnames(va_ctr) <- colnames(va_comp)
round(va_ctr / 1e6, 2)                              # bn US$
round(100 * va_ctr / rowSums(va_ctr), 1)            # % of each country's VA in EU final demand


# ---- 7. Key numbers --------------------------------------------------
for (r in c("material", "mat_bio", "mat_met", "land_agri", "land_crop", "energy",
            "en_oilgas", "en_biofuel", "en_coal", "en_nuclear", "ghg", "co2_fos", "ch4")) {
  add(paste("Footprint M->EU,", r), balances[r, "M_to_EU"], unit_of(r), "03 block 3")
  add(paste("Footprint EU->M,", r), balances[r, "EU_to_M"], unit_of(r), "03 block 3")
  add(paste("Ratio M->EU / EU->M,", r), balances[r, "ratio"], "x", "03 block 3")
  add(paste("VA per unit, EU over Mercosur,", r),
      ratios[ratios$va == "va_off" & ratios$indicator == r, "EU_over_M"], "x", "03 block 3")
  add(paste("Share of the EU footprint extracted in the Mercosur,", r),
      C[[r]]["Mercosur", "EU"] / sum(C[[r]][, "EU"]), "share", "03 block 2")
  add(paste("Share of Mercosur extraction pulled by EU / China final demand,", r),
      paste(round(C[[r]]["Mercosur", c("EU", "China")] / sum(C[[r]]["Mercosur", ]), 3), collapse = " / "),
      "share", "03 block 2")
}
add("VA M->EU", va_flows["M_to_EU", "va_off"] / 1e6, "bn US$", "03 block 3")
add("VA EU->M", va_flows["EU_to_M", "va_off"] / 1e6, "bn US$", "03 block 3")
# VAX ratio: VA absorbed in the partner's final demand over gross exports
# (Johnson & Noguera 2012, Def. 2, p. 226)
add("VAX ratio M->EU", va_flows["M_to_EU", "va_off"] / sum(ex_ME), "share", "05 block 7")
add("VAX ratio EU->M", va_flows["EU_to_M", "va_off"] / sum(ex_EM), "share", "05 block 7")
for (r in c("material", "mat_met", "land_agri", "energy"))
  add(paste("Third-country share of content M->EU / EU->M,", r),
      paste(round(third_share[, r], 3), collapse = " / "), "share", "03 block 4")
for (r in rownames(dec_tab)) {
  add(paste("Composition share of the gap, 10 groups,", r), dec_tab[r, "share_composition"], "share", "04 block 3")
  add(paste("Composition share of the gap, 120 sectors,", r), dec120[r, "share_composition"], "share", "04 block 3")
}
imp <- function(v, col) sum(v$by_sector[[col]]) / sum(v$by_sector$exports)
add("Imported inputs in exports M->EU, total / direct",
    paste(round(imp(vs_M, "imp_total"), 3), round(imp(vs_M, "imp_direct"), 3), sep = " / "), "share", "04 block 4")
add("Imported inputs in exports EU->M, total / direct",
    paste(round(imp(vs_E, "imp_total"), 3), round(imp(vs_E, "imp_direct"), 3), sep = " / "), "share", "04 block 4")

key_numbers <- do.call(rbind, key)
num <- suppressWarnings(as.numeric(key_numbers$value))
key_numbers$value <- ifelse(is.na(num), key_numbers$value, as.character(signif(num, 4)))
key_numbers
write.csv(key_numbers, paste0(out.path, "05_key_numbers_2019.csv"), row.names = FALSE)