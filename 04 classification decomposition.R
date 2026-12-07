# ============================================================
# 04_classification_decomposition.R
# Part A, steps 7-8 of the plan:
#   1. sector classifications (codigo/classificacao_setores_proposta.csv):
#      OECD-based decomposition groups (Kaio, main), the same with
#      agriculture + agro-industry merged (variant), GIC groups (Marta,
#      provisional mapping)
#   2. composition of bilateral exports by group: gross exports, VA and
#      resources embodied (own bloc, rule A)
#   3. decomposition of the gap in VA per unit of resource (H3):
#      composition effect + within-group effect (midpoint shift-share);
#      3b. the same with the 120 sectors, and where the within effect comes from;
#      3c. the three sectors that mix GIC groups (51, 70, 89): weight and robustness
#   4. foreign inputs in bilateral exports (Marta's version): imported
#      intermediates embodied in exports, direct and indirect, by origin
#      (vertical specialisation, as in Costa, Castilho & Anyul 2017);
#      4b. revealed comparative advantage (VCR) and contribution to the
#      balance (CS), by GIC group and by decomposition group
#   5. save (~/work/results/)
#
# Blocks 1-3 only need the results of script 03 (read from disk).
# Block 4 needs labels, sectors, group_IO (script 01), e_ME, e_EM
# (script 01, block 4) and A (script 02, or readRDS); 4b also x, x_row,
# FD and exp_dest (script 01).
# Money: thousand US$, 2019, basic prices.
# ============================================================


# ---- 0. Inputs -------------------------------------------------
out.path   <- "~/work/results/"
class.path <- "~/work/MIP/codigo/classificacao_setores_proposta.csv"   # adjust if needed
stopifnot(file.exists(class.path))

res03 <- readRDS(paste0(out.path, "03_results_2019.rds"))
exp_M <- res03$exp_M          # Mercosur sectors exporting to the EU (480 rows)
exp_E <- res03$exp_E          # EU sectors exporting to the Mercosur (3,240 rows)

cls <- read.csv(class.path, stringsAsFactors = FALSE, encoding = "UTF-8")
stopifnot(nrow(cls) == 120, cls$n == 1:120)
if (exists("sectors")) stopifnot(identical(trimws(cls$sector), trimws(sectors)))   # same order as GLORIA


# ---- 1. Classifications for each exporting sector ----------------
# Each row of exp_M / exp_E is a country-sector; its sector name gives
# the row of the classification table.
schemes <- c(kaio      = "grupo_decomposicao",    # 10 groups (OECD-based)
             kaio_agro = "grupo_variante_agro",   # agriculture + agro-industry merged
             marta     = "gic_provisorio",        # GIC groups (provisional) + services
             ocde      = "ocde")                  # OECD R&D intensity, 5 groups (+ not classified)
attach_groups <- function(d) {
  k <- match(d$sector, cls$sector)
  stopifnot(!anyNA(k))
  for (s in names(schemes)) d[[paste0("g_", s)]] <- cls[[schemes[s]]][k]
  d
}
exp_M <- attach_groups(exp_M)
exp_E <- attach_groups(exp_E)
table(exp_M$g_kaio)                   # number of Mercosur country-sectors per group


# ---- 2. Composition by group -------------------------------------
# Shares of gross exports, own VA and own resource content, by group.
resources <- c("mat_bio", "mat_met", "land_agri", "land_crop", "energy", "ghg", "ch4", "co2_fos",
               "material")
va <- "va_off_own"                    # official VA (plan 9, item 3); va_res_own as robustness

composition <- function(d, scheme) {
  g   <- d[[paste0("g_", scheme)]]
  cols <- c("exports", va, paste0(resources, "_own"))
  tab <- rowsum(as.matrix(d[, cols]), g)
  sweep(tab, 2, colSums(tab), "/")    # share of each group in each column
}
comp_kaio <- list(M_to_EU = composition(exp_M, "kaio"), EU_to_M = composition(exp_E, "kaio"))
show <- c("exports", va, "mat_bio_own", "mat_met_own", "land_agri_own", "energy_own", "ghg_own")
round(100 * comp_kaio$M_to_EU[, show], 1)
round(100 * comp_kaio$EU_to_M[, show], 1)


# ---- 3. Decomposition of the gap in VA per unit of resource (H3) --
# For resource r, each bloc's ratio is R = VA / resource of its exports
# to the other bloc = sum_g w_g * r_g, with
#   w_g = share of group g in the resource embodied in the exports,
#   r_g = VA / resource of group g.
# Gap = R_EU - R_M = composition + within (midpoint weights, no residual):
#   composition = sum_g (w_g^EU - w_g^M) * (r_g^EU + r_g^M) / 2
#   within      = sum_g (w_g^EU + w_g^M) / 2 * (r_g^EU - r_g^M)
# r_g is exact wherever the group has some resource. Groups with a very
# small weight on one side (< tol x the largest weight) are flagged: their
# r_g rests on a tiny denominator and can blow up the within effect (plan
# 5.3, step 8: merge them with a neighbour group). If a group has no
# resource at all on one side, r_g takes the other side's value; then the
# VA of that group drops out and the residual is no longer zero (reported).
decompose <- function(r, scheme, va_col = va, tol = 1e-3) {
  agg <- function(d) {
    g <- d[[paste0("g_", scheme)]]
    cbind(va = rowsum(d[[va_col]], g)[, 1], res = rowsum(d[[paste0(r, "_own")]], g)[, 1])
  }
  aM <- agg(exp_M); aE <- agg(exp_E)
  groups <- union(rownames(aM), rownames(aE))
  get <- function(a, col) { v <- setNames(rep(0, length(groups)), groups); v[rownames(a)] <- a[, col]; v }
  vaM <- get(aM, "va"); resM <- get(aM, "res")
  vaE <- get(aE, "va"); resE <- get(aE, "res")
  
  wM <- resM / sum(resM); wE <- resE / sum(resE)
  flag <- wM < tol * max(wM) | wE < tol * max(wE)
  rM <- ifelse(resM > 0, vaM / resM, NA)
  rE <- ifelse(resE > 0, vaE / resE, NA)
  rM[is.na(rM)] <- rE[is.na(rM)]; rE[is.na(rE)] <- rM[is.na(rE)]
  rM[is.na(rM)] <- 0; rE[is.na(rE)] <- 0          # group with no resource on either side
  
  R_M <- sum(vaM) / sum(resM); R_E <- sum(vaE) / sum(resE)
  comp   <- (wE - wM) * (rE + rM) / 2
  within <- (wE + wM) / 2 * (rE - rM)
  by_group <- data.frame(group = groups, w_M = wM, w_EU = wE, r_M = rM, r_EU = rE,
                         composition = comp, within = within, flagged = flag,
                         row.names = NULL)
  summary <- c(R_M = R_M, R_EU = R_E, gap = R_E - R_M,
               composition = sum(comp), within = sum(within),
               residual = (R_E - R_M) - sum(comp) - sum(within),
               share_composition = sum(comp) / (R_E - R_M))
  list(summary = summary, by_group = by_group)
}

# Main: Kaio groups, each resource
dec_kaio <- lapply(resources, decompose, scheme = "kaio"); names(dec_kaio) <- resources
dec_tab  <- t(sapply(dec_kaio, `[[`, "summary"))
round(dec_tab, 4)                              # residual should be ~0 (see block 3 note)
dec_tab[abs(dec_tab[, "residual"]) > 1e-8 * abs(dec_tab[, "gap"]), , drop = FALSE]   # resources with a residual
sapply(dec_kaio, function(d) paste(d$by_group$group[d$by_group$flagged], collapse = "; "))   # flagged groups

# Detail for one resource (biomass), to read group by group
dec_kaio$mat_bio$by_group

# Robustness: other groupings and residual VA
share_comp <- sapply(c("kaio", "kaio_agro", "marta", "ocde"), function(s)
  sapply(resources, function(r) decompose(r, s)$summary["share_composition"]))
rownames(share_comp) <- resources
round(share_comp, 3)                           # share of the gap explained by composition
share_comp_res <- sapply(resources, function(r)
  decompose(r, "kaio", va_col = "va_res_own")$summary["share_composition"])
round(share_comp_res, 3)                       # same, residual VA


# -- 3b. Robustness: each of the 120 sectors as its own group ------
# Upper bound for the composition effect at the detail GLORIA allows.
# Sectors with an almost-zero weight on one side can inflate the within
# effect (tiny denominators): read the flagged ones before trusting a
# number (it happens for CH4, plan 5.6).
exp_M$g_sector <- exp_M$sector; exp_E$g_sector <- exp_E$sector
dec120 <- t(sapply(resources, function(r) decompose(r, "sector")$summary))
round(dec120[, c("gap", "composition", "within", "residual", "share_composition")], 3)

# Where the within-sector effect comes from: the sectors with the largest
# contribution, their weights on each side and their VA per unit of
# resource (r_M, r_EU)
top_within <- function(r, n = 8) {
  b <- decompose(r, "sector")$by_group
  b$within_share <- b$within / sum(b$within)
  b <- b[order(-abs(b$within)), ]
  head(b[, c("group", "w_M", "w_EU", "r_M", "r_EU", "within", "within_share", "flagged")], n)
}
top_within("mat_bio")
top_within("land_agri")
top_within("mat_met")
top_within("energy")
top_within("ch4")

# What each bloc sells inside the agro-industry group (billion US$)
agro <- grep("^6 ", unique(exp_M$g_kaio), value = TRUE)
round(sort(tapply(exp_M$exports[exp_M$g_kaio == agro], exp_M$sector[exp_M$g_kaio == agro], sum),
           decreasing = TRUE) / 1e6, 2)
round(sort(tapply(exp_E$exports[exp_E$g_kaio == agro], exp_E$sector[exp_E$g_kaio == agro], sum),
           decreasing = TRUE) / 1e6, 2)

# -- 3c. Robustness: the three GLORIA sectors that mix GIC groups ---
# 51 sugar (CA) with cocoa and chocolate (IT); 70 soaps and cosmetics (IT),
# paints (CI and IT), other chemicals (IT) and pesticides (IN); 89 repair
# of machinery (not in the GIC lists). Each sits in the group of its
# larger part (observacao column of the classification table). Two checks:
# their weight in bilateral trade, and whether moving them changes the
# share of the gap explained by composition (GIC groups).
doubt <- cls$sector[c(51, 70, 89)]
w_doubt <- sapply(list(M_to_EU = exp_M, EU_to_M = exp_E), function(d)
  sapply(doubt, function(s) c(exports = sum(d$exports[d$sector == s]) / sum(d$exports),
                              va      = sum(d[[va]][d$sector == s])    / sum(d[[va]]))))
rownames(w_doubt) <- paste(rep(c(51, 70, 89), each = 2), c("exports", "va"))
round(100 * w_doubt, 2)               # % of bilateral exports and of own VA, each direction

alt <- list(s51_IT = c("51" = "IT Industria tradicional"),
            s70_IN = c("70" = "IN Industria inovativa"),
            s70_CI = c("70" = "CI Commodities industriais"),
            s89_IT = c("89" = "IT Industria tradicional"))
alt$all <- c(alt$s51_IT, alt$s70_IN, alt$s89_IT)
stopifnot(unlist(alt) %in% cls$gic_provisorio)
for (a in names(alt)) {
  g <- cls$gic_provisorio
  g[as.integer(names(alt[[a]]))] <- alt[[a]]
  exp_M[[paste0("g_", a)]] <- g[match(exp_M$sector, cls$sector)]
  exp_E[[paste0("g_", a)]] <- g[match(exp_E$sector, cls$sector)]
}
share_comp_gic <- sapply(c("marta", names(alt)), function(s)
  sapply(resources, function(r) decompose(r, s)$summary["share_composition"]))
rownames(share_comp_gic) <- resources
round(share_comp_gic, 3)              # first column = GIC as in the table


# ---- 4. Foreign inputs in bilateral exports (Marta's version) ------
# Imported intermediates embodied in the exports of a bloc, by origin:
#   direct   = inputs the exporting sector itself buys from outside the bloc
#            = A[out, own] e
#   total    = imported inputs bought anywhere in the bloc's chain
#            = A[out, own] L_D e,  with L_D = (I - A[own, own])^-1
#   indirect = total - direct
# total / exports = vertical specialisation (Costa, Castilho & Anyul 2017:
# EV = s'M (I - A^D)^-1 e / s'e), with the bloc as "domestic economy".
# Imports are valued in full (gross), so they include VA that originally
# came from the exporting bloc itself (reported as its own origin group).
vs <- function(own, e, label) {
  out <- setdiff(seq_along(e), own)
  LD  <- solve(diag(length(own)) - A[own, own])
  e_o <- e[own]
  dir <- as.vector(A[out, own] %*% e_o)                 # by foreign country-sector
  totv <- as.vector(A[out, own] %*% (LD %*% e_o))
  origin <- group_IO[out]
  by_origin <- rbind(direct = tapply(dir, origin, sum), total = tapply(totv, origin, sum))
  by_origin <- rbind(by_origin, indirect = by_origin["total", ] - by_origin["direct", ])
  # by exporting sector (multipliers x exports), for the group tables
  m_dir <- colSums(A[out, own])                          # direct imported inputs per $ of output
  m_tot <- as.vector(m_dir %*% LD)                       # total, per $ of final output of the bloc
  sec <- data.frame(ctr = labels$IO[own, 1], sector = labels$IO[own, 3], exports = e_o,
                    imp_direct = m_dir * e_o, imp_total = m_tot * e_o)
  stopifnot(abs(sum(sec$imp_total) - sum(totv)) < 1e-6 * sum(totv))
  cat(label, ": exports", round(sum(e_o) / 1e6, 1), "bn US$; imported inputs",
      round(100 * sum(totv) / sum(e_o), 1), "% (direct", round(100 * sum(dir) / sum(e_o), 1), "%)\n")
  list(by_origin = by_origin, by_sector = sec)
}
merc <- which(group_IO == "Mercosur"); eu <- which(group_IO == "EU")
vs_M <- vs(merc, e_ME, "Mercosur -> EU")
vs_E <- vs(eu,   e_EM, "EU -> Mercosur")
gc()

round(vs_M$by_origin / 1e6, 2)       # billion US$, by origin group
round(vs_E$by_origin / 1e6, 2)

# By GIC group (Marta) and by OECD group: share of imported inputs in exports
vs_by_group <- function(v, scheme) {
  d <- attach_groups(v$by_sector)
  tab <- rowsum(as.matrix(d[, c("exports", "imp_direct", "imp_total")]), d[[paste0("g_", scheme)]])
  cbind(exports_bn = tab[, "exports"] / 1e6,
        direct_pct = 100 * tab[, "imp_direct"] / tab[, "exports"],
        total_pct  = 100 * tab[, "imp_total"]  / tab[, "exports"])
}
round(vs_by_group(vs_M, "marta"), 1)
round(vs_by_group(vs_E, "marta"), 1)

# Comparison with the MRIO measure of script 03 (VA from third countries,
# global L): same order of magnitude expected, not the same number
c(MRIO_third_VA_M_to_EU = sum(exp_M$va_off_third) / sum(exp_M$exports),
  VS_total_M_to_EU      = sum(vs_M$by_sector$imp_total) / sum(vs_M$by_sector$exports))


# ---- 4b. Revealed comparative advantage and contribution to the balance --
# Trade indicators of class 6 (Marta's version), with GLORIA's gross trade
# flows (goods and services, basic prices), by GIC group and by the 10
# decomposition groups. Formulas: Holland & Xavier (2005, Annex 1, p. 104-105).
#   VCR_k = (X_ik / X_i) / (X_wk / X_w)            (Balassa)
#   CS_k  = S1 - S2, S1 = 100 (X_k - M_k) / [(X + M) / 2],
#                    S2 = 100 (X - M) / [(X + M) / 2] * (X_k + M_k) / (X + M)
# Holland & Xavier multiply CS by 1000 / GDP (Lafay); left out here: it
# changes the scale, not the sign or the ranking. CS sums to zero over k.
# Needs labels, x_row, FD, exp_dest, group_IO (script 01), A (script 02).
if (!exists("exp_dest")) exp_dest <- readRDS(paste0(out.path, "exp_dest_2019.rds"))   # saved by 02
if (!exists("x_row")) x_row <- x      # GLORIA's x differs from x_row by ~0.001% (rounding)
ctr    <- labels$IO[, 1]
fd_ctr <- labels$FD[, 1]
dom <- numeric(length(ctr))           # sales inside the producing country
for (cc in unique(ctr)) {
  i <- which(ctr == cc)
  dom[i] <- as.vector(A[i, i] %*% x[i]) + rowSums(FD[i, fd_ctr == cc, drop = FALSE])
}
x_extra <- x_row - dom                # exports to other countries, each country-sector
stopifnot(min(x_extra) > -1e-6 * max(x_row))

grp5 <- colnames(exp_dest)
extra_bloc <- function(b) rowSums(exp_dest[, setdiff(grp5, b), drop = FALSE]) * (group_IO == b)
X_M <- extra_bloc("Mercosur")         # Mercosur exports outside the Mercosur
X_E <- extra_bloc("EU")
eu_imp <- exp_dest[, "EU"] * (group_IO != "EU")   # what the EU buys from outside, by supplier

g_of <- function(scheme) cls[[schemes[scheme]]][match(labels$IO[, 3], cls$sector)]
by_g <- function(v, scheme) tapply(v, g_of(scheme), sum)
vcr <- function(num, ref, scheme) { a <- by_g(num, scheme); b <- by_g(ref, scheme)
(a / sum(a)) / (b / sum(b)) }
cs <- function(Xv, Mv, scheme) {
  Xk <- by_g(Xv, scheme); Mk <- by_g(Mv, scheme); X <- sum(Xk); M <- sum(Mk)
  S1 <- 100 * (Xk - Mk) / ((X + M) / 2)
  S2 <- 100 * (X - M) / ((X + M) / 2) * (Xk + Mk) / (X + M)
  S1 - S2
}
trade_ind <- function(scheme) {
  out <- cbind(share_M_to_EU  = 100 * by_g(e_ME, scheme) / sum(e_ME),
               share_EU_to_M  = 100 * by_g(e_EM, scheme) / sum(e_EM),
               VCR_M_world    = vcr(X_M,  x_extra, scheme),   # Mercosur in world exports
               VCR_EU_world   = vcr(X_E,  x_extra, scheme),
               VCR_M_EUmarket = vcr(e_ME, eu_imp,  scheme),   # Mercosur among the EU's suppliers
               CS_M_vs_EU     = cs(e_ME, e_EM, scheme))       # Mercosur's bilateral balance with the EU
  stopifnot(abs(sum(out[, "CS_M_vs_EU"])) < 1e-8)
  out
}
trade_gic  <- trade_ind("marta")
trade_kaio <- trade_ind("kaio")
round(trade_gic, 2)
round(trade_kaio, 2)


# ---- 5. Save -----------------------------------------------------
saveRDS(list(composition = comp_kaio, dec_kaio = dec_kaio, dec_tab = dec_tab,
             share_comp = share_comp, share_comp_res = share_comp_res, dec120 = dec120,
             w_doubt = w_doubt, share_comp_gic = share_comp_gic,
             trade_gic = trade_gic, trade_kaio = trade_kaio,
             vs_M = vs_M, vs_E = vs_E),
        paste0(out.path, "04_results_2019.rds"))
write.csv(dec_tab, paste0(out.path, "04_decomposition_kaio_2019.csv"))
write.csv(do.call(rbind, lapply(names(dec_kaio), function(r)
  cbind(resource = r, dec_kaio[[r]]$by_group))),
  paste0(out.path, "04_decomposition_by_group_2019.csv"), row.names = FALSE)