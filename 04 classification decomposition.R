# ============================================================
# 04_classification_decomposition.R
# 1. sector groups, 2. composition of bilateral exports,
# 3. decomposition of the gap in VA per unit of resource (H3),
# 4. imported inputs in bilateral exports, 5. VCR and contribution to
# the trade balance (Marta's version).
# Blocks 1-3 need only the saved results of 03; blocks 4-5 need the
# objects of 01 and 02 in memory (A, labels, group_IO, ex_ME, ex_EM,
# exp_dest, exports).
# ============================================================

out.path   <- "~/work/results/"
class.path <- "~/work/MIP/classificacao_setores_proposta.csv"

res03 <- readRDS(paste0(out.path, "03_results_2019.rds"))
exp_M <- res03$exp_M          # Mercosur sectors selling to the EU
exp_E <- res03$exp_E          # EU sectors selling to the Mercosur

cls <- read.csv(class.path, stringsAsFactors = FALSE, encoding = "UTF-8")
stopifnot(nrow(cls) == 120, cls$n == 1:120)


# ---- 1. Sector groups ------------------------------------------
schemes <- c(kaio      = "grupo_decomposicao",    # 10 groups (main, Kaio)
             kaio_agro = "grupo_variante_agro",   # agriculture and agro-industry together
             marta     = "gic_provisorio",        # GIC groups (main, Marta)
             ocde      = "ocde")                  # OECD R&D intensity
attach_groups <- function(d) {
  k <- match(d$sector, cls$sector)
  stopifnot(!anyNA(k))
  for (s in names(schemes)) d[[paste0("g_", s)]] <- cls[[schemes[s]]][k]
  d
}
exp_M <- attach_groups(exp_M)
exp_E <- attach_groups(exp_E)


# ---- 2. Composition by group -----------------------------------
# Share of each group in gross exports, own VA and own resource content
resources <- c("mat_bio", "mat_met", "land_agri", "land_crop", "energy",
               "ghg", "ch4", "co2_fos", "material")
va <- "va_off_own"

composition <- function(d, scheme) {
  cols <- c("exports", va, paste0(resources, "_own"))
  tab  <- rowsum(as.matrix(d[, cols]), d[[paste0("g_", scheme)]])
  sweep(tab, 2, colSums(tab), "/")
}
comp_kaio <- list(M_to_EU = composition(exp_M, "kaio"), EU_to_M = composition(exp_E, "kaio"))
show <- c("exports", va, "mat_bio_own", "mat_met_own", "land_agri_own", "energy_own")
round(100 * comp_kaio$M_to_EU[, show], 1)
round(100 * comp_kaio$EU_to_M[, show], 1)


# ---- 3. Decomposition of the gap in VA per unit (H3) -------------
# rho = VA / resource of each bloc's exports = sum_g w_g rho_g
#   w_g:   share of group g in the resource embodied in the exports
#   rho_g: VA per unit of resource in group g
# rho_EU - rho_M = composition + within, with averages of the two blocs
# (Johnson & Noguera 2012, eq. 13, p. 232):
#   composition = sum_g (w_EU - w_M) * (rho_g_EU + rho_g_M) / 2
#   within      = sum_g (w_EU + w_M) / 2 * (rho_g_EU - rho_g_M)
decompose <- function(r, scheme, va_col = va) {
  agg <- function(d) {
    g <- d[[paste0("g_", scheme)]]
    cbind(va = tapply(d[[va_col]], g, sum), res = tapply(d[[paste0(r, "_own")]], g, sum))
  }
  aM <- agg(exp_M); aE <- agg(exp_E)
  groups <- union(rownames(aM), rownames(aE))
  aM <- aM[match(groups, rownames(aM)), ]; aE <- aE[match(groups, rownames(aE)), ]
  aM[is.na(aM)] <- 0; aE[is.na(aE)] <- 0          # group absent on one side
  
  wM <- aM[, "res"] / sum(aM[, "res"]); wE <- aE[, "res"] / sum(aE[, "res"])
  rhoM <- ifelse(aM[, "res"] > 0, aM[, "va"] / aM[, "res"], NA)
  rhoE <- ifelse(aE[, "res"] > 0, aE[, "va"] / aE[, "res"], NA)
  rhoM[is.na(rhoM)] <- rhoE[is.na(rhoM)]; rhoE[is.na(rhoE)] <- rhoM[is.na(rhoE)]   # no resource on one side
  rhoM[is.na(rhoM)] <- 0; rhoE[is.na(rhoE)] <- 0
  
  comp   <- (wE - wM) * (rhoE + rhoM) / 2
  within <- (wE + wM) / 2 * (rhoE - rhoM)
  rho_M <- sum(aM[, "va"]) / sum(aM[, "res"]); rho_E <- sum(aE[, "va"]) / sum(aE[, "res"])
  # tiny weight on one side: rho_g rests on an almost-zero denominator
  small <- wM < 1e-3 * max(wM) | wE < 1e-3 * max(wE)
  list(summary = c(rho_M = rho_M, rho_EU = rho_E, gap = rho_E - rho_M,
                   composition = sum(comp), within = sum(within),
                   residual = (rho_E - rho_M) - sum(comp) - sum(within),
                   share_composition = sum(comp) / (rho_E - rho_M)),
       by_group = data.frame(group = groups, w_M = wM, w_EU = wE, rho_g_M = rhoM, rho_g_EU = rhoE,
                             composition = comp, within = within, small_weight = small,
                             row.names = NULL))
}

dec_kaio <- lapply(resources, decompose, scheme = "kaio"); names(dec_kaio) <- resources
dec_tab  <- t(sapply(dec_kaio, `[[`, "summary"))
round(dec_tab, 3)                        # residual should be 0
dec_kaio$mat_bio$by_group

# Robustness: other groupings, residual VA, and the 120 sectors as groups
share_comp <- sapply(names(schemes), function(s)
  sapply(resources, function(r) decompose(r, s)$summary["share_composition"]))
rownames(share_comp) <- resources
share_comp_res <- sapply(resources, function(r)
  decompose(r, "kaio", va_col = "va_res_own")$summary["share_composition"])
exp_M$g_sector <- exp_M$sector; exp_E$g_sector <- exp_E$sector
dec120 <- t(sapply(resources, function(r) decompose(r, "sector")$summary))
round(cbind(share_comp, va_res = share_comp_res, sectors_120 = dec120[, "share_composition"]), 3)

# Where the within effect comes from (120 sectors)
top_within <- function(r, n = 8) {
  b <- decompose(r, "sector")$by_group
  b$within_share <- b$within / sum(b$within)
  head(b[order(-abs(b$within)), c("group", "w_M", "w_EU", "rho_g_M", "rho_g_EU", "within_share", "small_weight")], n)
}
top_within("mat_bio")
top_within("land_agri")

# What each bloc sells inside agro-industry (billion US$)
agro <- function(d) {
  k <- grepl("^6 ", d$g_kaio)
  round(sort(tapply(d$exports[k], d$sector[k], sum), decreasing = TRUE) / 1e6, 2)
}
agro(exp_M); agro(exp_E)


# -- 3b. The three GLORIA sectors that mix GIC groups ---------------
# 51 sugar (CA) with cocoa and chocolate (IT); 70 soaps, paints and other
# chemicals (IT) with pesticides (IN); 89 repair of machinery, a service
# with no NCM product, kept with services. Weight in trade, and the
# composition share if each is moved.
doubt <- cls$sector[c(51, 70, 89)]
w_doubt <- sapply(list(M_to_EU = exp_M, EU_to_M = exp_E), function(d)
  sapply(doubt, function(s) sum(d$exports[d$sector == s]) / sum(d$exports)))
round(100 * w_doubt, 2)                  # % of bilateral exports

alt <- list(s51_IT = c("51" = "IT Industria intensiva em trabalho"),
            s70_IN = c("70" = "IN Industria intensiva em inovacao"),
            s70_CI = c("70" = "CI Commodities industriais"),
            s89_IN = c("89" = "IN Industria intensiva em inovacao"))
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
round(share_comp_gic, 3)


# ---- 4. Imported inputs in bilateral exports ----------------------
# Vertical specialisation with the bloc as the domestic economy
# (Costa, Castilho & Anyul 2017): EV = s'M (I - A_D)^-1 ex / s'ex
#   direct   = A[out, own] ex       inputs the exporting sector buys abroad
#   total    = A[out, own] L_D ex   imported inputs anywhere in the bloc's chain
#   indirect = total - direct
merc <- which(group_IO == "Mercosur"); eu <- which(group_IO == "EU")
vs <- function(own, ex) {
  out <- setdiff(seq_along(ex), own)
  LD  <- solve(diag(length(own)) - A[own, own])     # domestic Leontief inverse of the bloc
  m_dir <- colSums(A[out, own])                     # imported inputs per $ of output
  m_tot <- as.vector(m_dir %*% LD)
  dir <- as.vector(A[out, own] %*% ex[own])
  tot <- as.vector(A[out, own] %*% (LD %*% ex[own]))
  by_origin <- rbind(direct = tapply(dir, group_IO[out], sum),
                     total  = tapply(tot, group_IO[out], sum))
  list(by_origin = rbind(by_origin, indirect = by_origin["total", ] - by_origin["direct", ]),
       by_sector = data.frame(ctr = labels$IO[own, 1], sector = labels$IO[own, 3],
                              exports = ex[own], imp_direct = m_dir * ex[own],
                              imp_total = m_tot * ex[own]))
}
vs_M <- vs(merc, ex_ME)
vs_E <- vs(eu,   ex_EM)
share <- function(v) 100 * colSums(v$by_sector[, c("imp_direct", "imp_total")]) / sum(v$by_sector$exports)
rbind(M_to_EU = share(vs_M), EU_to_M = share(vs_E))     # % of exports
round(vs_M$by_origin / 1e6, 2)                            # billion US$, by origin
round(vs_E$by_origin / 1e6, 2)

vs_by_group <- function(v, scheme) {
  d <- attach_groups(v$by_sector)
  tab <- rowsum(as.matrix(d[, c("exports", "imp_direct", "imp_total")]), d[[paste0("g_", scheme)]])
  cbind(exports_bn = tab[, "exports"] / 1e6,
        direct_pct = 100 * tab[, "imp_direct"] / tab[, "exports"],
        total_pct  = 100 * tab[, "imp_total"]  / tab[, "exports"])
}
round(vs_by_group(vs_M, "marta"), 1)
round(vs_by_group(vs_E, "marta"), 1)


# ---- 5. VCR and contribution to the trade balance ----------------
# Holland & Xavier (2005, Annex 1, p. 104-105):
#   VCR_k = (X_ik / X_i) / (X_wk / X_w)                       (Balassa)
#   CS_k  = S1 - S2, S1 = 100 (X_k - M_k) / [(X + M) / 2],
#                    S2 = 100 (X - M) / [(X + M) / 2] * (X_k + M_k) / (X + M)
# CS without the factor 1000 / GDP (scale only). CS sums to zero over k.
# exp_dest and exports come from 01 (in memory, or in 01_trade_2019.rds)
X_M    <- rowSums(exp_dest[, colnames(exp_dest) != "Mercosur"]) * (group_IO == "Mercosur")
X_E    <- rowSums(exp_dest[, colnames(exp_dest) != "EU"]) * (group_IO == "EU")
eu_imp <- exp_dest[, "EU"] * (group_IO != "EU")   # what the EU buys from outside the EU

by_g <- function(v, scheme) tapply(v, cls[[schemes[scheme]]][match(labels$IO[, 3], cls$sector)], sum)
vcr  <- function(num, ref, scheme) { a <- by_g(num, scheme); b <- by_g(ref, scheme)
(a / sum(a)) / (b / sum(b)) }
cs <- function(Xv, Mv, scheme) {
  Xk <- by_g(Xv, scheme); Mk <- by_g(Mv, scheme); X <- sum(Xk); M <- sum(Mk)
  100 * (Xk - Mk) / ((X + M) / 2) - 100 * (X - M) / ((X + M) / 2) * (Xk + Mk) / (X + M)
}
trade_ind <- function(scheme) {
  out <- cbind(share_M_to_EU  = 100 * by_g(ex_ME, scheme) / sum(ex_ME),
               share_EU_to_M  = 100 * by_g(ex_EM, scheme) / sum(ex_EM),
               VCR_M_world    = vcr(X_M,  exports, scheme),   # Mercosur in world exports
               VCR_EU_world   = vcr(X_E,  exports, scheme),
               VCR_M_EUmarket = vcr(ex_ME, eu_imp, scheme),          # Mercosur among the EU's suppliers
               CS_M_vs_EU     = cs(ex_ME, ex_EM, scheme))             # Mercosur's balance with the EU
  stopifnot(abs(sum(out[, "CS_M_vs_EU"])) < 1e-8)
  out
}
trade_gic  <- trade_ind("marta");  round(trade_gic, 2)
trade_kaio <- trade_ind("kaio");   round(trade_kaio, 2)


# ---- 6. Save ---------------------------------------------------
saveRDS(list(composition = comp_kaio, dec_kaio = dec_kaio, dec_tab = dec_tab,
             share_comp = share_comp, share_comp_res = share_comp_res, dec120 = dec120,
             w_doubt = w_doubt, share_comp_gic = share_comp_gic,
             vs_M = vs_M, vs_E = vs_E, trade_gic = trade_gic, trade_kaio = trade_kaio),
        paste0(out.path, "04_results_2019.rds"))
write.csv(dec_tab, paste0(out.path, "04_decomposition_2019.csv"))