# ============================================================
# 06_figures.R
# Figures and tables of the two papers, from the saved results of 03 and
# 04 (nothing is recomputed). Labels in English. Each figure in two
# versions: "artigo" (16 cm wide, for the paper) and "slide" (16:9, for
# PowerPoint), as PNG, with a csv of its numbers.
#   figures/kaio/   1 exchange ratio (H1a), 2 VA per unit (H2),
#                   3 decomposition (H3), A1 composition (appendix),
#                   tables 1 and 2
#   figures/marta/  1 gross exports and VA exported (VAX), 2 imported
#                   inputs by origin, 3 composition by GIC group,
#                   5 VA per unit (same as Kaio's 2), tables 2, 4 and 5
# ============================================================

library(ggplot2)

out.path   <- "~/work/results/"
fig.path   <- paste0(out.path, "figures/")
class.path <- "~/work/MIP/classificacao_setores_proposta.csv"   # adjust if needed
for (d in c("kaio", "marta")) dir.create(paste0(fig.path, d), recursive = TRUE, showWarnings = FALSE)

res03 <- readRDS(paste0(out.path, "03_results_2019.rds"))
res04 <- readRDS(paste0(out.path, "04_results_2019.rds"))
cls   <- read.csv(class.path, stringsAsFactors = FALSE, encoding = "UTF-8")


# ---- 0. Palettes, sizes, theme --------------------------------------
# All palettes checked for colour-blind readers and neighbouring colours.
col_M <- "#3c915f"; col_E <- "#4fa6d9"
pal_block  <- c("Mercosur to EU" = col_M, "EU to Mercosur" = col_E)
pal_sector <- c("Agriculture and agro-food"            = "#3c915f",
                "Mining: metal ores"                   = "#4fa6d9",
                "Mining: other"                        = "#e6a654",
                "Manufacturing: low and medium"        = "#d96d90",
                "Manufacturing: medium-high and high"  = "#746fbb",
                "Services"                             = "#95a952")
pal_group4 <- c("Agriculture and agro-food" = "#3c915f", "Manufacturing" = "#746fbb",
                "Services" = "#95a952", "Mining" = "#4fa6d9")
pal_gic <- c("Agriculture and livestock"     = "#3c915f",
             "Agricultural commodities"      = "#e6a654",
             "Petroleum"                     = "#4fa6d9",
             "Industrial commodities"        = "#d96d90",
             "Labour-intensive industry"     = "#746fbb",
             "Innovation-intensive industry" = "#c06b2e",
             "Services"                      = "#95a952")
pal_origin <- c("Partner bloc" = "#3c915f", "China" = "#4fa6d9",
                "USA" = "#e6a654", "Rest of the world" = "#d96d90")
pal_measure <- c("Gross exports" = "#4fa6d9", "Value added exported" = "#3c915f")
ink <- "#1f2a37"; muted <- "#5b6370"

# Text colour inside a coloured bar: dark on light fills, white on dark
ink_on <- function(hex) {
  rgb <- grDevices::col2rgb(hex) / 255
  lin <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  ifelse(0.2126 * lin[1, ] + 0.7152 * lin[2, ] + 0.0722 * lin[3, ] > 0.28, ink, "white")
}

# artigo: 16 cm wide, height per figure; slide: 16:9 at 24 x 13.5 cm
sizes <- list(artigo = list(w = 16, base = 9), slide = list(w = 24, h = 13.5, base = 16))

theme_fig <- function(base) {
  theme_minimal(base_size = base) +
    theme(text = element_text(colour = ink),
          axis.text = element_text(colour = muted),
          axis.title = element_text(colour = muted, size = rel(0.9)),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank(),
          legend.position = "bottom", legend.title = element_blank(),
          legend.key.size = unit(base * 0.9, "pt"),
          strip.text = element_text(face = "bold", hjust = 0, size = rel(1)),
          plot.margin = margin(4, 8, 4, 4))
}

fmt <- function(v) ifelse(v >= 10, format(round(v), big.mark = ",", trim = TRUE),
                          formatC(v, digits = 1, format = "f"))

# build(base) returns the plot for a font size; h = height of the paper
# version in cm. Saves figures/<paper>/<name>_artigo.png and _slide.png.
save_fig <- function(build, paper, name, h) {
  for (s in names(sizes)) {
    z <- sizes[[s]]
    ggsave(paste0(fig.path, paper, "/", name, "_", s, ".png"), build(z$base),
           width = z$w, height = if (s == "slide") z$h else h, units = "cm", dpi = 300, bg = "white")
  }
  build(sizes$artigo$base)
}
save_csv <- function(d, paper, name) write.csv(d, paste0(fig.path, paper, "/", name, ".csv"), row.names = FALSE)

# The four resources, in a fixed order, and their display units
lab_res <- c(mat_bio = "Biomass", mat_met = "Metal ores",
             land_agri = "Agricultural land", energy = "Primary energy")
disp <- data.frame(ind  = names(lab_res),
                   qty  = c("Mt", "Mt", "Mha", "PJ"),
                   qdiv = c(1e6, 1e6, 1e3, 1e3),      # GLORIA units: t, 1000 ha, TJ
                   per  = c("t", "t", "ha", "TJ"),
                   mult = c(1e3, 1e3, 1, 1e3))        # thousand US$ per GLORIA unit -> US$ per unit

bal <- res03$balances
rownames(bal) <- bal$indicator
stopifnot(all(names(lab_res) %in% rownames(bal)))

# Unit checks against the plan (section 1): biomass 145 Mt, land 15.8 Mha,
# energy 547 PJ. If one fails, check the units printed in 03, block 1.
stopifnot(abs(bal["mat_bio",   "M_to_EU"] / 1e6 - 145)  < 10,
          abs(bal["land_agri", "M_to_EU"] / 1e3 - 15.8) < 1.5,
          abs(bal["energy",    "M_to_EU"] / 1e3 - 547)  < 30)

rt <- res03$ratios
rt <- rt[rt$va == "va_off" & rt$indicator %in% names(lab_res), ]
rt <- merge(rt, disp, by.x = "indicator", by.y = "ind")
rt <- rt[match(names(lab_res), rt$indicator), ]

dec_tab <- res04$dec_tab


# ---- 1. Tables of Kaio's paper ----------------------------------
# Table 1: balances, exchange ratios and VA per unit of the four resources,
# with the VA flows (official VA). Table 2: decomposition (H3).
va_bn <- res03$va_flows[, "va_off"] / 1e6               # billion US$
tab1 <- data.frame(resource  = c(lab_res, "Value added"),
                   unit      = c(disp$qty, "US$ bn"),
                   M_to_EU   = c(bal[names(lab_res), "M_to_EU"] / disp$qdiv, va_bn["M_to_EU"]),
                   EU_to_M   = c(bal[names(lab_res), "EU_to_M"] / disp$qdiv, va_bn["EU_to_M"]))
tab1$balance <- tab1$M_to_EU - tab1$EU_to_M
tab1$ratio   <- tab1$M_to_EU / tab1$EU_to_M
tab1$va_unit     <- c(paste0("US$ per ", disp$per), NA)
tab1$va_per_unit_M_to_EU <- c(rt$mult * rt$M_to_EU, NA)
tab1$va_per_unit_EU_to_M <- c(rt$mult * rt$EU_to_M, NA)
tab1$va_per_unit_EU_over_M <- c(rt$EU_over_M, NA)
tab1
save_csv(tab1, "kaio", "tabela1_saldos_e_va_por_unidade")

tab2 <- data.frame(resource = lab_res,
                   gap_US_per_unit = dec_tab[names(lab_res), "gap"] * disp$mult,
                   unit = paste0("US$ per ", disp$per),
                   composition_pct = 100 * dec_tab[names(lab_res), "share_composition"],
                   within_pct = 100 * (1 - dec_tab[names(lab_res), "share_composition"]))
tab2
save_csv(tab2, "kaio", "tabela2_decomposicao")


# ---- 2. Kaio, Fig. 1: exchange ratio by resource (H1a) --------------
# ratio = embodied in Mercosur -> EU / embodied in EU -> Mercosur
# (footprints C). VA left out on purpose (plan, section 6). Line at 1.
d1 <- data.frame(ind = names(lab_res), label = factor(lab_res, levels = rev(lab_res)),
                 ratio = bal[names(lab_res), "ratio"])

fig1 <- function(base) {
  ggplot(d1, aes(x = ratio, y = label)) +
    geom_col(fill = col_M, width = 0.65) +
    geom_vline(xintercept = 1, colour = muted, linewidth = 0.4) +
    geom_text(aes(label = paste0(fmt(ratio), "x")), hjust = -0.25, size = base / .pt, colour = ink) +
    scale_x_continuous(breaks = c(0, 10, 20, 30, 40, 50), expand = expansion(mult = c(0, 0.1))) +
    labs(x = "Mercosur to EU / EU to Mercosur (1 = balanced)", y = NULL) +
    theme_fig(base)
}
save_fig(fig1, "kaio", "1_razao_troca_recursos", h = 6)
save_csv(d1, "kaio", "1_razao_troca_recursos")


# ---- 3. Kaio, Fig. 2 (= Marta, Fig. 5): VA per unit of resource (H2) --
# US$ per unit, official VA, one panel per resource, log scale (the gap
# of 7 to 70 times hides the Mercosur bar on a linear axis).
d2 <- rbind(data.frame(ind = rt$indicator, per = rt$per, dir = "Mercosur to EU", value = rt$mult * rt$M_to_EU),
            data.frame(ind = rt$indicator, per = rt$per, dir = "EU to Mercosur", value = rt$mult * rt$EU_to_M))
panel_lab <- setNames(paste0(lab_res, " (US$ per ", disp$per, ")"), names(lab_res))
d2$panel <- factor(panel_lab[d2$ind], levels = panel_lab)
d2$dir   <- factor(d2$dir, levels = names(pal_block))

fig2 <- function(base) {
  short <- function(b) ifelse(b >= 1e6, paste0(b / 1e6, "M"), ifelse(b >= 1e3, paste0(b / 1e3, "k"), b))
  ggplot(d2, aes(x = value, y = dir, fill = dir)) +
    geom_col(width = 0.65) +
    geom_text(aes(label = fmt(value)), hjust = -0.2, size = base / .pt * 0.9, colour = ink) +
    facet_wrap(~ panel, ncol = 2, scales = "free_x") +
    scale_fill_manual(values = pal_block, guide = "none") +
    scale_y_discrete(limits = rev(names(pal_block))) +
    scale_x_log10(breaks = 10^seq(0, 8, by = 2), labels = short, expand = expansion(mult = c(0, 0.45))) +
    labs(x = "US$ of value added per unit (log scale)", y = NULL) +
    theme_fig(base) + theme(panel.spacing.x = unit(1, "cm"))
}
save_fig(fig2, "kaio",  "2_va_por_unidade_recurso", h = 9)
save_fig(fig2, "marta", "5_va_por_unidade_recurso", h = 9)
save_csv(d2[, c("ind", "dir", "value", "per")], "kaio", "2_va_por_unidade_recurso")


# ---- 4. Kaio, Fig. 3: decomposition of the gap (H3) -----------------
# Script 04, block 3 (10 groups, midpoint shift-share). Each group's two
# terms in % of the gap, groups merged into 4. Both bars of a resource
# add up to 100%; a negative term is drawn left of zero.
to4 <- c("1" = "Agriculture and agro-food", "2" = "Agriculture and agro-food",
         "6" = "Agriculture and agro-food", "3" = "Mining", "4" = "Mining", "5" = "Mining",
         "7" = "Manufacturing", "8" = "Manufacturing", "9" = "Manufacturing", "10" = "Services")
d3 <- do.call(rbind, lapply(names(lab_res), function(r) {
  b   <- res04$dec_kaio[[r]]$by_group
  gap <- dec_tab[r, "gap"]
  g4  <- to4[sub(" .*", "", b$group)]
  stopifnot(!anyNA(g4))
  comp <- tapply(b$composition, g4, sum); wit <- tapply(b$within, g4, sum)
  out <- rbind(data.frame(ind = r, effect = "Composition", group = names(comp), share = 100 * as.vector(comp) / gap),
               data.frame(ind = r, effect = "Within-sector", group = names(wit), share = 100 * as.vector(wit) / gap))
  stopifnot(abs(sum(out$share) - 100) < 1e-6)
  out
}))
d3$resource <- factor(lab_res[d3$ind], levels = lab_res)
d3$effect   <- factor(d3$effect, levels = c("Within-sector", "Composition"))
d3$group    <- factor(d3$group, levels = names(pal_group4))
d3$txt      <- ink_on(pal_group4[as.character(d3$group)])
tot3 <- aggregate(share ~ resource + effect, d3, sum)
tot3$xpos <- aggregate(share ~ resource + effect, d3, function(v) sum(pmax(v, 0)))$share

fig3 <- function(base) {
  ggplot(d3, aes(x = share, y = effect, fill = group, group = group)) +
    geom_vline(xintercept = 50, colour = muted, linewidth = 0.3, linetype = "dotted") +
    geom_col(width = 0.72, colour = "white", linewidth = 0.4, position = position_stack(reverse = TRUE)) +
    geom_vline(xintercept = 0, colour = muted, linewidth = 0.4) +
    geom_text(aes(label = ifelse(abs(share) >= 8, round(share), ""), colour = txt),
              position = position_stack(vjust = 0.5, reverse = TRUE), size = base / .pt * 0.8) +
    geom_text(data = tot3, aes(x = xpos, y = effect, label = paste0(round(share), "%")),
              inherit.aes = FALSE, hjust = -0.25, fontface = "bold", size = base / .pt * 0.9, colour = ink) +
    facet_grid(resource ~ ., switch = "y") +
    scale_fill_manual(values = pal_group4) +
    scale_colour_identity() +
    scale_x_continuous(breaks = c(0, 25, 50, 75, 100), expand = expansion(mult = c(0.03, 0.1))) +
    guides(fill = guide_legend(nrow = 1)) +
    labs(x = "Contribution to the gap in value added per unit (%)", y = NULL) +
    theme_fig(base) +
    theme(strip.placement = "outside",
          strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold"),
          panel.spacing.y = unit(base * 0.6, "pt"))
}
save_fig(fig3, "kaio", "3_decomposicao", h = 11)
save_csv(d3[, c("ind", "effect", "group", "share")], "kaio", "3_decomposicao")


# ---- 5. Composition by sector group (Kaio A1, Marta 3) ---------------
# Content of gross exports by exporting sector (ê L ex, own bloc).
# Kaio: the 10 decomposition groups merged into 6. Marta: GIC groups.
to6 <- c("1" = "Agriculture and agro-food", "2" = "Agriculture and agro-food",
         "6" = "Agriculture and agro-food", "3" = "Mining: metal ores",
         "4" = "Mining: other", "5" = "Mining: other",
         "7" = "Manufacturing: low and medium", "8" = "Manufacturing: low and medium",
         "9" = "Manufacturing: medium-high and high", "10" = "Services")
gic_en <- c(AG = "Agriculture and livestock", CA = "Agricultural commodities", PE = "Petroleum",
            CI = "Industrial commodities", IT = "Labour-intensive industry",
            IN = "Innovation-intensive industry", Servicos = "Services")
g_kaio  <- to6[sub(" .*", "", cls$grupo_decomposicao)]
g_marta <- gic_en[sub(" .*", "", cls$gic_provisorio)]
stopifnot(!anyNA(g_kaio), !anyNA(g_marta))

shares <- function(d, dir, groups, measures) {
  g <- groups[match(d$sector, cls$sector)]
  stopifnot(!anyNA(g))
  tab <- rowsum(as.matrix(d[, names(measures)]), g)
  tab <- sweep(tab, 2, colSums(tab), "/")
  data.frame(dir = dir, group = rep(rownames(tab), ncol(tab)),
             measure = rep(measures, each = nrow(tab)), share = 100 * as.vector(tab))
}

fig_comp <- function(d, pal, nrow_legend) function(base) {
  ggplot(d, aes(x = share, y = measure, fill = group, group = group)) +
    geom_col(width = 0.75, colour = "white", linewidth = 0.5, position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(share >= 8, round(share), ""), colour = txt),
              position = position_stack(vjust = 0.5, reverse = TRUE), size = base / .pt * 0.85) +
    facet_wrap(~ dir, ncol = 2) +
    scale_fill_manual(values = pal) +
    scale_colour_identity() +
    scale_x_continuous(expand = expansion(mult = c(0, 0))) +
    guides(fill = guide_legend(nrow = nrow_legend, byrow = TRUE)) +
    labs(x = NULL, y = NULL) +
    theme_fig(base) +
    theme(panel.grid = element_blank(), axis.text.x = element_blank(), panel.spacing.x = unit(0.8, "cm"))
}
prep <- function(d, pal, measures) {
  d$group   <- factor(d$group, levels = names(pal))
  d$measure <- factor(d$measure, levels = rev(measures))
  d$dir     <- factor(d$dir, levels = names(pal_block))
  d$txt     <- ink_on(pal[as.character(d$group)])
  d
}

m_kaio <- c(exports = "Gross exports", va_off_own = "Value added",
            mat_bio_own = "Biomass", land_agri_own = "Agricultural land")
dA <- prep(rbind(shares(res03$exp_M, "Mercosur to EU", g_kaio, m_kaio),
                 shares(res03$exp_E, "EU to Mercosur", g_kaio, m_kaio)), pal_sector, m_kaio)
save_fig(fig_comp(dA, pal_sector, 3), "kaio", "A1_composicao_exportacoes", h = 8)
save_csv(dA[, c("dir", "measure", "group", "share")], "kaio", "A1_composicao_exportacoes")

m_marta <- c(exports = "Gross exports", va_off_own = "Value added exported")
dG <- prep(rbind(shares(res03$exp_M, "Mercosur to EU", g_marta, m_marta),
                 shares(res03$exp_E, "EU to Mercosur", g_marta, m_marta)), pal_gic, m_marta)
save_fig(fig_comp(dG, pal_gic, 3), "marta", "3_composicao_grupos_gic", h = 6.5)
save_csv(dG[, c("dir", "measure", "group", "share")], "marta", "3_composicao_grupos_gic")


# ---- 6. Marta, Fig. 1: gross exports and VA exported (VAX) -----------
# VA of the exporting bloc absorbed in the partner's final demand (B) and
# gross bilateral exports; VAX = VA / gross exports (Johnson & Noguera
# 2012, Def. 2, p. 226).
gross <- c(M_to_EU = sum(res03$exp_M$exports), EU_to_M = sum(res03$exp_E$exports)) / 1e6
dV <- data.frame(dir = rep(names(pal_block), 2),
                 measure = rep(names(pal_measure), each = 2),
                 value = c(gross, va_bn[c("M_to_EU", "EU_to_M")]))
dV$dir     <- factor(dV$dir, levels = rev(names(pal_block)))
dV$measure <- factor(dV$measure, levels = rev(names(pal_measure)))
vax <- data.frame(dir = factor(names(pal_block), levels = levels(dV$dir)),
                  vax = va_bn[c("M_to_EU", "EU_to_M")] / gross, top = gross)
vax

figV <- function(base) {
  ggplot(dV, aes(x = value, y = dir, fill = measure)) +
    geom_col(position = position_dodge(width = 0.75), width = 0.7) +
    geom_text(aes(label = fmt(value)), position = position_dodge(width = 0.75),
              hjust = -0.2, size = base / .pt * 0.85, colour = ink) +
    geom_text(data = vax, aes(x = top * 1.18, y = dir, label = paste0("VAX = ", formatC(vax, digits = 2, format = "f"))),
              inherit.aes = FALSE, hjust = 0, fontface = "bold", size = base / .pt * 0.9, colour = ink) +
    scale_fill_manual(values = pal_measure, breaks = names(pal_measure)) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.45))) +
    labs(x = "US$ billion, 2019", y = NULL) +
    theme_fig(base)
}
save_fig(figV, "marta", "1_exportacoes_e_va_exportado", h = 5.5)
save_csv(cbind(dV, vax = rep(vax$vax, 2)), "marta", "1_exportacoes_e_va_exportado")


# ---- 7. Marta: imported inputs in exports, by origin (table 2, Fig. 2) --
# Script 04, block 4: imported inputs anywhere in the bloc's chain, % of
# the bloc's bilateral exports, direct and indirect, by origin.
origin <- function(v, dir, partner) {
  ex <- sum(v$by_sector$exports)
  o  <- v$by_origin
  lab <- ifelse(colnames(o) == partner, "Partner bloc",
                ifelse(colnames(o) == "Rest", "Rest of the world", colnames(o)))
  data.frame(dir = dir, origin = lab,
             direct_pct = 100 * o["direct", ] / ex, indirect_pct = 100 * o["indirect", ] / ex,
             total_pct = 100 * o["total", ] / ex, row.names = NULL)
}
tO <- rbind(origin(res04$vs_M, "Mercosur to EU", "EU"), origin(res04$vs_E, "EU to Mercosur", "Mercosur"))
stopifnot(all(tO$origin %in% names(pal_origin)))
tO
save_csv(tO, "marta", "tabela2_conteudo_importado_origem")

dO <- tO
dO$origin <- factor(dO$origin, levels = names(pal_origin))
dO$dir    <- factor(dO$dir, levels = rev(names(pal_block)))
dO$txt    <- ink_on(pal_origin[as.character(dO$origin)])
totO <- aggregate(total_pct ~ dir, dO, sum)

figO <- function(base) {
  ggplot(dO, aes(x = total_pct, y = dir, fill = origin, group = origin)) +
    geom_col(width = 0.6, colour = "white", linewidth = 0.5, position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(total_pct >= 1.5, formatC(total_pct, digits = 1, format = "f"), ""), colour = txt),
              position = position_stack(vjust = 0.5, reverse = TRUE), size = base / .pt * 0.8) +
    geom_text(data = totO, aes(x = total_pct, y = dir, label = paste0(formatC(total_pct, digits = 1, format = "f"), "%")),
              inherit.aes = FALSE, hjust = -0.2, fontface = "bold", size = base / .pt * 0.9, colour = ink) +
    scale_fill_manual(values = pal_origin) +
    scale_colour_identity() +
    scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(x = "Imported inputs, % of bilateral exports", y = NULL) +
    theme_fig(base)
}
save_fig(figO, "marta", "2_conteudo_importado_origem", h = 5)


# ---- 8. Marta: tables 4 and 5 ----------------------------------------
# Table 4: share of each GIC group in bilateral exports, VCR and the
# contribution to the balance (script 04, block 5). Table 5: VA per unit
# of resource (the same numbers as Kaio's table 1).
tab4 <- data.frame(group = gic_en[sub(" .*", "", rownames(res04$trade_gic))],
                   round(res04$trade_gic, 2), row.names = NULL)
tab4 <- tab4[order(match(tab4$group, names(pal_gic))), ]
tab4
save_csv(tab4, "marta", "tabela4_vcr_e_contribuicao_saldo_gic")
save_csv(tab1[tab1$resource != "Value added",
              c("resource", "va_unit", "va_per_unit_M_to_EU", "va_per_unit_EU_to_M", "va_per_unit_EU_over_M")],
         "marta", "tabela5_va_por_unidade_recurso")