# ============================================================
# 06_figures.R
# Figures of Kaio's paper and of the presentation (plan, section 6): one
# figure per hypothesis, from the saved results of scripts 03 and 04.
# Nothing here recomputes the model: only reshaping, shares and plots.
#   Fig. 1  (H1a) exchange ratio, Mercosur -> EU over EU -> Mercosur, for
#           the four resources (biomass, metal ores, agricultural land,
#           primary energy). Bars with a line at 1, as Johnson & Noguera
#           2011, Fig. 3; linear axis. The loads (fossil CO2, methane) do
#           not answer the question and stay in the text (plan, section 2);
#           show_loads <- TRUE brings them back as a second block, on a log axis
#   Fig. 2  (H2) VA per unit of resource, both directions, in levels (as
#           Dorninger et al. 2021, Fig. 3; paired bars as Johnson &
#           Noguera 2011, Fig. 3)
#   Fig. 3  (H3) decomposition of the gap in VA per unit, for the four
#           resources: two bars per resource (composition effect, within-
#           sector effect), each stacked by 4 sector groups (agriculture and
#           agro-food, manufacturing, services, mining), in % of the gap; the
#           total of each bar (the answer to H3) at its end. Own choice: the
#           form (the precedent is a table, Alves-Passoni 2024, Table 3,
#           p. 152) and the line at 50%
#   Fig. A1 (appendix) composition by 6 sector groups, 100% stacked bars,
#           one panel per direction (Wilke 2019, ch. 10)
# Cropland only stays in the text and tables (robustness), not in the
# figures. Each figure is saved alone, without title or caption (they go
# in the paper and in the slides), in two sizes: "paper" (16 cm wide,
# small type) and "slide" (16:9, large type). A csv with the numbers of
# each figure is saved next to it, to check against the text.
# Palette C (plan, section 2): Mercosur green, EU blue; sector groups in
# fixed order. Labels in English, ASCII only (arrows and other symbols
# do not render on every graphics device).
#
# Inputs (~/work/results/): 03_results_2019.rds, 04_results_2019.rds,
# classification table. Run 03 and 04 first (with energy in them).
# Output: ~/work/results/figures/ (png and pdf). Never the bucket, never git.
#
# AI use: this script was written with the help of Claude (Anthropic)
# and checked and run by the author. Declared once in the papers.
# ============================================================

library(ggplot2)

out.path   <- "~/work/results/"
fig.path   <- paste0(out.path, "figures/")
class.path <- "~/work/MIP/codigo/classificacao_setores_proposta.csv"   # adjust if needed
dir.create(fig.path, recursive = TRUE, showWarnings = FALSE)

res03 <- readRDS(paste0(out.path, "03_results_2019.rds"))
res04 <- readRDS(paste0(out.path, "04_results_2019.rds"))
cls   <- read.csv(class.path, stringsAsFactors = FALSE, encoding = "UTF-8")


# ---- 0. Palette, sizes, theme --------------------------------------
# Palette C, validated for colour-blind readers (protan, deutan) and for
# neighbouring colours. Block colours repeat two sector colours: never
# show blocks and sectors in the same figure.
col_M <- "#3c915f"; col_E <- "#4fa6d9"
pal_block  <- c("Mercosur to EU" = col_M, "EU to Mercosur" = col_E)
pal_sector <- c("Agriculture and agro-food"            = "#3c915f",
                "Mining: metal ores"                   = "#4fa6d9",
                "Mining: other"                        = "#e6a654",
                "Manufacturing: low and medium"        = "#d96d90",
                "Manufacturing: medium-high and high"  = "#746fbb",
                "Services"                             = "#95a952")
# Fig. 3: the 6 sector groups merged into 4, same colours as their main
# part in pal_sector (validated as a set of 4: CVD and normal vision pass)
pal_group4 <- c("Agriculture and agro-food" = "#3c915f", "Manufacturing" = "#746fbb",
                "Services" = "#95a952", "Mining" = "#4fa6d9")
ink <- "#1f2a37"; muted <- "#5b6370"

# Text colour inside a coloured bar: dark on light fills, white on dark
ink_on <- function(hex) {
  rgb <- grDevices::col2rgb(hex) / 255
  lin <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  ifelse(0.2126 * lin[1, ] + 0.7152 * lin[2, ] + 0.0722 * lin[3, ] > 0.28, ink, "white")
}

# Two output sizes; base = font size in pt
sizes <- list(paper = list(w = 16, h_unit = 1.0, base = 9),
              slide = list(w = 24, h_unit = 1.5, base = 15))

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

# build(base) returns the plot for a given font size; h = height in cm for
# the paper version (the slide version scales it)
save_fig <- function(build, name, h) {
  for (s in names(sizes)) {
    z <- sizes[[s]]
    p <- build(z$base)
    f <- paste0(fig.path, name, "_", s)
    ggsave(paste0(f, ".png"), p, width = z$w, height = h * z$h_unit, units = "cm", dpi = 300, bg = "white")
    ggsave(paste0(f, ".pdf"), p, width = z$w, height = h * z$h_unit, units = "cm", bg = "white")
  }
  build(sizes$paper$base)
}

# Indicators of Kaio's figures, in a fixed order, by family (plan 5.2)
lab_res  <- c(mat_bio = "Biomass", mat_met = "Metal ores",
              land_agri = "Agricultural land", energy = "Primary energy")
lab_load <- c(ch4 = "Methane (CH4)", co2_fos = "Fossil CO2")
lab_all  <- c(lab_res, lab_load)
block_of <- c(setNames(rep("Resources", length(lab_res)), names(lab_res)),
              setNames(rep("Loads", length(lab_load)), names(lab_load)))

bal <- res03$balances
rownames(bal) <- bal$indicator
stopifnot(all(names(lab_all) %in% rownames(bal)))   # energy missing? run 03 again
bal[names(lab_all), c("indicator", "unit", "M_to_EU", "EU_to_M", "ratio")]   # units: CHECK

# Unit checks against the numbers in the plan (section 1): materials in
# tonnes (388 Mt), land in 1000 ha (15.8 Mha), energy in TJ (547 PJ).
# If one fails, read the unit column above before going on.
check_units <- TRUE
if (check_units) {
  stopifnot(abs(bal["material",  "M_to_EU"] / 1e6 - 388)  < 20,
            abs(bal["land_agri", "M_to_EU"] / 1e3 - 15.8) < 1.5,
            abs(bal["energy",    "M_to_EU"] / 1e3 - 547)  < 30)
}
# VA per unit for the figure: from thousand US$ per GLORIA unit to US$
# per display unit (land: GLORIA unit is 1000 ha, shown per ha)
disp <- data.frame(ind  = names(lab_res),
                   per  = c("t", "t", "ha", "TJ"),
                   mult = c(1e3, 1e3, 1, 1e3))       # thousand US$ per 1000 ha = US$ per ha


# ---- 1. Fig. 1: exchange ratio by resource ---------------------------
# ratio = embodied in Mercosur -> EU / embodied in EU -> Mercosur
# (footprints F, rule A). VA left out on purpose (plan, section 6): its
# ratio mostly reflects the gross trade imbalance, not the exchange of
# resources. Linear axis from zero (ratios 5 to 47), line at 1 = balanced.
show_loads <- FALSE
lab1 <- if (show_loads) lab_all else lab_res
d1 <- data.frame(ind = names(lab1), label = lab1, ratio = bal[names(lab1), "ratio"],
                 block = factor(block_of[names(lab1)], levels = c("Resources", "Loads")))
d1$label <- factor(d1$label, levels = rev(lab1))             # fixed order, top to bottom

fig1 <- function(base) {
  p <- ggplot(d1, aes(x = ratio, y = label)) +
    geom_col(fill = col_M, width = 0.65) +
    geom_vline(xintercept = 1, colour = muted, linewidth = 0.4) +
    geom_text(aes(label = paste0(fmt(ratio), "x")), hjust = -0.25,
              size = base / .pt, colour = ink) +
    labs(x = if (show_loads) "Mercosur to EU / EU to Mercosur (log scale; 1 = balanced)"
         else "Mercosur to EU / EU to Mercosur (1 = balanced)", y = NULL) +
    theme_fig(base)
  if (show_loads) p + facet_grid(block ~ ., scales = "free_y", space = "free_y") +
    scale_x_log10(breaks = c(1, 2, 5, 10, 20, 50), expand = expansion(mult = c(0, 0.12))) +
    theme(strip.text.y = element_text(angle = 0, hjust = 0, face = "bold"))
  else p + scale_x_continuous(breaks = c(0, 10, 20, 30, 40, 50), expand = expansion(mult = c(0, 0.1)))
}
save_fig(fig1, "fig1_exchange_ratio", h = if (show_loads) 8 else 6)
write.csv(d1, paste0(fig.path, "fig1_data.csv"), row.names = FALSE)


# ---- 2. Fig. 2: VA per unit of resource, both directions --------------
# Levels in US$ per unit (ratios of script 03 are thousand US$ per GLORIA
# unit). Official VA (plan, section 2). One panel per resource, free
# scales. Log scale optional: the gap of 7 to 70 times hides the Mercosur
# bar on a linear axis.
log_fig2 <- TRUE
rt <- res03$ratios
rt <- rt[rt$va == "va_off" & rt$indicator %in% names(lab_res), ]
rt <- merge(rt, disp, by.x = "indicator", by.y = "ind")
d2 <- rbind(data.frame(ind = rt$indicator, per = rt$per, dir = "Mercosur to EU", value = rt$mult * rt$M_to_EU),
            data.frame(ind = rt$indicator, per = rt$per, dir = "EU to Mercosur", value = rt$mult * rt$EU_to_M))
panel_lab <- setNames(paste0(lab_res, " (US$ per ", disp$per[match(names(lab_res), disp$ind)], ")"),
                      names(lab_res))
d2$panel <- factor(panel_lab[d2$ind], levels = panel_lab)
d2$dir   <- factor(d2$dir, levels = names(pal_block))

fig2 <- function(base) {
  p <- ggplot(d2, aes(x = value, y = dir, fill = dir)) +
    geom_col(width = 0.65) +
    geom_text(aes(label = fmt(value)), hjust = -0.2, size = base / .pt * 0.9, colour = ink) +
    facet_wrap(~ panel, ncol = 2, scales = "free_x") +
    scale_fill_manual(values = pal_block, guide = "none") +
    scale_y_discrete(limits = rev(names(pal_block))) +
    labs(x = if (log_fig2) "US$ of value added per unit (log scale)" else "US$ of value added per unit",
         y = NULL) +
    theme_fig(base) + theme(panel.spacing.x = unit(1, "cm"))
  # short axis labels (10k, 1M), so the last one is not cut at the edge
  short <- function(b) ifelse(b >= 1e6, paste0(b / 1e6, "M"), ifelse(b >= 1e3, paste0(b / 1e3, "k"), b))
  if (log_fig2) p + scale_x_log10(breaks = 10^seq(0, 8, by = 2), labels = short,
                                  expand = expansion(mult = c(0, 0.45)))
  else p + scale_x_continuous(expand = expansion(mult = c(0, 0.2)))
}
save_fig(fig2, "fig2_va_per_unit", h = 9)
write.csv(d2[, c("ind", "dir", "value", "per")], paste0(fig.path, "fig2_data.csv"), row.names = FALSE)


# ---- 3. Fig. 3: decomposition of the gap, by sector group (H3) -------
# Script 04, block 3 (10 groups, midpoint shift-share, official VA): for
# each resource, gap = R_EU - R_M = sum over groups of composition_g +
# within_g. Each group's two terms in % of the gap, groups merged into 4
# (1+2+6 agriculture and agro-food; 7+8+9 manufacturing; 10 services;
# 3+4+5 mining). Both bars of a resource add up to 100%. A negative term
# (a group where the Mercosur's weight is larger, e.g. agriculture in the
# composition effect) is drawn left of zero.
# Example, biomass: composition = +3.9 from services, +2.2 from high-tech
# manufacturing, -0.2 from agriculture and agro-food, in thousand US$ per
# tonne, of a gap of 12.7: the EU's biomass goes out inside services and
# manufactures, which yield much VA per tonne.
dt <- res04$dec_tab
stopifnot(all(names(lab_res) %in% rownames(dt)), all(names(lab_res) %in% names(res04$dec_kaio)))
to4 <- c("1" = "Agriculture and agro-food", "2" = "Agriculture and agro-food",
         "6" = "Agriculture and agro-food", "3" = "Mining", "4" = "Mining", "5" = "Mining",
         "7" = "Manufacturing", "8" = "Manufacturing", "9" = "Manufacturing", "10" = "Services")
d3 <- do.call(rbind, lapply(names(lab_res), function(r) {
  b   <- res04$dec_kaio[[r]]$by_group
  gap <- dt[r, "gap"]
  g4  <- to4[sub(" .*", "", b$group)]
  stopifnot(!anyNA(g4))
  comp <- tapply(b$composition, g4, sum); wit <- tapply(b$within, g4, sum)
  out <- rbind(data.frame(ind = r, effect = "Composition", group = names(comp), share = 100 * as.vector(comp) / gap),
               data.frame(ind = r, effect = "Within-sector", group = names(wit), share = 100 * as.vector(wit) / gap))
  stopifnot(abs(sum(out$share) - 100) < 1e-6)              # the two effects add up to the gap
  out
}))
d3$resource <- factor(lab_res[d3$ind], levels = lab_res)
d3$effect   <- factor(d3$effect, levels = c("Within-sector", "Composition"))   # composition on top
d3$group    <- factor(d3$group, levels = names(pal_group4))
d3$txt      <- ink_on(pal_group4[as.character(d3$group)])
# Total of each bar (= the share of each effect, the answer to H3), printed
# after the positive part of the bar
tot3 <- aggregate(share ~ resource + effect, d3, sum)
tot3$xpos <- aggregate(share ~ resource + effect, d3, function(v) sum(pmax(v, 0)))$share
stopifnot(all(abs(tot3$share[tot3$effect == "Composition"] -
                    100 * dt[names(lab_res), "share_composition"]) < 1e-6))   # same as script 04

fig3 <- function(base) {
  ggplot(d3, aes(x = share, y = effect, fill = group, group = group)) +
    geom_vline(xintercept = 50, colour = muted, linewidth = 0.3, linetype = "dotted") +
    geom_col(width = 0.72, colour = "white", linewidth = 0.4,
             position = position_stack(reverse = TRUE)) +
    geom_vline(xintercept = 0, colour = muted, linewidth = 0.4) +
    geom_text(aes(label = ifelse(abs(share) >= 8, round(share), ""), colour = txt),
              position = position_stack(vjust = 0.5, reverse = TRUE),
              size = base / .pt * 0.8) +
    geom_text(data = tot3, aes(x = xpos, y = effect, label = paste0(round(share), "%")),
              inherit.aes = FALSE, hjust = -0.25, fontface = "bold",
              size = base / .pt * 0.9, colour = ink) +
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
save_fig(fig3, "fig3_decomposition", h = 11)
write.csv(d3[, c("ind", "effect", "group", "share")], paste0(fig.path, "fig3_data.csv"), row.names = FALSE)


# ---- 4. Fig. A1 (appendix): composition by 6 sector groups -----------
# Content of gross exports by exporting sector (q^ L e, own bloc, rule A;
# script 03, block 4). The 10 decomposition groups merged into 6 for the
# figures (plan, section 2). Sector names, not resource names (plan 6).
to6 <- c("1" = "Agriculture and agro-food", "2" = "Agriculture and agro-food",
         "6" = "Agriculture and agro-food", "3" = "Mining: metal ores",
         "4" = "Mining: other", "5" = "Mining: other",
         "7" = "Manufacturing: low and medium", "8" = "Manufacturing: low and medium",
         "9" = "Manufacturing: medium-high and high", "10" = "Services")
g10 <- sub(" .*", "", cls$grupo_decomposicao)                    # leading number of the group
stopifnot(all(g10 %in% names(to6)))
group6 <- function(d) to6[g10[match(d$sector, cls$sector)]]

measures <- c(exports = "Gross exports", va_off_own = "Value added",
              mat_bio_own = "Biomass", land_agri_own = "Agricultural land")
shares <- function(d, dir) {
  g <- group6(d); stopifnot(!anyNA(g))
  tab <- rowsum(as.matrix(d[, names(measures)]), g)
  tab <- sweep(tab, 2, colSums(tab), "/")
  data.frame(dir = dir, group = rep(rownames(tab), ncol(tab)),
             measure = rep(measures, each = nrow(tab)), share = 100 * as.vector(tab))
}
dA <- rbind(shares(res03$exp_M, "Mercosur to EU"), shares(res03$exp_E, "EU to Mercosur"))
dA$group   <- factor(dA$group, levels = names(pal_sector))
dA$measure <- factor(dA$measure, levels = rev(measures))          # gross exports on top
dA$dir     <- factor(dA$dir, levels = names(pal_block))
dA$txt     <- ink_on(pal_sector[as.character(dA$group)])

# Stack order: agriculture next to the axis, services at the end;
# values (%) printed inside segments of 8% or more, so no x axis.
# group = group keeps the labels stacked like the bars (the text colour
# would otherwise split the groups).
figA1 <- function(base) {
  ggplot(dA, aes(x = share, y = measure, fill = group, group = group)) +
    geom_col(width = 0.75, colour = "white", linewidth = 0.5,
             position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(share >= 8, round(share), ""), colour = txt),
              position = position_stack(vjust = 0.5, reverse = TRUE),
              size = base / .pt * 0.85) +
    facet_wrap(~ dir, ncol = 2) +
    scale_fill_manual(values = pal_sector) +
    scale_colour_identity() +
    scale_x_continuous(expand = expansion(mult = c(0, 0))) +
    guides(fill = guide_legend(nrow = 3, byrow = TRUE)) +
    labs(x = NULL, y = NULL) +
    theme_fig(base) +
    theme(panel.grid = element_blank(), axis.text.x = element_blank(),
          panel.spacing.x = unit(0.8, "cm"))
}
save_fig(figA1, "figA1_composition", h = 8)
write.csv(dA[, c("dir", "measure", "group", "share")],
          paste0(fig.path, "figA1_data.csv"), row.names = FALSE)