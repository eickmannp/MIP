# ============================================================
# 06_figures.R
# Figures of the papers and of the presentation (plan, section 6), from
# the saved results of script 03. Nothing here recomputes the model:
# only reshaping, shares and plots.
#   Fig. 1  exchange ratio (Mercosur -> EU over EU -> Mercosur) by resource
#   Fig. 2  VA per unit of resource, both directions (levels, as
#           Dorninger et al. 2021, Fig. 3; paired bars as Johnson &
#           Noguera 2011, Fig. 3)
#   Fig. 3  composition by 6 sector groups, 100% stacked bars, one panel
#           per direction (stacked bars for several conditions: Wilke 2019,
#           Fundamentals of Data Visualization, ch. 10)
# Each figure is saved alone, without title or caption (they go in the
# paper and in the slides), in two sizes: "paper" (16 cm wide, small
# type) and "slide" (16:9, large type).
# Palette C (plan, section 2): Mercosur green, EU blue; sector groups in
# fixed order. Labels in English, ASCII only (arrows and other symbols
# do not render on every graphics device).
#
# Inputs (~/work/results/): 03_results_2019.rds, classification table.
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
cls   <- read.csv(class.path, stringsAsFactors = FALSE, encoding = "UTF-8")


# ---- 0. Palette, sizes, theme --------------------------------------
# Palette C, validated for colour-blind readers (protan, deutan) and for
# neighbouring colours. Block colours repeat two sector colours: never
# show blocks and sectors in the same figure.
col_M <- "#3c915f"; col_E <- "#4fa6d9"
pal_block  <- c("Mercosur to EU" = col_M, "EU to Mercosur" = col_E)
pal_sector <- c("Agriculture and agro-food" = "#3c915f",
                "Metal ores"                = "#4fa6d9",
                "Other extractive"          = "#e6a654",
                "Low and medium manuf."     = "#d96d90",
                "Medium-high and high manuf." = "#746fbb",
                "Services"                  = "#95a952")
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

bal <- res03$balances
rownames(bal) <- bal$indicator
bal[, c("indicator", "unit", "M_to_EU", "EU_to_M", "ratio")]   # units: CHECK before reading the figures

# Unit check: materials in tonnes, so 388 Mt Mercosur -> EU (plan, section 1).
stopifnot(abs(bal["material", "M_to_EU"] / 1e6 - 388) < 20)


# ---- 1. Fig. 1: exchange ratio by resource ---------------------------
# ratio = embodied in Mercosur -> EU / embodied in EU -> Mercosur
# (footprints F, rule A). Log scale: ratios from 1.2 to 47 on one axis.
# VA left out on purpose (plan, section 6): its ratio mostly reflects the
# gross trade imbalance, not the exchange of resources.
lab1 <- c(mat_met = "Metal ores", land_agri = "Agricultural land",
          land_crop = "Cropland only", mat_bio = "Biomass",
          ch4 = "Methane (CH4)", co2_fos = "Fossil CO2")
d1 <- data.frame(label = lab1, ratio = bal[names(lab1), "ratio"])
d1$label <- reorder(d1$label, d1$ratio)

fig1 <- function(base) {
  ggplot(d1, aes(x = ratio, y = label)) +
    geom_col(fill = col_M, width = 0.65) +
    geom_vline(xintercept = 1, colour = muted, linewidth = 0.4) +
    geom_text(aes(label = paste0(fmt(ratio), "x")), hjust = -0.25,
              size = base / .pt, colour = ink) +
    scale_x_log10(breaks = c(1, 2, 5, 10, 20, 50), expand = expansion(mult = c(0, 0.12))) +
    labs(x = "Mercosur to EU / EU to Mercosur (log scale; 1 = balanced)", y = NULL) +
    theme_fig(base)
}
save_fig(fig1, "fig1_exchange_ratio", h = 8)


# ---- 2. Fig. 2: VA per unit of resource, both directions --------------
# Levels in US$ per unit (ratios of script 03 are thousand US$ per unit).
# Official VA (plan, section 2). One panel per resource, free scales.
# Log scale optional: the gap of 36-70 times hides the Mercosur bar.
log_fig2 <- TRUE
lab2 <- c(mat_bio = "Biomass", mat_met = "Metal ores",
          land_agri = "Agricultural land", land_crop = "Cropland only")
rt <- res03$ratios
rt <- rt[rt$va == "va_off" & rt$indicator %in% names(lab2), ]
d2 <- rbind(data.frame(ind = rt$indicator, dir = "Mercosur to EU", value = 1e3 * rt$M_to_EU),
            data.frame(ind = rt$indicator, dir = "EU to Mercosur", value = 1e3 * rt$EU_to_M))
d2$panel <- factor(paste0(lab2[d2$ind], " (US$ per ", bal[d2$ind, "unit"], ")"),
                   levels = paste0(lab2, " (US$ per ", bal[names(lab2), "unit"], ")"))
d2$dir <- factor(d2$dir, levels = names(pal_block))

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
  if (log_fig2) p + scale_x_log10(labels = function(b) format(b, big.mark = ",", scientific = FALSE, trim = TRUE),
                                  expand = expansion(mult = c(0, 0.45)))
  else p + scale_x_continuous(expand = expansion(mult = c(0, 0.2)))
}
save_fig(fig2, "fig2_va_per_unit", h = 9)


# ---- 3. Fig. 3: composition by 6 sector groups ------------------------
# Content of gross exports by exporting sector (q^ L e, own bloc, rule A;
# script 03, block 4). The 10 decomposition groups merged into 6 for the
# figures (plan, section 2).
to6 <- c("1" = "Agriculture and agro-food", "2" = "Agriculture and agro-food",
         "6" = "Agriculture and agro-food", "3" = "Metal ores",
         "4" = "Other extractive", "5" = "Other extractive",
         "7" = "Low and medium manuf.", "8" = "Low and medium manuf.",
         "9" = "Medium-high and high manuf.", "10" = "Services")
g10 <- sub(" .*", "", cls$grupo_decomposicao)                    # leading number of the group
stopifnot(all(g10 %in% names(to6)))
group6 <- function(d) to6[g10[match(d$sector, cls$sector)]]

measures <- c(exports = "Gross exports", va_off_own = "Value added",
              mat_bio_own = "Biomass", mat_met_own = "Metal ores",
              land_agri_own = "Agricultural land", ch4_own = "Methane (CH4)")
shares <- function(d, dir) {
  g <- group6(d); stopifnot(!anyNA(g))
  tab <- rowsum(as.matrix(d[, names(measures)]), g)
  tab <- sweep(tab, 2, colSums(tab), "/")
  data.frame(dir = dir, group = rep(rownames(tab), ncol(tab)),
             measure = rep(measures, each = nrow(tab)), share = 100 * as.vector(tab))
}
d3 <- rbind(shares(res03$exp_M, "Mercosur to EU"), shares(res03$exp_E, "EU to Mercosur"))
d3$group   <- factor(d3$group, levels = names(pal_sector))
d3$measure <- factor(d3$measure, levels = rev(measures))          # gross exports on top
d3$dir     <- factor(d3$dir, levels = names(pal_block))
d3$txt     <- ink_on(pal_sector[as.character(d3$group)])

# Stack order: agriculture next to the axis, services at the end;
# values (%) printed inside segments of 8% or more, so no x axis.
# group = group keeps the labels stacked like the bars (the text colour
# would otherwise split the groups).
fig3 <- function(base) {
  ggplot(d3, aes(x = share, y = measure, fill = group, group = group)) +
    geom_col(width = 0.75, colour = "white", linewidth = 0.5,
             position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(share >= 8, round(share), ""), colour = txt),
              position = position_stack(vjust = 0.5, reverse = TRUE),
              size = base / .pt * 0.85) +
    facet_wrap(~ dir, ncol = 2) +
    scale_fill_manual(values = pal_sector) +
    scale_colour_identity() +
    scale_x_continuous(expand = expansion(mult = c(0, 0))) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    labs(x = NULL, y = NULL) +
    theme_fig(base) +
    theme(panel.grid = element_blank(), axis.text.x = element_blank(),
          panel.spacing.x = unit(0.8, "cm"))
}
save_fig(fig3, "fig3_composition", h = 9)

# Shares behind Fig. 3, for the text and for checking against script 04
write.csv(d3[, c("dir", "measure", "group", "share")],
          paste0(fig.path, "fig3_shares.csv"), row.names = FALSE)