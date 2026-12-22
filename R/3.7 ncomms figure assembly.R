library(ggplot2)
library(patchwork)
library(sf)          # map panels need sf to draw
library(ggnewscale)  # map panels carry two fill scales
source(here::here("R/0.8 ncomms figure functions.R"))

rp       <- read_ncomms_panel
tag_case <- letters   # journal style a, b, c; LETTERS gives the original A, B
nolegend <- theme(legend.position = "none")
leg_sex  <- legend_patch(rp("legend_sex_scenario"))  # Gender / Scenario

# ---- Figure 1: programme and survey data (single panel) ---------------------
fig1 <- rp("fig1_survey_program") +
  theme(axis.title.x = element_blank(), axis.title.y = element_blank())
save_ncomms_figure(fig1, "Figure 1", height = 205)

# ---- Figure 2: maps a-b (left), pooled volumes c-e (right) ------------------
t2 <- c(
  a = paste0("Maximum Decline in Non-ANC Testing Volume\n",
             "in Percent (%) Over 2015-2023"),
  b = "Maximum Decline in ANC Testing Volume\nin Percent (%) Over 2015-2023",
  c = "Total Number of HIV Tests by Year\nin 37 African Countries: 2015-2023",
  d = paste0("Number of Positive HIV Tests by Year\n",
             "in 37 African Countries: 2015-2023"),
  e = "Positivity of HIV Tests by Year\nin 37 African Countries: 2015-2023"
)
f2a <- style_panel(rp("fig2a_nonanc_decline_map"), t2[["a"]], tag_case[1],
                   map = TRUE)
f2b <- style_panel(rp("fig2b_anc_decline_map"), t2[["b"]], tag_case[2],
                   map = TRUE)
f2c <- style_panel(rp("fig2c_total_tests"), t2[["c"]], tag_case[3])
f2d <- style_panel(rp("fig2d_positive_tests"), t2[["d"]], tag_case[4])
f2e <- style_panel(rp("fig2e_positivity"), t2[["e"]], tag_case[5])

# legends: map keys under the maps; total and positive test keys stacked
# under the line plots (side by side they overlapped in the narrow column)
f2_leg <- (legend_patch(f2a, key = 4) |
             (legend_patch(f2c) / legend_patch(f2d))) +
  plot_layout(widths = c(1.25, 1))
f2_body <- wrap_plots(f2a + nolegend, f2b + nolegend, f2c + nolegend,
                      f2d + nolegend, f2e + nolegend,
                      design = "AC\nAC\nAD\nBD\nBE\nBE",
                      widths = c(1.25, 1))
fig2 <- (f2_body / f2_leg) + plot_layout(heights = c(1, 0.08))
save_ncomms_figure(fig2, "Figure 2", height = 210, width = 170)

# ---- Figure 3: a-d in a 2 x 2 grid, shared legend, e maps below -------------
t3 <- c(
  a = "Status Awareness among MLHIV\nin Countries with a Decline: 2015-2023",
  b = "Status Awareness among WLHIV\nin Countries with a Decline: 2015-2023",
  c = paste0("Additional Percentage Points of\nStatus Awareness Lost ",
             "due to Declines:\n2015-2023"),
  d = paste0("Additional Number of Undiagnosed\nPLHIV among Countries ",
             "with a Decline:\n2015-2023"),
  e = paste0("Excess Years Before Countries Reached UNAIDS First 95\n",
             "due to Declines in Men and Women")
)
f3_grid <- wrap_plots(
  style_panel(rp("fig3a_aware_men"), t3[["a"]], tag_case[1]),
  style_panel(rp("fig3b_aware_women"), t3[["b"]], tag_case[2]),
  style_panel(rp("fig3c_aware_diff"), t3[["c"]], tag_case[3]),
  style_panel(rp("fig3d_undiagnosed"), t3[["d"]], tag_case[4]),
  ncol = 2
)
e_men   <- style_panel(rp("fig3e_years_late_men"), "Men", map = TRUE)
e_women <- style_panel(rp("fig3e_years_late_women"), "Women", map = TRUE)
# years-late key lists only categories found on either map, so every entry
# has a colour swatch (layer 2 of each map holds the years-late fills;
# colours as in 3.2)
yl_lvls  <- c("Not Late", "1 Years", "2 Years", "3 Years", "Did Not Reach")
yl_cols  <- c("#66c2a4", "#fff7bc", "#fec44f", "#fe9929", "#cc0000")
yl_labs  <- c("Not late", "1 year", "2 years", "3 years", "Did not reach")
yl_used  <- toupper(c(layer_data(e_men, 2)$fill,
                      layer_data(e_women, 2)$fill))
yl_keep  <- toupper(yl_cols) %in% yl_used
yl_scale <- scale_fill_manual(
  name   = "Years late",
  limits = yl_lvls[yl_keep],
  values = setNames(yl_cols, yl_lvls)[yl_keep],
  labels = yl_labs[yl_keep],
  guide  = guide_legend(order = 1, nrow = 2),
  drop   = FALSE
)
e_men   <- e_men + yl_scale
e_women <- e_women + yl_scale
# one legend for both maps (the two scales are now identical)
e_block <- ((e_men + nolegend) |
              (e_women + nolegend + theme(axis.text.y = element_blank()))) /
  legend_patch(e_women) +
  plot_layout(heights = c(1, 0.2))
# shared Gender / Scenario key with space before each title ("Men" ran
# into "Scenario")
leg_sex3 <- legend_patch(
  rp("legend_sex_scenario") +
    theme(legend.title = element_text(margin = margin(r = 1.5, l = 4,
                                                      unit = "mm")))
)
fig3 <- (f3_grid / leg_sex3 / wrap_titled(e_block, t3[["e"]], tag_case[5])) +
  plot_layout(heights = c(1.9, 0.08, 1.35))
save_ncomms_figure(fig3, "Figure 3", height = 220, width = 135)

# ---- Figure 4: a-c in a row, legends below, d centred underneath ------------
t4 <- c(
  a = paste0("Pooled Median Time to Diagnosis or AIDS\nDeath by Gender ",
             "in Countries With\na Decline: 2015-2023"),
  b = paste0("Additional Years to Diagnosis or AIDS\nDeath by Gender ",
             "in Countries With\na Decline: 2015-2023"),
  c = "Pooled Composition of Diagnoses\nwith AHD by Gender 2015-2023",
  d = paste0("Pooled Median Time to Diagnosis or AIDS Death by Age Group\n",
             "in Countries With a Decline: 2015-2023")
)
f4c <- style_panel(rp("fig4c_ahd"), t4[["c"]], tag_case[3], minor = FALSE)
f4_row1 <- style_panel(rp("fig4a_ttd_sex"), t4[["a"]], tag_case[1]) |
  style_panel(rp("fig4b_ttd_diff"), t4[["b"]], tag_case[2]) |
  (f4c + nolegend)
f4_row2 <- (leg_sex | legend_patch(f4c)) + plot_layout(widths = c(2, 1))
f4d     <- wrap_titled(rp("fig4d_ttd_age") & theme_orig(), t4[["d"]],
                       tag_case[4])
f4_row3 <- (plot_spacer() | f4d | plot_spacer()) +
  plot_layout(widths = c(0.12, 1, 0.12))
fig4 <- (f4_row1 / f4_row2 / f4_row3) +
  plot_layout(heights = c(1, 0.13, 1.2))
save_ncomms_figure(fig4, "Figure 4", height = 175)

# ---- Figure 5: additional years to diagnosis by country, 2018-2023 ----------
t5 <- paste0("Additional Years of Median Time to Diagnosis or AIDS Death ",
             "in the\nObserved vs Counterfactual Scenario")
f5_years <- 2018:2023
# lat/long labels on outer maps only (left column, bottom row)
f5_maps <- lapply(seq_along(f5_years), function(i) {
  p <- style_panel(rp(paste0("fig5_ttd_map_", f5_years[i])),
                   as.character(f5_years[i]), map = TRUE) +
    theme(legend.position = "none")
  if (i %% 3 != 1) p <- p + theme(axis.text.y = element_blank())
  if (i <= 3)      p <- p + theme(axis.text.x = element_blank())
  p
})
# longer keys so the colourbar (5 x key width) has room for its labels
f5_leg   <- legend_patch(rp("fig5_ttd_map_2023"), key = 4, key_w = 8)
f5_block <- (wrap_plots(f5_maps, ncol = 3) / f5_leg) +
  plot_layout(heights = c(1, 0.07))
fig5 <- wrap_titled(f5_block, t5, tag_case[1]) + plot_layout(ncol = 1)
save_ncomms_figure(fig5, "Figure 5", height = 150)
