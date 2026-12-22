library(ggplot2)
library(patchwork)
source(here::here("R/0.8 ncomms figure functions.R"))

rp       <- read_ncomms_panel
tag_case <- letters   # journal style a, b, c; LETTERS gives A, B, C

# ---- S1-S2: correlation of total and positive tests by country -------------
s1 <- style_panel(
  rp("supp_s1_cor_nonanc"),
  paste0("Pearson's Correlation: Total vs Positive HIV Tests\n",
         "pairwise by year, Non-ANC")
) + labs(y = NULL)
save_supp_figure(s1, "Supplementary Figure S1", height = 140, width = 110)

s2 <- style_panel(
  rp("supp_s2_cor_anc"),
  "Pearson's Correlation: Total vs Positive HIV Tests\npairwise by year, ANC"
) + labs(y = NULL)
save_supp_figure(s2, "Supplementary Figure S2", height = 140, width = 110)

# ---- S3: a awareness, b time to diagnosis, c PEPFAR, d undiagnosed ---------
t_s3 <- c(
  a = paste0("Status Awareness among PLHIV\nPooled in Countries ",
             "with a Decline:\n2015-2023"),
  b = paste0("Pooled Median Time to Diagnosis\nor AIDS Death in Countries ",
             "With\na Decline: 2015-2023"),
  c = paste0("Additional Years of Median Time to Diagnosis\nor AIDS Death ",
             "in PEPFAR and non-PEPFAR\nCountries in 2023"),
  d = paste0("Number of Undiagnosed PLHIV\nPooled in Countries ",
             "with a Decline:\n2015-2023")
)
s3_grid <- wrap_plots(
  style_panel(rp("supp_s3a_aware_both"), t_s3[["a"]], tag_case[1]),
  style_panel(rp("supp_s3b_ttd_both"), t_s3[["b"]], tag_case[2]),
  style_panel(rp("supp_s3c_ttd_pepfar"), t_s3[["c"]], tag_case[3]),
  style_panel(rp("supp_s3d_undiagnosed"), t_s3[["d"]], tag_case[4]),
  ncol = 2
)
# shared Gender / Scenario key, with space before each title
s3_leg <- legend_patch(
  rp("legend_sex_scenario") +
    theme(legend.title = element_text(margin = margin(r = 1.5, l = 4,
                                                      unit = "mm")))
)
s3 <- (s3_grid / s3_leg) + plot_layout(heights = c(1, 0.06))
save_supp_figure(s3, "Supplementary Figure S3", height = 160, width = 135)

# ---- S4: share of diagnoses among women by modality, by country ------------
# six columns (was eight) so each country panel is large enough to read
s4 <- style_panel(
  rp("supp_s4_prop_anc_country") + facet_wrap(~ country, ncol = 6),
  paste0("Proportion of Diagnoses That are Reached by\nEach Testing ",
         "Modality among WLHIV 2015-2023")
) +
  theme(strip.text.x  = element_text(size = 6),
        axis.text.x   = element_text(size = 5),
        axis.text.y   = element_text(size = 5),
        panel.spacing = unit(1.5, "mm"))
save_supp_figure(s4, "Supplementary Figure S4", height = 215)

# ---- S5: pooled share of diagnoses among women from ANC --------------------
s5 <- style_panel(
  rp("supp_s5_prop_anc_pooled"),
  paste0("Proportion of Diagnoses That are Reached by\nthe ANC Testing ",
         "Modality among WLHIV:\n2015-2023 Pooled among All Modelled ",
         "Countries")
)
save_supp_figure(s5, "Supplementary Figure S5", height = 80, width = 88)
