library(writexl)
source(here::here("R/0.8 ncomms figure functions.R"))

# sheet name (figure panel) = saved data stem(s); two stems are stacked
src_sheets <- list(
  "Figure 1"                 = "fig1_survey_program",
  "Figure 2a"                = "fig2a_nonanc_decline_map",
  "Figure 2b"                = "fig2b_anc_decline_map",
  "Figure 2c"                = "fig2c_total_tests",
  "Figure 2d"                = "fig2d_positive_tests",
  "Figure 2e"                = "fig2e_positivity",
  "Figure 3a"                = "fig3a_aware_men",
  "Figure 3b"                = "fig3b_aware_women",
  "Figure 3c"                = "fig3c_aware_diff",
  "Figure 3d"                = "fig3d_undiagnosed",
  "Figure 3e"                = c("fig3e_years_late_men",
                                 "fig3e_years_late_women"),
  "Figure 4a"                = "fig4a_ttd_sex",
  "Figure 4b"                = "fig4b_ttd_diff",
  "Figure 4c"                = "fig4c_ahd",
  "Figure 4d"                = "fig4d_ttd_age",
  "Figure 5"                 = "fig5_ttd_map",
  "Supplementary Figure S1"  = "supp_s1_cor_nonanc",
  "Supplementary Figure S2"  = "supp_s2_cor_anc",
  "Supplementary Figure S3a" = "supp_s3a_aware_both",
  "Supplementary Figure S3b" = "supp_s3b_ttd_both",
  "Supplementary Figure S3c" = "supp_s3c_ttd_pepfar",
  "Supplementary Figure S3d" = "supp_s3d_undiagnosed",
  "Supplementary Figure S4"  = "supp_s4_prop_anc_country",
  "Supplementary Figure S5"  = "supp_s5_prop_anc_pooled",
  "National estimates HIV tests"   = "supp2_tests",
  "National estimates positives"   = "supp2_positive_tests",
  "National estimates ever tested" = "supp2_evertested",
  "National estimates time to dx"  = "supp2_ttd",
  "National estimates awareness"   = "supp2_aware"
)
stopifnot(nchar(names(src_sheets)) <= 31)   # Excel sheet-name limit

# stop early, naming any panel whose saved data are missing
src_files <- here::here("outputs/ncomms/source_data",
                        paste0(unlist(src_sheets), ".rds"))
if (!all(file.exists(src_files))) {
  stop("missing source data: ",
       paste(basename(src_files[!file.exists(src_files)]), collapse = ", "))
}

src_data <- list()
for (sheet in names(src_sheets)) {
  src_data[[sheet]] <- do.call(rbind, lapply(src_sheets[[sheet]],
                                             read_ncomms_data))
}

write_xlsx(src_data,
           here::here("outputs/ncomms/Source Data.xlsx"))
