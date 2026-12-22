source(here::here("R/1.0 simmod.R"))
source(here::here("R/1.1 tot test out.R"))
source(here::here("R/0.8 ncomms figure functions.R"))
make_country = readRDS(here::here("data/make_country_simul_final.rds"))
# depricated, interest is program data not already assumption driven simulation data
# CI_cor = matrix(nrow = 37, ncol = 4)
# CI_cor = as.data.frame(CI_cor)
# colnames(CI_cor) = c("country", "median", "lci", "uci")
# CI_cor[, 1] = names(make_country)
# 
# 
# for (j in 1:dim(simul_vec_vct)[3]) {
#   #need to do this for now( later fix simul creation)
#   CI_cor[j, 2:4] <- sapply(1:3000, function(i) {
#     cor(
#       simul_vec_vct[16:24, i, j, drop = FALSE] - simul_vec_anc[16:24, i, j, drop =
#                                                                  FALSE],
#       simul_vec_vct_pos[16:24, i, j, drop = FALSE] - simul_vec_anc_pos[16:24, i, j, drop =
#                                                                          FALSE],
#       use = "pairwise.complete.obs",
#       method = "pearson"
#     )
#   }) %>% quantile(c(0.5, 0.025, 0.975), na.rm = T)
#   
# }
# 
# 
# 
# CI_cor = CI_cor %>% arrange(country)
# CI_cor$country = factor(CI_cor$country, levels = sort(unique(CI_cor$country), decreasing = T))
# # 5. Plot
# correlationplot = ggplot(CI_cor, aes(y = country)) +
#   geom_errorbarh(aes(xmin = lci, xmax = uci),
#                  size = 0.4,
#                  colour = "red") +
#   geom_point(aes(x = median)) +
#   
#   theme_minimal() +
#   scale_x_continuous(name = "Pearson's correlation") +
#   labs(title = "Pearson's Correlation: Total vs Positive HIV Tests") +
#   theme(
#     plot.title = element_text(size = 12, face = "bold", hjust = 1.3),
#     axis.title.x = element_text(size = 12),
#     axis.title.y = element_text(size = 0),
#     axis.text.x = element_text(size = 12, hjust = 0.5)
#   ) +
#   
#   geom_vline(xintercept = 0, linetype = 3)
# 
# 
# correlationplot
# path_out <- here::here("outputs/2026 ttd/")
# 
# ggsave(
#   plot = correlationplot,
#   file = paste0(path_out, "/correlationplot.png"),
#   width = 6,
#   height = 7,
#   dpi = 700
# )


# collapse program data to one row per year, both sexes combined
# prg : one country's program data
# usage: prg_both(make_country[[i]]$prgm_dat)
prg_both <- function(prg) {
  yrs <- sort(unique(prg$year))
  out <- t(sapply(yrs, function(y) {
    p <- prg[prg$year == y, c("sex", "vct", "vctpos", "anc", "ancpos")]
    if ("both" %in% p$sex) {
      unlist(p[p$sex == "both", -1][1, ])
    } else {
      colSums(p[p$sex %in% c("male", "female"), -1], na.rm = TRUE)
    }
  }))
  out[out == 0] <- NA
  data.frame(year = yrs, out)
}

# Pearson r per country with Fisher-z 95% CI from programme data
# mc : make_country list, x : total tests column, y : positive tests
# column, yrs : years used
# usage: cor_fisher(make_country, "vct", "vctpos")
cor_fisher <- function(mc, x, y, yrs = 2015:2023) {
  out <- data.frame(country = names(mc), n_years = 0L, r = NA_real_,
                    lci = NA_real_, uci = NA_real_)
  for (i in seq_along(mc)) {
    prg_i <- prg_both(mc[[i]]$prgm_dat)
    d     <- prg_i[prg_i$year %in% yrs, c(x, y)]
    d     <- d[stats::complete.cases(d), ]
    n     <- nrow(d)
    out$n_years[i] <- n
    if (n < 2) next
    r <- stats::cor(d[[x]], d[[y]])          # as cor(complete.obs) before
    out$r[i] <- r
    # interval as cor.test(): tanh(atanh(r) -/+ 1.96 / sqrt(n - 3))
    if (n >= 4 && !is.na(r) && abs(r) < 1) {
      ci <- tanh(atanh(r) + c(-1, 1) * stats::qnorm(0.975) / sqrt(n - 3))
      out$lci[i] <- ci[1]
      out$uci[i] <- ci[2]
    }
  }
  out
}

CI_cor_vct <- cor_fisher(make_country, "vct", "vctpos")
CI_cor_vct$country[CI_cor_vct$country ==
                     "Democratic Republic of the Congo"] <- "DRC"
CI_cor_vct$country[CI_cor_vct$country ==
                     "United Republic of Tanzania"] <- "Tanzania"
# alphabetical (system locale, as before), A at the top; n in the label
CI_cor_vct <- CI_cor_vct[order(CI_cor_vct$country), ]
CI_cor_vct <- CI_cor_vct %>%
  mutate(label = paste0(country, " (n = ", n_years, ")"),
         label = factor(label, levels = rev(label)),
         ci    = n_years >= 4)
CI_cor_vct %>% pull(r) %>% quantile(na.rm = TRUE)

# red bars: Fisher-z 95% CI; open circles: under 4 years, no interval
correlationplot = ggplot(CI_cor_vct, aes(y = label)) +
  geom_errorbar(aes(xmin = lci, xmax = uci), orientation = "y",
                width = 0.3, linewidth = 0.4, colour = "red",
                na.rm = TRUE) +
  geom_point(aes(x = r, shape = ci), na.rm = TRUE) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1),
                     guide = "none") +
  theme_minimal() +
  scale_x_continuous(
    name = "Pearson's correlation",
    limits = c(-1, 1),
    labels = c(-1, -0.5, 0, 0.5, 1)
  ) +
  labs(title = paste0("Pearson's Correlation: Total vs Positive HIV ",
                      "Tests\npairwise by year, Non-ANC")) +
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 0),
    axis.text.x = element_text(size = 12, hjust = 0.5)
  ) +
  geom_vline(xintercept = 0, linetype = 3)

correlationplot
path_out <- here::here("outputs/supplemental")

correlationplot <- correlationplot + theme_ncomms()

# Supplementary Figure S1: saved for "3.8 supplement figure assembly.R"
save_ncomms_panel(correlationplot, "supp_s1_cor_nonanc")

# Supplementary Figure S1 source data: one correlation per country with
# its complete years and Fisher-z 95% CI (NA under 4 years)
s1_dat <- CI_cor_vct %>%
  transmute(country    = as.character(country),
            n_years,
            estimate   = r,
            lower_95CI = lci,
            upper_95CI = uci,
            units = "Pearson's correlation, non-ANC total vs positive")
save_ncomms_data(s1_dat, "supp_s1_cor_nonanc")

# anc
CI_cor_anc <- cor_fisher(make_country, "anc", "ancpos")
CI_cor_anc$country[CI_cor_anc$country ==
                     "Democratic Republic of the Congo"] <- "DRC"
CI_cor_anc$country[CI_cor_anc$country ==
                     "United Republic of Tanzania"] <- "Tanzania"
# alphabetical (system locale, as before), A at the top; n in the label
CI_cor_anc <- CI_cor_anc[order(CI_cor_anc$country), ]
CI_cor_anc <- CI_cor_anc %>%
  mutate(label = paste0(country, " (n = ", n_years, ")"),
         label = factor(label, levels = rev(label)),
         ci    = n_years >= 4)
CI_cor_anc %>% pull(r) %>% quantile(na.rm = TRUE)

# red bars: Fisher-z 95% CI; open circles: under 4 years, no interval
correlationplot = ggplot(CI_cor_anc, aes(y = label)) +
  geom_errorbar(aes(xmin = lci, xmax = uci), orientation = "y",
                width = 0.3, linewidth = 0.4, colour = "red",
                na.rm = TRUE) +
  geom_point(aes(x = r, shape = ci), na.rm = TRUE) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1),
                     guide = "none") +
  theme_minimal() +
  scale_x_continuous(
    name = "Pearson's correlation",
    limits = c(-1, 1),
    labels = c(-1, -0.5, 0, 0.5, 1)
  ) +
  labs(title = paste0("Pearson's Correlation: Total vs Positive HIV ",
                      "Tests\npairwise by year, ANC")) +
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 0),
    axis.text.x = element_text(size = 12, hjust = 0.5)
  ) +
  geom_vline(xintercept = 0, linetype = 3)

correlationplot
path_out <- here::here("outputs/supplemental")

correlationplot <- correlationplot + theme_ncomms()

# Supplementary Figure S2: saved for "3.8 supplement figure assembly.R"
save_ncomms_panel(correlationplot, "supp_s2_cor_anc")

# Supplementary Figure S2 source data: one correlation per country with
# its complete years and Fisher-z 95% CI (NA under 4 years)
s2_dat <- CI_cor_anc %>%
  transmute(country    = as.character(country),
            n_years,
            estimate   = r,
            lower_95CI = lci,
            upper_95CI = uci,
            units = "Pearson's correlation, ANC total vs positive")
save_ncomms_data(s2_dat, "supp_s2_cor_anc")



#---- propprtion plots----
library(Rcpp)
path_out_data <- here::here("data")
hivdemo_proj_list <- readRDS(here::here("data/hivdemo_proj_dt_cnt.rds"))

pmtct_list <- readRDS(here::here("data/pmtct_list_cnt.rds"))

# long simulation, set rerun_init to T if this is the first time with a new simulation
rerun_init = F
if (rerun_init) {
  anc_prop = data.frame(year = 2005:2030, value = NA)
  simul_vec_anc_prop = array(0, dim = c(31, 3000, 39))
  simul_vec_anc_dx = array(0, dim = c(31, 3000, 39))
  prop_anc = list()
  for (l in 1:length(make_country)) {
    cnt = names(make_country)[l]
    if (is.null(make_country[[l]]$simul)) {
      #didnt_run = c(didnt_run,cnt)
      next
    }
    print(cnt)
    pmtct = pmtct_list[[cnt]]
    hivdemo_proj = hivdemo_proj_list[[cnt]]
    
    fp <- make_country[[l]]$fp
    mod = make_country[[l]]$mod
    samp = make_country[[l]]$samp
    
    simul_prop = array(0, dim = c(31, 3000))
    simul_dx = array(0, dim = c(31, 3000))
    for (i in 1:3000) {
      fp = create_anc_param(samp[i,], fp, pmtct, hivdemo_proj)
      mod = simmod_anc_t(fp, VERSION = "C")
      
      dx_vct = get_out_diagnoses(mod, fp, testtype = "vct", "female")$value
      dx_anc = get_out_diagnoses(mod, fp, testtype = "anc", "female")$value
      vct_prop = dx_vct / (dx_anc + dx_vct)
      simul_prop[, i] = vct_prop
      simul_dx[, i] = dx_anc + dx_vct
      
    }
    country_prop = as.data.frame(matrix(nrow = 31, ncol = 5))
    names(country_prop) = c("country", "year", "est", "l_ci", "u_ci")
    country_prop$country = cnt
    country_prop$year = 2000:2030
    for (j in 1:31) {
      country_prop[j, 3:5] =  (quantile(simul_prop[j,], c(0.5, 0.025, 0.975)))
      
    }
    prop_anc[[cnt]] = country_prop
    simul_prop
    simul_vec_anc_prop[, , l] = as.matrix(simul_prop)
    simul_vec_anc_dx[, , l] = simul_dx
    
  }
  saveRDS(object = prop_anc, file.path(path_out_data, "prop anc diagnoses.rds"))
  
  saveRDS(object = simul_vec_anc_prop, file.path(path_out_data, "simul prop anc diagnoses.rds"))
  saveRDS(object = simul_vec_anc_dx,
          file.path(path_out_data, "simul anc dx female.rds"))
}

simul_vec_anc_prop = readRDS(file.path(path_out_data, "simul prop anc diagnoses.rds"))
simul_vec_anc_dx = readRDS(file.path(path_out_data, "simul anc dx female.rds"))
prop_anc = readRDS(file.path(path_out_data, "prop anc diagnoses.rds"))

prop_anc_df <- dplyr::bind_rows(prop_anc, .id = "country")

prop_anc_df$country[prop_anc_df$country == "United Republic of Tanzania"] = "Tanzania"
prop_anc_df$country[prop_anc_df$country == "Democratic Republic of the Congo"] = "DRC"

prop_anc_df$testtype = "vct"
prop_vct_df = prop_anc_df
prop_vct_df$est  = 1 - prop_anc_df$est
prop_vct_df$l_ci  = 1 - prop_anc_df$u_ci
prop_vct_df$u_ci  = 1 - prop_anc_df$l_ci
prop_vct_df$testtype = "anc"

prop_df = rbind(prop_vct_df, prop_anc_df)
prop_df$testtype <-
  factor(prop_df$testtype, levels = c("vct", "anc"))  # anc on bottom, vct on top

path_out = here::here("outputs/supplemental")

prop_anc_plot = ggplot() +
  geom_area(
    prop_df,
    mapping = aes(
      x = year,
      y = est,
      group = testtype,
      fill = testtype
    ),
    alpha = 0.7
  ) +
  geom_ribbon(
    data = subset(prop_df, testtype == "anc"),
    mapping = aes(x = year, ymax = l_ci, ymin = u_ci),
    alpha = 0.5
  ) +
  geom_line(
    data = subset(prop_df, testtype == "anc"),
    mapping = aes(x = year, y = est),
    colour = "black"
  ) +
  scale_x_continuous(limits = c(2015, 2023), ) +
  labs(title = "Proportion of Diagnoses That are Reached by\nEach Testing Modality among WLHIV 2015-2023",
       x = NULL,
       y = "Proportion of New Diagnoses from ANC") +
  scale_fill_manual(
    name = "Testing\nModality",
    values = c("vct" = "aquamarine4",
               "anc" = "salmon"),
    labels = c("vct" = "Non-ANC",
               "anc" = "ANC")
  ) +
  geom_hline(yintercept = c(0.25, 0.75), linetype = 3) +
  geom_hline(
    yintercept = c(0.5),
    linetype = 2,
    colour = "black"
  ) +
  facet_wrap( ~ country, ncol = 8) +
  theme_minimal() +
  theme(
    #legend.position = "bottom",
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    # Center the title,
    axis.title.x = element_text(size = 13),
    axis.title.y = element_text(size = 13),
    axis.text.x = element_text(
      size = 13,
      angle = 45,
      vjust = 1,
      hjust = 1
    ),
    axis.text.y = element_text(size = 15),
    axis.ticks.x = element_line(),
    axis.ticks.length = unit(0.15, "cm")
  ) +
  theme(
    legend.position = c(0.75, 0.02),
    # x, y in [0,1] relative to panel area
    legend.justification = c(0.5, 0),
    # anchor point of the legend box
    legend.direction = "horizontal"
  ) +
  guides(fill = guide_legend(nrow = 1))


prop_anc_plot <- prop_anc_plot + theme_ncomms()

# Supplementary Figure S4: saved for "3.8 supplement figure assembly.R"
save_ncomms_panel(prop_anc_plot, "supp_s4_prop_anc_country")

# Supplementary Figure S4 source data: share of new diagnoses among WLHIV
# by modality (stacked to 1); interval drawn for ANC only, non-ANC
# interval is the complement of the ANC one
s4_dat <- prop_df %>%
  filter(year %in% 2015:2023) %>%
  transmute(country,
            year,
            modality    = ifelse(testtype == "anc", "ANC", "Non-ANC"),
            estimate    = est,
            lower_95CrI = l_ci,
            upper_95CrI = u_ci,
            units       = "Proportion of new diagnoses among WLHIV") %>%
  arrange(country, year, modality)
save_ncomms_data(s4_dat, "supp_s4_prop_anc_country")


#---- proportion pooled ----
# match weighting to status awareness

aware_agg_simul_femalefull <-
  readRDS(file = here::here("data", "female aware observed.rda"))
# samp is identical so can utilize already calculated weights from unaware
library(data.table)
weighted_prop = list()
for (j in 1:length(make_country)) {
  cnt = make_country[[j]]$cnt
  aware = aware_agg_simul_femalefull[[cnt]]
  if (is.null(make_country[[cnt]]$simul)) {
    next
  }
  
  
  # weights: female diagnoses (ANC + non-ANC), by year then draw, as dt
  yrs <- which(2000:2030 %in% 2015:2023)
  weight <- as.vector(t(simul_vec_anc_dx[yrs, , j]))
  
  
  # x is 31 x 3000 for one country j
  x <- simul_vec_anc_prop[, , j]
  
  dt <- as.data.table(as.table(x))
  setnames(dt, c("year_idx", "sample", "value"))
  
  dt[, year := rep(2000:2030, times = ncol(x))][, year_idx := NULL]
  dt[, sample := rep(1:3000, each  = 31)]# columns: sample (1..3000), value, year (2005..2030)
  dt <- dt[year >= 2015 & year <= 2023]
  setorder(dt, year, sample)
  
  dt$w = weight
  weighted_prop[[cnt]] = dt
}


weighted_prop



all_dt <-
  rbindlist(weighted_prop,
            idcol = "country",
            use.names = TRUE,
            fill = TRUE)

weighted_ANC_prop <-
  all_dt[, .(mean = sum(value * w, na.rm = TRUE) / sum(w, na.rm = TRUE)), by = .(year, sample)]

setorder(weighted_ANC_prop, year, sample)

weighted_ANC_prop_CrI <- weighted_ANC_prop[, .(
  est = quantile(mean, 0.5,   na.rm = TRUE),
  lci = quantile(mean, 0.025, na.rm = TRUE),
  uci = quantile(mean, 0.975, na.rm = TRUE)
), by = year]

setorder(weighted_ANC_prop_CrI, year)

1 - weighted_ANC_prop_CrI
anc_pooled_prop = ggplot(weighted_ANC_prop_CrI) +
  geom_ribbon(
    mapping = aes(
      x = year,
      ymax = 1 - lci,
      ymin = 1 - uci
    ),
    fill = "salmon",
    alpha = 0.5
  ) +
  geom_line(mapping = aes(x = year, y = 1 - est),
            colour = "salmon") +
  scale_x_continuous(limits = c(2015, 2023),
                     breaks = 2015:2023) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(title = paste0("Proportion of Diagnoses That are Reached by\n",
                      "the ANC Testing Modality among WLHIV:\n",
                      "2015-2023 Pooled among All Modelled Countries"),
       x = NULL,
       y = "Proportion of New Diagnoses from ANC") +
  geom_hline(yintercept = c(0.25, 0.75), linetype = 3) +
  geom_hline(
    yintercept = c(0.5),
    linetype = 2,
    colour = "black"
  ) +
  theme_minimal() +
  theme(
    #legend.position = "bottom",
    plot.title = element_text(hjust = 0.5, size = 13, face = "bold"),
    # Center the title,
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12),
    axis.text.x = element_text(
      size = 12,
      angle = 45,
      vjust = 1,
      hjust = 1
    ),
    axis.text.y = element_text(size = 12),
    axis.ticks.x = element_line(),
    axis.ticks.length = unit(0.15, "cm")
  )


anc_pooled_prop <- anc_pooled_prop + theme_ncomms()

# Supplementary Figure S5: saved for "3.8 supplement figure assembly.R"
save_ncomms_panel(anc_pooled_prop, "supp_s5_prop_anc_pooled")

# Supplementary Figure S5 source data: pooled share from ANC (1 - non-ANC)
s5_dat <- as.data.frame(weighted_ANC_prop_CrI) %>%
  filter(year %in% 2015:2023) %>%
  transmute(year,
            estimate    = 1 - est,
            lower_95CrI = 1 - uci,
            upper_95CrI = 1 - lci,
            units = "Proportion of new diagnoses among WLHIV from ANC")
save_ncomms_data(s5_dat, "supp_s5_prop_anc_pooled")
