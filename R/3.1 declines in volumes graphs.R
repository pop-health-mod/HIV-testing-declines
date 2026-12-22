library(first90)
library(tidyverse)
library(ggplot2)
source(here::here("R/1.1 tot test out.R"))
source(here::here("R/0.8 ncomms figure functions.R"))

path_out <- here::here("outputs/volume decline")

make_country = readRDS(here::here("data/make_country_simul_final.rds"))


# ----total tests/anc-nonanc ----

# these are for checking if countries fail
didnt_run = vector()

vcttestvalue = data.frame(year = 2005:2030, value = NA)
simul_vec_vct = array(0, dim = c(31, 3000, 39))
for (i in 1:length(make_country)) {
  cnt = names(make_country)[i]
  if (is.null(make_country[[cnt]]$simul)) {
    didnt_run = c(didnt_run, cnt)
    next
  }
  fp <- make_country[[cnt]]$fp
  mod = make_country[[cnt]]$mod
  year_start = 2005
  sex  = "both"
  hivstatus = "all"
  test_type = "vcttests"
  end_date <- fp$ss$proj_start + fp$ss$PROJ_YEARS - 1L
  
  out_test <-
    expand.grid(
      year = year_start:end_date,
      outcome = "numbertests",
      agegrp = "15+",
      sex = sex,
      hivstatus = hivstatus
    )
  
  out_test$hivstatus <- as.character(out_test$hivstatus)
  
  out_test$value <-
    vct_total_tests(mod, add_ss_indices(out_test, fp$ss))
  
  out_test = out_test[c(1, 6)]
  names(out_test)[2] = cnt
  
  vcttestvalue = merge(vcttestvalue, out_test, by = "year")
  
  simul = subset(make_country[[cnt]]$simul$vcttests, sex == "both")
  simul = tibble(simul[, 7:3006])
  
  simul_vec_vct[, , i] = as.matrix(simul)
  
}
simul_vec_vct[1,1,]


didnt_run = vector()

anctestvalue = data.frame(year = 2005:2030, value = NA)
simul_vec_anc = array(0, dim = c(31, 3000, 39))

for (i in 1:length(make_country)) {
  cnt = names(make_country)[i]
  if (is.null(make_country[[i]]$simul)) {
    didnt_run = c(didnt_run, cnt)
    next
  }
  fp <- make_country[[i]]$fp
  mod = make_country[[i]]$mod
  year_start = 2005
  sex  = "both"
  hivstatus = "all"
  test_type = "anctests"
  end_date <- fp$ss$proj_start + fp$ss$PROJ_YEARS - 1L
  
  out_test <-
    expand.grid(
      year = year_start:end_date,
      outcome = "numbertests",
      agegrp = "15+",
      sex = sex,
      hivstatus = hivstatus
    )
  
  out_test$hivstatus <- as.character(out_test$hivstatus)
  
  if (test_type == "anctests") {
    out_test$value <-
      anc_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  } else if (test_type == "vcttests") {
    out_test$value <-
      vct_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  }
  out_test = out_test[c(1, 6)]
  names(out_test)[2] = cnt
  
  anctestvalue = merge(anctestvalue, out_test, by = "year")
  
  simul = subset(make_country[[cnt]]$simul$anctests, sex == "both")
  simul = tibble(simul[, 7:3006])
  
  simul_vec_anc[, , i] = as.matrix(simul)
  
}


vcttestvalue = select(vcttestvalue, !value)
anctestvalue = select(anctestvalue, !value)


CI_VCT = matrix(nrow = 31, ncol = 3)
CI_VCT = as.data.frame(CI_VCT)
colnames(CI_VCT) = c("year", "lci", "uci")
CI_VCT[, 1] = 2000:2030
CI_ANC = CI_VCT
j = 1
for (j in 1:dim(simul_vec_vct)[1]) {
  #need to do this for now( later fix simul creation)
  CI_VCT[j, 2:3] = quantile(apply(simul_vec_vct[j, , , drop = FALSE], 2, sum), c(0.025, 0.975))
  CI_ANC[j, 2:3] = quantile(apply(simul_vec_anc[j, , , drop = FALSE], 2, sum), c(0.025, 0.975))
  
  
}
# find declines #2018(19) for vct max and 2021(22) min
1 - (quantile(
  probs =  c(0.025, 0.5, 0.975),
  x = (apply(simul_vec_vct[22, , , drop = FALSE], 2, sum) /
         apply(simul_vec_vct[19, , , drop = FALSE], 2, sum))
))

# find declines #2018(19) for anc max and 2021(22) min
1 - (quantile(
  probs =  c(0.025, 0.5, 0.975),
  x = (apply(simul_vec_anc[22, , , drop = FALSE], 2, sum) /
         apply(simul_vec_anc[19, , , drop = FALSE], 2, sum))
))


#find declines 2023(24) and max 2018(19)
1 - (quantile(
  probs =  c(0.025, 0.5, 0.975),
  x = (apply(simul_vec_vct[24, , , drop = FALSE], 2, sum) /
         apply(simul_vec_vct[19, , , drop = FALSE], 2, sum))
))

tottests = data.frame(
  Year = vcttestvalue$year,
  test = c(rowSums(vcttestvalue[-1]), rowSums(anctestvalue[-1])),
  lci = c(CI_VCT$lci[CI_VCT$year > 2004],
          CI_ANC$lci[CI_ANC$year > 2004]),
  uci = c(CI_VCT$uci[CI_VCT$year > 2004],
          CI_ANC$uci[CI_ANC$year > 2004]),
  testtype = rep(
    x = c("VCT", "ANC"),
    each = length(vcttestvalue$year)
  )
)

col = "forestgreen"
col2 = "red"

plot_total_anc_vct = ggplot() +
  geom_ribbon(
    data = tottests,
    aes(
      x = Year,
      ymin = lci / 1e6,
      ymax = uci / 1e6,
      group = testtype
    ),
    alpha = 0.2
  ) +
  geom_line(
    data = tottests,
    mapping = aes(y = test / 1e6, x = Year, colour = testtype),
    linewidth = 0.5
  ) +
  labs(x = NULL,
       y = "HIV tests (millions)") +
  scale_color_manual(
    name = "Total tests",
    breaks = c("VCT", "ANC"),
    values = c("VCT" = col,
               "ANC" = col2),
    labels = c("VCT" = "Non-ANC", "ANC" = "ANC")
    
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title.x = element_text(size = 15),
    axis.title.y = element_text(size = 15),
    axis.text.x = element_text(
      size = 15,
      angle = 45,
      vjust = 1,
      hjust = 1
    ),
    axis.text.y = element_text(size = 15),
    legend.position = "none"
  ) +
  scale_y_continuous(#labels = "comma",
                     breaks = c(0, 15, 30, 45, 60, 75, 90, 105, 120)) +  # does not pick good break points automatically
  scale_x_continuous(breaks = c(2015:2023),
                     limits = c(2015, 2023))  # Formats numbers with commas

plot_total_anc_vct <- plot_total_anc_vct + theme_ncomms() +
  theme(legend.position = "bottom")
plot_total_anc_vct

# Figure 2c: saved for "3.7 ncomms figure assembly.R"
save_ncomms_panel(plot_total_anc_vct, "fig2c_total_tests")

# Figure 2c source data: years drawn, tests in millions
fig2c_dat <- tottests %>%
  filter(Year %in% 2015:2023) %>%
  transmute(year        = Year,
            modality    = ifelse(testtype == "VCT", "Non-ANC", "ANC"),
            estimate    = test / 1e6,
            lower_95CrI = lci / 1e6,
            upper_95CrI = uci / 1e6,
            units       = "HIV tests (millions)") %>%
  arrange(modality, year)
save_ncomms_data(fig2c_dat, "fig2c_total_tests")

# ----total postives/positivity anc-nonanc ----

didnt_run = vector()

vcttestvaluepos = data.frame(year = 2005:2030, value = NA)
simul_vec_vct_pos = array(0, dim = c(31, 3000, 39))
names(make_country)
for (i in 1:length(make_country)) {
  cnt = names(make_country)[i]
  if (is.null(make_country[[i]]$simul)) {
    didnt_run = c(didnt_run, cnt)
    next
  }
  fp <- make_country[[i]]$fp
  mod = make_country[[i]]$mod
  year_start = 2005
  sex  = "both"
  hivstatus = "positive"
  test_type = "vcttests"
  end_date <- fp$ss$proj_start + fp$ss$PROJ_YEARS - 1L
  
  out_test <-
    expand.grid(
      year = year_start:end_date,
      outcome = "numbertests",
      agegrp = "15+",
      sex = sex,
      hivstatus = hivstatus
    )
  
  out_test$hivstatus <- as.character(out_test$hivstatus)
  
  if (test_type == "anctests") {
    out_test$value <-
      anc_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  } else if (test_type == "vcttests") {
    out_test$value <-
      vct_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  }
  out_test = out_test[c(1, 6)]
  names(out_test)[2] = cnt
  
  vcttestvaluepos = merge(vcttestvaluepos, out_test, by = "year")
  
  simul = subset(make_country[[cnt]]$simul$vcttestspos, sex == "both")
  simul = tibble(simul[, 7:3006])
  
  simul_vec_vct_pos[, , i] = as.matrix(simul)
  
  
}

anctestvaluepos = data.frame(year = 2005:2030, value = NA)
simul_vec_anc_pos = array(0, dim = c(31, 3000, 39))
for (i in 1:length(make_country)) {
  cnt = names(make_country)[i]
  if (is.null(make_country[[i]]$simul)) {
    #didnt_run = c(didnt_run,cnt)
    next
  }
  fp <- make_country[[i]]$fp
  mod = make_country[[i]]$mod
  year_start = 2005
  sex  = "both"
  hivstatus = "positive"
  test_type = "anctests"
  end_date <- fp$ss$proj_start + fp$ss$PROJ_YEARS - 1L
  
  out_test <-
    expand.grid(
      year = year_start:end_date,
      outcome = "numbertests",
      agegrp = "15+",
      sex = sex,
      hivstatus = hivstatus
    )
  
  out_test$hivstatus <- as.character(out_test$hivstatus)
  
  if (test_type == "anctests") {
    out_test$value <-
      anc_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  } else if (test_type == "vcttests") {
    out_test$value <-
      vct_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  }
  out_test = out_test[c(1, 6)]
  names(out_test)[2] = cnt
  
  anctestvaluepos = merge(anctestvaluepos, out_test, by = "year")
  
  simul = subset(make_country[[cnt]]$simul$anctestspos, sex == "both")
  simul = tibble(simul[, 7:3006])
  
  simul_vec_anc_pos[, , i] = as.matrix(simul)
  
}

vcttestvaluepos = select(vcttestvaluepos, !value)
anctestvaluepos = select(anctestvaluepos, !value)


CI_VCT = matrix(nrow = 31, ncol = 3)
CI_VCT = as.data.frame(CI_VCT)
colnames(CI_VCT) = c("year", "lci", "uci")
CI_VCT[, 1] = 2000:2030
CI_ANC = CI_VCT

for (j in 1:dim(simul_vec_vct_pos)[1]) {
  CI_VCT[j, 2:3] = quantile(apply(simul_vec_vct_pos[j, , , drop = FALSE], 2, sum), c(0.025, 0.975))
  CI_ANC[j, 2:3] = quantile(apply(simul_vec_anc_pos[j, , , drop = FALSE], 2, sum), c(0.025, 0.975))
}

postests = data.frame(
  Year = vcttestvaluepos$year,
  test = c(rowSums(vcttestvaluepos[-1]), rowSums(anctestvaluepos[-1])),
  lci = c(CI_VCT$lci[CI_VCT$year > 2004],
          CI_ANC$lci[CI_ANC$year > 2004]),
  uci = c(CI_VCT$uci[CI_VCT$year > 2004],
          CI_ANC$uci[CI_ANC$year > 2004]),
  testtype = rep(c("VCT", "ANC"), each = length(vcttestvaluepos$year))
)

plot_pos_anc_vct = ggplot() +
  geom_ribbon(
    data = postests,
    aes(
      x = Year,
      ymin = lci / 1e6,
      ymax = uci / 1e6,
      group = testtype
    ),
    alpha = 0.2
  ) +
  geom_line(
    data = postests,
    mapping = aes(y = test / 1e6, x = Year, colour = testtype),
    linewidth = 0.5
  ) +
  labs(x = NULL,
       y = "Positive HIV tests (millions)") +
  scale_color_manual(
    name = "Positive tests",
    breaks = c("VCT", "ANC"),
    values = c("VCT" = "aquamarine3",
               "ANC" = "lightsalmon3"),
    labels = c("VCT" = "Non-ANC", "ANC" = "ANC")
    
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    # Center the title,
    axis.title.x = element_text(size = 15),
    axis.title.y = element_text(size = 15),
    axis.text.x = element_text(
      size = 15,
      angle = 45,
      vjust = 1,
      hjust = 1
    ),
    axis.text.y = element_text(size = 15),
    legend.position = "none"  # Moves legend inside the plot (80% right, 20% up)
    
    
  ) +
  scale_y_continuous(
    #labels = "comma",
    breaks = seq(0, 3000, by = 500) / 1000,
    limits = c(0, max(postests$uci) / 1e6)
  ) +  # Formats numbers with commas
  scale_x_continuous(breaks = c(seq(
    from = 2015, to = 2023, by = 1
  )), limits = c(2015, 2023))  # Formats numbers with commas

plot_pos_anc_vct <- plot_pos_anc_vct + theme_ncomms() +
  theme(legend.position = "bottom")
plot_pos_anc_vct

# Figure 2d: saved for "3.7 ncomms figure assembly.R"
save_ncomms_panel(plot_pos_anc_vct, "fig2d_positive_tests")

# Figure 2d source data: years drawn, positive tests in millions
fig2d_dat <- postests %>%
  filter(Year %in% 2015:2023) %>%
  transmute(year        = Year,
            modality    = ifelse(testtype == "VCT", "Non-ANC", "ANC"),
            estimate    = test / 1e6,
            lower_95CrI = lci / 1e6,
            upper_95CrI = uci / 1e6,
            units       = "Positive HIV tests (millions)") %>%
  arrange(modality, year)
save_ncomms_data(fig2d_dat, "fig2d_positive_tests")

# --- positivity ----

vct_pos = rowSums(vcttestvaluepos[-1]) / rowSums(vcttestvalue[-1])
anc_pos = rowSums(anctestvaluepos[-1]) / rowSums(anctestvalue[-1])


CI_VCT = matrix(nrow = 31, ncol = 3)
CI_VCT = as.data.frame(CI_VCT)
colnames(CI_VCT) = c("year", "lci", "uci")
CI_VCT[, 1] = 2000:2030
CI_ANC = CI_VCT
for (j in 1:dim(simul_vec_vct)[1]) {
  numerator <- apply(simul_vec_vct_pos[j, , , drop = FALSE], 2, sum)
  denominator <- apply(simul_vec_vct[j, , , drop = FALSE], 2, sum)
  
  ratio <- ifelse(denominator == 0, 0, numerator / denominator)
  CI_VCT[j, 2:3] <- quantile(ratio, probs = c(0.025, 0.975))
  
  numerator <- apply(simul_vec_anc_pos[j, , , drop = FALSE], 2, sum)
  denominator <- apply(simul_vec_anc[j, , , drop = FALSE], 2, sum)
  
  ratio <- ifelse(denominator == 0, 0, numerator / denominator)
  CI_ANC[j, 2:3] <- quantile(ratio, probs = c(0.025, 0.975))
  
  
}

positivitytests = data.frame(
  Year = vcttestvaluepos$year,
  test = c(vct_pos, anc_pos),
  lci = c(CI_VCT$lci[CI_VCT$year > 2004],
          CI_ANC$lci[CI_ANC$year > 2004]),
  uci = c(CI_VCT$uci[CI_VCT$year > 2004],
          CI_ANC$uci[CI_ANC$year > 2004]),
  testtype = rep(c("VCT", "ANC"), each = length(vcttestvaluepos$year))
)


plot_positvity_anc_vct = ggplot() +
  geom_ribbon(
    data = positivitytests,
    aes(
      x = Year,
      ymin = lci * 100,
      ymax = uci * 100,
      group = testtype
    ),
    alpha = 0.2
  ) +
  geom_line(
    data = positivitytests,
    mapping = aes(y = test * 100, x = Year, colour = testtype),
    linewidth = 0.5,
    linetype = 4
  ) +
  labs(x = NULL,
       y = "HIV test positivity (%)") +
  scale_color_manual(
    name = "Positive tests",
    values = c("VCT" = "aquamarine3",
               "ANC" = "lightsalmon3"),
    labels = c("VCT" = "Non-Antenatal care\nHIV Testing",
               "ANC" = "Antenatal care\nHIV Testing")
    
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    # Center the title,
    axis.title.x = element_text(size = 15),
    axis.title.y = element_text(size = 15),
    axis.text.x = element_text(
      size = 15,
      angle = 45,
      vjust = 1,
      hjust = 1
    ),
    axis.text.y = element_text(size = 15),
    legend.position = "none"  # Moves legend inside the plot (80% right, 20% up)
    
    
  ) +
  #geom_vline(xintercept = 2018,linetype = "dotted",size = 0.7)+
  scale_y_continuous(
    #labels = "comma",
    breaks = seq(0, 6, by = 1),
    limits = c(0, max(positivitytests$uci[positivitytests$Year >= 2015]) * 100)
  ) +  # Formats numbers with commas
  scale_x_continuous(breaks = c(seq(
    from = 2015, to = 2023, by = 1
  )), limits = c(2015, 2023))  # Formats numbers with commas

# colours keyed by the shared legend of panel d
plot_positvity_anc_vct <- plot_positvity_anc_vct +
  guides(colour = "none") + theme_ncomms()
plot_positvity_anc_vct

# Figure 2e: saved for "3.7 ncomms figure assembly.R"
save_ncomms_panel(plot_positvity_anc_vct, "fig2e_positivity")

# Figure 2e source data: years drawn, positivity in percent
fig2e_dat <- positivitytests %>%
  filter(Year %in% 2015:2023) %>%
  transmute(year        = Year,
            modality    = ifelse(testtype == "VCT", "Non-ANC", "ANC"),
            estimate    = test * 100,
            lower_95CrI = lci * 100,
            upper_95CrI = uci * 100,
            units       = "HIV test positivity (%)") %>%
  arrange(modality, year)
save_ncomms_data(fig2e_dat, "fig2e_positivity")

#---- legend ----

tottests_legend = data.frame(
  x = 1:4,
  y = 1:4,
  test_type = rep(x = c("ANC", "VCT")),
  test_type2 = rep(x = c("ANC", "VCT")),
  test_type3 = rep(x = c("pos", "ivity"))
)

col = "forestgreen"
col2 = "red"

plot_total_anc_vct = ggplot() +
  geom_line(
    data = tottests_legend,
    mapping = aes(y = y, x = x, colour = test_type),
    linewidth = 1.1
  ) +
  scale_color_manual(
    name = "Positive\nTests",
    values = c("VCT" = "aquamarine3",
               "ANC" = "lightsalmon3"),
    breaks = c("VCT", "ANC"),
    labels = c("VCT" = "Non-ANC\nHIV Testing",
               "ANC" = "ANC\nHIV Testing")
    
  ) +
  guides(colour = guide_legend(
    order = 2,
    title.position = "left",
    title.hjust = 0,
    nrow = 2
  )) +
  ggnewscale::new_scale_colour() +
  geom_line(
    data = tottests_legend,
    mapping = aes(y = y, x = x, colour = test_type),
    linewidth = 1.1
  ) +
  scale_color_manual(
    name = "Total\nTests",
    values = c("VCT" = col,
               "ANC" = col2),
    breaks = c("VCT", "ANC"),
    labels = c("VCT" = "Non-ANC\nHIV Testing",
               "ANC" = "ANC\nHIV Testing")
    
  ) +
  guides(colour = guide_legend(
    order = 1,
    title.position = "left",
    title.hjust = 0,
    nrow = 2
  )) +
  theme_minimal() +
  theme(legend.position = "bottom")

plot_total_anc_vct

ggsave(
  plot = plot_total_anc_vct,
  file.path(path_out, "total tests legend.png"),
  width = 7,
  height = 5,
  dpi = 500
)

#---- ANC geo map ----

# set up geo
library(rnaturalearth)
library(rnaturalearthdata)
library(sf)
library(ggnewscale)
library(tidyverse)

# Get the world map (western sahara missing to align with UNAIDS)
world <-
  read_sf(here::here(
    "data/ne_10m_admin_0_countries_vnm/ne_10m_admin_0_countries_vnm.shp"))
world$name = world$NAME

# Filter for africa_anc
africa_anc <- world[world$CONTINENT == "Africa",]

#adjust names to match with those from package( ensure your match up too)
africa_anc$name[africa_anc$name == "Dem. Rep. Congo"] = "Democratic Republic of the Congo"
africa_anc$name[africa_anc$name == "S. Sudan"] = "South Sudan"
africa_anc$name[africa_anc$name == "Tanzania"] = "United Republic of Tanzania"
africa_anc$name[africa_anc$name == "Cabo Verde"] = "Cape Verde"
africa_anc$name[africa_anc$name == "Republic of the Congo"] = "Congo"

geo_anctestvalue = data.frame(year = 2015:2023, value = NA)

for (i in 1:length(make_country)) {
  cnt = names(make_country)[i]
  if (is.null(make_country[[i]]$simul)) {
    next
  }
  fp <- make_country[[i]]$fp
  mod = make_country[[i]]$mod
  year_start = 2016
  sex  = "both"
  hivstatus = "all"
  test_type = "anctests"
  end_date <- 2023
  
  out_test <-
    expand.grid(
      year = year_start:end_date,
      outcome = "numbertests",
      agegrp = "15+",
      sex = sex,
      hivstatus = hivstatus
    )
  
  out_test$hivstatus <- as.character(out_test$hivstatus)
  
  if (test_type == "anctests") {
    out_test$value <-
      anc_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  } else if (test_type == "vcttests") {
    out_test$value <-
      vct_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  }
  out_test = out_test[c(1, 6)]
  names(out_test)[2] = cnt
  
  geo_anctestvalue = merge(geo_anctestvalue, out_test, by = "year")
  
  
}

geo_anctestvalue = select(geo_anctestvalue, !value)
geo_anctestvalue[dim(geo_anctestvalue)[1] + 1, 1] <-  "max"
geo_anctestvalue[dim(geo_anctestvalue)[1] + 1, 1] <-  "min"
geo_anctestvalue[dim(geo_anctestvalue)[1] + 1, 1] <-  "percent"
rownames(geo_anctestvalue) = c(geo_anctestvalue$year)
geo_anctestvalue = select(geo_anctestvalue, !year)

#last possible year before declines: 2020
geo_anctestvalue[dim(geo_anctestvalue)[1] - 2,] <-
  ifelse(apply(geo_anctestvalue[, ], 2, which.max) >
           which(rownames(geo_anctestvalue) == "2020"),
         nrow(geo_anctestvalue) - 3,
         apply(geo_anctestvalue[, ], 2, which.max))

#finds minimum idx after decline
geo_anctestvalue[dim(geo_anctestvalue)[1] - 1, ] <-
  sapply(seq_along(geo_anctestvalue[dim(geo_anctestvalue)[1] - 1, ]), function(j) {
    start_idx <-
      unlist(geo_anctestvalue[dim(geo_anctestvalue)[1] - 2, ][j]) + 1
    if (start_idx > (nrow(geo_anctestvalue) - 3))
      return(NA)
    subvec <-
      geo_anctestvalue[unlist(start_idx):(nrow(geo_anctestvalue) - 3), j]
    return(which.min(subvec) + start_idx - 1)  # adjust to get global row index
  })

geo_anctestvalue[dim(geo_anctestvalue)[1], ] <-
  sapply(seq_along(geo_anctestvalue[dim(geo_anctestvalue)[1], ]), function(j) {
    max_idx <-
      unlist(geo_anctestvalue[dim(geo_anctestvalue)[1] - 2, ])[j]
    min_idx <-
      unlist(geo_anctestvalue[dim(geo_anctestvalue)[1] - 1, ])[j]
    if (is.na(min_idx))
      return(NA)
    #uses min and max idx to find the corresponding values and finds % decline
    maxvec <- geo_anctestvalue[max_idx, j]
    minvec <- geo_anctestvalue[min_idx, j]
    return(round(1 - minvec / maxvec, 2))
    
  })

# set no-decline to NA
geo_anctestvalue["percent", ] <-
  ifelse(geo_anctestvalue["percent", ] <= 0, NA, geo_anctestvalue["percent", ])

#find number of countries with ANC declines
length(geo_anctestvalue["percent",!is.na(geo_anctestvalue["percent",])])

# create dataframe with country name and hiv_decline
africa_anc_data <- data.frame(name = names(geo_anctestvalue[, ]),
                              hiv_decline = unlist(geo_anctestvalue["percent", ]))
# find median decline
median(africa_anc_data$hiv_decline, na.rm = T)
quantile(africa_anc_data$hiv_decline, na.rm = T)
names(make_country) # find south sudan
# find south sudans decline
1 - quantile(simul_vec_anc[19, , 31] / simul_vec_anc[18, , 31], c(0.025, 0.5, 0.975))

# Merge with map data
africa_map <- africa_anc %>%
  left_join(africa_anc_data, by = c("name" = "name"))

vec_empty = vector()


for (i in 1:length(make_country)) {
  if (is.null(make_country[[i]]$simul)) {
    vec_empty = c(vec_empty, names(make_country)[i])
  }
}
black_countries <- names(make_country)
black_countries = black_countries[!(black_countries %in% vec_empty)]

# Create a new column for color
africa_map$color <-
  ifelse(africa_map$name %in% black_countries, "black", NA)

black_countries[!(black_countries %in% africa_map$name)]

sum(!is.na(africa_map$hiv_decline))

countries <- c(
  "Angola",
  "Botswana",
  "Burundi",
  "Cameroon",
  "Côte d'Ivoire",
  "Dominican Republic",
  "Democratic Republic of the Congo",
  "Swaziland",
  "Ethiopia",
  "Haiti",
  "Kenya",
  "Lesotho",
  "Malawi",
  "Mozambique",
  "Namibia",
  "Nigeria",
  "Rwanda",
  "South Africa",
  "South Sudan",
  "United Republic of Tanzania",
  "Uganda",
  "Ukraine",
  "Vietnam",
  "Zambia",
  "Zimbabwe"
)


africa_map <- africa_map %>%
  mutate(
    category = case_when(
      !(name %in% black_countries) ~ "Selected Countries",
      is.na(hiv_decline) ~ "No Data",
      
      TRUE ~ "Gradient"
    ),
    pepfar = case_when(name %in% countries ~ "pepfar",
                       TRUE ~ "not")
  )
africa_map$hiv_decline[africa_map$category == "Gradient"]

plot_africa_maximum_anc_declines = ggplot() +
  # Gradient layer for hiv_decline
  geom_sf(
    data = africa_map %>% filter(category == "Gradient"),
    aes(fill = hiv_decline * 100),
    color = "black",
    linewidth = 0.1
  ) +
  scale_fill_viridis_c(
    guide = guide_colourbar(order = 1, display = "gradient"),
    option = "rocket",
    na.value = "white",
    name = "Maximum\ndecline (%)",
    direction = -1,
    limits = c(0, 100),
    breaks = c(0, 20, 40, 60, 80, 100)
    
  ) +
  
  # New fill scale for categorical values
  ggnewscale::new_scale_fill() +
  
  # Categorical layers (No Data & Selected Countries)
  geom_sf(
    data = africa_map %>% filter(category %in% c("No Data", "Selected Countries")),
    aes(fill = category),
    color = "black",
    linewidth = 0.1
  ) +
  scale_fill_manual(
    guide = guide_legend(order = 2),
    name = NULL,
    values = c(
      "No Data" = "white",
      "Selected Countries" = "grey80"
    ),
    labels = c("No Data" = "No decline",
               "Selected Countries" = "Not included")
  ) +
  geom_sf(
    data = africa_map %>% filter(pepfar == "pepfar"),
    aes(color = pepfar),
    linewidth = 1,
    fill = NA
  ) +
  
  # Define the red outline color
  scale_color_manual(
    guide = F,
    name = NULL,
    values = c("pepfar" = "NA"),
    labels = c("pepfar" = "PEPFAR")
  ) +
  
  # Theme and labels
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 14),
      legend.key = element_rect(size = 0.1)
    ) +
  theme_ncomms() +
  map_axes_ncomms()

plot_africa_maximum_anc_declines

# Figure 2b: saved for "3.7 ncomms figure assembly.R"
save_ncomms_panel(plot_africa_maximum_anc_declines, "fig2b_anc_decline_map")

# 95% CrI of each country's maximum decline from posterior test draws
# geo : decline table with max/min rows, draws : year x draw x country,
# cnt : country names of draws, draw_years : years of draw rows
# usage: decline_cri(geo_anctestvalue, simul_vec_anc, names(make_country))
decline_cri <- function(geo, draws, cnt, draw_years = 2000:2030) {
  yrs <- as.numeric(rownames(geo)[!rownames(geo) %in%
                                    c("max", "min", "percent")])
  out <- data.frame(country = names(geo), lower_95CrI = NA_real_,
                    upper_95CrI = NA_real_)
  for (k in seq_along(geo)) {
    if (is.na(geo["percent", k])) next          # no decline: no interval
    r_max <- match(yrs[geo["max", k]], draw_years)
    r_min <- match(yrs[geo["min", k]], draw_years)
    j     <- match(names(geo)[k], cnt)
    dec   <- 1 - draws[r_min, , j] / draws[r_max, , j]
    out[k, 2:3] <- quantile(dec, c(0.025, 0.975), na.rm = TRUE) * 100
  }
  out
}

# Figure 2b source data: modelled countries only (all others drawn
# grey, "Not included"); estimate and interval NA = no decline; interval
# from the posterior draws at the same peak and trough years
fig2b_dat <- sf::st_drop_geometry(africa_map) %>%
  filter(category != "Selected Countries") %>%
  transmute(country  = name,
            category = ifelse(category == "Gradient", "Decline",
                              "No decline"),
            estimate = hiv_decline * 100) %>%
  left_join(decline_cri(geo_anctestvalue, simul_vec_anc,
                        names(make_country)), by = "country") %>%
  mutate(units = "Maximum decline in ANC testing volume (%)") %>%
  arrange(country)
save_ncomms_data(fig2b_dat, "fig2b_anc_decline_map")


#---- non-ANC geo map ----
geo_vcttestvalue = data.frame(year = 2015:2023, value = NA)

for (i in 1:length(make_country)) {
  cnt = names(make_country)[i]
  if (is.null(make_country[[i]]$simul)) {
    #didnt_run = c(didnt_run,cnt)
    next
  }
  fp <- make_country[[i]]$fp
  mod = make_country[[i]]$mod
  year_start = 2016
  sex  = "both"
  hivstatus = "all"
  test_type = "vcttests"
  end_date <- 2023
  
  out_test <-
    expand.grid(
      year = year_start:end_date,
      outcome = "numbertests",
      agegrp = "15+",
      sex = sex,
      hivstatus = hivstatus
    )
  
  out_test$hivstatus <- as.character(out_test$hivstatus)
  
  if (test_type == "anctests") {
    out_test$value <-
      anc_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  } else if (test_type == "vcttests") {
    out_test$value <-
      vct_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  }
  out_test = out_test[c(1, 6)]
  names(out_test)[2] = cnt
  
  geo_vcttestvalue = merge(geo_vcttestvalue, out_test, by = "year")
  
  
}
geo_vcttestvalue = select(geo_vcttestvalue,!value)
geo_vcttestvalue[dim(geo_vcttestvalue)[1] + 1, 1] = "max"
geo_vcttestvalue[dim(geo_vcttestvalue)[1] + 1, 1] = "min"
geo_vcttestvalue[dim(geo_vcttestvalue)[1] + 1, 1] = "percent"
rownames(geo_vcttestvalue) = c(geo_vcttestvalue$year)
geo_vcttestvalue = select(geo_vcttestvalue,!year)

#last possible year before declines: 2020
geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 2, ] <-
  ifelse(apply(geo_vcttestvalue[,], 2, which.max) >
           which(rownames(geo_vcttestvalue) == "2020"),
         nrow(geo_vcttestvalue) - 3,
         apply(geo_vcttestvalue[,], 2, which.max))

#finds minimum idx after decline
geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 1,] <-
  sapply(seq_along(geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 1,]), function(j) {
    start_idx <-
      unlist(geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 2,][j]) + 1
    if (start_idx > (nrow(geo_vcttestvalue) - 3))
      return(NA)
    subvec <-
      geo_vcttestvalue[unlist(start_idx):(nrow(geo_vcttestvalue) - 3), j]
    return(which.min(subvec) + start_idx - 1)  # adjust to get global row index
  })

geo_vcttestvalue[dim(geo_vcttestvalue)[1],] <-
  sapply(seq_along(geo_vcttestvalue[dim(geo_vcttestvalue)[1],]), function(j) {
    max_idx <-
      unlist(geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 2,])[j]
    min_idx <-
      unlist(geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 1,])[j]
    if (is.na(min_idx))
      return(NA)
    #uses min and max idx to find the corresponding values and finds % decline
    maxvec <- geo_vcttestvalue[max_idx, j]
    minvec <- geo_vcttestvalue[min_idx, j]
    return(round(1 - minvec / maxvec, 2))
    
  })

# set no-decline to NA
geo_vcttestvalue["percent", ] <-
  ifelse(geo_vcttestvalue["percent", ] <= 0, NA, geo_vcttestvalue["percent", ])

length(geo_vcttestvalue["percent", !is.na(geo_vcttestvalue["percent", ])])

# create dataframe with country name and hiv_decline
africa_anc_data <- data.frame(name = names(geo_vcttestvalue[, ]),
                              hiv_decline = unlist(geo_vcttestvalue["percent", ]))


# find median decline
median(africa_anc_data$hiv_decline, na.rm = T)
quantile(africa_anc_data$hiv_decline, na.rm = T)
names(make_country) # find south sudan
# find south sudans decline
1 - quantile(simul_vec_anc[19, , 31] / simul_vec_anc[18, , 31], c(0.025, 0.5, 0.975))


# Merge with map data
africa_map <- africa_anc %>%
  left_join(africa_anc_data, by = c("name" = "name"))

vec_empty = vector()


for (i in 1:length(make_country)) {
  if (is.null(make_country[[i]]$simul)) {
    vec_empty = c(vec_empty, names(make_country)[i])
  }
}
black_countries <- names(make_country)
black_countries = black_countries[!(black_countries %in% vec_empty)]

# Create a new column for color
africa_map$color <-
  ifelse(africa_map$name %in% black_countries, "black", NA)

africa_map$name[!(africa_map$name %in% black_countries)]
black_countries[!(black_countries %in% africa_map$name)]

sum(!is.na(africa_map$hiv_decline))

countries <- c(
  "Angola",
  "Botswana",
  "Burundi",
  "Cameroon",
  "Côte d'Ivoire",
  "Dominican Republic",
  "Democratic Republic of the Congo",
  "Swaziland",
  "Ethiopia",
  "Haiti",
  "Kenya",
  "Lesotho",
  "Malawi",
  "Mozambique",
  "Namibia",
  "Nigeria",
  "Rwanda",
  "South Africa",
  "South Sudan",
  "United Republic of Tanzania",
  "Uganda",
  "Ukraine",
  "Vietnam",
  "Zambia",
  "Zimbabwe",
  "Burkina Faso",
  "Ghana",
  "Liberia",
  "Mali",
  "Sierra Leone",
  "Senegal",
  "Togo"
)

africa_map <- africa_map %>%
  mutate(
    category = case_when(
      !(name %in% black_countries) ~ "Selected Countries",
      is.na(hiv_decline) ~ "No Data",
      
      TRUE ~ "Gradient"
    ),
    pepfar = case_when(name %in% countries ~ "pepfar",
                       TRUE ~ "not")
  )

africa_map$name[africa_map$category == "Selected Countries"]

plot_africa_maximum_vct_declines = ggplot() +
  # Gradient layer for hiv_decline
  geom_sf(
    data = africa_map %>% filter(category == "Gradient"),
    aes(fill = hiv_decline * 100),
    color = "black",
    linewidth = 0.1
  ) +
  scale_fill_viridis_c(
    guide = guide_colourbar(order = 1, display = "gradient"),
    option = "rocket",
    na.value = "white",
    name = "Maximum\ndecline (%)",
    direction = -1,
    limits = c(0, 100),
    breaks = c(0, 20, 40, 60, 80, 100)
  ) +
  
  # New fill scale for categorical values
  ggnewscale::new_scale_fill() +
  
  # Categorical layers (No Data & Selected Countries)
  geom_sf(
    data = africa_map %>% filter(category %in% c("No Data", "Selected Countries")),
    aes(fill = category),
    # Map fill to category
    color = "black",
    linewidth = 0.1
  ) +
  scale_fill_manual(
    guide = guide_legend(order = 2),
    name = NULL,
    values = c(
      "No Data" = "white",
      "Selected Countries" = "grey80"
    ),
    labels = c("No Data" = "No decline",
               "Selected Countries" = "Not included")
  ) +
  geom_sf(
    data = africa_map %>% filter(pepfar == "pepfar"),
    aes(color = pepfar),
    linewidth = 1,
    fill = NA
  ) +
  
  # Define the red outline color
  scale_color_manual(
    guide = F,
    name = NULL,
    values = c("pepfar" = "NA"),
    labels = c("pepfar" = "PEPFAR")
    #guide = "bottom"  # Remove legend if unnecessary
  ) +
  
  # Theme and labels
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    plot.title = element_text(
      hjust = 0.5,
      # Center the title
      face = "bold",
      # Make the title bold
      size = 14,
      # Adjust the font size
      ),
      legend.key = element_rect(size = 0.1),
      
    ) +
  
  theme_ncomms() +
  map_axes_ncomms()

plot_africa_maximum_vct_declines

# Figure 2a: saved for "3.7 ncomms figure assembly.R"
save_ncomms_panel(plot_africa_maximum_vct_declines, "fig2a_nonanc_decline_map")

# Figure 2a source data: modelled countries only (all others drawn
# grey, "Not included"); estimate and interval NA = no decline; interval
# from the posterior draws at the same peak and trough years
fig2a_dat <- sf::st_drop_geometry(africa_map) %>%
  filter(category != "Selected Countries") %>%
  transmute(country  = name,
            category = ifelse(category == "Gradient", "Decline",
                              "No decline"),
            estimate = hiv_decline * 100) %>%
  left_join(decline_cri(geo_vcttestvalue, simul_vec_vct,
                        names(make_country)), by = "country") %>%
  mutate(units = "Maximum decline in non-ANC testing volume (%)") %>%
  arrange(country)
save_ncomms_data(fig2a_dat, "fig2a_nonanc_decline_map")



#---- pepfar vs non pepfar ----
geo_vcttestvalue = data.frame(year = 2015:2023, value = NA)

for (i in 1:length(make_country)) {
  cnt = names(make_country)[i]
  if (is.null(make_country[[i]]$simul)) {
    #didnt_run = c(didnt_run,cnt)
    next
  }
  fp <- make_country[[i]]$fp
  mod = make_country[[i]]$mod
  year_start = 2016
  sex  = "both"
  hivstatus = "all"
  test_type = "vcttests"
  end_date <- 2023
  
  out_test <-
    expand.grid(
      year = year_start:end_date,
      outcome = "numbertests",
      agegrp = "15+",
      sex = sex,
      hivstatus = hivstatus
    )
  
  out_test$hivstatus <- as.character(out_test$hivstatus)
  
  if (test_type == "anctests") {
    out_test$value <-
      anc_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  } else if (test_type == "vcttests") {
    out_test$value <-
      vct_total_tests(mod, add_ss_indices(out_test, fp$ss))
    
  }
  out_test = out_test[c(1, 6)]
  names(out_test)[2] = cnt
  
  geo_vcttestvalue = merge(geo_vcttestvalue, out_test, by = "year")
  
  
}
geo_vcttestvalue = select(geo_vcttestvalue,!value)
geo_vcttestvalue[dim(geo_vcttestvalue)[1] + 1, 1] = "max"
geo_vcttestvalue[dim(geo_vcttestvalue)[1] + 1, 1] = "min"
geo_vcttestvalue[dim(geo_vcttestvalue)[1] + 1, 1] = "percent"
rownames(geo_vcttestvalue) = c(geo_vcttestvalue$year)
geo_vcttestvalue = select(geo_vcttestvalue,!year)

#last possible year before declines: 2020
geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 2,] <-
  ifelse(apply(geo_vcttestvalue[, ], 2, which.max) >
           which(rownames(geo_vcttestvalue) == "2020"),
         nrow(geo_vcttestvalue) - 3,
         apply(geo_vcttestvalue[, ], 2, which.max))
#finds minimum idx after decline
geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 1,] <-
  sapply(seq_along(geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 1,]), function(j) {
    start_idx <-
      unlist(geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 2,][j]) + 1
    if (start_idx > (nrow(geo_vcttestvalue) - 3))
      return(NA)
    subvec <-
      geo_vcttestvalue[unlist(start_idx):(nrow(geo_vcttestvalue) - 3), j]
    return(which.min(subvec) + start_idx - 1)  # adjust to get global row index
  })

geo_vcttestvalue[dim(geo_vcttestvalue)[1],] <-
  sapply(seq_along(geo_vcttestvalue[dim(geo_vcttestvalue)[1],]), function(j) {
    max_idx <-
      unlist(geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 2,])[j]
    min_idx <-
      unlist(geo_vcttestvalue[dim(geo_vcttestvalue)[1] - 1,])[j]
    if (is.na(min_idx))
      return(NA)
    #uses min and max idx to find the corresponding values and finds % decline
    maxvec <- geo_vcttestvalue[max_idx, j]
    minvec <- geo_vcttestvalue[min_idx, j]
    return(round(1 - minvec / maxvec, 2))
    
  })



# set no-decline to NA
geo_vcttestvalue["percent", ] <-
  ifelse(geo_vcttestvalue["percent", ] <= 0, NA, geo_vcttestvalue["percent", ])

# create dataframe with country name and hiv_decline
africa_anc_data <- data.frame(name = names(geo_vcttestvalue[, ]),
                              hiv_decline = unlist(geo_vcttestvalue["percent", ]))


# Merge with map data
africa_map <- africa_anc %>%
  left_join(africa_anc_data, by = c("name" = "name"))

vec_empty = vector()


for (i in 1:length(make_country)) {
  if (is.null(make_country[[i]]$simul)) {
    vec_empty = c(vec_empty, names(make_country)[i])
  }
}
black_countries <- names(make_country)
black_countries = black_countries[!(black_countries %in% vec_empty)]

# Create a new column for color
africa_map$color <-
  ifelse(africa_map$name %in% black_countries, "black", NA)

africa_map$name[!(africa_map$name %in% black_countries)]
black_countries[!(black_countries %in% africa_map$name)]

sum(!is.na(africa_map$hiv_decline))

countries <- c(
  "Angola",
  "Botswana",
  "Burundi",
  "Cameroon",
  "Côte d'Ivoire",
  "Dominican Republic",
  "Democratic Republic of the Congo",
  "Swaziland",
  "Ethiopia",
  "Haiti",
  "Kenya",
  "Lesotho",
  "Malawi",
  "Mozambique",
  "Namibia",
  "Nigeria",
  "Rwanda",
  "South Africa",
  "South Sudan",
  "United Republic of Tanzania",
  "Uganda",
  "Ukraine",
  "Vietnam",
  "Zambia",
  "Zimbabwe"
)


africa_map <- africa_map %>%
  mutate(
    category = case_when(
      !(name %in% black_countries) ~ "Selected Countries",
      is.na(hiv_decline) ~ "No Data",
      
      TRUE ~ "Gradient"
    ),
    pepfar = case_when(name %in% countries ~ "pepfar",
                       TRUE ~ "not")
  )

africa_map$name[africa_map$category == "Selected Countries"]

plot_africa_maximum_vct_declines = ggplot() +
  # Gradient layer for hiv_decline
  geom_sf(
    data = africa_map %>% filter(category == "Gradient"),
    aes(fill = hiv_decline * 100),
    color = "black"
  ) +
  scale_fill_viridis_c(
    guide = F,
    option = "viridis",
    na.value = "white",
    name = "Maximum \npercent (%)\ndecline",
    direction = -1,
    limits = c(0, 100),
    breaks = c(0, 20, 40, 60, 80, 100)
    
  ) +
  
  # New fill scale for categorical values
  ggnewscale::new_scale_fill() +
  
  # Categorical layers (No Data & Selected Countries)
  geom_sf(
    data = africa_map %>% filter(category %in% c("No Data", "Selected Countries")),
    aes(fill = category),
    # Map fill to category
    color = "black"
  ) +
  scale_fill_manual(
    guide = F,
    name = NULL,
    values = c(
      "No Data" = "white",
      "Selected Countries" = "grey80"
    ),
    labels = c("No Data" = "No Decline",
               "Selected Countries" = "Not Included")
  ) +
  geom_sf(
    data = africa_map %>% filter(pepfar == "pepfar"),
    aes(color = pepfar),
    linewidth = 1,
    fill = NA
  ) +
  
  # Define the red outline color
  scale_color_manual(
    name = NULL,
    values = c("pepfar" = "NA"),
    labels = c("pepfar" = "PEPFAR")
    #guide = "bottom"  # Remove legend if unnecessary
  ) +
  
  # Theme and labels
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    #legend.background = element_blank(),legend.key = element_blank()
    plot.title = element_text(
      hjust = 0.5,
      # Center the title
      face = "bold",
      # Make the title bold
      size = 12,
      # Adjust the font size
      ),
      legend.key = element_rect(size = 0.1)
    )+
  geom_sf(
    data = africa_map %>% filter(pepfar == "pepfar"),
    aes(color = pepfar),
    linewidth = 1.5,
    fill = NA
  ) +
  
  # Define the red outline color
  scale_color_manual(
    name = NULL,
    values = c("pepfar" = "red"),
    labels = c("pepfar" = "PEPFAR")
    #guide = "none"  # Remove legend if unnecessary
  ) +
  
  labs(title = "Maximum decline in non-ANC testing volume\nin percent (%) over the time period 2015-2023")

plot_africa_maximum_vct_declines

ggsave(
  plot = plot_africa_maximum_vct_declines,
  file = file.path(path_out, "plot_africa_vct_maxdecline_with_pepfar.png"),
  width = 7,
  height = 7,
  dpi = 700
)
# ---- paper values ----

# vct
# create dataframe with country name and hiv_decline
africa_vct_data <- data.frame(name = names(geo_vcttestvalue[, ]),
                              hiv_decline = unlist(geo_vcttestvalue["percent", ]))


# find median decline
median(africa_vct_data$hiv_decline, na.rm = T)
quantile(africa_vct_data$hiv_decline, na.rm = T)

# find decliens #2018(19) for vct pos max and 2021(22) min
1 - (quantile(
  x = (apply(
    simul_vec_vct[22, , , drop = FALSE], # VCT+ excludes ANC (1.0:1776-1782)
    2, sum
  )) / (apply(
    simul_vec_vct[19, , , drop = FALSE],
    2, sum
  )),
  probs = c(0.025, 0.5, 0.975)
)) %>% round(2)

# find decliens #2018(19) for vct pos max and 2021(22) min
1 - (quantile(
  x = (apply(
    simul_vec_vct_pos[22, , , drop = FALSE], # VCT+ excludes ANC (1.0:1776-1782)
    2, sum
  )) / (apply(
    simul_vec_vct_pos[19, , , drop = FALSE],
    2, sum
  )),
  probs = c(0.025, 0.5, 0.975)
)) %>% round(2)

# find decliens #2018(19) for anc pos max and 2021(22) min
1 - (quantile(
  x = (apply(
    simul_vec_anc[22, , , drop = FALSE], # anc+ excludes ANC (1.0:1776-1782)
    2, sum
  )) / (apply(
    simul_vec_anc[19, , , drop = FALSE],
    2, sum
  )),
  probs = c(0.025, 0.5, 0.975)
)) %>% round(2)

# find decliens #2018(19) for anc pos max and 2021(22) min
1 - (quantile(
  x = (apply(
    simul_vec_anc_pos[22, , , drop = FALSE], # anc+ excludes ANC (1.0:1776-1782)
    2, sum
  )) / (apply(
    simul_vec_anc_pos[19, , , drop = FALSE],
    2, sum
  )),
  probs = c(0.025, 0.5, 0.975)
)) %>% round(2)

