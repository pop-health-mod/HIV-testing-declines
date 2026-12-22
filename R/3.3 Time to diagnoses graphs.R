source(here::here("R/0.4 functions.R"))
source(here::here("R/0.6 time dx functions.R"))
source(here::here("R/1.1 tot test out.R"))
source(here::here("R/1.0 simmod.R"))
source(here::here("R/0.8 ncomms figure functions.R"))
library(sf)
library(ggplot2)
# update file path
path_out <- here::here("outputs/TDX")
counter_years <-  readRDS(here::here("data/counter_years.rds"))
make_country = readRDS(here::here("data/make_country_simul_final.rds"))

out_dir <- here::here("data")

rd <- function(tag) {
  f <- file.path(out_dir, paste0(tag, ".rda"))
  if (!file.exists(f))
    stop("missing input: ", f)
  readRDS(f)
}
get_outcome <- function(set_dat, year_search = c(2018,2023)){
  set_dat %>% 
    filter(year %in% year_search) %>% 
    select(year,time_dx,time_dx_lci,time_dx_uci) %>% 
    round(2) %>%
    print()
}

tdx_agg_simul_male_diff = list()
tdx_agg_simul_female_diff = list()

## ---- factual ----
simul_tdxB_unpool <- rd("both tdx observed")

## ---- counterfactual ----
simul_tdxB_unpool_counter <- rd("both tdx counter")

# extract pooled estimats for both
simul_tdxB   <- extract_pooled(simul_tdxB_unpool)
simul_tdxBcount   <- extract_pooled(simul_tdxB_unpool_counter)

simul_tdxM <- pool_age_groups(simul_tdxB_unpool,sex_grps = "male")
simul_tdxF <- pool_age_groups(simul_tdxB_unpool,sex_grps = "female")

simul_tdxMcount <- pool_age_groups(simul_tdxB_unpool_counter,sex_grps = "male")
simul_tdxFcount <- pool_age_groups(simul_tdxB_unpool_counter,sex_grps = "female")


tdx_agg_simul_male = simul_tdxM
tdx_agg_simul_female = simul_tdxF
tdx_agg_simul_both = simul_tdxB
tdx_agg_simul_male_counter = simul_tdxMcount
tdx_agg_simul_female_counter = simul_tdxFcount
tdx_agg_simul_both_counter = simul_tdxBcount

countries <- c(
  "Angola",
  "Botswana",
  "Burundi",
  "Cameroon",
  "Côte d'Ivoire",
  "Dominican Republic",
  "Democratic Republic of the Congo",
  "eSwatini",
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
x = names(make_country)[(names(make_country) %in% countries)]
x = names(make_country)[!(names(make_country) %in% countries)]

x[!(x %in% names(tdx_agg_simul_both_counter))]
  

tdx_agg_simul_male_diff = list()
tdx_agg_simul_female_diff = list()
tdx_agg_simul_both_diff = list()
tdx_agg_simul_diff_diff = list()
tdx_agg_simul_diff_diff_obs = list()
tdx_agg_simul_male_percent_diff = list()
tdx_agg_simul_female_percent_diff = list()

for (i in 1:length(tdx_agg_simul_male)) {
  cnt = names(tdx_agg_simul_male)[i]
  print(cnt)
  if (!is.null(simul_tdxBcount[[cnt]])) {
    tryCatch(
      expr = {
        yearsim = 2015:2023
        
        diff_men = subset(simul_tdxM[[cnt]]$out_simul_tdx_all, year %in% yearsim)
        diff_women = subset(simul_tdxF[[cnt]]$out_simul_tdx_all, year %in% yearsim)
        diff_both = subset(simul_tdxB[[cnt]]$out_simul_tdx_all, year %in% yearsim)
        
        diff_diff = subset(simul_tdxB[[cnt]]$out_simul_tdx_all, year %in% yearsim)
        diff_diff_obs = subset(simul_tdxB[[cnt]]$out_simul_tdx_all, year %in% yearsim)
        
        per_diff_men = subset(simul_tdxM[[cnt]]$out_simul_tdx_all, year %in% yearsim)
        per_diff_women = subset(simul_tdxF[[cnt]]$out_simul_tdx_all, year %in% yearsim)
        
        
        diff_men$time_dx_med = (
          subset(simul_tdxM[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5] - subset(simul_tdxMcount[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5]
        )
        diff_women$time_dx_med = (
          subset(simul_tdxF[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5] - subset(simul_tdxFcount[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5]
        )
        diff_both$time_dx_med = (
          subset(simul_tdxB[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5] - subset(simul_tdxBcount[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5]
        )
        
        diff_diff$time_dx_med = (
          subset(simul_tdxMcount[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5] -
            subset(simul_tdxFcount[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5]
        )
        
        diff_diff_obs$time_dx_med = (
          subset(simul_tdxM[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5] -
            subset(simul_tdxF[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5]
        )
        
        per_diff_men$time_dx_med = (
          subset(simul_tdxM[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5]/ subset(simul_tdxMcount[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5]
        ) * 100 - 100
        per_diff_women$time_dx_med = (
          subset(simul_tdxF[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5]/ subset(simul_tdxFcount[[cnt]]$out_simul_tdx_all, year %in% yearsim)[, 5]
        ) * 100 - 100
        
        
        quantile(diff_women$time_dx_med, c(0.95, 0.5, 0.05))
        
        quantile(diff_men$time_dx_med, c(0.95, 0.5, 0.05))
        
        
        tdx_agg_simul_male_diff[[cnt]]$out_simul_tdx_all = diff_men
        tdx_agg_simul_female_diff[[cnt]]$out_simul_tdx_all = diff_women
        tdx_agg_simul_both_diff[[cnt]]$out_simul_tdx_all = diff_both
        
        tdx_agg_simul_diff_diff[[cnt]]$out_simul_tdx_all = diff_diff
        tdx_agg_simul_diff_diff_obs[[cnt]]$out_simul_tdx_all = diff_diff_obs
        
        tdx_agg_simul_male_percent_diff[[cnt]]$out_simul_tdx_all = per_diff_men
        tdx_agg_simul_female_percent_diff[[cnt]]$out_simul_tdx_all = per_diff_women
        
        
      },
      error = function(e) {
        message("Caught an error: ", e$message)
        
      },
      finally = {
        
      }
    )
  }
  
}

pepfar_male_ttd = list()
pepfar_female_ttd = list()
pepfar_both_ttd = list()
nonpepfar_both_ttd = list()
nonpepfar_male_ttd = list()
nonpepfar_female_ttd = list()
sort(names(pepfar_male_ttd))
sort(names(nonpepfar_male_ttd))

for (i in 1:length(tdx_agg_simul_male_diff)) {
  cnt = names(tdx_agg_simul_male_diff)[i]
  if (cnt %in% countries) {
    pepfar_male_ttd[[cnt]] = tdx_agg_simul_male_diff[[cnt]]
    pepfar_female_ttd[[cnt]] = tdx_agg_simul_female_diff[[cnt]]
    pepfar_both_ttd[[cnt]] = tdx_agg_simul_both_diff[[cnt]]
    
  } else{
    nonpepfar_male_ttd[[cnt]] = tdx_agg_simul_male_diff[[cnt]]
    nonpepfar_female_ttd[[cnt]] = tdx_agg_simul_female_diff[[cnt]]
    nonpepfar_both_ttd[[cnt]] = tdx_agg_simul_both_diff[[cnt]]
    
  }
  
}

male_agg_diff = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_male_diff, sex = "male")
male_agg_diff %>% get_outcome(2018:2023)
female_agg_diff = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_female_diff, sex = "female")
female_agg_diff %>% get_outcome(2018:2023)
both_agg_diff = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_both_diff, sex = "male+female")
both_agg_diff %>% get_outcome()

diff_agg_diff = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_diff_diff, sex = "male+female")
diff_agg_diff %>% get_outcome(2015:2023)
diff_agg_diff_obs = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_diff_diff_obs, sex = "male+female")
diff_agg_diff_obs %>% get_outcome(2015:2023)

male_agg_per = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_male_percent_diff, sex = "male")
female_agg_per = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_female_percent_diff, sex = "female")

pepfarM = Agg_simul_pool_time_dx_prev_2(pepfar_male_ttd, sex = "male")
pepfarM %>% get_outcome(2015:2023)
pepfarF = Agg_simul_pool_time_dx_prev_2(pepfar_female_ttd, sex = "female")
pepfarF %>% get_outcome(2015:2023)
pepfarB = Agg_simul_pool_time_dx_prev_2(pepfar_both_ttd, sex = "male+female")

non_pepfarM = Agg_simul_pool_time_dx_prev_2(nonpepfar_male_ttd, sex = "male")
non_pepfarM %>% get_outcome(2015:2023)
non_pepfarF = Agg_simul_pool_time_dx_prev_2(nonpepfar_female_ttd, sex = "female")
non_pepfarF %>% get_outcome(2015:2023)
non_pepfarB = Agg_simul_pool_time_dx_prev_2(nonpepfar_both_ttd, sex = "male+female")

#isolate to only countries with a decline

tdx_agg_simul_male_subset = list()
tdx_agg_simul_female_subset = list()
tdx_agg_simul_both_subset = list()

for (i in 1:length(tdx_agg_simul_male_counter)) {
  cnt = names(tdx_agg_simul_male_counter) [i]
  tdx_agg_simul_male_subset[[cnt]] = simul_tdxM[[cnt]]
  tdx_agg_simul_female_subset[[cnt]] = simul_tdxF[[cnt]]
  tdx_agg_simul_both_subset[[cnt]] = simul_tdxB[[cnt]]
}


male_agg = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_male_subset, sex = "male")
male_agg %>% get_outcome(year_search = 2018:2023)
female_agg = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_female_subset, sex = "female")
female_agg %>% get_outcome(year_search = 2018:2023)
both_agg = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_both_subset, sex = "male+female")
both_agg %>% get_outcome()

male_agg_counter = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_male_counter, sex = "male")
female_agg_counter = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_female_counter, sex = "female")
both_agg_counter = Agg_simul_pool_time_dx_prev_2(tdx_agg_simul_both_counter, sex = "male+female")

both_no_decline_agg = Agg_simul_pool_time_dx_prev_2(simul_tdxB, sex = "male+female")

male_agg$time_dx - female_agg$time_dx


# ----plot male_female ttd----
start_year = 2015
male_colour = "steelblue"
female_colour = "firebrick"
end_year = 2023
#install.packages("ggpattern")
#library(ggpattern)

# Define sex setting
sex <- "female"  # Options: "male", "female", "both"

if (sex == "female") {
  col = "firebrick3"
  col2 = "steelblue"
  sex2 = "male"
} else{
  col = "steelblue"
  col2 = "firebrick3"
  sex2 = "female"
}

# Dynamically construct the variable name
var_name <- paste0(sex, "_agg")
var_name2 <- paste0(sex, "_agg_counter")

var_namea = paste0(sex2, "_agg")
var_namea2 = paste0(sex2, "_agg_counter")

plot = ggplot() +
  geom_ribbon(
    data = get(var_name),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_name),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 0.5
  ) +
  geom_ribbon(
    data = get(var_name2),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = 0.2
  ) +
  geom_line(
    data = get(var_name2),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 0.5,
    linetype = 2
  ) +
  
  
  geom_ribbon(
    data = get(var_namea),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col2,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_namea),
    aes(y = time_dx, x = year),
    color = col2,
    linewidth = 0.5
  ) +
  geom_ribbon(
    data = get(var_namea2),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col2,
    alpha = 0.2
  ) +
  geom_line(
    data = get(var_namea2),
    aes(y = time_dx, x = year),
    color = col2,
    linewidth = 0.5,
    linetype = 2
  ) +
  theme_minimal() +
  labs(
    x = NULL,
    y = "Years to diagnosis or AIDS death"
  ) +
  scale_x_continuous(breaks = seq(start_year, end_year, 1),
                     limits = c(start_year, 2023)) +
  scale_y_continuous(limits = c(0, 4)) +
  #max(tdx_female$time_dx_med[tdx_female$year >= start_year]))))+
  # #Add legend for Line 1
  # annotate("segment", x = 2019.4,xend = 2020,y = 0.5,yend = 0.5 ,color = "steelblue", linewidth = 1)+
  # annotate("segment", x = 2020.3,xend = 2020.9,y = 0.5,yend = 0.5 ,color = female_colour, linewidth = 1)+
  # annotate("segment", x = 2019.4,xend = 2020,y = 0.7,yend = 0.7 ,color = "steelblue", linewidth = 0.5,linetype = "dashed")+
  # annotate("segment", x = 2020.3,xend = 2020.9,y = 0.7,yend = 0.7 ,color = female_colour, linewidth = 0.5, linetype = "dashed")+
  # annotate("text", x = 2019.3, y = 0.9, label = "Male", color = "steelblue", hjust = 0, vjust = 0.5)+
  # annotate("text", x = 2020.3, y = 0.9, label = "Female", color = "firebrick3", hjust = 0, vjust = 0.5)+
  # annotate("text", x = 2021.1, y = 0.5, label = "Observed", color = "black", hjust = 0, vjust = 0.5)+
  # annotate("text", x = 2021.1, y = 0.7, label = "Counterfactual", color = "black", hjust = 0, vjust = 0.5)+
  #geom_vline(xintercept = 2018, linetype = "dashed", color = "black", size = 0.5)+
#geom_vline(xintercept = 2016, linetype = "dashed", color = "black", size = 0.1)+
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
  
  
)
plot <- plot + theme_ncomms()
plot

# Figure 4a: saved for "3.7 ncomms figure assembly.R" (last save wins)
save_ncomms_panel(plot, "fig4a_ttd_sex")

plot = ggplot() +
  geom_ribbon(
    data = get(var_name),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_name),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 0.5
  ) +
  geom_ribbon(
    data = get(var_name2),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = 0.2
  ) +
  geom_line(
    data = get(var_name2),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 0.5,
    linetype = 2
  ) +
  
  
  geom_ribbon(
    data = get(var_namea),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col2,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_namea),
    aes(y = time_dx, x = year),
    color = col2,
    linewidth = 0.5
  ) +
  geom_ribbon(
    data = get(var_namea2),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col2,
    alpha = 0.2
  ) +
  geom_line(
    data = get(var_namea2),
    aes(y = time_dx, x = year),
    color = col2,
    linewidth = 0.5,
    linetype = 2
  ) +
  theme_minimal() +
  labs(
    x = NULL,
    y = "Years to diagnosis or AIDS death"
  ) +
  scale_x_continuous(breaks = seq(start_year, end_year, 1),
                     limits = c(start_year, 2023)) +
  scale_y_continuous(limits = c(0, 4)) +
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
    legend.position = "bottom"
    
  )
plot <- plot + theme_ncomms()
plot

# Figure 4a: saved for "3.7 ncomms figure assembly.R" (last save wins)
save_ncomms_panel(plot, "fig4a_ttd_sex")

# Figure 4a source data: both genders, observed and counterfactual
fig4a_dat <- bind_rows(
  female_agg %>% mutate(gender = "Women", scenario = "Observed"),
  female_agg_counter %>% mutate(gender = "Women",
                                scenario = "Counterfactual"),
  male_agg %>% mutate(gender = "Men", scenario = "Observed"),
  male_agg_counter %>% mutate(gender = "Men", scenario = "Counterfactual")
) %>%
  filter(year %in% 2015:2023) %>%
  transmute(year, gender, scenario,
            estimate    = time_dx,
            lower_95CrI = time_dx_lci,
            upper_95CrI = time_dx_uci,
            units       = "Years to diagnosis or AIDS death")
save_ncomms_data(fig4a_dat, "fig4a_ttd_sex")


library(ggplot2)
library(grid)

## match your panel colours (swap in whatever col / col2 are)
sex_cols <- c("Women" = col, "Men" = col2)

## minimal data purely to generate the two guides
leg_df <- data.frame(
  x        = 1:2, y = 1:2,
  Gender      = factor(c("Women", "Men"), levels = c("Women", "Men")),
  Scenario = factor(c("Observed", "Counterfactual"),
                    levels = c("Counterfactual", "Observed"))
)

plot <- ggplot(leg_df, aes(x, y)) +
  geom_ribbon(aes(ymin = y - 1, ymax = y + 1, fill = Gender), alpha = 0.5) +   # filled-box keys
  geom_line(aes(linetype = Scenario), linewidth = 0.5, colour = "grey20") +   # line keys
  scale_fill_manual(values = sex_cols) +
  scale_linetype_manual(values = c("Counterfactual" = 2, "Observed" = 1)) +
  guides(
    fill     = guide_legend(order = 1, override.aes = list(alpha = 0.6)),
    linetype = guide_legend(order = 2, override.aes = list(fill = NA, colour = "grey20"))
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position  = "bottom",
    legend.box       = "horizontal",
    legend.direction = "horizontal",
    legend.title     = element_text(face = "plain"),
    legend.spacing.x = unit(6, "pt")
  )

plot 

# shared legend for Figures 3 and 4 (sex colours, scenario line types)
save_ncomms_panel(plot + theme_ncomms(), "legend_sex_scenario")


# ----map both----

geo_ttd_both = matrix(nrow = 9, ncol = 26)
geo_ttd_both = as.data.frame(geo_ttd_both)
geo_ttd_both[, 1] = 2015:2023

# Figure 5 source data intervals, filled per country in the loop below
fig5_cri <- list()

for (i in 1:length(tdx_agg_simul_female_diff)) {
  cnt = names(tdx_agg_simul_female_diff)[i]
  
  
  agg_temp =  Agg_simul_pool_time_dx_prev(tdx_agg_simul_both_diff[[cnt]]$out_simul_tdx_all, sex = "male+female")
  geo_ttd_both[, i + 1] = agg_temp$time_dx
  # 95% CrI by year, kept for the Figure 5 source data
  fig5_cri[[cnt]] <- data.frame(year        = agg_temp$year,
                                country     = cnt,
                                lower_95CrI = agg_temp$time_dx_lci,
                                upper_95CrI = agg_temp$time_dx_uci)
}
names(geo_ttd_both) = c("year", names(tdx_agg_simul_female_diff))

geo_ttd_both[geo_ttd_both < 0] = 0
geo_ttd_both[geo_ttd_both == 0] = NA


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



# create dataframe with country name and hiv_decline
africa_both_data2015 <-
  data.frame(name = names(geo_ttd_both[, 2:dim(geo_ttd_both)[2]]),
             hiv_decline = unlist(geo_ttd_both[1, 2:dim(geo_ttd_both)[2]]))
# create dataframe with country name and hiv_decline
africa_both_data2016 <-
  data.frame(name = names(geo_ttd_both[, 2:dim(geo_ttd_both)[2]]),
             hiv_decline = unlist(geo_ttd_both[2, 2:dim(geo_ttd_both)[2]]))
# create dataframe with country name and hiv_decline
africa_both_data2017 <-
  data.frame(name = names(geo_ttd_both[, 2:dim(geo_ttd_both)[2]]),
             hiv_decline = unlist(geo_ttd_both[3, 2:dim(geo_ttd_both)[2]]))
# create dataframe with country name and hiv_decline
africa_both_data2018 <-
  data.frame(name = names(geo_ttd_both[, 2:dim(geo_ttd_both)[2]]),
             hiv_decline = unlist(geo_ttd_both[4, 2:dim(geo_ttd_both)[2]]))
# create dataframe with country name and hiv_decline
africa_both_data2019 <-
  data.frame(name = names(geo_ttd_both[, 2:dim(geo_ttd_both)[2]]),
             hiv_decline = unlist(geo_ttd_both[5, 2:dim(geo_ttd_both)[2]]))
# create dataframe with country name and hiv_decline
africa_both_data2020 <-
  data.frame(name = names(geo_ttd_both[, 2:dim(geo_ttd_both)[2]]),
             hiv_decline = unlist(geo_ttd_both[6, 2:dim(geo_ttd_both)[2]]))
# create dataframe with country name and hiv_decline
africa_both_data2021 <-
  data.frame(name = names(geo_ttd_both[, 2:dim(geo_ttd_both)[2]]),
             hiv_decline = unlist(geo_ttd_both[7, 2:dim(geo_ttd_both)[2]]))
# create dataframe with country name and hiv_decline
africa_both_data2022 <-
  data.frame(name = names(geo_ttd_both[, 2:dim(geo_ttd_both)[2]]),
             hiv_decline = unlist(geo_ttd_both[8, 2:dim(geo_ttd_both)[2]]))
# create dataframe with country name and hiv_decline
africa_both_data2023 <-
  data.frame(name = names(geo_ttd_both[, 2:dim(geo_ttd_both)[2]]),
             hiv_decline = unlist(geo_ttd_both[9, 2:dim(geo_ttd_both)[2]]))

# Figure 5 source data, filled per year in the loop below
fig5_lst <- list()

for (j in 1:length(geo_ttd_both$year)) {
  year1 = geo_ttd_both$year[j]
  # Merge with map data
  africa_map <- africa_anc %>%
    left_join(get(paste0("africa_both_data", year1)), by = c("name" = "name"))
  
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
    "eSwatini",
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
  africa_map$category
  
  plot_africa_ttd = ggplot() +
    # Gradient layer for hiv_decline
    geom_sf(
      data = africa_map %>% filter(category == "Gradient"),
      aes(fill = hiv_decline),
      color = "black",
      linewidth = 0.1
    ) +
    scale_fill_viridis_c(
      option = "magma",
      na.value = "white",
      name = "Additional years\nto diagnosis",
      direction = -1,
      limits = c(0, 3.5),
      breaks = c(seq(0, 3.5, by = 0.5)),
      guide = guide_colourbar(order = 1, display = "gradient")
      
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
      name = NULL,
      values = c("pepfar" = "NA"),
      labels = c("pepfar" = NULL),
      guide = NULL  # Remove legend if unnecessary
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
        face = "bold",
        # Center the title
        size = 18           # Adjust the font size
      ),
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.background = element_rect(fill = "transparent", color = NA),
      legend.background = element_rect(fill = "transparent", color = NA),
      legend.box.background = element_rect(fill = "transparent", color = NA),
      #legend.key = element_rect(size = 0.1),
      #legend.key.size = c(2,2)
      
    ) +
    
    #labs(title = paste0("Difference in Time to Diagnosis or AIDS death between Counterfactual and Observed in ",year1))+
    labs(title = year1) +
    theme_ncomms() +
    map_axes_ncomms()
  plot_africa_ttd
  
  # Figure 5 (one map per year): saved for "3.7 ncomms figure assembly.R"
  save_ncomms_panel(plot_africa_ttd, paste0("fig5_ttd_map_", year1))

  # Figure 5 source data for this year: modelled countries only (all
  # others drawn grey, "Not included"); estimate NA = no decline
  fig5_lst[[as.character(year1)]] <- sf::st_drop_geometry(africa_map) %>%
    filter(category != "Selected Countries") %>%
    transmute(year     = year1,
              country  = name,
              category = ifelse(category == "Gradient",
                                "Additional years", "No decline"),
              estimate = hiv_decline,
              units    = "Additional years to diagnosis or AIDS death")
  
}

# Figure 5 source data: only the years drawn in 3.7 (keep equal to
# f5_years there); interval NA where no decline (estimate NA)
fig5_years <- 2018:2023
fig5_dat   <- bind_rows(fig5_lst) %>%
  filter(year %in% fig5_years) %>%
  left_join(bind_rows(fig5_cri), by = c("year", "country")) %>%
  mutate(lower_95CrI = ifelse(is.na(estimate), NA, lower_95CrI),
         upper_95CrI = ifelse(is.na(estimate), NA, upper_95CrI)) %>%
  relocate(units, .after = last_col()) %>%
  arrange(year, country)
save_ncomms_data(fig5_dat, "fig5_ttd_map")

## map axis
year1 = geo_ttd_both$year[j]
# Merge with map data
africa_map <- africa_anc %>%
  left_join(get(paste0("africa_both_data", year1)), by = c("name" = "name"))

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
  "eSwatini",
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
north_Africa = c("W. Sahara", "Morocco", "Libya", "Tunisia", "Egypt", "Algeria")

africa_map <- africa_map %>%
  mutate(
    category = case_when(
      (name %in% north_Africa) ~ "North africa",!(name %in% black_countries) ~ "Selected Countries",
      is.na(hiv_decline) ~ "No Data",
      
      TRUE ~ "Gradient"
    ),
    pepfar = case_when(name %in% countries ~ "pepfar",
                       TRUE ~ "not")
  )
africa_map$category

plot_africa_ttd = ggplot() +
  # Gradient layer for hiv_decline
  geom_sf(
    data = africa_map %>% filter(category == "Gradient"),
    aes(fill = hiv_decline),
    color = "black"
  ) +
  scale_fill_viridis_c(
    option = "magma",
    na.value = "white",
    name = "Additional \nyears to\ndiagnosis",
    direction = -1,
    limits = c(0, 3.1),
    breaks = c(seq(0, 3.1, by = 0.6)),
    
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
    name = NULL,
    values = c(
      "No Data" = "white",
      "Selected Countries" = "grey80",
      "North africa" = "grey70"
      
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
    labels = c("pepfar" = NULL),
    guide = NULL  # Remove legend if unnecessary
  ) +
  
  # Theme and labels
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    legend.position = "top",
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      # Center the title
      size = 16),
    legend.key = element_rect(size = 0.1),
    legend.text = element_text(size = 10),
    legend.title = element_text(size = 10)
    
  ) +
  labs(title = year1) +
  theme()
plot_africa_ttd

ggsave(
  plot = plot_africa_ttd,
  file = file.path(path_out, "time to diagnosis africa/plot legend.png"),
  width = 10,
  height = 7,
  dpi = 700
)



# ----plot female diff ttd----
start_year = 2015
male_colour = "steelblue"
female_colour = "firebrick"
end_year = 2023

# Define sex setting
sex <- "female"  # Options: "male", "female", "both"

if (sex == "female") {
  col = "firebrick3"
  col2 = "steelblue"
  sex2 = "male"
} else{
  col = "steelblue"
  col2 = "firebrick3"
  sex2 = "female"
}

# Dynamically construct the variable name
var_name <- paste0(sex, "_agg_diff")

var_namea = paste0(sex2, "_agg_diff")

plot = ggplot() +
  geom_ribbon(
    data = get(var_name),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_name),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 0.5
  ) +
  
  geom_ribbon(
    data = get(var_namea),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col2,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_namea),
    aes(y = time_dx, x = year),
    color = col2,
    linewidth = 0.5
  ) +
  theme_minimal() +
  labs(
    x = NULL,
    y = "Additional years to diagnosis or AIDS death"
  ) +
  scale_x_continuous(breaks = seq(start_year, end_year, 1),
                     limits = c(start_year, 2023)) +
  scale_y_continuous(limits = c(-0.1, 1.01)) +
  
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
    
    
  )
plot <- plot + theme_ncomms()
plot

# Figure 4b: saved for "3.7 ncomms figure assembly.R" (last save wins)
save_ncomms_panel(plot, "fig4b_ttd_diff")


# ---- legend ----

# ----plot female diff ttd----
start_year = 2015
male_colour = "steelblue"
female_colour = "firebrick"
end_year = 2023

# Define sex setting
sex <- "female"  # Options: "male", "female", "both"

if (sex == "female") {
  col = "firebrick3"
  col2 = "steelblue"
  sex2 = "male"
} else{
  col = "steelblue"
  col2 = "firebrick3"
  sex2 = "female"
}

# Dynamically construct the variable name
var_name <- paste0(sex, "_agg_diff")

var_namea = paste0(sex2, "_agg_diff")

plot = ggplot() +
  geom_ribbon(
    data = get(var_name),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_name),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 0.5
  ) +
  
  geom_ribbon(
    data = get(var_namea),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col2,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_namea),
    aes(y = time_dx, x = year),
    color = col2,
    linewidth = 0.5
  ) +
  theme_minimal() +
  labs(
    x = NULL,
    y = "Additional years to diagnosis or AIDS death"
  ) +
  scale_x_continuous(breaks = seq(start_year, end_year, 1),
                     limits = c(start_year, 2023)) +
  scale_y_continuous(limits = c(-0.1, 1.01)) +
  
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
    
    
  )
plot <- plot + theme_ncomms()
plot

# Figure 4b: saved for "3.7 ncomms figure assembly.R" (last save wins)
save_ncomms_panel(plot, "fig4b_ttd_diff")

# Figure 4b source data: observed minus counterfactual, by gender
fig4b_dat <- bind_rows(
  female_agg_diff %>% mutate(gender = "Women"),
  male_agg_diff %>% mutate(gender = "Men")
) %>%
  filter(year %in% 2015:2023) %>%
  transmute(year, gender,
            estimate    = time_dx,
            lower_95CrI = time_dx_lci,
            upper_95CrI = time_dx_uci,
            units       = "Additional years to diagnosis or AIDS death")
save_ncomms_data(fig4b_dat, "fig4b_ttd_diff")


#---- pepfar ----

pepfarM
non_pepfarM
pepfarF
non_pepfarF
data <- data.frame(
  Country = c("**Pepfar**", "**non-Pepfar**"),
  CentralEstimate = c(pepfarB[9, 4:6][[1]], non_pepfarB[9, 4:6][[1]]),
  LowerCI = c(pepfarB[9, 4:6][[2]], non_pepfarB[9, 4:6][[2]]),
  UpperCI = c(pepfarB[9, 4:6][[3]], non_pepfarB[9, 4:6][[3]])
)


data[4, 2:4] = 0



plot1 = ggplot(data, aes(x = Country, y = CentralEstimate)) +
  geom_errorbar(aes(ymin = LowerCI, ymax = UpperCI),
                width = 0.15,
                color = "red") +  # Error bars for 95% CI
  geom_point(size = 1.5, color = "black") +  # Central estimate as a point
  theme_minimal() +
  labs(title = "Additional Years of Median Time to Diagnosis or\nAIDS Death in PEPFAR and non-PEPFAR Countries in 2023",
       x = NULL,
       y = "Additional years to diagnosis\nor AIDS death") +
  # caption = paste0("Footnote1: PEPFAR countries:\n",
  #                  # stringr::str_wrap(paste(names(tdx_agg_simul_male)[names(tdx_agg_simul_male)%in%countries][1:5], collapse = ", "),width = 80),"\n",
  #                  stringr::str_wrap(paste(sort(names(pepfar_male_ttd)), collapse = ", "),width = 120),"\n",
  #                  "\nFootnote2: NON-PEPFAR countries:\n",
  #                  # stringr::str_wrap(paste(names(tdx_agg_simul_male)[!(names(tdx_agg_simul_male)%in%countries)][1:5], collapse = ", "),width = 10),"\n",
  #                  stringr::str_wrap(paste(sort(names(nonpepfar_male_ttd)), collapse = ", "),width = 120)
  # ))+
  # annotate("text", x = 1, y = 0.55, label = "non-PEPFAR", size = 5) +
  # annotate("text", x = 2, y = 0.55, label = "PEPFAR", size = 5) +
  # geom_segment(aes(x = 0.7, xend = 1.3, y = 0.5, yend = 0.5), linewidth = 0.3) + # Line for PEPFAR
  # geom_segment(aes(x = 1.7, xend = 2.3, y = 0.5, yend = 0.5), linewidth = 0.3) + # Line for PEPFAR
scale_y_continuous(limits = c(-0.09, 0.6)) +
  scale_x_discrete(labels = c("NON-PEPFAR", "PEPFAR")) +
  theme(
    plot.caption = element_text(size = 10, hjust = 0),
    plot.title = element_text(size = 12, hjust = 0.5),
    axis.text.x = element_text(size = 10),
    # Increase text size and make bold
    axis.text.y = element_text(size = 10),
    # Increase text size and make bold
    axis.title.y = element_text(size = 10)  # Increase text size and make bold
    
  )


pepfarM
non_pepfarM
pepfarF
non_pepfarF

# explicit order so the Women/Men labels and group headers below always
# match the data, whatever the locale's sort order
data <- data.frame(
  Country = factor(
    c(
      "**Pepfar Male**",
      "**Pepfar Female**",
      "**non-Pepfar Male**",
      "**non-Pepfar Female**"
    ),
    levels = c("**non-Pepfar Female**", "**non-Pepfar Male**",
               "**Pepfar Female**", "**Pepfar Male**")
  ),
  CentralEstimate = c(pepfarM[9, 4:6][[1]], pepfarF[9, 4:6][[1]], non_pepfarM[9, 4:6][[1]], non_pepfarF[9, 4:6][[1]]),
  LowerCI = c(pepfarM[9, 4:6][[2]], pepfarF[9, 4:6][[2]], non_pepfarM[9, 4:6][[2]], non_pepfarF[9, 4:6][[2]]),
  UpperCI = c(pepfarM[9, 4:6][[3]], pepfarF[9, 4:6][[3]], non_pepfarM[9, 4:6][[3]], non_pepfarF[9, 4:6][[3]])
)


plot1 = ggplot(data, aes(x = Country, y = CentralEstimate)) +
  geom_errorbar(aes(ymin = LowerCI, ymax = UpperCI),
                width = 0.1,
                color = "red") +  # Error bars for 95% CI
  geom_point(size = 1.5, color = "black") +  # Central estimate as a point
  theme_minimal() +
  labs(title = "Additional Years of Median Time to Diagnosis\n or AIDS Death in PEPFAR and non-PEPFAR\nCountries in 2023",
       x = NULL,
       y = "Additional years to diagnosis\nor AIDS death") +
  
  #   caption = paste0("Footnote1: PEPFAR countries:\n",
  #                    # stringr::str_wrap(paste(names(tdx_agg_simul_male)[names(tdx_agg_simul_male)%in%countries][1:5], collapse = ", "),width = 80),"\n",
  #                    stringr::str_wrap(paste(sort(names(tdx_agg_simul_male)[names(tdx_agg_simul_male)%in%countries][1:14]), collapse = ", "),width = 120),"\n",
  #                    "\nFootnote2: NON-PEPFAR countries:\n",
  #                    # stringr::str_wrap(paste(names(tdx_agg_simul_male)[!(names(tdx_agg_simul_male)%in%countries)][1:5], collapse = ", "),width = 10),"\n",
  #                    stringr::str_wrap(paste(sort(names(tdx_agg_simul_male)[!(names(tdx_agg_simul_male)%in%countries)][1:10]), collapse = ", "),width = 120)
  #   ))+
  annotate(
    "text",
    x = 1.5,
    y = 1.4,
    label = "non-PEPFAR",
    size = 2.3,
    fontface = "bold"
  ) +
  annotate(
    "text",
    x = 3.5,
    y = 1.4,
    label = "PEPFAR",
    size = 2.3,
    fontface = "bold"
  ) +
  geom_segment(aes(
    x = 0.8,
    xend = 2.2,
    y = 1.35,
    yend = 1.35
  ), linewidth = 0.3) + # Line for PEPFAR
  geom_segment(aes(
    x = 2.8,
    xend = 4.2,
    y = 1.35,
    yend = 1.35
  ), linewidth = 0.3) + # Line for PEPFAR
  scale_y_continuous(limits = c(0, 1.40)) +
  scale_x_discrete(labels = c("Women", "Men", "Women", "Men")) +
  theme(
    plot.caption = element_text(size = 10, hjust = 0),
    plot.title = element_text(size = 16, hjust = 0.6, face = "bold"),
    axis.text.x = element_text(size = 15, face = "bold"),
    # Increase text size and make bold
    axis.text.y = element_text(size = 15, face = "bold"),
    # Increase text size and make bold
    axis.title.y = element_text(
      size = 15,
      face = "bold",
      vjust = 2,
      hjust = 0.5
    )  # Increase text size and make bold
    
  )


plot1



plot1 <- plot1 + theme_ncomms()

# Supplementary Figure S3c: saved for "3.8 supplement figure assembly.R"
save_ncomms_panel(plot1, "supp_s3c_ttd_pepfar")

# Supplementary Figure S3c source data: 2023, by PEPFAR status and gender
s3c_dat <- data %>%
  arrange(Country) %>%
  transmute(year        = 2023,
            pepfar      = ifelse(grepl("non-Pepfar", Country),
                                 "non-PEPFAR", "PEPFAR"),
            gender      = ifelse(grepl("Female", Country), "Women", "Men"),
            estimate    = CentralEstimate,
            lower_95CrI = LowerCI,
            upper_95CrI = UpperCI,
            units       = "Additional years to diagnosis or AIDS death")
save_ncomms_data(s3c_dat, "supp_s3c_ttd_pepfar")




# ----plot male ttd----
start_year = 2015
male_colour = "steelblue"
female_colour = "firebrick"
end_year = 2023
#install.packages("ggpattern")
#library(ggpattern)

# Define sex setting
sex <- "male"  # Options: "male", "female", "both"

if (sex == "female") {
  col = "steelblue"
  col2 = "steelblue"
  sex2 = "male"
} else{
  col = "steelblue"
  col2 = "steelblue"
  sex2 = "male"
}

# Dynamically construct the variable name
var_name <- paste0(sex, "_agg")
var_name2 <- paste0(sex, "_agg_counter")

var_namea = paste0(sex2, "_agg")
var_namea2 = paste0(sex2, "_agg_counter")

plot = ggplot() +
  geom_ribbon(
    data = get(var_name),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_name),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 1
  ) +
  geom_ribbon(
    data = get(var_name2),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = 0.2
  ) +
  geom_line(
    data = get(var_name2),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 1,
    linetype = 2
  ) +
  
  
  geom_ribbon(
    data = get(var_namea),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col2,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_namea),
    aes(y = time_dx, x = year),
    color = col2,
    linewidth = 1
  ) +
  geom_ribbon(
    data = get(var_namea2),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col2,
    alpha = 0.2
  ) +
  geom_line(
    data = get(var_namea2),
    aes(y = time_dx, x = year),
    color = col2,
    linewidth = 1,
    linetype = 2
  ) +
  theme_minimal() +
  labs(
    title = paste0(
      "Pooled Median Time to Diagnosis\nor AIDS Death ",
      "by Gender in\nCountries With a Decline: ",
      start_year,
      "-",
      end_year
    ),
    x = NULL,
    y = "Years to Diagnosis or AIDS Death"
  ) +
  scale_x_continuous(breaks = seq(start_year, end_year, 1),
                     limits = c(start_year, 2023)) +
  scale_y_continuous(limits = c(0, 4)) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16),
    # Center the title,
    axis.title.x = element_text(size = 15),
    axis.title.y = element_text(size = 15),
    axis.text.x = element_text(size = 15),
    axis.text.y = element_text(size = 15),
    
    
  )
plot


ggsave(
  plot = plot,
  file = file.path(path_out, "_tdx_paper male.png"),
  width = 5,
  height = 5,
  dpi = 500,
  scale = 1
)


# ----plot male_female ttd----
start_year = 2015
male_colour = "steelblue"
female_colour = "firebrick"
end_year = 2023
#install.packages("ggpattern")
#library(ggpattern)

# Define sex setting
sex <- "female"  # Options: "male", "female", "both"

if (sex == "female") {
  col = "firebrick3"
  col2 = "firebrick3"
  sex2 = "female"
} else{
  col = "firebrick3"
  col2 = "firebrick3"
  sex2 = "female"
}

# Dynamically construct the variable name
var_name <- paste0(sex, "_agg")
var_name2 <- paste0(sex, "_agg_counter")

var_namea = paste0(sex2, "_agg")
var_namea2 = paste0(sex2, "_agg_counter")

plot = ggplot() +
  geom_ribbon(
    data = get(var_name),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_name),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 1
  ) +
  geom_ribbon(
    data = get(var_name2),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = 0.2
  ) +
  geom_line(
    data = get(var_name2),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 1,
    linetype = 2
  ) +
  
  
  geom_ribbon(
    data = get(var_namea),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col2,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_namea),
    aes(y = time_dx, x = year),
    color = col2,
    linewidth = 1
  ) +
  geom_ribbon(
    data = get(var_namea2),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col2,
    alpha = 0.2
  ) +
  geom_line(
    data = get(var_namea2),
    aes(y = time_dx, x = year),
    color = col2,
    linewidth = 1,
    linetype = 2
  ) +
  theme_minimal() +
  labs(
    title = paste0(
      "Pooled Median Time to Diagnosis or AIDS Death\n ",
      "by Gender in Countries With a Decline: ",
      start_year,
      "-",
      end_year
    ),
    x = NULL,
    y = "Years to Diagnosis or AIDS Death"
  ) +
  scale_x_continuous(breaks = seq(start_year, end_year, 1),
                     limits = c(start_year, 2023)) +
  scale_y_continuous(limits = c(0, 4)) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16),
    # Center the title,
    axis.title.x = element_text(size = 15),
    axis.title.y = element_text(size = 15),
    axis.text.x = element_text(size = 15),
    axis.text.y = element_text(size = 15),
    
    
  )
plot


ggsave(
  plot = plot,
  file = file.path(path_out, "_tdx_paper female.png"),
  width = 5,
  height = 5,
  dpi = 500,
  scale = 1
)


# ----plot both ttd----
start_year = 2015
male_colour = "steelblue"
female_colour = "firebrick"
end_year = 2023
#install.packages("ggpattern")
#library(ggpattern)

# Define sex setting
sex <- "both"  # Options: "male", "female", "both"

if (sex == "both") {
  col = "cyan4"
  col2 = "firebrick3"
  sex2 = "female"
} else{
  col = "firebrick3"
  col2 = "firebrick3"
  sex2 = "female"
}

# Dynamically construct the variable name
var_name <- paste0(sex, "_agg")
var_name2 <- paste0(sex, "_agg_counter")


plot = ggplot() +
  geom_ribbon(
    data = get(var_name),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_name),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 0.5
  ) +
  geom_ribbon(
    data = get(var_name2),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = 0.2
  ) +
  geom_line(
    data = get(var_name2),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 0.5,
    linetype = 2
  ) +
  
  
  theme_minimal() +
  labs(
    title = paste0(
      "Pooled Median Time to Diagnosis or AIDS Death\n ",
      "in Countries With a Decline: ",
      start_year,
      "-",
      end_year
    ),
    x = NULL,
    y = "Years to diagnosis or AIDS death"
  ) +
  scale_x_continuous(breaks = seq(start_year, end_year, 1),
                     limits = c(start_year, 2023)) +
  scale_y_continuous(limits = c(0, 4)) +
  theme(
    plot.title = element_text(hjust = 0.7, size = 16, face = "bold"),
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
    
    
    
  )

plot <- plot + theme_ncomms()
plot

# Supplementary Figure S3b: saved for "3.8 supplement figure assembly.R"
save_ncomms_panel(plot, "supp_s3b_ttd_both")

# Supplementary Figure S3b source data: both genders, both scenarios
s3b_dat <- bind_rows(
  both_agg %>% mutate(scenario = "Observed"),
  both_agg_counter %>% mutate(scenario = "Counterfactual")
) %>%
  filter(year %in% 2015:2023) %>%
  transmute(year, gender = "Both", scenario,
            estimate    = time_dx,
            lower_95CrI = time_dx_lci,
            upper_95CrI = time_dx_uci,
            units       = "Years to diagnosis or AIDS death")
save_ncomms_data(s3b_dat, "supp_s3b_ttd_both")




# ----plot both no decline ttd----
start_year = 2015
male_colour = "steelblue"
female_colour = "firebrick"
end_year = 2023
#install.packages("ggpattern")
#library(ggpattern)

# Define sex setting
sex <- "both"  # Options: "male", "female", "both"

if (sex == "both") {
  col = "cyan3"
  col2 = "firebrick3"
  sex2 = "female"
} else{
  col = "firebrick3"
  col2 = "firebrick3"
  sex2 = "female"
}

# Dynamically construct the variable name
var_name <- paste0(sex, "_no_decline_agg")
var_name2 <- paste0(sex, "_agg_counter")


plot = ggplot() +
  geom_ribbon(
    data = get(var_name),
    aes(
      x = year,
      ymin = time_dx_lci,
      ymax = time_dx_uci,
      group = 1
    ),
    fill = col,
    alpha = ifelse(sex == "female", 0.2, 0.3)
  ) +
  geom_line(
    data = get(var_name),
    aes(y = time_dx, x = year),
    color = col,
    linewidth = 1
  ) +
  
  theme_minimal() +
  labs(
    title = paste0(
      "Pooled Median Time to Diagnosis or AIDS Death\n ",
      "in All Modelled Countries: ",
      start_year,
      "-",
      end_year
    ),
    x = NULL,
    y = "Years to Diagnosis or AIDS Death"
  ) +
  scale_x_continuous(breaks = seq(start_year, end_year, 1),
                     limits = c(start_year, 2023)) +
  scale_y_continuous(limits = c(0, 4)) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12),
    # Center the title,
    axis.title.x = element_text(size = 10),
    axis.title.y = element_text(size = 10),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    
    
  )
plot


ggsave(
  plot = plot,
  file = file.path(path_out, "_tdx_paper both_decline_no counter.png"),
  width = 5,
  height = 5,
  dpi = 500,
  scale = 1
)

