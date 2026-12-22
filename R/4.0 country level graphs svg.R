hivdemo_proj_list <- readRDS(here::here("data/hivdemo_proj_dt_cnt.rds"))

pmtct_list <- readRDS(here::here("data/pmtct_list_cnt.rds"))
make_country = readRDS(here::here("data/make_country_simul_final.rds"))
source(here::here("R/1.0 simmod.R"))
source(here::here("R/1.1 tot test out.R"))
source(here::here("R/0.6 time dx functions.R"))
source(here::here("R/0.5 simul-aware-functions.R"))
source(here::here("R/0.4 functions.R"))
library(Rcpp)
library(Matrix)
library(first90)
library(tidyverse)
library(patchwork)
library(ggplot2)
library(grid)
library(gridExtra)
library(data.table)


img_dir <- here::here("outputs/country_png")
dir.create(img_dir, recursive = TRUE, showWarnings = FALSE)

# safe filename
slug <- function(x){
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "-", x)
  x <- gsub("(^-|-$)", "", x)
  x
}

namelist = names(make_country)#[c(1,2,6,11,17,20,23,27)]

make_country$Niger$tdx_male_counter = NULL

make_country$Niger$survey_hts[(make_country$Niger$survey_hts$year == 2006 & 
                                 make_country$Niger$survey_hts$sex == "male"&
                                 make_country$Niger$survey_hts$agegr == "15-24"&
                                 make_country$Niger$survey_hts$hivstatus == "positive"),7:10] = c(0.00500000, 0.20916501, 0.000000000, 0.4099559)

make_country$Niger$survey_hts[(make_country$Niger$survey_hts$year == 2006 & 
                                 make_country$Niger$survey_hts$sex == "female"&
                                 make_country$Niger$survey_hts$agegr == "35-49"&
                                 make_country$Niger$survey_hts$hivstatus == "positive"),7:10] = c(0.00500000, 0.07268548, 0.000000000, 0.14246091)


make_country$Niger$survey_hts[(make_country$Niger$survey_hts$year == 2012 & 
                                 make_country$Niger$survey_hts$sex == "male"&
                                 make_country$Niger$survey_hts$agegr == "25-34"&
                                 make_country$Niger$survey_hts$hivstatus == "positive"),7:10] = c(0.00500000, 0.17320508, 0.000000000, 0.3394757)


for(cnt in sort(namelist)[26]){
  if(is.null(make_country[[cnt]]$aware_both)){ 
    next
  }
  # panel alignment 
  panel_align_theme <- theme(
    plot.title.position = "panel",
    plot.margin = margin(6, 0, 6, 0),
    axis.title.y = element_text(margin = margin(r = 3),size = 14,vjust = 0),
    plot.title = element_text(size = 12,hjust = 0,face = "bold")
  )
  
  # Render a section title
  id <- tolower(cnt)
  id <- gsub("[^a-z0-9]+", "-", id)
  id <- gsub("(^-|-$)", "", id)
  
  cat(sprintf("\n\n## %s {#%s}\n\n", cnt, id))
    
    
    
    
    ## survey fits tot----
    
    panel_survey_theme <- theme(
      plot.title.position = "panel",
      plot.title = element_text(hjust = 0.5,size = 12),
      plot.margin = margin(0, 0, 0, 0),
      axis.title.y = element_text(#margin = margin(r = 3),
        size = 12),
      
    )
    
    hivstatus = "all"
    
    # female all
    a = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                       sex = "female",  hivstatus = hivstatus, 
                       age = "15-24", year_start = 2000, year_end = 2023,
                       TitleT = F,axisx = F,axisx_text = F)   
    # female all
    b = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                       sex = "female",  hivstatus = hivstatus, 
                       age = "25-34", year_start = 2000, year_end = 2023,
                       TitleT = F,axisy = F,axisx = F,axisx_text = F,axisy_text = F)   
    # female all
    c = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                       sex = "female",  hivstatus = hivstatus, 
                       age = "35-49", year_start = 2000, year_end = 2023,TitleT = F,
                       axisy = F,axisx = F,axisx_text = F,axisy_text = F)   
    
    
    # male all
    am = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                        sex = "male",  hivstatus = hivstatus, 
                        age = "15-24", year_start = 2000, year_end = 2023,TitleT = F,axis_angle = 315)   
    # male all
    bm = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                        sex = "male",  hivstatus = hivstatus, 
                        age = "25-34", year_start = 2000, year_end = 2023,
                        TitleT = F,axisy = F,axisy_text = F,axis_angle = 315)   
    # male all
    cm = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                        sex = "male",  hivstatus = hivstatus, 
                        age = "35-49", year_start = 2000, year_end = 2023,
                        TitleT = F,axisy = F,axisy_text = F,axis_angle = 315)   
    
    
    a  <- a  + ggtitle("age: 15–24") + labs(y = "Female\nProportion Evertested") + panel_survey_theme
    b  <- b  + ggtitle("age: 25–34") + labs(y = NULL)     + panel_survey_theme
    c  <- c  + ggtitle("age: 35–49") + labs(y = NULL)     + panel_survey_theme
    
    am <- am + labs(y = "Male\nProportion Evertested")  + panel_survey_theme
    bm <- bm + labs(y = NULL)    + panel_survey_theme
    cm <- cm + labs(y = NULL)    + panel_survey_theme
    
    survey_panels <- (a + b + c) / (am + bm + cm)  +
      plot_layout(heights = c(1,1))
    
    
    survey_title = ggplot() +
      theme_void() +
      labs(title = paste0("Proportion Evertested 2000 to 2023\nby age: ", cnt)) +
      theme(
        plot.title = element_text(hjust = 0, size = 12,face = "bold"),
        plot.margin = margin(0, 0, 0, 0)  # small gap below the title
      )
    
    survey_plot  <- survey_title / survey_panels + plot_layout(heights = c(0.01, 1))
    
    ## survey fits totpos----
    
    # female hiv+
    a1 = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                        sex = "female", hivstatus = "positive", 
                        age = "15-24", year_start = 2000, year_end = 2023,
                        TitleT = F,axisx = F,axisx_text = F)
    # female hiv+
    b1 = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                        sex = "female", hivstatus = "positive", 
                        age = "25-34", year_start = 2000, year_end = 2023,
                        TitleT = F, axisy = F,axisx = F,axisx_text = F,axisy_text = F)   
    
    # female hiv+
    c1 = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                        sex = "female", hivstatus = "positive", 
                        age = "35-49", year_start = 2000, year_end = 2023,TitleT = F,
                        axisy = F,axisx = F,axisx_text = F,axisy_text = F)   
    
    
    # male hiv+
    a1m = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                         sex = "male", hivstatus = "positive", 
                         age = "15-24", year_start = 2000, year_end = 2023,TitleT = F,axis_angle = 315)
    # male hiv+
    b1m = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                         sex = "male", hivstatus = "positive", 
                         age = "25-34", year_start = 2000, year_end = 2023,
                         TitleT = F,axisy = F,axisy_text = F,axis_angle = 315)   
    
    # male hiv+
    c1m = graph_evertest(make_country[[cnt]], cnt = cnt, dat_org = make_country[[cnt]]$survey_hts,
                         sex = "male", hivstatus = "positive", 
                         age = "35-49", year_start = 2000, year_end = 2023,
                         TitleT = F,axisy = F,axisy_text = F,axis_angle = 315)   
    
    
    
    a1  <- a1  + ggtitle("age: 15–24") + labs(y = "Female\nProportion Evertested") + panel_survey_theme
    b1  <- b1  + ggtitle("age: 25–34") + labs(y = NULL)     + panel_survey_theme
    c1  <- c1  + ggtitle("age: 35–49") + labs(y = NULL)     + panel_survey_theme
    
    a1m <- a1m + labs(y = "Male\nProportion Evertested") + panel_survey_theme
    b1m <- b1m + labs(y = NULL)   + panel_survey_theme
    c1m <- c1m + labs(y = NULL)   + panel_survey_theme
    
    survey_panels_pos <- (a1 + b1 + c1) / (a1m + b1m + c1m) + 
      plot_layout(heights = c(1, 1))
    
    survey_title_pos = ggplot() +
      theme_void() +
      labs(title = paste0("Proportion Positive Evertested 2000 to 2023\nby age: ", cnt)) +
      theme(
        plot.title = element_text(hjust = 0, size = 12,face = "bold"),
        plot.margin = margin(0, 0, 0, 0)  # small gap below the title
      )
    survey_plot_pos  <- survey_title_pos / survey_panels_pos + plot_layout(heights = c(0.01, 1))
    
    
    #survey_plot_pos
    
    ## test fits----
    
    
    vct = graph_tot_tests(make_country[[cnt]], cnt = cnt, sex = "both",  hivstatus = "all", 
                          test_type = "vcttests", year_start = 2000, year_end = 2023)
    vct_pos = graph_tot_tests(make_country[[cnt]], cnt = cnt, sex = "both", hivstatus = "positive",
                              test_type = "vcttests", year_start = 2000, year_end = 2023)
    
    
    
    # anc tests
    anc = graph_tot_tests(make_country[[cnt]], cnt = cnt, sex = "both",  hivstatus = "all",
                          test_type = "anctests", year_start = 2000, year_end = 2023)
    anc_pos = graph_tot_tests(make_country[[cnt]], cnt = cnt, sex = "both", hivstatus = "positive", 
                              test_type = "anctests", year_start = 2000, year_end = 2023)
    
    
    ## graphing-----
    #' graphs
    #' vct
    #' vctpos
    #' anc
    #' ancpos
    #' ttd
    #' awareplotfemale
    #' awareplotmale
    #' survey_plot
    #' survey_plot_pos
    
  #ENSURE alignment
  vct            <- vct            + panel_align_theme
  vct_pos        <- vct_pos        + panel_align_theme
  anc            <- anc            + panel_align_theme
  anc_pos        <- anc_pos        + panel_align_theme
  
  
  design <- "
  AB
  CD
  EF
  "
  
  final_plot <- wrap_plots(
    A = vct,            B = vct_pos,
    C = anc,            D = anc_pos,
    E = survey_plot,    F = survey_plot_pos,
    design = design
  ) + plot_layout(
    heights = c(0.8, 0.8, 1),  # row heights now apply to BOTH columns
    widths  = c(1, 1)
  )
  print(final_plot)
  
  
  # fn <- file.path(img_dir, paste0(slug(cnt), ".png"))
  # 
  # ggsave(
  #   filename = fn,
  #   plot     = final_plot,
  #   width    = 14,
  #   height   = 20,
  #   units    = "in",
  #   dpi      = 1000,
  #   bg       = "white"
  # )
  # install.packages("svglite")
  svglite::svglite(fn <- file.path(img_dir, paste0(slug(cnt), ".svg")),
                   width = 14, height = 20)
  print(final_plot)
  dev.off()
  
}




