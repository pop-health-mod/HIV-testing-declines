library(ggh4x)
library(tidyverse)
library(first90)

make_country = readRDS(here::here("data/make_country_simul_final.rds"))


# make survey program and ANC program data/ pmtct data avilibility graphs
testtype = c("tot", "vct", "anc")
prgpres = data.frame(year = vector(),
                     Modality = vector(),
                     country = vector())
for (i in 1:length(make_country)) {
  cnt = names(make_country)[i]
  print(cnt)
  # some countries have sex stratification (and include both, i.e. male, female, both)
  # this code ensure no double counting
  prg <- make_country[[i]]$prgm_dat %>%
    group_by(country, year) %>%
    summarise(across(everything(), ~ {
      if ("both" %in% sex) {
        .[sex == "both"][1]
      } else if (is.numeric(.)) {
        sum(.[sex %in% c("male", "female")], na.rm = TRUE)
      } else if (cur_column() == "sex") {
        "both"
      } else {
        first(.[sex %in% c("male", "female")])
      }
    }),
    .groups = "drop")
  
  prg = prg[, c("year", "tot", "anc", "vct")]
  # no true 0's only artifacts from processing
  prg[prg == 0] <- NA
  temp = prgpres[0,]
  
  # selects for years with each modality - checks for stratified/unstratified by anc
  for (test in testtype) {
    temp_mod = prgpres[0,]
    if (length(prg$year[!is.na(prg[, test])]) > 0) {
      temp_mod[1:length(prg$year[!is.na(prg[, test])]), 1] = prg$year[!is.na(prg[, test])]
      temp_mod$Modality = test
      temp_mod$country = cnt
      
      temp = rbind(temp, temp_mod)
    }
  }
  for (year in temp$year) {
    if (length(temp$Modality[temp$year == year]) == 3) {
      temp$Modality[(temp$year == year & temp$Modality == "tot")] = "vct"
      temp = distinct(temp)
    }
    if (length(temp$Modality[temp$year == year]) == 2 &&
        "tot" %in% temp$Modality[temp$year == year]) {
      temp$Modality[(temp$year == year & temp$Modality == "vct")] = "tot"
      temp = distinct(temp)
      
    }
  }
  prgpres = rbind(prgpres, temp)
  
}

#do this before rbind, finds total years
subset(prgpres, Modality %in% c("tot", "vct")) %>%
  count(country) %>%
  select(n) %>%
  sum()

#and finds info on antenatal care years
subset(prgpres, Modality %in% c("anc")) %>%
  count(country) %>%
  select(n) %>%
  sum()

#required for next step to make detecting discontinuities way easier
prgpres = rbind(prgpres, prgpres)


# surveys
survey_type <- function(survey_code) {
  dplyr::case_when(
    grepl("\\d(?:AIS|DHS)$", survey_code) ~ "DHS",
    grepl("MICS",    survey_code) ~ "MICS",
    grepl("PHIA",    survey_code) ~ "PHIA",
    TRUE                         ~ "other"
  )
}


surveydf = data.frame(
  country = vector(),
  surveyid = vector(),
  year = vector(),
  sex = vector(),
  hivstatus = vector(),
  age = vector(),
  est = vector(),
  se = vector(),
  counts = vector()
)

prgdf <- select_prgmdata(
  as.data.frame(make_country[[i]]$prgm_dat),
  age_group = c('15-24', '25-34', '35-49'),
  cnt = names(make_country)[1])[0,]

for (i in 1:length(make_country)) {
  
  surv = select_hts(
    as.data.frame(make_country[[i]]$survey_hts),
    age_group = c('15-24', '25-34', '35-49'),
    cnt = names(make_country)[i])[c("country","surveyid","year",'sex',"hivstatus",
                                    'agegr',"est","se","counts")]
  
  prg = select_prgmdata(
    as.data.frame(make_country[[i]]$prgm_dat),
    age_group = c('15-24', '25-34', '35-49'),
    cnt = names(make_country)[i])
  
  surv = distinct(surv)
  names(surv) <- names(surveydf)
  surveydf = rbind(surveydf, surv)
  
  
  prgdf <- rbind(prgdf,prg)
  
}

surveydf <- surveydf %>% 
  mutate(counts = ifelse(counts == 0,NA,counts))

library(writexl)
path_out <- here::here("outputs")

write_xlsx(list(Sheet1 = surveydf, Sheet2 = prgdf), file.path(path_out, "Supplement3.xlsx"))
           
           