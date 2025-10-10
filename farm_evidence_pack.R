#update powerpoint example

#0. set-up
rm(list=ls())

library(tidyverse)
library(janitor)
library(here)
library(glue)
library(readODS)
library(officer)
library(lubridate)

setwd(here::here())
source(here::here("fns", "get_address.R"))

if(!exists(here::here("data"))) {
  dir.create(here::here("data"))
}
if(!exists(here::here("outputs"))) {
  dir.create(here::here("outputs"))
}

#1. get data####################################################################
#year===========================================================================
data_year <- lubridate::year(Sys.Date())-1
data_year_financial <- paste0(data_year-1, "/", substring(data_year, 3, 4))

#Slide2=========================================================================
#"https://assets.publishing.service.gov.uk/media/67f76d3190615dd92bc90e14/structure-england-june-farmtype-apr25.ods"
url_slide2 <- 
  get_address("https://www.gov.uk/government/statistical-data-sets/structure-of-the-agricultural-industry-in-england-and-the-uk-at-june",
              "ODS",
              1)
download.file(url_slide2, 
              here::here("data", "data_slide2.ods"),
              mode = "wb")


#2. process data################################################################
data_slide2_n <- 
  readODS::read_ods(here::here("data", "data_slide2.ods"),
                                 sheet = "Farm_type_(holdings)",
                                 skip = 1) %>%
  dplyr::select(`Farm type`, `2024`) %>%
  dplyr::slice(1:11) %>%
  dplyr::rename(n = `2024`) %>%
  dplyr::mutate(prop = (n/.$n[.$`Farm type` == "England"] ) * 100,
                prop = round(prop, 0),
                n_100 = round(n, -2))

data_slide2_area <- 
  readODS::read_ods(here::here("data", "data_slide2.ods"),
                    sheet = "Farm_type_(area)",
                    skip = 1) %>%
  dplyr::select(`Farm type`, `2024`) %>%
  dplyr::rename(area = `2024`) %>%
  dplyr::slice(1:11) %>% #could use 1:10 and adorn_totals instead
  dplyr::mutate(`Farm type` = ifelse(grepl("Other", `Farm type`), "Other/unclassified", `Farm type`),
                prop = ( area/.$area[.$`Farm type` == "England"] ) * 100,
                prop = round(prop, 0),
                area_100 = round(area, -2),
                area_mha = round(area / 1e6, 1))

#3. create placeholders (ph's)##################################################

#slide2=========================================================================
#ph_s2_banner
s2_greatest_n_type <- data_slide2_n %>% dplyr::filter(`Farm type` != "England") %>% dplyr::filter(n == max(n)) %>% dplyr::pull(`Farm type`) %>% tolower()
s2_greatest_n_prop <- data_slide2_n %>% dplyr::filter(`Farm type` != "England") %>% dplyr::filter(n == max(n)) %>% dplyr::pull(prop) %>% paste0(., "%")
s2_greatest_area_type <- data_slide2_area %>% dplyr::filter(`Farm type` != "England") %>% dplyr::filter(area == max(area)) %>% dplyr::pull(`Farm type`) %>% tolower()
s2_greatest_area_prop <- data_slide2_area %>% dplyr::filter(`Farm type` != "England") %>% dplyr::filter(area == max(area)) %>% dplyr::pull(prop) %>% paste0(., "%")

ph_s2_banner <- glue::glue("In England in {data_year}, {s2_greatest_n_type} had the greatest number of farms ({s2_greatest_n_prop} of total), and {s2_greatest_area_type} farms used the largest amount of farmed area ({s2_greatest_area_prop} of total).")
ph_s2_banner <- officer::fpar(officer::ftext(ph_s2_banner, 
                                             prop = officer::fp_text(font.family = "Arial",
                                                                     font.size = 16,
                                                                     color = "white"))) 

#ph_s2_n_farms_total
s2_n_farms_total <- data_slide2_n %>% dplyr::filter(`Farm type` == "England") %>% dplyr::filter(n == max(n)) %>% dplyr::pull(n) %>% scales::label_comma()(.)
ph_s2_n_farms_total <- glue::glue("Number of farms by sector type*\nTotal Farm Holdings: {s2_n_farms_total}")
ph_s2_n_farms_total <- officer::fpar(officer::ftext(ph_s2_n_farms_total,
                                                    prop = officer::fp_text(font.family = "Arial",
                                                                            font.size = 12)))


#ph_s2_grazing_low_percent
ph_s2_grazing_low_percent <- data_slide2_n %>% dplyr::filter(grepl("lowland", `Farm type`)) %>% dplyr::pull(prop) %>% paste0(., "%")
ph_s2_grazing_low_percent <- officer::fpar(officer::ftext(ph_s2_grazing_low_percent,
                                                          prop = officer::fp_text(font.family = "Arial",
                                                                                  font.size = 16)),
                                           fp_p = officer::fp_par(text.align = "center"))

#ph_s2_grazing_low_n
ph_s2_grazing_low_n <- data_slide2_n %>% dplyr::filter(grepl("lowland", `Farm type`)) %>% dplyr::pull(n) %>% scales::label_comma()(.)
ph_s2_grazing_low_n <- officer::fpar(officer::ftext(ph_s2_grazing_low_n,
                                                    prop = officer::fp_text(font.family = "Arial",
                                                                            font.size = 10)),
                                     fp_p = officer::fp_par(text.align = "center"))


#slide9=========================================================================
ph_s9_chart_title <- glue::glue("Average income (£) from agriculture, diversification, Agri-environment and Direct Payments for all farms from 2005/06 to {data_year_financial} (current prices)")
ph_s9_chart_title <- officer::fpar(officer::ftext(ph_s9_chart_title,
                                                  prop = officer::fp_text(font.family = "Arial",
                                                                          font.size = 11,
                                                                          bold = TRUE)))

ph_s9_chart <- here::here("outputs", "income_over_time.png")


#4. create and open pp template#################################################
  #a. make a new PP with the exact number of (blank) slides you want to have
  #b. view > slide master > backspace on slides to delete all slides
  #c. create new slide (in slide master) > delete all pre-populated slides, keeping only the parent and one child. also delete all content on slide. do this for the same number of slides as the actual presentation (note, it's advised to name each parent/layout by right-clicking each new parent slide in slide master)
  #d. copy and paste the content that stays static year-on-year into the parent slide  (i.e. the template parts)
  #e. in the child slide in slide master, insert placeholders for the parts that change year-on-year (i.e. the values / charts). ensure the type of placeholder relates to the type of content e.g. text, picture
  #f. show the list of placeholders in slide master by going Home > selection pane
  #g. rename the placeholders to be referenced later in the script (to tell officer where to paste each item)
  #h. to apply the slide master to a slide, exit the slide master, then create a new slide and apply that layout. layouts can be renamed in slide master
  #i. it is important to note that no pin icons appear next to any of the slides when in slide master. if they do, then right click it and select 'preserve master', but do not delete 
template <- officer::read_pptx(path = here::here("data", "templates", "powerpoint_template.pptx"))

#5. add placeholders (ph's) to slide############################################
template %>% officer::layout_properties()

minister_pack <- 
  template %>%
  #slide 2======================================================================
  officer::on_slide(index = 1) %>% #number of the slide for which the following ph's are linked to 
  officer::ph_with(ph_s2_banner,
                   location = officer::ph_location_label(ph_label="s2_banner")) %>%
  officer::ph_with(ph_s2_n_farms_total,
                   location = officer::ph_location_label(ph_label="s2_n_farms_total")) %>%
  officer::ph_with(ph_s2_grazing_low_percent,
                   location = officer::ph_location_label(ph_label="s2_grazing_low_percent")) %>%
  officer::ph_with(ph_s2_grazing_low_n,
                   location = officer::ph_location_label(ph_label="s2_grazing_low_n")) %>%
  #slide 9======================================================================
  officer::on_slide(index = 2) %>% #number of the slide for which the following ph's are linked to 
  officer::ph_with(ph_s9_chart_title,
                   location = officer::ph_location_label(ph_label="s9_chart_title")) %>%
  officer::ph_with(officer::external_img(ph_s9_chart),
                   location = officer::ph_location_label(ph_label="s9_chart")) 
 

#6. save slide##################################################################

print(minister_pack, target = here::here("outputs", "minister_pack.pptx"))


