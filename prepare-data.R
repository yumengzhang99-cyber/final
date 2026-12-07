library(httr)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(plotly)
library(knitr)

dir.create("data-local", showWarnings=FALSE)
data_file <- "data-local/nors_food_2009_2023.csv"

if (!file.exists(data_file)) {
  pages <- list()
  offset <- 0
  repeat {
    response <- GET("https://data.cdc.gov/resource/5xkq-dg7x.csv",
      query=list(
        "$select"=paste(":id AS record_id", "year", "month", "state", "etiology",
          "etiology_status", "setting", "illnesses", "hospitalizations",
          "info_on_hospitalizations", "food_vehicle", "ifsac_category", sep=","),
        "$where"="primary_mode='Food' AND year between 2009 and 2023",
        "$order"=":id", "$limit"=5000, "$offset"=offset),
      config=httr::config(connecttimeout=60, timeout=180))
    page <- read.csv(text=content(response, as="text", encoding="UTF-8"),
                     colClasses="character", na.strings=c("", "NA"))
    pages[[length(pages)+1]] <- page
    if (nrow(page)<5000) break
    offset <- offset+5000
  }
  raw <- bind_rows(pages)
  write.csv(raw, data_file, row.names=FALSE, fileEncoding="UTF-8")
}
raw <- read.csv(data_file, colClasses="character", na.strings=c("", "NA"),
                fileEncoding="UTF-8")

duplicate_ids <- sum(duplicated(raw$record_id))
raw_unique <- raw |> distinct(record_id, .keep_all=TRUE)
outbreaks <- raw_unique |>
  mutate(across(c(year, month, illnesses, hospitalizations, info_on_hospitalizations),
                as.numeric),
         across(c(etiology, etiology_status, setting, ifsac_category, food_vehicle),
                ~na_if(na_if(str_squish(.x), ""), "Unknown")),
         ifsac_category=na_if(ifsac_category, "N/A"),
         invalid_counts=coalesce(
           illnesses<2 | illnesses!=floor(illnesses) |
           hospitalizations<0 | hospitalizations!=floor(hospitalizations) |
           info_on_hospitalizations<0 |
           info_on_hospitalizations!=floor(info_on_hospitalizations) |
           hospitalizations>info_on_hospitalizations |
           info_on_hospitalizations>illnesses, FALSE),
         valid_hosp=!is.na(illnesses) & !is.na(hospitalizations) &
           !is.na(info_on_hospitalizations) & info_on_hospitalizations>0 &
           !invalid_counts,
         hosp_percent=ifelse(valid_hosp,
           100*hospitalizations/info_on_hospitalizations, NA_real_))



outbreaks <- outbreaks |>
  mutate(single_agent=!is.na(etiology) & !str_detect(coalesce(etiology, ""), ";"),
    agent=case_when(
      !single_agent ~ NA_character_,
      str_detect(etiology, "^Norovirus") ~ "Norovirus",
      str_detect(etiology, "^Salmonella") ~ "Salmonella",
      str_detect(etiology, "^Campylobacter") ~ "Campylobacter",
      etiology=="Escherichia coli, Shiga toxin-producing" ~ "STEC",
      TRUE ~ etiology),
    setting_group=case_when(
      is.na(setting) ~ "Unknown setting",
      str_detect(setting, ";") ~ "Multiple settings",
      setting %in% c("Private home/residence", "Residence - Single-family home") ~ "Private home/residence",
      str_detect(setting, "^Restaurant:") ~ "Restaurant",
      TRUE ~ setting))

# Intermediate samples document selection; they are not the study EDA sample.
confirmed_all <- outbreaks |> filter(single_agent, etiology_status=="Confirmed")
eligible_single <- confirmed_all |> filter(valid_hosp)

# The six common agents are selected by frequency before examining hospitalization percentages.
agent_levels <- confirmed_all |> count(agent, sort=TRUE) |>
  arrange(desc(n), agent) |> slice_head(n=6) |> pull(agent)
dat <- eligible_single |> filter(agent %in% agent_levels)


