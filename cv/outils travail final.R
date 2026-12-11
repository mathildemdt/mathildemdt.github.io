library(haven)
library(tidyverse)
library(survey)
library(srvyr)
library(readr)

tf <- read_csv2("/Users/mathilde/Desktop/automne 2026/POL-6078/F00017093-WVS_Wave_7_India_Csv_v6.0.csv")

xtabs(~Q6, tf,na.rm =TRUE)

tf <- tf %>%
  mutate(
    IMM = case_when (
      Q121 == 5 | Q121 == 4 ~ "bon",
      Q121 == 3  ~ "neutre",
      Q121 == 2 | Q121 == 1 ~ "mauvais",
      Q121 == -1 ~ "ne sait pas"
    )
  )

xtabs(~IMM,tf)

xtabs(~IMM+Q57,tf)%>%
  prop.table(1)*100

xtabs(~IMM+Q46,tf)%>%
  prop.table(1)*100


tf <- tf %>%
  mutate(
    FIN = case_when(
      Q50 == 1 | Q50 == 2 ~ "pas du tout satisfait",
      Q50 == 3 | Q50 == 4 ~ "pas satisfait",
      Q50 == 5 | Q50 == 6 ~ "assez satisfait",
      Q50 == 7 | Q50 == 8 ~ "satisfait",
      Q50 == 9 | Q50 == 10 ~ "très satisfait",
      Q50 == -1 ~"Ne sait pas/ n'a pas répondu"
    )
  )

xtabs(~IMM+FIN,tf)%>%
  prop.table(1)*100

