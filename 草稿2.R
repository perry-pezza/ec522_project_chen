library(tidyverse)
library(fpp3)

exchange <- read_csv("data/EXCHUS.csv")
us_rate <- read_csv("data/IR3TIB01USM156N.csv")
cn_rate <- read_csv("data/IR3TIB01CNM156N.csv")
us_cpi <- read_csv("data/CPIAUCNS.csv")
cn_inflation <- read_csv("data/CPALTT01CNM659N.csv")

colSums(is.na(exchange))
colSums(is.na(us_rate))
colSums(is.na(cn_rate))
colSums(is.na(us_cpi))
colSums(is.na(cn_inflation))

us_rate |> filter(is.na(IR3TIB01USM156N))

#data cleanning

liquor_raw <- read_csv(
  "data/EXCHUS.csv",
  na = ".",
  col_types = cols(
    observation_date = col_date(format = "%Y-%m-%d"),
    MRTSSM4453USN = col_double()
  )
)

liquor <- liquor_raw |>
  transmute(Month = yearmonth(observation_date), sales = MRTSSM4453USN) |>
  as_tsibble(index = Month) |>
  filter(Month <= yearmonth("2019 Dec"))

has_gaps(liquor)

#data  transformation(在这里是怎么转换，需要转换什么)