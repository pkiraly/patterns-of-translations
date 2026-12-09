library(tidyverse)

date <- '2026-12-09'
df <- readRDS(sprintf('data_raw/merged-Demeter-and-IT-(books-only)-v4-%s.rds', date))
df_range <- df |> 
  filter(year_n >= 1975 & year_n <= 1993) |> 
  filter(!(author %in% c('---', 'MAGYAR NÉPKÖLTÉS − PRÓZA')))

df_range |> 
  count(author) |> 
  arrange(desc(n)) |> 
  print(n = Inf)
# 