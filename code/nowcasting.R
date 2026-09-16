library(tidyverse)
library(readxl)
library(nowcaster)

## Installing nowcaster 
remotes::install_github("https://github.com/covid19br/nowcaster")

## Intalling nowcaster from cran_clean2 (nowcasting_mgcv is implemented there)
remotes::install_github("https://github.com/covid19br/nowcaster", ref = "cran_clean2")


dados <- read_xlsx("data/Ucrania e polonia.xlsx")


dados |> 
  group_by(Observation.date..dd.mm.yyyy., Country, Animal.type) |> tally() |> 
  ggplot(aes(x = Observation.date..dd.mm.yyyy., y = n, color = Animal.type)) + 
  geom_line() + 
  theme_bw() + 
  facet_wrap(~Country, scales = "free_y")

dados.Pol_Wil <- dados |> 
  filter(Country == "Poland", Animal.type == "Wild") |> 
  mutate(
    Obs_date = ymd(Observation.date..dd.mm.yyyy.),
    Report_date = ymd(Report.date..dd.mm.yyyy.)
  )


# Setting today as 25/6/2025
Today = ymd("2025-06-25")

now.poland <- nowcasting_inla(dataset = dados.Pol_Wil |> filter(Report_date <= Today), 
                              date_onset = Obs_date,
                              date_report = Report_date, 
                              use.epiweek = T, data.by.week = T)

## Nowcasting usando GAM ainda em fase de teste
# now.poland.gam <- nowcasting_mgcv(dataset = dados.Pol_Wil |> filter(Report_date <= Today), 
#                               date_onset = Obs_date,
#                               date_report = Report_date, 
#                               use.epiweek = T, data.by.week = T)

now.poland$data |> group_by(dt_event) |> summarise(n = sum(Y, na.rm = T)) |> tail()
# now.poland.gam$data |> group_by(dt_event) |> summarise(n = sum(Y, na.rm = T)) |> tail()


data_triangle <- now.poland$data |> 
  filter(delay < 30) |> 
  arrange(delay) |> 
  select(-Time)

data_triangle |> 
  filter(dt_event >= (max(dt_event) - 84),
         delay <= 10) |> 
  tidyr::spread(key = delay, value = Y)

dados.Pol_Wil.ag <- dados.Pol_Wil |> 
  mutate(
    dt_event = Obs_date - as.numeric(format(Obs_date, "%w"))
  ) |> group_by(dt_event) |> 
  summarise( 
    n = n(),
    y = sum(Report_date <= Today) ) |> 
  filter(dt_event <= Today - as.numeric(format(Today, "%w")) -7 )

dados.Pol_Wil.ag |> 
  ggplot(aes(x = dt_event)) + 
  geom_pointrange(aes(y = Median, ymin = LIb, ymax = LSb, color = "Nowcast"), 
                  data = now.poland$total) + 
  geom_point(aes(y = n, color = "Observed at 2025-12-31")) + 
  geom_point(aes(y = y, color = paste("Observed at", Today))) + 
  theme_bw() + 
  labs(x = "Observation date (by week)",
       y = "Cases")
  
  


