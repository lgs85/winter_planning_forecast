rm(list=ls())

library(tidyverse)
library(readxl)
library(forecast)

run_forecasts <- TRUE

to_forecast <- c(
  "A&E Attends",
                 "111 Calls",
                 "Admissions",
                 "Non-Elective Admissions",
                 "Discharges",
                 "Out of Area Inpatients",
                 "LPFT Bed Inpatients",
                 "Crisis Team Referrals",
                 "Crisis Team Referrals (including referral transfers)",
                 "HBPoS Referrals",
                 "Paeds NEL Admissions - Respiratory Related",
                 "Total Calls (111 ITK + Other Calls)",
                 "Hear & Treat (ASI)",
                 "Hear & Treat (Non ASI Criteria)",
                 "Ambulance Responses",
                 "Ambulance Outcome: Hear & Treat",
                 "Ambulance Outcome: See & Treat",
                 "Ambulance Outcome: See, Treat & Convey"
)

dd <- read_xlsx('example_data.xlsx', sheet = 'Data') |>
  select(-`Fin Year`:-Day) |>
  pivot_longer(-Period, names_to = "Metric", values_to = "Value") |>
  mutate(Period = as.Date(Period)) |>
  filter(Metric %in% to_forecast,
         Period <= '2025-05-31')


inds <- unique(dd$Metric)
out <- list()
dd_out <- list()


if(!run_forecasts)
{
    load('forecast.Rdata')
}

for(i in c(1:length(inds)))
{
  ind <- inds[i]
  cd <- dd |>
    filter(Metric == ind)
  
  if(run_forecasts)
  {
    ts <- ts(cd$Value,start = c(year(min(cd$Period)),format(min(cd$Period),"%j")), frequency = 365)
    m <- auto.arima(ts,seasonal= TRUE,approximation = TRUE)
    fc <- forecast(m,h = 365)     
    out[[i]] <- fc
    cat('done model ',i,'\n')
    
  } else

    dd_out[[i]] <- tibble(Period = as.Date(c((max(cd$Period)+1):(max(cd$Period)+365))),
                          Metric = ind,
                     Central = as.numeric(out[[i]]$mean),
                     Surge = as.matrix(out[[i]]$upper)[,'80%'],
                     Supersurge = as.matrix(out[[i]]$upper)[,'95%'])
  

}


if(run_forecasts)
{
  save(out,file = 'forecast.Rdata')
}