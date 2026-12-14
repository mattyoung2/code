library(readxl)
library(writexl)
library(tidyverse)

####################
### Add On Months###
####################
month = 'November'
year = 26
fy = 27

#### Sales Summary ####
sales = read_xlsx(paste0('RASCO/', month, ' Product Summary.xlsx'), skip = 5)

sales$Measure = case_when(grepl('(EACH)', sales$`PRODUCT NAME`) ~ 'Each',
                         grepl('(TONS)', sales$`PRODUCT NAME`) ~ 'Tons',
                         TRUE ~ NA)
sales$`PRODUCT NAME` = gsub('\\s*\\([^)]*\\)', '', sales$`PRODUCT NAME`)
sales$`PRODUCT NAME` = gsub('&', ' and ', sales$`PRODUCT NAME`)
sales$month = str_sub(month, 1, 3)
sales$year = year
sales$Date = as.Date(paste(month, year, '01', sep = '-'), format = '%b-%y-%d')

sales$FY = ifelse(as.numeric(format(sales$Date, "%m")) >6, as.integer(format(sales$Date, '%y')) +1, as.integer(format(sales$Date, '%y'))) 

oldsales = read_xlsx('RASCO/Sales Data.xlsx')
sales = bind_rows(oldsales, sales)

write_xlsx(list('Jul 2025 - Current' = sales), 'Rasco/Sales Data.xlsx')

#### Tonnage Report ####
tons = read_xlsx("RASCO/RASCO Daily Tonnage.xlsx", 'October 2025') #will want to automate the date going forward
tons = tail(tons, 1)
tons[1] = colnames(tons)[1]
# tons = tons[is.na(tons[1]), -1]
tons$Date = as.Date(paste(month, year, '01', sep = '-'), format = '%b-%y-%d')
tons[1:9] = lapply(tons[1:9], as.numeric)
tons$FY = ifelse(as.numeric(format(tons$Date, "%m")) >6, as.integer(format(tons$Date, '%y')) +1, as.integer(format(tons$Date, '%y'))) 

oldtons = read_xlsx('RASCO/Tonnage.xlsx', 'Jul 2025 - Current Monthly Data')

tons = bind_rows(oldtons, tons)

tons2 = tons |>
  select(c(1,6,7,11:13,19,21,22)) |>
  pivot_longer(
    cols = c(Smith, `Ohio County`, `Bi-County`, Mattresses, `Wood Out Tons`, `Tires Out Tons`),   # the columns to stack
    names_to = "Disposal",             # new column holding the old column names
    values_to = "Loads"              # new column holding the stacked values
  )

write_xlsx(list('Jul 2025 - Current Monthly Data' = tons, 'Jul 2025 - Current Outflows' = tons2), 'Rasco/Tonnage.xlsx')

##########################################
######### Build Initial Datasets ######### 
##########################################

#### Sales Summary ####
months = seq(as.Date("2025-07-01"), as.Date("2026-10-01"), by = "month")

sheets = paste0(format(months, "%B"), ' ', format(months, "%y"))

data = lapply(sheets, function(s) read_xlsx("RASCO/Product Summary.xlsx", skip = 5, sheet = s))
names(data) = sheets

data = Map(function(df, nm) {
    mutate(df, Date = as.Date(paste0(nm, '-1'), '%b %y-%d'))
}, data, names(data))

data = bind_rows(data, .id = 'Month')

data$Measure = case_when(grepl('(EACH)', data$`PRODUCT NAME`) ~ 'Each',
                         grepl('(TONS)', data$`PRODUCT NAME`) ~ 'Tons',
                         TRUE ~ NA)
data$`PRODUCT NAME` = gsub('\\s*\\([^)]*\\)', '', data$`PRODUCT NAME`)
data$`PRODUCT NAME` = gsub('&', ' and ', data$`PRODUCT NAME`)

data$FY = ifelse(as.numeric(format(data$Date, "%m")) >6, as.integer(format(data$Date, '%y')) +1, as.integer(format(data$Date, '%y'))) 

write_xlsx(list('Jul 2025 - Current' = data), 'Rasco/Sales Data.xlsx')

#### P&L ####
months = seq(as.Date("2025-07-01"), as.Date("2026-11-01"), by = "month")

sheets = paste0(as.integer(format(months, "%m")), "-", format(months, "%y"))

pl = lapply(sheets, function(s) read_xlsx("RASCO/Profit & Loss.xlsx", sheet = s))
names(pl) = paste0("pl", format(months, "%y"), ".", as.integer(format(months, "%m")))

pl = lapply(pl, function(df) {
  df %>%
    mutate(Line = do.call(coalesce, unname(df[1:5])),
           Date = as.Date(paste0(names(df)[6], '-1'), '%b %y-%d')) %>%
    rename(Amount = 6) %>%
    select(-(1:5))
})

pl = bind_rows(pl, .id = 'Month')
pl$Source = ifelse(str_detect(pl$Line, "^6|^8|^9"), 'Expense', 'Revenue')
pl$Category = case_when(str_detect(pl$Line, '^60|^66') & !str_detect(pl$Line, '^6635') ~ 'Wages and Payroll',
                        str_detect(pl$Line, '^6135') ~ 'Health Insurance',
                        str_detect(pl$Line, '^611|^612|^613|^614') & !str_detect(pl$Line, '^6135') ~ 'Prof Svs',
                        str_detect(pl$Line, '^6160|^6195') ~ 'Payroll Tax & Pension',
                        str_detect(pl$Line, '^615|^6165|^8040') ~ 'Office/Misc',
                        str_detect(pl$Line, '^617|^618|^62|^64') ~ 'Util & Fasc Maint',
                        str_detect(pl$Line, '^6505') ~ 'Capps Gap',
                        str_detect(pl$Line, '^6635') ~ 'Bad Debts',
                        str_detect(pl$Line, '^6800|^8080|^9020') ~ 'Equip Maint & Rent',
                        str_detect(pl$Line, '^6850') ~ 'Oak Grove',
                        str_detect(pl$Line, '^6900|^692|^695') ~ 'Monofill',
                        str_detect(pl$Line, '^6980') ~ 'Brush',
                        str_detect(pl$Line, '^6960') ~ 'Recycling',
                        str_detect(pl$Line, '^8090') ~ 'Fuel',
                        str_detect(pl$Line, '^9028') ~ 'Tire Disposal',
                        str_detect(pl$Line, '^9035') ~ 'Waste Disposal',
                        TRUE ~ NA)
pl$Category = ifelse(pl$Source == 'Expense' & is.na(pl$Category), 'NO CAT!!', pl$Category)

pl$FY = ifelse(as.numeric(format(pl$Date, "%m")) >6, as.integer(format(pl$Date, '%y')) +1, as.integer(format(pl$Date, '%y'))) 

write_xlsx(list('Jul 2025 - Current' = pl), 'Rasco/P & L.xlsx')

#### Tonnage ####
months = seq(as.Date("2025-07-01"), as.Date("2026-11-01"), by = "month")

sheets = paste0(format(months, "%B"), ' ', format(months, "%Y"))
sheets[2] = 'Aug 2025'

tons = lapply(sheets, function(s) read_xlsx("RASCO/RASCO Daily Tonnage.xlsx", sheet = s))
names(tons) = sheets

tons = lapply(tons, tail, 1)

tons = Map(function(df, nm) {
  mutate(df, Date = as.Date(paste0(nm, '-1'), '%B %Y-%d')) %>%
    select(-1)
}, tons, names(tons))

tons = lapply(tons, function(df) {
  df[1:(ncol(df) -1)] = lapply(df[(1:ncol(df) -1)], as.numeric)
  df
  })

tons = bind_rows(tons, .id = 'Month')

tons$FY = ifelse(as.numeric(format(tons$Date, "%m")) >6, as.integer(format(tons$Date, '%y')) +1, as.integer(format(tons$Date, '%y'))) 

tons2 = tons |>
  select(c(1,6,7,11:13,19,21,22)) |>
  pivot_longer(
    cols = c(Smith, `Ohio County`, `Bi-County`, Mattresses, `Wood Out Tons`, `Tires Out Tons`),   # the columns to stack
    names_to = "Disposal",             # new column holding the old column names
    values_to = "Loads"              # new column holding the stacked values
  )

write_xlsx(list('Jul 2025 - Current Monthly Data' = tons, 'Jul 2025 - Current Outflows' = tons2), 'Rasco/Tonnage.xlsx')

