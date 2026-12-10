library(readxl)

rater.data <- read_excel("docs/standard_setting_sample.xlsx", sheet = "data1")
View(rater.data)

rater.data <- rater.data %>% mutate(
  Rater1 = round(Rater1, 0), 
  Rater2 = round(Rater2, 0), 
  Rater3 = round(Rater3, 0), 
  Rater4 = round(Rater4, 0), 
  Rater5 = round(Rater5, 0), 
  Rater6 = round(Rater6, 0), 
  Rater7 = round(Rater7, 0), 
  Rater8 = round(Rater8, 0))
