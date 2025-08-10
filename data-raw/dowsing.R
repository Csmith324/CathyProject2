library(readr)
library(usethis)

dowsing <- read_csv("data-raw/DOWSING.csv")

use_data(dowsing, overwrite = TRUE)


