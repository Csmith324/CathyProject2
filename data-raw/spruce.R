library(readr)
library(usethis)

spruce <- read_csv("data-raw/SPRUCE.csv")
use_data(spruce, overwrite = TRUE)
