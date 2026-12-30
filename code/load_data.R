# Reads the plain-language files in the data folder and gives the columns the short names used in the code.
# The full list of names is in data/what_each_column_means.csv
dictionary <- read.csv("../data/what_each_column_means.csv", fileEncoding = "UTF-8-BOM")

read_plain <- function(file) {
  z <- as.data.frame(data.table::fread(file.path("../data", file), encoding = "UTF-8"))
  part <- dictionary[dictionary$file == file, ]
  names(z) <- part$name_used_in_code[match(names(z), part$column)]
  if ("group_census" %in% names(z)) {
    short <- c(upgraded_2002_to_2009 = "upgraded", no_recorded_upgrade = "no_upgrade")
    z$group_census <- unname(short[z$group_census])
  }
  z
}
