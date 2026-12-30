# Outcomes measured after the upgrades (housing, spending, poverty, work, water) and primary schools.
# Set the working directory to this "code" folder, then click Source.
library(fixest); library(data.table)
source("load_data.R")
dir.create("../results", showWarnings = FALSE)

v <- read_plain("village_profile_2001_2011.csv")
x <- merge(v[, c("shrid2", "district", "subdistrict", "group_census", "population_2001",
                 "literacy_female_2001", "irrigated_2001")],
           read_plain("village_living_standards.csv"), by = "shrid2")
x <- x[x$group_census %in% c("upgraded", "no_upgrade"), ]
x$upgraded <- as.numeric(x$group_census == "upgraded")

## measured once, after the upgrades:  "label" = column
once <- list(
  "Share of homes with a solid roof (2012)"                      = "solid_roof_2012",
  "Share of homes with solid walls (2012)"                       = "solid_walls_2012",
  "Spending per person, rupees a year (2012)"                    = "consumption_2012",
  "Share of people below the poverty line (2012)"                = "poverty_rate_2012",
  "Share of households earning mainly from farming (2012)"       = "income_farming_2012",
  "Share of households earning mainly from manual labour (2012)" = "income_manual_2012",
  "Share of households with piped water (2020)"                  = "piped_water_2020")

## measured before and after:  "label" = c(2001 column, 2011 column)
change <- list("Primary schools per 1,000 people" = c("schools_2001", "schools_2011"))

estimate <- function(name, y) {
  x$y <- y
  m <- feols(y ~ upgraded + log(population_2001 + 1) + literacy_female_2001 + irrigated_2001 | district,
             data = x, cluster = ~district^subdistrict)
  k <- m$coeftable["upgraded", ]
  data.frame(What = name,
             Average_not_upgraded = signif(mean(x$y[x$upgraded == 0], na.rm = TRUE), 3),
             Difference_upgraded = signif(k[[1]], 3),
             Likely_low = signif(k[[1]] - 1.96 * k[[2]], 3),
             Likely_high = signif(k[[1]] + 1.96 * k[[2]], 3),
             Clear_difference = ifelse(abs(k[[1]] / k[[2]]) > 1.96, "Yes", "No"),
             Villages = m$nobs)
}
safely <- function(name, y) tryCatch(estimate(name, y), error = function(e) {
  message("Skipped '", name, "': ", conditionMessage(e)); NULL })

results <- rbind(
  do.call(rbind, lapply(names(once), function(n) safely(n, x[[once[[n]]]]))),
  do.call(rbind, lapply(names(change), function(n)
    safely(paste(n, "(change 2001-2011)"), x[[change[[n]][2]]] - x[[change[[n]][1]]]))))

print(results, row.names = FALSE)
write.csv(results, "../results/other_outcomes.csv", row.names = FALSE)
