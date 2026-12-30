# Makes every table and graph for the report, in plain words.
# Keep this file in the "code" folder.
# In RStudio: Session > Set Working Directory > To Source File Location, then click Source.
library(did); library(fixest); library(ggplot2); library(data.table)
source("load_data.R")

dir.create("../results", showWarnings = FALSE)
out_file <- function(x) file.path("../results", x)
html <- out_file("all_tables.html")
cat("<meta charset='utf-8'><style>body{font-family:Calibri,Arial;max-width:1000px;margin:30px auto}
table{border-collapse:collapse;margin-bottom:6px}td,th{border:1px solid #999;padding:5px 10px;text-align:right}
td:first-child,th:first-child{text-align:left}p{margin-bottom:30px;color:#444}</style>\n", file = html)

add_table <- function(title, table, note) {
  row <- function(x, tag) paste0("<tr>", paste0("<", tag, ">", x, "</", tag, ">", collapse = ""), "</tr>")
  body <- apply(as.matrix(format(table, trim = TRUE)), 1, row, tag = "td")
  cat("<h3>", title, "</h3><table>", row(names(table), "th"), body, "</table><p>", note, "</p>\n",
      file = html, append = TRUE, sep = "")
}

clean_theme <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"), plot.title.position = "plot",
        plot.caption = element_text(hjust = 0), plot.caption.position = "plot",
        legend.position = "bottom")
save_graph <- function(name, g) ggsave(out_file(name), g, width = 9, height = 5.8, dpi = 200, bg = "white")
wrap <- function(x) paste(strwrap(x, 100), collapse = "\n")

## ---------------- data ----------------
v <- read_plain("village_profile_2001_2011.csv")
d <- read_plain("night_light_by_year.csv")
d <- d[!is.na(d$log_light), ]

for (s in c("male", "female")) for (y in c("2001", "2011"))
  v[[paste0("illiterate_", s, "_", y)]] <- 1 - v[[paste0("literacy_", s, "_", y)]]

labels <- c(
  illiterate_male = "Men and boys (7+) who cannot read and write",
  illiterate_female = "Women and girls (7+) who cannot read and write",
  cultivator_male = "Working men who farm their own or rented land",
  cultivator_female = "Working women who farm their own or rented land",
  farm_labour_male = "Working men who do farm work for wages",
  farm_labour_female = "Working women who do farm work for wages",
  home_industry_male = "Working men in home-based industry",
  home_industry_female = "Working women in home-based industry",
  other_work_male = "Working men in other jobs (trade, services, factories and so on)",
  other_work_female = "Working women in other jobs (trade, services, factories and so on)",
  irrigated = "Farmland that gets irrigation water")

u <- v[v$group_census %in% c("upgraded", "no_upgrade"), ]
u$upgraded <- as.numeric(u$group_census == "upgraded")

## ---------------- Table 1: describe the data ----------------
describe <- function(z, name) data.frame(What = name, Villages = sum(!is.na(z)),
  Average = round(mean(z, na.rm = TRUE), 3), Spread_SD = round(sd(z, na.rm = TRUE), 3),
  Lowest = round(min(z, na.rm = TRUE), 3), Highest = round(max(z, na.rm = TRUE), 3))
t1 <- rbind(
  describe(u$population_2001, "People per village, 2001"),
  do.call(rbind, lapply(names(labels), function(o) describe(u[[paste0(o, "_2001")]], paste0(labels[o], ", 2001")))),
  describe(d$light, "Night light per village per year (upgraded villages)"))
add_table("Table 1. What the villages look like", t1,
  "Shares run from 0 to 1, so 0.40 means 40 out of 100. Spread (SD) shows how much villages differ from each other.")

## ---------------- Table 2: were the groups alike at the start? ----------------
balance <- function(column, name) {
  a <- u[[column]][u$upgraded == 1]; b <- u[[column]][u$upgraded == 0]
  data.frame(What = name, Upgraded = round(mean(a, na.rm = TRUE), 3), Not_upgraded = round(mean(b, na.rm = TRUE), 3),
    Difference = round(mean(a, na.rm = TRUE) - mean(b, na.rm = TRUE), 3),
    Real_difference = ifelse(t.test(a, b)$p.value < 0.05, "Yes", "Not clear"))
}
t2 <- rbind(balance("population_2001", "People per village"),
  do.call(rbind, lapply(names(labels), function(o) balance(paste0(o, "_2001"), labels[o]))))
add_table("Table 2. The two groups in 2001, before the upgrades", t2,
  "'Yes' means the gap is unlikely to be luck (p below 0.05). Big gaps mean the groups were not alike to begin with.")

## ---------------- yearly outcomes: night light and air pollution ----------------
base <- c("population_2001", "literacy_female_2001", "irrigated_2001")
prepare <- function(z) {
  z <- merge(z, v[, c("shrid2", base)], by = "shrid2")
  z[complete.cases(z[, base]), ]
}
d <- prepare(d)

pm <- NULL
if (file.exists("../data/air_pollution_by_year.csv")) {
  p <- read_plain("air_pollution_by_year.csv")
  ids <- unique(d[, c("shrid2", "village_id", "road_id", "first_treat", base)])
  pm <- merge(p, ids, by = "shrid2")
  pm <- pm[!is.na(pm$pm25_mean) & pm$pm25_mean > 0, ]
  pm$log_pm25 <- log(pm$pm25_mean)
}

run <- function(data, outcome, adjusted) {
  set.seed(123)   # same numbers every time you run it
  formula <- if (adjusted) ~ log(population_2001 + 1) + literacy_female_2001 + irrigated_2001 else ~ 1
  att <- att_gt(yname = outcome, tname = "year", idname = "village_id", gname = "first_treat",
                data = data, control_group = "notyettreated", xformla = formula,
                clustervars = "road_id", base_period = "universal")
  list(overall = aggte(att, type = "simple", na.rm = TRUE),
       events = aggte(att, type = "dynamic", min_e = -6, max_e = 6, na.rm = TRUE))
}
percent <- function(b) round(100 * (exp(b) - 1), 1)
result_row <- function(name, b, se) data.frame(Model = name, Change_percent = percent(b),
  Likely_low = percent(b - 1.96 * se), Likely_high = percent(b + 1.96 * se),
  Clear_effect = ifelse(abs(b / se) > 1.96, "Yes", "No"))

plain <- run(d, "log_light", FALSE)
short <- run(d[d$year <= 2009, ], "log_light", FALSE)
adjusted <- run(d[d$year <= 2009, ], "log_light", TRUE)
t3 <- rbind(
  result_row("A. Night light: simple comparison, all years", plain$overall$overall.att, plain$overall$overall.se),
  result_row("B. Night light: simple comparison, up to 2009", short$overall$overall.att, short$overall$overall.se),
  result_row("C. Night light: similar villages compared, up to 2009", adjusted$overall$overall.att, adjusted$overall$overall.se))
if (!is.null(pm)) {
  air <- run(pm[pm$year <= 2009, ], "log_pm25", TRUE)
  t3 <- rbind(t3, result_row("D. Air pollution (PM2.5): similar villages compared, up to 2009",
                             air$overall$overall.att, air$overall$overall.se))
}
add_table("Table 3. Main results: what changed after the road upgrade", t3,
  "Change_percent is the estimated change after the upgrade. The true value is likely between Likely_low and Likely_high.
   If that range includes 0, we cannot say there was any change. Always read this together with the graphs:
   a result is only trustworthy if the points before the upgrade are close to zero.
   Method: Callaway and Sant'Anna difference-in-differences, errors grouped by road.")

## second method, as a double check
t4 <- tryCatch({
  s <- d[d$year <= 2010, ]
  later <- sort(unique(s$first_treat[s$first_treat >= 2011]))
  f <- as.formula(sprintf("log_light ~ sunab(first_treat, year, ref.c = c(%s)) | village_id + year",
                          paste(later, collapse = ", ")))
  m <- feols(f, data = s, cluster = ~road_id)
  a <- summary(m, agg = "att")$coeftable["ATT", ]
  result_row("Night light: Sun and Abraham method, up to 2010", a[[1]], a[[2]])
}, error = function(e) data.frame(Model = "Sun and Abraham did not run", Reason = conditionMessage(e)))
add_table("Table 4. Double check with a second method", t4,
  "Villages upgraded in 2011 or later are the comparison. If this disagrees with Table 3, the result is fragile.")

## ---------------- census results ----------------
census <- lapply(names(labels), function(o) {
  u$change <- u[[paste0(o, "_2011")]] - u[[paste0(o, "_2001")]]
  m <- feols(change ~ upgraded + log(population_2001 + 1) | district, data = u, cluster = ~district^subdistrict)
  k <- m$coeftable["upgraded", ]
  data.frame(What = unname(labels[o]), Extra_change = 100 * k[[1]],
             Low = 100 * (k[[1]] - 1.96 * k[[2]]), High = 100 * (k[[1]] + 1.96 * k[[2]]), Villages = m$nobs)
})
census <- do.call(rbind, census)
t5 <- census
t5[, 2:4] <- round(t5[, 2:4], 2)
t5$Clear_difference <- ifelse(census$Low > 0 | census$High < 0, "Yes", "No")
add_table("Table 5. Changes between 2001 and 2011: upgraded compared with not upgraded", t5,
  "Extra_change is in percentage points: +1 means the share rose by 1 more person in every 100 than in villages without an upgrade.
   Compares villages within the same district and allows for village size.
   This shows a link, not proof of cause, because the groups were different at the start (Table 2).")

add_table("Table 6. Items in the original study that this data cannot measure", data.frame(
  Original_study = c("Zinc or fibro roof, each year", "House with TV or electricity", "Price of rice at the farm",
                     "Chemical fertilizer use", "Moving away for work", "School enrolment",
                     "Illiteracy by age group", "Boiling drinking water", "Families affected by pollution"),
  Here = c("Night light used as a rough stand-in", "Not measured", "Not measured", "Not measured", "Not measured",
           "Not measured", "Only ages 7 and above together", "Not measured", "Satellite air pollution used instead")),
  "State these in your report as limits.")

## ---------------- graphs ----------------
timing <- unique(d[, c("shrid2", "first_treat")])
save_graph("figure1_upgrade_years.png", ggplot(timing, aes(factor(first_treat))) +
  geom_bar(fill = "#2b6c8f") + geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.4) +
  labs(title = "Figure 1. When were the village roads upgraded?",
       x = "Year the road upgrade was finished", y = "Number of villages") + clean_theme)

timing_group <- cut(d$first_treat, c(2001, 2004, 2007, Inf), labels = c("2002-2004", "2005-2007", "2008 or later"))
avg <- aggregate(d$log_light, list(year = d$year, group = timing_group), mean)
save_graph("figure2_light_over_time.png", ggplot(avg, aes(year, x, colour = group)) + geom_line(linewidth = 1) +
  labs(title = "Figure 2. How bright villages were at night, year by year",
       x = "Year", y = "Average night brightness (log scale; higher = brighter)", colour = "Road upgraded in",
       caption = wrap("Jumps shared by all lines usually come from changes of satellite, not changes on the ground.")) + clean_theme)

event_graph <- function(result, title, file) {
  e <- result$events
  g <- data.frame(time = e$egt, b = e$att.egt, se = e$se.egt)
  crit <- e$crit.val.egt
  g$se[is.na(g$se)] <- 0
  g$low <- percent(g$b - crit * g$se); g$high <- percent(g$b + crit * g$se); g$b <- percent(g$b)
  g$when <- factor(ifelse(g$time < 0, "Before the upgrade", "After the upgrade"),
                   levels = c("Before the upgrade", "After the upgrade"))
  save_graph(file, ggplot(g, aes(time, b, colour = when)) +
    geom_hline(yintercept = 0, linetype = "dashed") + geom_vline(xintercept = -0.5, colour = "grey60") +
    geom_errorbar(aes(ymin = low, ymax = high), width = 0.2) + geom_point(size = 3) +
    scale_x_continuous(breaks = -6:6) +
    scale_colour_manual(values = c("#d9695f", "#1f8a8a")) +
    labs(title = title, colour = NULL,
         x = "Years since the road upgrade (0 = year it was finished, -1 = the year before)",
         y = "Gap with not-yet-upgraded villages (%)",
         caption = wrap("Dot = best estimate. Vertical line = likely range. If the line crosses the dashed zero line, there is no clear difference. Dots BEFORE the upgrade should sit near zero; if they do not, the dots after cannot be trusted as the effect of the road. All values are measured against year -1.")) +
    clean_theme)
}
event_graph(plain, "Figure 3. Night light: simple comparison", "figure3_light_simple.png")
event_graph(adjusted, "Figure 4. Night light: comparing similar villages (up to 2009)", "figure4_light_similar.png")
if (!is.null(pm)) event_graph(air, "Figure 5. Air pollution: comparing similar villages (up to 2009)", "figure5_air.png")

census$What <- factor(census$What, levels = rev(census$What))
save_graph("figure6_census.png", ggplot(census, aes(Extra_change, What)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = Low, xmax = High), width = 0.2, orientation = "y") + geom_point(size = 3, colour = "#2b6c8f") +
  labs(title = "Figure 6. Changes from 2001 to 2011 in upgraded villages",
       x = "Extra change (percentage points)\ncompared with villages not upgraded", y = NULL,
       caption = wrap("A line crossing zero means no clear difference. These are links, not proof of cause.")) + clean_theme)

cat("\nFinished. Open the folder 'results'.\n")
