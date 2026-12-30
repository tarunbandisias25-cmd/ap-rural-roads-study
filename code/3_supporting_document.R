# Builds "Supporting_Data.docx": data, methods, all tables and graphs, extra checks and references.
# Keep this file in the "code" folder. It runs the other two scripts for you.
# In RStudio: Session > Set Working Directory > To Source File Location, then click Source.

for (p in c("officer", "flextable")) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
if (!requireNamespace("HonestDiD", quietly = TRUE)) try(install.packages("HonestDiD"), silent = TRUE)

# graphs are saved without a heading; the document puts a numbered caption on each one
ggsave <- function(filename, plot, ...) {
  plot$labels$title <- NULL
  ggplot2::ggsave(filename, plot, ...)
}
source("1_main_results.R")               # main tables and graphs
more <- new.env(); source("2_other_outcomes.R", local = more)
library(officer); library(flextable)

# Figure 2 again, with a shorter side label so it is not cut off
save_graph("figure2_light_over_time.png", ggplot(avg, aes(year, x, colour = group)) + geom_line(linewidth = 1) +
  labs(title = "Figure 2. How bright villages were at night, year by year", x = "Year",
       y = "Night brightness (higher = brighter)", colour = "Road upgraded in",
       caption = wrap("Average of log(light + 1). Jumps shared by all lines usually come from changes of satellite.")) +
  clean_theme)

## ---------------- Sun and Abraham: graphs for light and air ----------------
sun_abraham <- function(data, outcome, title, file) {
  s <- data[data$year <= 2010, ]
  later <- sort(unique(s$first_treat[s$first_treat >= 2011]))
  f <- as.formula(sprintf("%s ~ sunab(first_treat, year, ref.c = c(%s)) | village_id + year",
                          outcome, paste(later, collapse = ", ")))
  m <- feols(f, data = s, cluster = ~road_id)
  k <- summary(m)$coeftable
  k <- k[grepl("^year::", rownames(k)), , drop = FALSE]
  g <- data.frame(time = as.numeric(sub("year::", "", rownames(k))), b = k[, 1], se = k[, 2])
  g <- rbind(g, data.frame(time = -1, b = 0, se = 0))
  g <- g[g$time >= -6 & g$time <= 6, ]
  g$low <- percent(g$b - 1.96 * g$se); g$high <- percent(g$b + 1.96 * g$se); g$b <- percent(g$b)
  g$when <- factor(ifelse(g$time < 0, "Before the upgrade", "After the upgrade"),
                   levels = c("Before the upgrade", "After the upgrade"))
  save_graph(file, ggplot(g, aes(time, b, colour = when)) +
    geom_hline(yintercept = 0, linetype = "dashed") + geom_vline(xintercept = -0.5, colour = "grey60") +
    geom_errorbar(aes(ymin = low, ymax = high), width = 0.2) + geom_point(size = 3) +
    scale_x_continuous(breaks = -6:6) + scale_colour_manual(values = c("#d9695f", "#1f8a8a")) +
    labs(title = title, colour = NULL, x = "Years since the road upgrade",
         y = "Gap with villages upgraded in 2011 or later (%)",
         caption = wrap("Sun and Abraham method, years up to 2010. Dots before the upgrade should sit near zero.")) +
    clean_theme)
  a <- summary(m, agg = "att")$coeftable["ATT", ]
  result_row(title, a[[1]], a[[2]])
}
sa <- sun_abraham(d, "log_light", "Night light: Sun and Abraham", "figure7_sun_abraham_light.png")
if (!is.null(pm)) sa <- rbind(sa, sun_abraham(pm, "log_pm25", "Air pollution: Sun and Abraham", "figure8_sun_abraham_air.png"))

## ---------------- what if a trend had already started before the upgrade? ----------------
# Gets the event study numbers and how uncertain they are together (grouped by road).
pieces <- function(result) {
  e <- result$events
  f <- as.matrix(e$inf.function$dynamic.inf.func.e)
  road <- e$DIDparams$cluster_vector
  if (length(road) == nrow(f)) f_sum <- rowsum(f, road) else f_sum <- f
  V <- crossprod(f_sum) / nrow(f)^2
  keep <- which(e$egt != -1 & is.finite(e$att.egt) & is.finite(diag(V)) & diag(V) > 0)
  list(time = e$egt[keep], b = e$att.egt[keep], V = V[keep, keep])
}

trend_check <- function(result, name, file) {
  p <- pieces(result)
  pre <- which(p$time < -1); post <- which(p$time >= 0)
  x <- p$time[pre] + 1                               # zero in the year before the upgrade
  S <- p$V[pre, pre, drop = FALSE]
  weight <- x / sum(x^2)                            # ordinary straight line through year -1
  slope <- sum(weight * p$b[pre])
  ahead <- mean(p$time[post] + 1)

  L <- numeric(length(p$b)); L[post] <- 1 / length(post); L[pre] <- -ahead * weight
  A <- numeric(length(p$b)); A[post] <- 1 / length(post)
  est <- function(w) c(sum(w * p$b), sqrt(as.numeric(t(w) %*% p$V %*% w)))

  # Roth (2022): how steep a hidden trend would the "before" dots detect only half the time?
  set.seed(1)
  R <- chol(S + diag(1e-10, length(pre)))
  noise <- matrix(rnorm(20000 * length(pre)), ncol = length(pre)) %*% R
  power <- function(s) mean(apply(abs(sweep(sweep(noise, 2, s * x, "+"), 2, sqrt(diag(S)), "/")) > 1.96, 1, any))
  low <- 0; high <- 1
  for (i in 1:30) { mid <- (low + high) / 2; if (power(mid) < 0.5) low <- mid else high <- mid }
  hidden <- mid

  a <- est(A); t_ <- est(L)
  table <- rbind(
    result_row("Average effect, years 0 to 6, as estimated", a[1], a[2]),
    result_row("Same, after removing the straight-line trend seen before the upgrade", t_[1], t_[2]),
    result_row("Same, if a falling hidden trend (50% detection) existed", a[1] + hidden * ahead, a[2]),
    result_row("Same, if a rising hidden trend (50% detection) existed", a[1] - hidden * ahead, a[2]))
  table <- cbind(Outcome = name, table)

  g <- data.frame(time = c(p$time, -1), b = c(p$b, 0))
  g$b <- percent(g$b)
  line <- data.frame(time = seq(min(p$time), max(p$time), 0.5))
  line$b <- 100 * (exp(slope * (line$time + 1)) - 1)
  save_graph(file, ggplot(g, aes(time, b)) + geom_hline(yintercept = 0, linetype = "dashed") +
    geom_line(data = line, colour = "#d9695f", linewidth = 1) + geom_point(size = 3, colour = "#1f8a8a") +
    scale_x_continuous(breaks = -6:6) +
    labs(title = paste0(name, ": trend check"), x = "Years since the road upgrade", y = "Gap (%)",
         caption = wrap("Red line = the trend seen BEFORE the upgrade, carried forward. Dots that stay on the line after year 0 suggest the earlier trend continued and the road changed little.")) +
    clean_theme)

  # Rambachan and Roth (2023), as in the original study
  honest <- NULL
  if (requireNamespace("HonestDiD", quietly = TRUE)) honest <- tryCatch({
    o <- c(pre, post)
    args <- list(betahat = p$b[o], sigma = p$V[o, o], numPrePeriods = length(pre), numPostPeriods = length(post),
                 l_vec = rep(1 / length(post), length(post)))
    # the package only searches near the estimate by default, which cuts wide ranges off
    r <- do.call(HonestDiD::createSensitivityResults_relativeMagnitudes,
                 c(args, list(Mbarvec = c(0.5, 1, 1.5, 2), grid.lb = -1.5, grid.ub = 1.5, gridPoints = 6000)))
    if (any(r$lb <= -1.499 | r$ub >= 1.499)) message("A range for ", name, " is wider than the search limit.")
    data.frame(Outcome = name, Size_of_violation_M = r$Mbar, Likely_low_percent = percent(r$lb),
               Likely_high_percent = percent(r$ub), Clear_effect = ifelse(r$lb > 0 | r$ub < 0, "Yes", "No"))
  }, error = function(e) { message("HonestDiD skipped for ", name, ": ", conditionMessage(e)); NULL })
  list(table = table, honest = honest, file = file)
}
checks <- list(trend_check(plain, "Night light, simple", "figure9_trend_light_simple.png"),
               trend_check(adjusted, "Night light, similar villages", "figure10_trend_light_similar.png"))
if (!is.null(pm)) checks <- c(checks, list(trend_check(air, "Air pollution", "figure11_trend_air.png")))
trend_table <- do.call(rbind, lapply(checks, `[[`, "table"))
honest_table <- do.call(rbind, lapply(checks, `[[`, "honest"))

## ---------------- crop greenness (from Google Earth Engine) ----------------
green_file <- if (file.exists("../data/crop_greenness_by_year.csv")) "crop_greenness_by_year.csv" else NA
green <- NULL
if (is.na(green_file)) {
  cat("Note: crop_greenness_by_year.csv is not in the data folder, so greenness is left out.\n")
} else {
  gr <- read_plain(green_file)
  ids <- unique(d[, c("shrid2", "village_id", "road_id", "first_treat", base)])
  gr <- merge(as.data.frame(gr), ids, by = "shrid2")
  gr <- gr[!is.na(gr$mean) & gr$mean > 0, ]
  gr$log_green <- log(gr$mean)
  cat("Greenness: ", length(unique(gr$shrid2)), "of", nrow(ids), "upgraded villages matched\n")
  green <- run(gr[gr$year <= 2009, ], "log_green", TRUE)
  event_graph(green, "Figure 12. Crop greenness: comparing similar villages (up to 2009)", "figure12_greenness.png")
  t3 <- rbind(t3, result_row("E. Crop greenness (NDVI): similar villages compared, up to 2009",
                             green$overall$overall.att, green$overall$overall.se))
  sa <- rbind(sa, sun_abraham(gr, "log_green", "Crop greenness: Sun and Abraham", "figure13_sun_abraham_greenness.png"))
  extra <- trend_check(green, "Crop greenness", "figure14_trend_greenness.png")
  trend_table <- rbind(trend_table, extra$table)
  honest_table <- rbind(honest_table, extra$honest)
  checks <- c(checks, list(extra))
}

## ---------------- village size by upgrade year ----------------
group <- ifelse(is.na(v$upgrade_year), "No recorded upgrade", as.character(v$upgrade_year))
pop <- do.call(rbind, lapply(sort(unique(group)), function(g) data.frame(
  Upgrade_year = g, Villages = sum(group == g),
  Average_people_2001 = round(mean(v$population_2001[group == g], na.rm = TRUE)),
  Average_people_2011 = round(mean(v$population_2011[group == g], na.rm = TRUE)))))

## ---------------- references, read from the .bib files in your data folder ----------------
bib_files <- list.files("../data", "\\.bib$", full.names = TRUE)
bib_files <- bib_files[basename(bib_files) != "references.bib"]

method_bib <- c(
"@misc{modis2021, author={Didan, Kamel}, title={MODIS/Terra Vegetation Indices 16-Day L3 Global 250m SIN Grid V061}, howpublished={NASA EOSDIS Land Processes Distributed Active Archive Center}, year={2021}, doi={10.5067/MODIS/MOD13Q1.061}}",
"@techreport{vu2024roads, author={Vu, Tien Manh and Yamada, Hiroyuki}, title={Impacts of improved rural roads on the well-being of Cambodian villagers}, institution={Keio University, Institute for Economic Studies, Discussion Paper DP2024-016}, year={2024}}",
"@article{vu2026roads, author={Vu, Tien Manh and Yamada, Hiroyuki}, title={Impacts of improved rural roads on the well-being of Cambodian villagers}, journal={Review of Development Economics}, year={2026}, volume={30}, number={1}, pages={78--90}}",
"@article{callaway2021, author={Callaway, Brantly and Sant'Anna, Pedro H. C.}, title={Difference-in-differences with multiple time periods}, journal={Journal of Econometrics}, year={2021}, volume={225}, number={2}, pages={200--230}}",
"@article{sun2021, author={Sun, Liyang and Abraham, Sarah}, title={Estimating dynamic treatment effects in event studies with heterogeneous treatment effects}, journal={Journal of Econometrics}, year={2021}, volume={225}, number={2}, pages={175--199}}",
"@article{roth2022, author={Roth, Jonathan}, title={Pretest with caution: Event-study estimates after testing for parallel trends}, journal={American Economic Review: Insights}, year={2022}, volume={4}, number={3}, pages={305--322}}",
"@article{rambachan2023, author={Rambachan, Ashesh and Roth, Jonathan}, title={A more credible approach to parallel trends}, journal={Review of Economic Studies}, year={2023}, volume={90}, number={5}, pages={2555--2591}}")

# cuts .bib text into single entries by counting curly brackets
split_bib <- function(text) {
  ch <- strsplit(text, "")[[1]]
  depth <- 0; start <- NA; out <- character()
  for (i in seq_along(ch)) {
    if (ch[i] == "@" && depth == 0) start <- i
    if (ch[i] == "{") depth <- depth + 1
    if (ch[i] == "}") {
      depth <- depth - 1
      if (depth == 0 && !is.na(start)) { out <- c(out, paste(ch[start:i], collapse = "")); start <- NA }
    }
  }
  out
}
field <- function(entry, name) {
  hit <- regexpr(paste0("(?i)[,\\s]", name, "\\s*=\\s*"), entry, perl = TRUE)
  if (hit < 0) return("")
  rest <- substring(entry, hit + attr(hit, "match.length"))
  ch <- strsplit(rest, "")[[1]]
  depth <- 0; quoted <- FALSE; end <- length(ch)
  for (i in seq_along(ch)) {
    if (ch[i] == "{") depth <- depth + 1
    if (ch[i] == "}") depth <- depth - 1
    if (ch[i] == "\"" && depth == 0) quoted <- !quoted
    if (depth < 0 || (ch[i] == "," && depth == 0 && !quoted)) { end <- i - 1; break }
  }
  value <- paste(ch[seq_len(end)], collapse = "")
  value <- gsub("\\\\url|[{}\"]|\\\\", "", value)
  trimws(gsub("\\s+", " ", value))
}
reference <- function(entry) {
  get <- function(n) field(entry, n)
  where <- c(get("journal"), get("booktitle"), get("institution"), get("publisher"))
  where <- where[nzchar(where)][1]
  if (is.na(where)) where <- ""
  issue <- get("volume")
  if (nzchar(get("number"))) issue <- paste0(issue, "(", get("number"), ")")
  parts <- c(gsub(" and ", "; ", get("author")), if (nzchar(get("year"))) paste0("(", get("year"), ")"),
             get("title"), where, issue, get("pages"), get("howpublished"), get("url"), get("doi"))
  out <- paste(sub("\\.$", "", parts[nzchar(parts)]), collapse = ". ")
  out <- gsub("; others\\b", " et al", out)
  out <- gsub("Mesuring", "Measuring", gsub("\\bshrug\\b", "SHRUG", out))
  gsub("--", "-", out)
}
data_bib <- unlist(lapply(bib_files, function(f)
  split_bib(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))))
all_bib <- c(method_bib, data_bib)
all_bib <- all_bib[!grepl("^@(comment|string|preamble)", all_bib, ignore.case = TRUE)]
all_bib <- all_bib[!duplicated(tolower(paste(sapply(all_bib, field, "title"), sapply(all_bib, field, "year"))))]
writeLines(all_bib, out_file("references.bib"), useBytes = TRUE)

## ---------------- write the Word file ----------------
doc <- read_docx()
styles <- file.path(doc$package_dir, "word", "styles.xml")   # switch off automatic heading numbers
xml <- paste(readLines(styles, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
writeLines(gsub("(?s)<w:numPr>.*?</w:numPr>", "", xml, perl = TRUE), styles, useBytes = TRUE)
h1 <- function(x) doc <<- body_add_par(doc, x, style = "heading 1")
h2 <- function(x) doc <<- body_add_par(doc, x, style = "heading 2")
say <- function(x) doc <<- body_add_par(doc, x, style = "Normal")
tab <- function(title, data, note = NULL) {
  h2(title)
  names(data) <- gsub("_", " ", names(data))
  for (j in names(data)) if (is.numeric(data[[j]]))
    data[[j]] <- ifelse(is.na(data[[j]]), "", trimws(sapply(data[[j]], format, digits = 4, scientific = FALSE)))
  # give wordy columns more room than number columns, within the page width
  size <- mapply(function(n, z) max(14, min(48, mean(nchar(as.character(z)), na.rm = TRUE) + 2), max(nchar(strsplit(n, " ")[[1]])) + 6),
                 names(data), data)
  ft <- fontsize(flextable(data), size = 9, part = "all")
  ft <- padding(ft, padding.top = 2, padding.bottom = 2, part = "all")
  ft <- width(ft, j = seq_along(data), width = 6 * size / sum(size))
  ft <- paginate(ft, init = TRUE, hdr_ftr = TRUE)
  doc <<- body_add_flextable(doc, ft)
  if (!is.null(note)) say(note)
}
figure_number <- 0
fig <- function(file, caption) if (file.exists(out_file(file))) {
  figure_number <<- figure_number + 1
  doc <<- body_add_fpar(doc, fpar(ftext(paste0("Figure ", figure_number, ". ", caption), fp_text(bold = TRUE, font.size = 11)),
                                  fp_p = fp_par(keep_with_next = TRUE, padding.top = 8)))
  doc <<- body_add_img(doc, out_file(file), width = 6, height = 6 * 5.8 / 9)
}

h1("Supporting data: Rural road upgrades and village well-being in Andhra Pradesh")
say("This file supports a study adapted from Vu and Yamada's study of improved rural roads in Cambodia. It holds the data description, methods, all tables and figures, extra checks and references.")

h1("A. Data")
tab("Table A1. Data sources", data.frame(
  Source = c("SHRUG keys", "Census 2001", "Census 2011", "PMGSY road records", "DMSP night lights", "PM2.5", "SECC 2012", "Mission Antyodaya 2020", "NASA MODIS MOD13Q1 (Google Earth Engine)"),
  Used_for = c("Village, subdistrict and district names and IDs", "Population, literacy, jobs, irrigation, schools before the upgrades",
               "The same items after the upgrades", "Which roads were upgraded and when", "Yearly night brightness",
               "Yearly air pollution", "Housing, consumption, poverty, income source", "Piped water",
               "Yearly crop greenness: highest NDVI from June to November, averaged over each village")))
say("All except the greenness data were downloaded through the SHRUG platform (CC BY-NC-SA licence). Raw files are not copied here because of their size.")
guide <- dictionary[, c("file", "column", "meaning")]
tab("Table A2. What each column in the data files means", guide)

h1("B. Methods")
h2("B1. Yearly outcomes (night light, air pollution, crop greenness)")
say("Callaway and Sant'Anna difference-in-differences. For villages upgraded in year g, the effect in year t is:")
say("ATT(g,t) = average change from year g-1 to year t in villages upgraded in g, minus the average change over the same years in villages not yet upgraded")
say("Event study: theta(e) = average of ATT(g, g+e) over upgrade years g, where e is years since the upgrade. Before the upgrade, theta(e) should be near zero.")
say("'Similar villages' versions also adjust for log population, female literacy and irrigation in 2001. Uncertainty is grouped by road.")
h2("B2. Second method")
say("Sun and Abraham: y(v,t) = village effect + year effect + sum over upgrade years g and event times e of b(g,e) x [upgraded in g and t-g = e] + error. Villages upgraded in 2011 or later are the comparison.")
h2("B3. Census outcomes, 2001 to 2011")
say("Y(v,2011) - Y(v,2001) = a(district) + b x Upgraded(v) + c x log(Population 2001 (v) + 1) + error(v). Errors are grouped by subdistrict.")
h2("B4. One-time outcomes (2012, 2020)")
say("Y(v) = a(district) + b x Upgraded(v) + controls from 2001 (log population, female literacy, irrigation) + error(v). These show links only.")

h1("Appendix 1. Descriptive statistics"); tab("Table 1. What the villages look like", t1)
h1("Appendix 2. Balance between the groups in 2001"); tab("Table 2. The two groups in 2001, before the upgrades", t2, "'Yes' means p below 0.05.")
h1("Appendix 3. Main results")
tab("Table 3. Change after the road upgrade", t3, "Percent changes with 95% ranges.")
fig("figure1_upgrade_years.png", "When the village roads were upgraded")
fig("figure2_light_over_time.png", "Night brightness year by year")
fig("figure3_light_simple.png", "Night light: simple comparison")
fig("figure4_light_similar.png", "Night light: similar villages compared (up to 2009)")
fig("figure5_air.png", "Air pollution: similar villages compared (up to 2009)")
fig("figure12_greenness.png", "Crop greenness: similar villages compared (up to 2009)")
h1("Appendix 4. Census outcomes")
tab("Table 4. Extra change, 2001 to 2011, in percentage points", t5); fig("figure6_census.png", "Census changes from 2001 to 2011")
h1("Appendix 5. Other variables")
other <- more$results
names(other) <- c("What", "Others_average", "Gap", "Low", "High", "Clear", "Villages")
tab("Table 5. Upgraded compared with not upgraded", other,
    "Others average = villages not upgraded. Gap = upgraded minus others, after controls. Shares run from 0 to 1.")
h1("Appendix 6. Second method (Sun and Abraham)")
tab("Table 6. Average effect", sa)
fig("figure7_sun_abraham_light.png", "Night light: Sun and Abraham method")
fig("figure8_sun_abraham_air.png", "Air pollution: Sun and Abraham method")
fig("figure13_sun_abraham_greenness.png", "Crop greenness: Sun and Abraham method")
h1("Appendix 7. Sensitivity to earlier trends")
tab("Table 7. Straight-line trend and hidden-trend checks", trend_table,
    "Average effect over years 0 to 6 with equal weight on each year, so it can differ from Table 3. The last two rows follow the idea in Roth (2022).")
if (!is.null(honest_table)) tab("Table 8. Rambachan and Roth (2023) check", honest_table,
    "M = 1 allows the departure from parallel trends after the upgrade to be as large as the largest one seen before it.")
for (k in checks) fig(k$file, paste0("Trend check: ", tolower(k$table$Outcome[1])))
h1("Appendix 8. Village size by upgrade year"); tab("Table 9. Villages and their size, by year of upgrade", pop)
h1("Appendix 9. Limits")
say("The original study repeats its results for villages within 2 km and 4 km of an improved road. This study could not: villages are matched to roads using the road records, not distance on a map.")
say("Crop greenness starts in 2000, so villages upgraded in 2002 have only two earlier years. It is a rough sign of crop growth, not a measure of yield.")
say("Not measured here: rice farm-gate price, fertiliser use, house with TV, migration, school enrolment, illiteracy by age group, boiling drinking water.")
h1("References")
for (r in sort(vapply(all_bib, reference, ""))) say(r)

print(doc, target = out_file("Supporting_Data.docx"))
cat("\nDone:", out_file("Supporting_Data.docx"), "\n")
if (is.null(honest_table)) cat("Note: Table 8 (HonestDiD) was left out. Run install.packages('HonestDiD') and try again.\n")
