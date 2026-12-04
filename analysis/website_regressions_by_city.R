###############################################################################
# Website data for "Option B": the chart and Table 2 for ANY combination of cities
#   The visitor ticks any of the 5 cities (or "All cities"): 2^5 - 1 = 31 combinations.
#   For each combination: the chart (128 control combinations x 3 models) and
#   Table 2, columns (1)-(3) x 3 models -- the same as website_regressions.R does
#   for "all / Los Angeles / the other 4".
# Run AFTER replication_airbnb.R (it needs the cleaned data frame `df`).
# Writes docs/data/regression-cities-data.js. Only regression results leave this
# script, never the raw data (the openICPSR terms do not allow redistribution).
#
# This is a trial next to the existing section ("Option A"). If the group keeps
# only one option, delete the other one's script, data file, JS file and HTML block.
###############################################################################

library(dplyr)
library(marginaleffects)
library(jsonlite)
library(sandwich)
library(parallel)        # mclapply(): the 31 city combinations run side by side

r5 <- function(x) round(x, 5)

# ---- The cities, in the order of the checkboxes on the website ------------------
# key letter position: 1 = Los Angeles, 2 = Washington, 3 = Dallas, 4 = Baltimore, 5 = St. Louis
cities <- c("Los-Angeles", "Washington", "Dallas", "Baltimore", "St-Louis")
city_labels <- c("Los Angeles", "Washington, DC", "Dallas", "Baltimore", "St. Louis")

# All 31 non-empty combinations, e.g. "10010" = Los Angeles + Baltimore
city_keys <- unlist(lapply(1:31, function(i) paste(rev(as.integer(intToBits(i))[1:5]), collapse = "")))

city_data <- function(key) {
  # All five ticked = the full sample, as in the paper and in Option A
  # (this keeps the 5 requests whose city is missing).
  if (key == "11111") return(df)
  chosen <- cities[strsplit(key, "")[[1]] == "1"]
  df %>% filter(city %in% chosen)
}


###############################################################################
# THE CHART: same as Part A of website_regressions.R
###############################################################################
controls <- c("guest_female", "host_race_black", "host_gender_M",
              "multiple_listings_new", "shared_property", "ten_reviews", "log_price")
switches <- expand.grid(rep(list(c(FALSE, TRUE)), length(controls)))
names(switches) <- controls
make_key <- function(on) paste(as.integer(on), collapse = "")

chart_one <- function(d, on, model) {
  f <- reformulate(c("guest_black", controls[on]), response = "yes")
  m <- switch(model,
              ols    = lm(f, data = d),
              logit  = glm(f, family = binomial(link = "logit"),  data = d),
              probit = glm(f, family = binomial(link = "probit"), data = d))
  vc <- ~ name_by_city
  p <- avg_predictions(m, variables = "guest_black", vcov = vc)
  p <- p[order(p$guest_black), ]
  g <- avg_slopes(m, variables = "guest_black", vcov = vc)
  list(white = r5(c(p$estimate[1], p$conf.low[1], p$conf.high[1])),
       black = r5(c(p$estimate[2], p$conf.low[2], p$conf.high[2])),
       gap   = r5(c(g$estimate, g$std.error)))
}

build_chart <- function(src) {
  d <- src %>%
    filter(!is.na(yes), if_all(all_of(controls), ~ !is.na(.x))) %>%
    select(yes, guest_black, all_of(controls), name_by_city)
  res <- list()
  for (i in seq_len(nrow(switches))) {
    on <- unlist(switches[i, ])
    res[[make_key(on)]] <- list(ols    = chart_one(d, on, "ols"),
                                logit  = chart_one(d, on, "logit"),
                                probit = chart_one(d, on, "probit"))
  }
  list(n = nrow(d), results = res)
}


###############################################################################
# THE TABLE: same as Part B of website_regressions.R
###############################################################################
columns <- list(
  "1" = character(0),
  "2" = c("host_race_black", "host_gender_M"),
  "3" = c("host_race_black", "host_gender_M", "multiple_listings_new",
          "shared_property", "ten_reviews", "log_price"))

table_one <- function(d_all, cs, model) {
  dt <- d_all[complete.cases(d_all[, c("yes", "guest_black", cs)]), ]
  f  <- reformulate(c("guest_black", cs), response = "yes")
  m  <- switch(model,
               ols    = lm(f, data = dt),
               logit  = glm(f, family = binomial(link = "logit"),  data = dt),
               probit = glm(f, family = binomial(link = "probit"), data = dt))
  G  <- length(unique(dt$name_by_city))
  V  <- vcovCL(m, cluster = dt$name_by_city, type = "HC1")
  b  <- coef(m)
  if (model == "ols") {
    vars <- names(b)[-1]
    est  <- b[vars]
    se   <- sqrt(diag(V))[vars]
  } else {
    s    <- avg_slopes(m, vcov = ~ name_by_city)
    vars <- s$term
    est  <- s$estimate
    se   <- s$std.error
  }
  t_stat <- est / se
  p_val  <- if (model == "ols") 2 * pt(-abs(t_stat), df = G - 1) else 2 * pnorm(-abs(t_stat))
  wald <- function(w) {
    if (length(w) == 0) return(NULL)
    q <- length(w)
    W <- as.numeric(t(b[w]) %*% solve(V[w, w], b[w]))
    if (model == "ols") c(round(W / q, 3), q, G - 1, signif(pf(W / q, q, G - 1, lower.tail = FALSE), 3))
    else                c(round(W, 3),     q, NA,    signif(pchisq(W, q, lower.tail = FALSE), 3))
  }
  list(effects = setNames(lapply(seq_along(vars), function(i)
                            c(r5(est[[i]]), r5(se[[i]]), signif(p_val[[i]], 3))), vars),
       tests   = list(controls = wald(cs), all = wald(c("guest_black", cs))),
       n       = nrow(dt),
       clusters = G,
       adj_r2  = if (model == "ols") round(summary(m)$adj.r.squared, 3) else NA)
}

build_table <- function(src) {
  d_all <- src %>%
    filter(!is.na(yes)) %>%
    select(yes, guest_black, all_of(columns[["3"]]), name_by_city)
  lapply(columns, function(cs) list(ols    = table_one(d_all, cs, "ols"),
                                    logit  = table_one(d_all, cs, "logit"),
                                    probit = table_one(d_all, cs, "probit")))
}


###############################################################################
# RUN ALL 31 CITY COMBINATIONS (side by side on several cores)
###############################################################################
one_combination <- function(key) {
  src <- city_data(key)
  list(requests = sum(!is.na(src$yes)),    # answered requests in these cities
       chart    = suppressWarnings(build_chart(src)),
       table    = suppressWarnings(build_table(src)))
}
cores <- max(1, detectCores() - 1)
results <- setNames(mclapply(city_keys, one_combination, mc.cores = cores), city_keys)
failed <- city_keys[sapply(results, function(r) inherits(r, "try-error") || is.null(r$chart))]
if (length(failed) > 0) stop("These city combinations failed: ", paste(failed, collapse = ", "))


###############################################################################
# WRITE THE FILE THE WEBSITE READS
###############################################################################
# DATA.combos[cityKey] = {requests, chart: {n, results: {controlKey: {model}}},
#                         table: {column: {model}}}
out <- list(controls = controls, cities = city_labels, combos = results)
writeLines(c("// Generated by website_regressions_by_city.R. Do not edit by hand.",
             paste0("window.REGRESSION_CITIES_DATA = ", toJSON(out, auto_unbox = TRUE, digits = NA, na = "null"), ";")),
           file.path("docs", "data", "regression-cities-data.js"))
cat("Wrote docs/data/regression-cities-data.js:", length(results), "city combinations\n")
