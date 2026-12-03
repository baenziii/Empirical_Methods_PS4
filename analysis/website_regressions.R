###############################################################################
# Website data for the "Chance of getting accepted by an Airbnb host" section
#   Part A: the chart -> any combination of 7 controls x 3 models (one fixed sample)
#   Part B: the table -> the paper's Table 2, columns (1)-(3) x 3 models (the paper's samples)
#   Both are run three times: all 5 cities, Los Angeles only, the other 4 cities.
#   Part C: the city chart -> Table 2, col. (1) for each of the 5 cities on its own
# Run AFTER replication_airbnb.R (it needs the cleaned data frame `df`).
# Writes docs/data/regression-data.js. Only regression results leave this script,
# never the raw data (the openICPSR terms do not allow redistribution).
###############################################################################

library(dplyr)
library(marginaleffects)
library(jsonlite)
library(sandwich)        # vcovCL(): clustered covariance matrix, as in PS3

r5 <- function(x) round(x, 5)

# ---- The city groups a visitor can choose --------------------------------------
# Los Angeles has 61% of the requests, so the site can show it on its own and
# compare it with the other four cities. (5 requests have no city: they are only
# in "all".)
other_cities <- c("Baltimore", "Dallas", "St-Louis", "Washington")
city_groups <- list(
  all   = df,
  la    = df %>% filter(city == "Los-Angeles"),
  other = df %>% filter(city %in% other_cities))


###############################################################################
# PART A: THE CHART
###############################################################################

# ---- A1. The controls a visitor can switch on and off --------------------------
# The six controls of Table 2, col. (3), plus the guest's gender.
controls <- c("guest_female", "host_race_black", "host_gender_M",
              "multiple_listings_new", "shared_property", "ten_reviews", "log_price")

# ---- A2. One fixed sample for every combination --------------------------------
# Requests with an answer and no missing control. 67 listings have no price;
# without a fixed sample, switching on "price" would silently drop them and
# move the estimate for a reason that has nothing to do with the control.
# (One such sample per city group.)
chart_sample <- function(src) {
  src %>%
    filter(!is.na(yes), if_all(all_of(controls), ~ !is.na(.x))) %>%
    select(yes, guest_black, all_of(controls), name_by_city)
}

# ---- A3. Every on/off combination of the switches: 2^7 = 128 rows -------------
switches <- expand.grid(rep(list(c(FALSE, TRUE)), length(controls)))
names(switches) <- controls
# Each row gets a key such as "0100001" (= host is Black and price switched on).
# The website builds the same key from its checkboxes and looks up the result.
make_key <- function(on) paste(as.integer(on), collapse = "")

# ---- A4. Fit one model and keep what the chart shows ---------------------------
chart_one <- function(d, on, model) {
  f <- reformulate(c("guest_black", controls[on]), response = "yes")
  m <- switch(model,
              ols    = lm(f, data = d),
              logit  = glm(f, family = binomial(link = "logit"),  data = d),
              probit = glm(f, family = binomial(link = "probit"), data = d))
  vc <- ~ name_by_city                      # clustered by name x city, as in PS3

  # Chance of a yes if every request had come from a white / an African American name
  p <- avg_predictions(m, variables = "guest_black", vcov = vc)
  p <- p[order(p$guest_black), ]            # row 1: white (0), row 2: African American (1)

  # The gap: effect of an African American name on the chance of a yes
  # (average marginal effect; for OLS simply the coefficient)
  g <- avg_slopes(m, variables = "guest_black", vcov = vc)

  list(white = r5(c(p$estimate[1], p$conf.low[1], p$conf.high[1])),
       black = r5(c(p$estimate[2], p$conf.low[2], p$conf.high[2])),
       gap   = r5(c(g$estimate, g$std.error)))
}

# ---- A5. Run all 128 x 3 = 384 regressions per city group ----------------------
build_chart <- function(src) {
  d <- chart_sample(src)
  chart <- list()
  for (i in seq_len(nrow(switches))) {
    on <- unlist(switches[i, ])
    chart[[make_key(on)]] <- list(ols    = chart_one(d, on, "ols"),
                                  logit  = chart_one(d, on, "logit"),
                                  probit = chart_one(d, on, "probit"))
  }
  list(n = nrow(d), results = chart)
}


###############################################################################
# PART B: THE TABLE = the paper's Table 2, columns (1)-(3)
###############################################################################

# ---- B1. The three columns of the paper ----------------------------------------
columns <- list(
  "1" = character(0),                                         # no controls
  "2" = c("host_race_black", "host_gender_M"),                # + the host's race and gender
  "3" = c("host_race_black", "host_gender_M", "multiple_listings_new",
          "shared_property", "ten_reviews", "log_price"))     # + details of the listing
# ---- B2. Fit one column with one model (d_all = one city group) ----------------
table_one <- function(d_all, cs, model) {
  # The paper's sample for this column: every request with an answer and no missing
  # control in this column (6,235 in columns 1 and 2; 6,168 in column 3, where
  # 67 listings have no price)
  dt <- d_all[complete.cases(d_all[, c("yes", "guest_black", cs)]), ]
  f  <- reformulate(c("guest_black", cs), response = "yes")
  m  <- switch(model,
               ols    = lm(f, data = dt),
               logit  = glm(f, family = binomial(link = "logit"),  data = dt),
               probit = glm(f, family = binomial(link = "probit"), data = dt))
  G  <- length(unique(dt$name_by_city))                     # number of clusters
  V  <- vcovCL(m, cluster = dt$name_by_city, type = "HC1")  # as in PS3
  b  <- coef(m)

  # The numbers in the table: the effect on the chance of a yes, with its standard error.
  # OLS: the coefficients, exactly as in the paper and in PS3 (Table 1).
  # Logit/probit: average marginal effects, as in the PS3 extension.
  if (model == "ols") {
    vars <- names(b)[-1]                                    # everything except the intercept
    est  <- b[vars]
    se   <- sqrt(diag(V))[vars]
  } else {
    s    <- avg_slopes(m, vcov = ~ name_by_city)
    vars <- s$term
    est  <- s$estimate
    se   <- s$std.error
  }

  # t-tests: is each effect different from zero? (estimate / standard error)
  # OLS: t distribution with G - 1 degrees of freedom, as Stata does with clustered SEs;
  # logit/probit: normal distribution, as marginaleffects does.
  t_stat <- est / se
  p_val  <- if (model == "ols") 2 * pt(-abs(t_stat), df = G - 1) else 2 * pnorm(-abs(t_stat))

  # F-tests (Wald tests with the clustered covariance matrix): are these coefficients all zero?
  # OLS: F = W / q with (q, G - 1) degrees of freedom; logit/probit: chi-squared with q df.
  wald <- function(w) {
    if (length(w) == 0) return(NULL)
    q <- length(w)
    W <- as.numeric(t(b[w]) %*% solve(V[w, w], b[w]))
    if (model == "ols") c(round(W / q, 3), q, G - 1, signif(pf(W / q, q, G - 1, lower.tail = FALSE), 3))
    else                c(round(W, 3),     q, NA,    signif(pchisq(W, q, lower.tail = FALSE), 3))
  }

  list(effects = setNames(lapply(seq_along(vars), function(i)
                            c(r5(est[[i]]), r5(se[[i]]), signif(p_val[[i]], 3))), vars),
                                            # each: c(estimate, standard error, p-value of the t-test)
       tests   = list(controls = wald(cs),  # each: c(statistic, df1, df2, p-value)
                      all      = wald(c("guest_black", cs))),
       n       = nrow(dt),
       adj_r2  = if (model == "ols") round(summary(m)$adj.r.squared, 3) else NA)
}

# ---- B3. Run the 3 columns x 3 models = 9 regressions per city group -----------
build_table <- function(src) {
  d_all <- src %>%
    filter(!is.na(yes)) %>%
    select(yes, guest_black, all_of(columns[["3"]]), name_by_city)
  lapply(columns, function(cs) list(ols    = table_one(d_all, cs, "ols"),
                                    logit  = table_one(d_all, cs, "logit"),
                                    probit = table_one(d_all, cs, "probit")))
}


###############################################################################
# RUN EVERYTHING FOR EACH CITY GROUP
###############################################################################
chart  <- list()
table2 <- list()
for (g in names(city_groups)) {
  chart[[g]]  <- build_chart(city_groups[[g]])
  table2[[g]] <- build_table(city_groups[[g]])
  cat("City group", g, "- chart sample:", chart[[g]]$n, "requests\n")
}


###############################################################################
# PART C: ONE ESTIMATE PER CITY (the "Does the gap show up in every city?" chart)
###############################################################################
# Table 2, col. (1) for each city on its own: OLS without controls, standard errors
# clustered by name x city (20 clusters per city), 95% range with the t distribution
# with G - 1 degrees of freedom, as in the table.
city_one <- function(src, label) {
  d  <- src %>% filter(!is.na(yes))
  m  <- lm(yes ~ guest_black, data = d)
  G  <- length(unique(d$name_by_city))
  se <- sqrt(vcovCL(m, cluster = d$name_by_city, type = "HC1")["guest_black", "guest_black"])
  b  <- unname(coef(m)["guest_black"])
  tq <- qt(0.975, df = G - 1)
  list(name  = label,
       n     = nrow(d),
       white = r5(mean(d$yes[d$guest_black == 0])),     # share of yes, white-sounding names
       black = r5(mean(d$yes[d$guest_black == 1])),     # share of yes, African American-sounding names
       gap   = r5(c(b, b - tq * se, b + tq * se)),      # c(estimate, low, high)
       p     = signif(2 * pt(-abs(b / se), df = G - 1), 3))
}
# biggest city first; the R names on the left, the labels for the website on the right
city_labels <- c("Los-Angeles" = "Los Angeles", "Washington" = "Washington, DC",
                 "Dallas" = "Dallas", "Baltimore" = "Baltimore", "St-Louis" = "St. Louis")
per_city <- c(list(city_one(df, "All 5 cities")),
              unname(lapply(names(city_labels), function(c)
                city_one(df %>% filter(city == c), city_labels[[c]]))))


###############################################################################
# WRITE THE FILE THE WEBSITE READS
###############################################################################
# DATA.chart[city].results[key][model], DATA.chart[city].n,
# DATA.table[city][column][model]   with city = "all", "la" or "other"
# DATA.per_city = one row per city (first row: all 5 cities)
out <- list(controls = controls, chart = chart, table = table2, per_city = per_city)
writeLines(c("// Generated by website_regressions.R. Do not edit by hand.",
             paste0("window.REGRESSION_DATA = ", toJSON(out, auto_unbox = TRUE, digits = NA, na = "null"), ";")),
           file.path("docs", "data", "regression-data.js"))
cat("Wrote docs/data/regression-data.js: 3 city groups x (128 chart specifications + 3 table columns) + 5 single cities\n")
