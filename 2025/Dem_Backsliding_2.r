################################################################################
## Even in Finland: Coalition Proximity and Public Tolerance of Executive
## Aggrandizement
##
## Replication script for Dem_Backsliding_2.rnw. The manuscript reads the named
## chunks below with knitr::read_chunk(); running this file from top to bottom
## reproduces every table (build/*.tex), figure and number in the paper.
##
## Data: dat_t.RData (object dat.t), 1,515 Finnish adults, Qualtrics online
## panel with quotas for age, gender and region, 9 January - 12 February 2025.
##
## Coding note. The Qualtrics export stores the endpoints of every 0-10 scale as
## text ("Not at all close to 0", "Very close to 10", ...); as.numeric() would
## silently turn them into missing values. recode_0_10() below maps them to 0
## and 10 and stops on any unexpected value.
################################################################################


## ---- setup ----------------------------------------------------------------

project_dir <- "/Users/hectorbahamonde/research/democratic_backsliding/2025"
if (file.exists("dat_t.RData")) project_dir <- getwd()
setwd(project_dir)

required <- c("dplyr", "tidyr", "ggplot2", "knitr", "MASS", "tibble")
missing_pkgs <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) stop("Please install: ", paste(missing_pkgs, collapse = ", "))
suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})
dir.create("build", showWarnings = FALSE)

## Helpers ---------------------------------------------------------------------

# 0-10 items: map labelled endpoints to 0/10, "I don't know" to NA, and fail
# loudly on anything else.
recode_0_10 <- function(x, zero = character(), ten = character()) {
  z <- trimws(as.character(x))
  z[z %in% c("I don't know", "", "NA", "<NA>")] <- NA
  z[z %in% zero] <- "0"
  z[z %in% ten] <- "10"
  bad <- setdiff(unique(stats::na.omit(z)), as.character(0:10))
  if (length(bad)) stop("Unexpected 0-10 values: ", paste(bad, collapse = ", "))
  as.numeric(z)
}

# Five-point agree-disagree items (1 = totally disagree, 5 = totally agree).
agree_levels <- c("Totally disagree", "Somewhat disagree",
                  "Neither agree nor disagree", "Somewhat agree", "Totally agree")
agree5 <- function(x) {
  z <- as.character(x)
  z[z %in% c("I don't know", "<NA>")] <- NA
  out <- match(z, agree_levels)
  if (any(!is.na(z) & is.na(out))) stop("Unexpected agree-disagree values")
  out
}

# Row mean requiring a minimum number of answered items.
row_mean_min <- function(df, min_items) {
  m <- rowMeans(df, na.rm = TRUE)
  m[rowSums(!is.na(df)) < min_items] <- NA
  m
}

# Weighted mean over the parties a respondent rated.
renorm_wmean <- function(x, w) {
  ok <- !is.na(x)
  if (!any(ok)) NA_real_ else sum(x[ok] * w[ok]) / sum(w[ok])
}

# HC1 covariance (base R).
vcov_hc1 <- function(model) {
  X <- stats::model.matrix(model)
  e <- model$residuals
  if (!is.null(model$weights)) {
    X <- X * sqrt(model$weights)
    e <- e * sqrt(model$weights)
  }
  n <- nrow(X); k <- model$rank
  if (k != ncol(X)) stop("Rank-deficient model")
  bread <- solve(crossprod(X))
  out <- (n / (n - k)) * bread %*% crossprod(X * as.numeric(e)) %*% bread
  dimnames(out) <- list(colnames(X), colnames(X))
  out
}

controls <- "satisfaction + trust_pol + educ + age + gender + region"
ols <- function(y, rhs, data = d, weights = NULL, adjust = TRUE) {
  f <- stats::as.formula(paste(y, "~", rhs, if (adjust) paste("+", controls)))
  if (is.null(weights)) lm(f, data = data) else lm(f, data = data, weights = weights)
}

est <- function(model, term) {
  V <- vcov_hc1(model)
  b <- unname(stats::coef(model)[term]); se <- sqrt(V[term, term])
  list(b = b, se = se, p = 2 * stats::pnorm(-abs(b / se)),
       lo = b - 1.96 * se, hi = b + 1.96 * se, n = stats::nobs(model))
}
wald_diff <- function(model, t1, t2) {
  V <- vcov_hc1(model); b <- stats::coef(model)
  z <- (b[[t1]] - b[[t2]]) / sqrt(V[t1, t1] + V[t2, t2] - 2 * V[t1, t2])
  2 * stats::pnorm(-abs(z))
}
stars <- function(p) if (p < 0.01) "^{***}" else if (p < 0.05) "^{**}" else if (p < 0.10) "^{*}" else ""
cell <- function(s) sprintf("$%.2f%s$ (%.2f)", s$b, stars(s$p), s$se)
p_txt <- function(p) if (p < 0.001) "p<0.001" else sprintf("p=%.3f", p)
inl <- function(s, digits = 2) {           # inline: b (SE, p)
  sprintf(paste0("$b=%.", digits, "f$ (SE $%.", digits, "f$, $%s$)"), s$b, s$se, p_txt(s$p))
}
pct <- function(x) sprintf("%.0f", 100 * x)
num <- function(x, digits = 1) formatC(x, format = "f", digits = digits, big.mark = ",")
ordinal <- function(k) paste0(k, ifelse(k %% 100 %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[k %% 10 + 1]))
ordinal_word <- function(k) c("first", "second", "third", "fourth", "fifth", "sixth", "seventh", "eighth", "ninth", "tenth")[k]
date_txt <- function(x) paste(as.integer(format(x, "%d")), month.name[as.integer(format(x, "%m"))])

write_tex <- function(lines, path) writeLines(enc2utf8(lines), path, useBytes = TRUE)
kable_tex <- function(df, path, align) {
  write_tex(as.character(knitr::kable(df, format = "latex", booktabs = TRUE,
                                      escape = FALSE, align = align, linesep = "")), path)
}

theme_paper <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        strip.text = element_text(face = "bold"), plot.title.position = "plot")
col_gov <- "#0072B2"; col_opp <- "#D55E00"


## ---- data -----------------------------------------------------------------

load("dat_t.RData")
raw <- dat.t %>% mutate(across(where(is.character), ~ na_if(.x, "<NA>")))

# Parliamentary parties: survey columns, 2023 seats and votes, Orpo-government
# membership and 2024 Chapel Hill Expert Survey positions (2023 election).
parties <- tibble::tribble(
  ~party, ~q27,    ~q26,    ~seats, ~votes, ~gov,  ~lrecon, ~galtan, ~vote_label,
  "SDP",  "Q27_1", "Q26_1", 43,     19.9,   FALSE, 3.18,    2.91,    "Social Democratic Party of Finland (SDP)",
  "PS",   "Q27_2", "Q26_2", 46,     20.1,   TRUE,  8.18,    8.91,    "True Finns (PS)",
  "KOK",  "Q27_3", "Q26_3", 48,     20.8,   TRUE,  8.00,    5.27,    "National Coalition Party (NCP)",
  "KESK", "Q27_4", "Q26_4", 23,     11.3,   FALSE, 5.82,    6.45,    "Centre Party of Finland (KESK)",
  "VIHR", "Q27_5", "Q26_5", 13,      7.0,   FALSE, 4.09,    0.82,    "Green Alliance (VIHR)",
  "VAS",  "Q27_6", "Q26_6", 11,      7.1,   FALSE, 1.64,    1.36,    "Left Alliance (VAS)",
  "RKP",  "Q27_7", "Q26_7",  9,      4.3,   TRUE,  7.00,    3.09,    "Swedish People's Party of Finland (RKP)",
  "KD",   "Q27_8", "Q26_8",  5,      4.2,   TRUE,  7.00,    8.82,    "Christian Democrats of Finland (KD)",
  "Liike","Q27_9", "Q26_9",  1,      2.4,   FALSE, 8.10,    4.86,    "Movement Now"
)
gov <- parties$gov

# Context figures quoted in the text (sources in brackets).
context <- list(
  parliament_seats = 200,                       # Eduskunta
  fh_score = 100,                               # Freedom House 2025 [FreedomHouse2025]
  rsf_rank = 5, rsf_n = 180,                    # World Press Freedom Index 2025 [RSF2025]
  strike_hours = 24,                            # 2024 limit on political strikes
  poll = c(SDP = 24.4, KOK = 19.9, PS = 15.0),  # Yle/Taloustutkimus, February 2025 [Yle2025]
  prothro_grigg_year = 1960                     # [ProthroGrigg1960]
)

close_m <- sapply(parties$q27, function(v) recode_0_10(raw[[v]], "Not at all close to 0", "Very close to 10"))
like_m  <- sapply(parties$q26, function(v) recode_0_10(raw[[v]], "I do not like at all 0", "I like very much 10"))
colnames(close_m) <- colnames(like_m) <- parties$party

# Agree-disagree batteries. Q10 was asked before the vote question; Q13 after.
items <- c(
  demo_best = "Q10_1", strong_leader = "Q10_2", free_media = "Q10_3",
  participation = "Q10_4", indep_judiciary = "Q10_5",
  censor = "Q13_1", protest = "Q13_2", courts = "Q13_3", scrutiny = "Q13_4",
  stretch = "Q13_5", experts = "Q13_6", business = "Q13_7"
)
agree_m <- sapply(items, function(v) agree5(raw[[v]]))

interest_levels <- c("Not at all interested", "Only a little interested", "Some interest", "Very interested")
q19_levels <- c("Much worse", "Somewhat worse", "Staying the same", "Some improvement", "Much better")
q19_m <- sapply(paste0("Q19_", 1:12), function(v) {
  z <- as.character(raw[[v]]); z[z == "I don't know"] <- NA
  z[z == "Remaining the same"] <- "Staying the same"   # one label variant in Q19_7
  out <- match(z, q19_levels)
  if (any(!is.na(z) & is.na(out))) stop("Unexpected Q19 values")
  out
})

vote_chr <- as.character(raw$Q15)
gov_labels <- parties$vote_label[gov]; opp_labels <- parties$vote_label[!gov]

d <- tibble::tibble(
  id = seq_len(nrow(raw)),
  # Coalition proximity: seat-weighted closeness to the four governing parties.
  prox        = apply(close_m[, gov], 1, renorm_wmean, w = parties$seats[gov]) / 10,
  prox_equal  = rowMeans(close_m[, gov], na.rm = TRUE) / 10,
  prox_max    = suppressWarnings(apply(close_m[, gov], 1, max, na.rm = TRUE)) / 10,
  prox_like   = apply(like_m[, gov], 1, renorm_wmean, w = parties$seats[gov]) / 10,
  opp_close   = apply(close_m[, !gov], 1, renorm_wmean, w = parties$seats[!gov]) / 10,
  tan_close   = rowMeans(close_m[, c("PS", "KD")], na.rm = TRUE) / 10,
  lib_close   = rowMeans(close_m[, c("KOK", "RKP")], na.rm = TRUE) / 10,
  # Closeness-weighted ideology (CHES 2024) and general party affinity.
  ideo_econ   = apply(close_m, 1, function(x) { ok <- !is.na(x) & x > 0
                  if (any(ok)) sum(x[ok] * parties$lrecon[ok]) / sum(x[ok]) / 10 else NA }),
  ideo_galtan = apply(close_m, 1, function(x) { ok <- !is.na(x) & x > 0
                  if (any(ok)) sum(x[ok] * parties$galtan[ok]) / sum(x[ok]) / 10 else NA }),
  party_affinity = rowMeans(close_m, na.rm = TRUE) / 10,
  # Affective polarization: vote-weighted spread of party likes (Wagner 2021).
  ap_spread   = apply(like_m, 1, function(x) { ok <- !is.na(x); if (sum(ok) < 5) return(NA)
                  w <- parties$votes[ok] / sum(parties$votes[ok]); m <- sum(w * x[ok])
                  sqrt(sum(w * (x[ok] - m)^2)) }),
  # Political attitudes and evaluations.
  satisfaction = recode_0_10(raw$Q8_1),
  trust_pol   = recode_0_10(raw$Q9_4, "I don't trust at all 0", "I have full confidence in 10"),
  trust_gov   = recode_0_10(raw$Q9_3, "I don't trust at all 0", "I have full confidence in 10"),
  trust_judiciary = recode_0_10(raw$Q9_6, "I don't trust at all 0", "I have full confidence in 10"),
  interest    = match(as.character(raw$Q11), interest_levels),
  gov_perf    = ifelse(rowSums(!is.na(q19_m)) >= 6, (rowMeans(q19_m, na.rm = TRUE) - 1) / 4, NA),
  # Demographics (categorical indicators).
  educ   = factor(na_if(as.character(raw$Q6), "Other/Don't know"),
                  levels = c("Less than primary school (grades 1-9)", "Primary school (grades 1-9)",
                             "Professional qualification", "Matriculation examination",
                             "Upper secondary school or polytechnic degree", "University degree")),
  age    = factor(as.character(raw$Q3), levels = c("18-24", "25-34", "35-44", "45-54", "55+")),
  gender = factor(na_if(as.character(raw$Q4), "Other/do not want to say"), levels = c("Female", "Male")),
  region = factor(as.character(raw$Q5)),
  # 2023 vote, the vote-contingent reminder, and the randomized battery order.
  vote = vote_chr,
  gov_voter = case_when(vote_chr %in% gov_labels ~ 1, vote_chr %in% opp_labels ~ 0, TRUE ~ NA_real_),
  reminder = case_when(vote_chr %in% gov_labels ~ "Government",
                       vote_chr %in% c(opp_labels, "Other party or grouping") ~ "Opposition",
                       TRUE ~ "None"),
  order_forward = as.numeric(as.character(raw$Q13_DO_6) == "6"),
  duration = as.numeric(raw$`Duration (in seconds)`),
  end_date = as.Date(raw$EndDate)
)
d <- bind_cols(d, as.data.frame(agree_m))
d$prox_max[!is.finite(d$prox_max)] <- NA

d <- d %>% mutate(
  party_vote = factor(case_when(vote %in% parties$vote_label ~ parties$party[match(vote, parties$vote_label)],
                                TRUE ~ "Other, none or DK"),
                      levels = c(parties$party, "Other, none or DK")),
  # Tolerance of executive aggrandizement: censor media, ignore courts, stretch
  # the law (mean of answered items, at least two).
  tea = row_mean_min(cbind(censor, courts, stretch), 2),
  tea_strict = row_mean_min(cbind(censor, courts, stretch), 3),
  # The matching liberal-democratic principles: free media, independent
  # judiciary, parliamentary scrutiny.
  principles = row_mean_min(cbind(free_media, indep_judiciary, scrutiny), 2),
  # Acquiescence-balanced index: aggrandizement items and reversed principles.
  balanced = (tea + (6 - principles)) / 2,
  across(c(censor, courts, stretch, strong_leader, free_media, indep_judiciary, scrutiny),
         ~ as.numeric(.x >= 4), .names = "{.col}_agree"),
  univ = as.numeric(educ == "University degree"),
  committed_democrat = as.numeric(demo_best == 5),
  prox_quintile = dplyr::ntile(prox, 5)
)

# Vote-recall weights: respondents reporting a party vote are weighted to the
# official 2023 shares; others keep weight 1.
shares <- c(setNames(parties$votes, parties$vote_label), "Other party or grouping" = 2.9)
in_vote <- d$vote %in% names(shares)
samp <- prop.table(table(d$vote[in_vote]))
d$w_vote <- 1
d$w_vote[in_vote] <- (shares[d$vote[in_vote]] / sum(shares)) / as.numeric(samp[d$vote[in_vote]])
d$w_vote[in_vote] <- d$w_vote[in_vote] * sum(in_vote) / sum(d$w_vote[in_vote])

stopifnot(nrow(d) == 1515)


## ---- theory-figure --------------------------------------------------------

# Expected value of removing checks for a citizen at distance d from the
# government (equation 3 in the paper): m = bite of checks, R = distance between
# government and rival, delta = weight on the future, pi = probability the
# government stays in power.
theory_par <- list(m = 0.6, r = 2, delta_myopic = 0, delta_forward = 1, pi_stay = 0.8, pi_lose = 0.2)
model_value <- function(dist, m = theory_par$m, R = theory_par$r, delta, pi) {
  m^2 * (1 + delta) - 2 * m * dist * (1 - delta + 2 * delta * pi) - 2 * m * R * delta * (1 - pi)
}
dist_grid <- seq(0, theory_par$r, length.out = 101)
theory_df <- bind_rows(
  tibble::tibble(dist = dist_grid, v = model_value(dist_grid, delta = theory_par$delta_myopic, pi = 0.5),
                 scenario = "Myopic citizen"),
  tibble::tibble(dist = dist_grid, v = model_value(dist_grid, delta = theory_par$delta_forward, pi = theory_par$pi_stay),
                 scenario = "Forward-looking, government expected to stay"),
  tibble::tibble(dist = dist_grid, v = model_value(dist_grid, delta = theory_par$delta_forward, pi = theory_par$pi_lose),
                 scenario = "Forward-looking, government expected to lose")
) %>% mutate(scenario = factor(scenario, levels = unique(scenario)))

theory_plot <- ggplot(theory_df, aes(dist, v, linetype = scenario)) +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_line(linewidth = 0.9) +
  scale_linetype_manual(values = c("solid", "longdash", "dotted")) +
  scale_x_continuous(breaks = c(0, theory_par$r / 2, theory_par$r), labels = c("At the government", "Midpoint", "At the rival")) +
  labs(x = "Citizen's position (distance from the government)",
       y = "Net value of loosening checks", linetype = NULL) +
  theme_paper + theme(legend.direction = "vertical", axis.text.y = element_blank())


## ---- descriptives ---------------------------------------------------------

item_labels <- c(
  free_media      = "Free, politically independent media is important",
  indep_judiciary = "No political pressure on the judiciary",
  scrutiny        = "MPs should scrutinise government decisions",
  censor          = "Government should be able to censor unduly critical media",
  courts          = "Government should be able to ignore politically biased court decisions",
  stretch         = "Government should be able to stretch the limits of legislation"
)
item_group <- c(free_media = "Liberal-democratic principles", indep_judiciary = "Liberal-democratic principles",
                scrutiny = "Liberal-democratic principles", censor = "Executive aggrandizement",
                courts = "Executive aggrandizement", stretch = "Executive aggrandizement")
resp_levels <- c("Totally disagree", "Somewhat disagree", "Neither", "Somewhat agree", "Totally agree", "Don't know")

dist_df <- bind_rows(lapply(names(item_labels), function(k) {
  x <- d[[k]]; dk <- is.na(x)
  tibble::tibble(item = k, response = factor(c(resp_levels[1:5][x[!dk]], rep("Don't know", sum(dk))),
                                             levels = resp_levels))
})) %>% count(item, response) %>% group_by(item) %>% mutate(share = n / sum(n)) %>% ungroup() %>%
  mutate(group = factor(item_group[item], levels = c("Liberal-democratic principles", "Executive aggrandizement")),
         label = factor(item_labels[item], levels = rev(item_labels)))

items_plot <- ggplot(dist_df, aes(share, label, fill = response)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.2, position = position_stack(reverse = TRUE)) +
  facet_wrap(~ group, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c("#B2182B", "#EF8A62", "#E0E0E0", "#67A9CF", "#2166AC", "#999999")) +
  scale_x_continuous(labels = function(x) paste0(100 * x, "%"), expand = expansion(mult = c(0, 0.03))) +
  labs(x = NULL, y = NULL, fill = NULL) +
  guides(fill = guide_legend(nrow = 2)) +
  theme_paper + theme(strip.text = element_text(hjust = 0), panel.grid.major.y = element_blank(),
                      legend.text = element_text(size = 8), legend.key.size = grid::unit(0.35, "cm"))

share_agree <- sapply(names(item_labels), function(k) mean(d[[k]] >= 4, na.rm = TRUE))

# Share agreeing by quintile of coalition proximity.
gradient_df <- bind_rows(lapply(names(item_labels), function(k) {
  d %>% filter(!is.na(prox_quintile), !is.na(.data[[k]])) %>% group_by(prox_quintile) %>%
    summarise(share = mean(.data[[k]] >= 4), n = n(), .groups = "drop") %>%
    mutate(item = k, se = sqrt(share * (1 - share) / n))
})) %>% mutate(group = factor(item_group[item], levels = c("Executive aggrandizement", "Liberal-democratic principles")),
               short = factor(c(free_media = "Free media", indep_judiciary = "Independent judiciary",
                                scrutiny = "Parliamentary scrutiny", censor = "Censor critical media",
                                courts = "Ignore court decisions", stretch = "Stretch the law")[item],
                              levels = c("Stretch the law", "Ignore court decisions", "Censor critical media",
                                         "Free media", "Independent judiciary", "Parliamentary scrutiny")))

gradient_plot <- ggplot(gradient_df, aes(prox_quintile, share, colour = short, shape = short)) +
  geom_line(linewidth = 0.8) +
  geom_pointrange(aes(ymin = pmax(share - 1.96 * se, 0), ymax = pmin(share + 1.96 * se, 1)), size = 0.35) +
  facet_wrap(~ group) +
  scale_colour_manual(values = c("#B2182B", "#D6604D", "#F4A582", "#2166AC", "#4393C3", "#92C5DE")) +
  scale_shape_manual(values = c(16, 17, 15, 16, 17, 15)) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1)) +
  scale_x_continuous(breaks = 1:5) +
  labs(x = "Quintile of proximity to the governing coalition (1 = least close, 5 = closest)",
       y = "Share agreeing", colour = NULL, shape = NULL) +
  guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
  theme_paper

q_share <- function(k, q) mean(d[[k]][d$prox_quintile == q] >= 4, na.rm = TRUE)

# Sample composition: reported 2023 vote against the official result.
vote_tab <- tibble::tibble(
  Party = c(parties$party, "Other party", "Did not vote", "Don't know"),
  Label = c(parties$vote_label, "Other party or grouping", "I did not vote", "I don't know")
) %>% mutate(n = as.integer(table(factor(d$vote, levels = Label))))
voters_n <- sum(vote_tab$n[1:10])
vote_tab <- vote_tab %>% mutate(
  `Sample (\\% of voters)` = ifelse(row_number() <= 10, sprintf("%.1f", 100 * n / voters_n), ""),
  `Official 2023 result (\\%)` = c(sprintf("%.1f", parties$votes), "2.9", "", ""),
  Government = c(ifelse(parties$gov, "Yes", "No"), "", "", "")
) %>% select(Party, n, `Sample (\\% of voters)`, `Official 2023 result (\\%)`, Government)
kable_tex(vote_tab, "build/table_sample_vote.tex", align = c("l", "r", "r", "r", "c"))

# Descriptive statistics for the analysis variables.
desc_vars <- c(tea = "Tolerance of executive aggrandizement (1--5)", balanced = "Acquiescence-balanced index (1--5)",
               principles = "Liberal-democratic principles (1--5)", prox = "Coalition proximity (0--1)",
               opp_close = "Closeness to opposition parties (0--1)", strong_leader = "Strong leader (1--5)",
               satisfaction = "Satisfaction with democracy (0--10)", trust_pol = "Trust in politicians (0--10)",
               trust_gov = "Trust in government (0--10)", gov_perf = "Government performance (0--1)",
               interest = "Political interest (1--4)", ideo_econ = "Ideology, economic (0--1)",
               ideo_galtan = "Ideology, GAL--TAN (0--1)", party_affinity = "Party affinity (0--1)",
               ap_spread = "Affective polarization (spread)")
desc_tab <- tibble::tibble(
  Variable = unname(desc_vars),
  Mean = sapply(names(desc_vars), function(v) sprintf("%.2f", mean(d[[v]], na.rm = TRUE))),
  SD = sapply(names(desc_vars), function(v) sprintf("%.2f", sd(d[[v]], na.rm = TRUE))),
  Min = sapply(names(desc_vars), function(v) sprintf("%.2f", min(d[[v]], na.rm = TRUE))),
  Max = sapply(names(desc_vars), function(v) sprintf("%.2f", max(d[[v]], na.rm = TRUE))),
  N = sapply(names(desc_vars), function(v) sum(!is.na(d[[v]])))
)
kable_tex(desc_tab, "build/table_descriptives.tex", align = c("l", "r", "r", "r", "r", "r"))

alpha <- function(X) { X <- stats::na.omit(X); k <- ncol(X)
  k / (k - 1) * (1 - sum(apply(X, 2, var)) / var(rowSums(X))) }


## ---- main-models ----------------------------------------------------------

specs <- c(
  "No controls" = "NOCONTROLS",
  "Baseline controls" = "",
  "+ Party-vote fixed effects" = "+ party_vote",
  "+ Ideology (CHES economic, GAL--TAN)" = "+ ideo_econ + ideo_galtan",
  "+ Government performance, trust in government" = "+ gov_perf + trust_gov",
  "+ General party affinity" = "+ party_affinity",
  "+ Affective polarization" = "+ ap_spread",
  "+ Political interest, trust in the judiciary" = "+ interest + trust_judiciary",
  "All of the above except party affinity" =
    "+ party_vote + ideo_econ + ideo_galtan + gov_perf + trust_gov + ap_spread + interest + trust_judiciary"
)
fit_spec <- function(y, s) {
  if (s == "NOCONTROLS") ols(y, "prox", adjust = FALSE) else ols(y, paste("prox", s))
}
spec_models <- lapply(specs, function(s) list(tea = fit_spec("tea", s), balanced = fit_spec("balanced", s),
                                              leader = fit_spec("strong_leader", s)))
spec_tab <- tibble::tibble(
  Specification = names(specs),
  `Tolerance index` = sapply(spec_models, function(m) cell(est(m$tea, "prox"))),
  `Balanced index` = sapply(spec_models, function(m) cell(est(m$balanced, "prox"))),
  `Strong leader` = sapply(spec_models, function(m) cell(est(m$leader, "prox"))),
  N = sapply(spec_models, function(m) format(nobs(m$tea), big.mark = ","))
)
kable_tex(spec_tab, "build/table_main.tex", align = c("l", "r", "r", "r", "r"))

m_base <- spec_models[["Baseline controls"]]$tea
m_bal <- spec_models[["Baseline controls"]]$balanced
m_lead <- spec_models[["Baseline controls"]]$leader

# Everything, including the two constructs built from the same nine closeness
# ratings as proximity (ideology and party affinity).
m_kitchen <- ols("tea", "prox + party_vote + gov_perf + trust_gov + ap_spread + interest + trust_judiciary + ideo_econ + ideo_galtan + party_affinity")
r2_constructs <- summary(lm(prox ~ ideo_econ + ideo_galtan + party_affinity, data = d))$r.squared

# Standardized coefficients: how proximity compares with other predictors.
z <- function(x) as.numeric(scale(x))
d_std <- d %>% mutate(across(c(tea, prox, satisfaction, trust_pol, trust_gov, trust_judiciary, interest, ap_spread, gov_perf), z))
m_std <- lm(tea ~ prox + satisfaction + trust_pol + trust_gov + trust_judiciary + interest + ap_spread + gov_perf + educ + age + gender + region, data = d_std)
std_coefs <- sort(abs(coef(m_std)[c("prox", "satisfaction", "trust_pol", "trust_gov", "trust_judiciary", "interest", "ap_spread", "gov_perf")]), decreasing = TRUE)

# Adjusted shares agreeing at the 10th and 90th percentile of proximity (LPM).
adj_q <- c(0.10, 0.90)
p10 <- stats::quantile(d$prox, adj_q[1], na.rm = TRUE); p90 <- stats::quantile(d$prox, adj_q[2], na.rm = TRUE)
adj_share <- function(k) {
  m <- ols(paste0(k, "_agree"), "prox"); mf <- stats::model.frame(m)
  lo <- mf; lo$prox <- p10; hi <- mf; hi$prox <- p90
  c(low = mean(predict(m, lo)), high = mean(predict(m, hi)))
}
adj <- lapply(c(censor = "censor", courts = "courts", stretch = "stretch", strong_leader = "strong_leader"), adj_share)


## ---- government-specificity -----------------------------------------------

m_bloc <- lapply(c(tea = "tea", balanced = "balanced"), function(y) ols(y, "prox + opp_close"))
m_partner <- lapply(c(tea = "tea", balanced = "balanced"), function(y) ols(y, "tan_close + lib_close + opp_close"))
m_within <- list(
  gov_voters = lapply(c(tea = "tea", balanced = "balanced"), function(y) ols(y, "prox", data = subset(d, gov_voter == 1))),
  opp_voters = lapply(c(tea = "tea", balanced = "balanced"), function(y) ols(y, "prox", data = subset(d, gov_voter == 0))),
  no_reminder = lapply(c(tea = "tea", balanced = "balanced"), function(y) ols(y, "prox", data = subset(d, reminder == "None")))
)
m_vote_only <- lapply(c(tea = "tea", balanced = "balanced"), function(y) ols(y, "gov_voter", data = subset(d, !is.na(gov_voter))))
m_vote_joint <- lapply(c(tea = "tea", balanced = "balanced"), function(y) ols(y, "prox + gov_voter", data = subset(d, !is.na(gov_voter))))

row2 <- function(label, f) sprintf("%s & %s & %s \\\\", label, f("tea"), f("balanced"))
gov_tab <- c(
  "\\begin{tabular}{lrr}", "\\toprule",
  " & Tolerance index & Balanced index \\\\", "\\midrule",
  "\\multicolumn{3}{l}{\\emph{A. Governing versus opposition parties}} \\\\",
  row2("\\quad Proximity to governing parties", function(y) cell(est(m_bloc[[y]], "prox"))),
  row2("\\quad Closeness to opposition parties", function(y) cell(est(m_bloc[[y]], "opp_close"))),
  row2("\\quad Test of equal coefficients ($p$)", function(y) { p <- wald_diff(m_bloc[[y]], "prox", "opp_close")
    if (p < 0.001) "$<$0.001" else sprintf("%.3f", p) }),
  row2("\\quad $N$", function(y) format(nobs(m_bloc[[y]]), big.mark = ",")),
  "\\midrule",
  "\\multicolumn{3}{l}{\\emph{B. Which governing parties?}} \\\\",
  row2("\\quad Closeness to PS and KD", function(y) cell(est(m_partner[[y]], "tan_close"))),
  row2("\\quad Closeness to KOK and RKP", function(y) cell(est(m_partner[[y]], "lib_close"))),
  row2("\\quad Closeness to opposition parties", function(y) cell(est(m_partner[[y]], "opp_close"))),
  row2("\\quad $N$", function(y) format(nobs(m_partner[[y]]), big.mark = ",")),
  "\\midrule",
  "\\multicolumn{3}{l}{\\emph{C. Proximity within groups of respondents}} \\\\",
  row2("\\quad Government-party voters", function(y) sprintf("%s [%s]", cell(est(m_within$gov_voters[[y]], "prox")), format(nobs(m_within$gov_voters[[y]]), big.mark = ","))),
  row2("\\quad Opposition-party voters", function(y) sprintf("%s [%s]", cell(est(m_within$opp_voters[[y]], "prox")), format(nobs(m_within$opp_voters[[y]]), big.mark = ","))),
  row2("\\quad No vote reminder (non-voters, don't know)", function(y) sprintf("%s [%s]", cell(est(m_within$no_reminder[[y]], "prox")), format(nobs(m_within$no_reminder[[y]]), big.mark = ","))),
  "\\bottomrule", "\\end{tabular}"
)
write_tex(gov_tab, "build/table_government.tex")

# Party-by-party: all nine closeness ratings in one model (per 10 points).
m_nine <- ols("tea", paste(parties$party, collapse = " + "), data = bind_cols(d, as.data.frame(close_m)))
nine_df <- bind_rows(lapply(parties$party, function(p) {
  s <- est(m_nine, p)
  tibble::tibble(party = p, b = 10 * s$b, lo = 10 * s$lo, hi = 10 * s$hi, p = s$p)
})) %>% left_join(parties %>% select(party, gov, galtan), by = "party") %>%
  mutate(status = ifelse(gov, "Governing party", "Opposition party"),
         party_lab = c(SDP = "SDP (Social Democrats)", PS = "PS (Finns Party)", KOK = "KOK (National Coalition)",
                       KESK = "KESK (Centre)", VIHR = "VIHR (Greens)", VAS = "VAS (Left Alliance)",
                       RKP = "RKP (Swedish People's Party)", KD = "KD (Christian Democrats)",
                       Liike = "Liike Nyt (Movement Now)")[party],
         party_lab = factor(party_lab, levels = party_lab[order(b)]))
nine_plot <- ggplot(nine_df, aes(b, party_lab, colour = status)) +
  geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.3) +
  geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.45) +
  scale_colour_manual(values = c("Governing party" = col_gov, "Opposition party" = col_opp)) +
  labs(x = "Change in tolerance index (1-5) from 0 to 10 on closeness to the party,\nholding closeness to the other eight parties constant",
       y = NULL, colour = NULL) +
  theme_paper


## ---- attention ------------------------------------------------------------

m_int <- ols("tea", "prox * interest")
m_int_bal <- ols("balanced", "prox * interest")
int_robust <- c(
  "+ Party-vote fixed effects" = "+ party_vote",
  "+ Ideology" = "+ ideo_econ + ideo_galtan",
  "+ Government performance and trust" = "+ gov_perf + trust_gov",
  "+ Party affinity" = "+ party_affinity",
  "+ Affective polarization" = "+ ap_spread",
  "+ Proximity x university degree" = "+ prox:univ"
)
int_robust_b <- sapply(int_robust, function(s) est(ols("tea", paste("prox * interest", s)), "prox:interest")$b)
int_robust_p <- sapply(int_robust, function(s) est(ols("tea", paste("prox * interest", s)), "prox:interest")$p)

slopes_df <- bind_rows(lapply(1:4, function(k) {
  s <- est(ols("tea", "prox", data = subset(d, interest == k)), "prox")
  tibble::tibble(interest = k, b = s$b, lo = s$lo, hi = s$hi, n = s$n)
})) %>% mutate(label = paste0(c("Not at all", "A little", "Somewhat", "Very")[interest], "\n(n = ", n, ")"))
attention_plot <- ggplot(slopes_df, aes(factor(interest), b)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  geom_pointrange(aes(ymin = lo, ymax = hi), size = 0.5, colour = col_gov) +
  scale_x_discrete(labels = slopes_df$label) +
  labs(x = "Interest in politics", y = "Effect of proximity on tolerance index\n(closest vs. least close, 1-5 scale)") +
  theme_paper

# Other moderators (appendix).
moderators <- c("University degree" = "univ", "Affective polarization" = "ap_spread",
                "Committed democrat (totally agrees democracy is best)" = "committed_democrat",
                "Trust in the judiciary" = "trust_judiciary")
mod_tab <- tibble::tibble(
  Moderator = names(moderators),
  `Proximity $\\times$ moderator` = sapply(moderators, function(v) {
    rhs <- if (v == "univ") "prox + prox:univ" else paste0("prox * ", v)
    cell(est(ols("tea", rhs), paste0("prox:", v)))
  })
)
kable_tex(mod_tab, "build/table_moderators.tex", align = c("l", "r"))

# Committed democrats: share agreeing that the government may ignore courts.
cd_courts <- d %>% filter(committed_democrat == 1, !is.na(courts), !is.na(prox_quintile)) %>%
  group_by(prox_quintile) %>% summarise(share = mean(courts >= 4), n = n(), .groups = "drop")


## ---- beyond-checks --------------------------------------------------------

beyond <- c("Strong leader, no need to care about elections" = "strong_leader",
            "Leave decisions to business leaders" = "business",
            "Leave decisions to independent experts" = "experts",
            "Democracy better than other forms" = "demo_best",
            "Protect the right to demonstrate" = "protest",
            "Do not restrict political participation" = "participation")
beyond_tab <- tibble::tibble(
  Statement = names(beyond),
  Battery = c("Before vote", "After vote", "After vote", "Before vote", "After vote", "Before vote"),
  Baseline = sapply(beyond, function(y) cell(est(ols(y, "prox"), "prox"))),
  `+ Party-vote FE` = sapply(beyond, function(y) cell(est(ols(y, "prox + party_vote"), "prox"))),
  `+ Party affinity` = sapply(beyond, function(y) cell(est(ols(y, "prox + party_affinity"), "prox")))
)
kable_tex(beyond_tab, "build/table_beyond.tex", align = c("l", "l", "r", "r", "r"))


## ---- robustness -----------------------------------------------------------

# Alternative proximity measures.
alt_measures <- c("Seat-weighted closeness (main)" = "prox", "Equally weighted closeness" = "prox_equal",
                  "Closest governing party" = "prox_max", "Seat-weighted party liking" = "prox_like")
alt_tab <- tibble::tibble(
  Measure = names(alt_measures),
  `Tolerance index` = sapply(alt_measures, function(x) cell(est(ols("tea", x), x))),
  `Balanced index` = sapply(alt_measures, function(x) cell(est(ols("balanced", x), x))),
  N = sapply(alt_measures, function(x) format(nobs(ols("tea", x)), big.mark = ","))
)
kable_tex(alt_tab, "build/table_measures.tex", align = c("l", "r", "r", "r"))

# Item by item: OLS and ordered logit.
item_set <- c("Censor unduly critical media" = "censor", "Ignore politically biased court decisions" = "courts",
              "Stretch the limits of legislation" = "stretch", "Free, independent media is important" = "free_media",
              "No political pressure on the judiciary" = "indep_judiciary", "MPs should scrutinise government" = "scrutiny",
              "Strong leader who need not care about elections" = "strong_leader")
ologit <- function(y) {
  f <- stats::as.formula(paste0("factor(", y, ") ~ prox + ", controls))
  m <- MASS::polr(f, data = d, Hess = TRUE)
  ct <- stats::coef(summary(m))["prox", ]
  list(b = ct[[1]], se = ct[[2]], p = 2 * stats::pnorm(-abs(ct[[3]])), n = nrow(m$model))
}
item_tab <- tibble::tibble(
  Item = names(item_set),
  OLS = sapply(item_set, function(y) cell(est(ols(y, "prox"), "prox"))),
  `Ordered logit` = sapply(item_set, function(y) cell(ologit(y))),
  N = sapply(item_set, function(y) format(nobs(ols(y, "prox")), big.mark = ","))
)
kable_tex(item_tab, "build/table_items.tex", align = c("l", "r", "r", "r"))

# Other checks.
m_weighted <- ols("tea", "prox", weights = d$w_vote)
m_strict <- ols("tea_strict", "prox")
m_order <- ols("tea", "prox * order_forward")
robust_tab <- tibble::tibble(
  Check = c("Weighted to the official 2023 vote", "All three items answered",
            "Battery in forward order", "Battery in reverse order",
            "All controls plus general party affinity (see text)"),
  `Tolerance index` = c(cell(est(m_weighted, "prox")), cell(est(m_strict, "prox")),
                        cell(est(ols("tea", "prox", data = subset(d, order_forward == 1)), "prox")),
                        cell(est(ols("tea", "prox", data = subset(d, order_forward == 0)), "prox")),
                        cell(est(m_kitchen, "prox"))),
  N = c(nobs(m_weighted), nobs(m_strict), nobs(ols("tea", "prox", data = subset(d, order_forward == 1))),
        nobs(ols("tea", "prox", data = subset(d, order_forward == 0))), nobs(m_kitchen))
)
kable_tex(robust_tab, "build/table_robustness.tex", align = c("l", "r", "r"))

# Within the voters of each party (parties with at least min_party_n respondents).
min_party_n <- 60
by_party <- bind_rows(lapply(levels(d$party_vote), function(p) {
  s <- subset(d, party_vote == p)
  if (sum(!is.na(s$tea) & !is.na(s$prox)) < min_party_n) return(NULL)
  e <- est(ols("tea", "prox", data = s), "prox")
  tibble::tibble(group = p, b = e$b, lo = e$lo, hi = e$hi, n = e$n)
})) %>% mutate(group = ifelse(group %in% parties$party,
                              paste0(group, ifelse(parties$gov[match(group, parties$party)], " voters (gov.)", " voters (opp.)")),
                              "Other party, non-voters, don't know"),
               label = paste0(group, " (n = ", n, ")"),
               label = factor(label, levels = label[order(b)]))
party_slopes_plot <- ggplot(by_party, aes(b, label)) +
  geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.3) +
  geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.45, colour = col_gov) +
  labs(x = "Effect of coalition proximity on the tolerance index", y = NULL) +
  theme_paper


## ---- inline ---------------------------------------------------------------

s_base <- est(m_base, "prox"); s_bal <- est(m_bal, "prox"); s_lead <- est(m_lead, "prox")
s_none <- est(spec_models[["No controls"]]$tea, "prox")
s_joint <- est(spec_models[["All of the above except party affinity"]]$tea, "prox")
s_ideo_aff <- est(ols("tea", "prox + ideo_econ + ideo_galtan + party_affinity"), "prox")
s_votefe <- est(spec_models[["+ Party-vote fixed effects"]]$tea, "prox")
s_ideo <- est(spec_models[["+ Ideology (CHES economic, GAL--TAN)"]]$tea, "prox")
s_perf <- est(spec_models[["+ Government performance, trust in government"]]$tea, "prox")
s_aff <- est(spec_models[["+ General party affinity"]]$tea, "prox")
s_kitchen <- est(m_kitchen, "prox")
s_int <- est(m_int, "prox:interest"); s_int_bal <- est(m_int_bal, "prox:interest")
s_order <- est(m_order, "prox:order_forward")
range_txt <- function(x) sprintf("%.2f to %.2f", min(x), max(x))

rv <- list(
  n = format(nrow(d), big.mark = ","),
  fieldwork = paste(date_txt(min(d$end_date)), "to", date_txt(max(d$end_date)), format(max(d$end_date), "%Y")),
  fieldwork_short = paste0(month.name[as.integer(format(min(d$end_date), "%m"))], "--",
                           month.name[as.integer(format(max(d$end_date), "%m"))], " ", format(max(d$end_date), "%Y")),
  years_since_pg = as.integer(format(max(d$end_date), "%Y")) - context$prothro_grigg_year,
  fh_score = context$fh_score, rsf_rank = ordinal_word(context$rsf_rank), rsf_n = context$rsf_n,
  strike_hours = context$strike_hours, parliament_seats = context$parliament_seats,
  poll = sapply(context$poll, num),
  seats = setNames(parties$seats, parties$party), votes = setNames(num(parties$votes), parties$party),
  galtan = setNames(num(parties$galtan), parties$party),
  gov_seats = sum(parties$seats[gov]),
  tan_seats = sum(parties$seats[parties$party %in% c("PS", "KD")]),
  lib_seats = sum(parties$seats[parties$party %in% c("KOK", "RKP")]),
  theory = lapply(theory_par, function(x) format(x)),
  adj_q = sapply(100 * adj_q, ordinal), min_party_n = min_party_n,
  median_minutes = sprintf("%.1f", median(d$duration, na.rm = TRUE) / 60),
  alpha_tea = sprintf("%.2f", alpha(d[, c("censor", "courts", "stretch")])),
  mean_tea = sprintf("%.2f", mean(d$tea, na.rm = TRUE)),
  sd_tea = sprintf("%.2f", sd(d$tea, na.rm = TRUE)),
  n_tea = format(sum(!is.na(d$tea)), big.mark = ","),
  mean_prox = sprintf("%.2f", mean(d$prox, na.rm = TRUE)),
  sd_prox = sprintf("%.2f", sd(d$prox, na.rm = TRUE)),
  n_prox = format(sum(!is.na(d$prox)), big.mark = ","),
  agree = sapply(share_agree, pct),
  q1 = sapply(c("censor", "courts", "stretch", "strong_leader"), function(k) pct(q_share(k, 1))),
  q5 = sapply(c("censor", "courts", "stretch", "strong_leader"), function(k) pct(q_share(k, 5))),
  adj_low = sapply(adj, function(a) pct(a[["low"]])),
  adj_high = sapply(adj, function(a) pct(a[["high"]])),
  p10 = sprintf("%.2f", p10), p90 = sprintf("%.2f", p90),
  base = inl(s_base), base_b = sprintf("%.2f", s_base$b), n_base = format(s_base$n, big.mark = ","),
  none = inl(s_none), bal = inl(s_bal), lead = inl(s_lead),
  votefe = inl(s_votefe), ideo = inl(s_ideo), perf = inl(s_perf), aff = inl(s_aff), joint = inl(s_joint),
  kitchen = inl(s_kitchen), r2_constructs = pct(r2_constructs), ideo_aff = inl(s_ideo_aff),
  cor_prox_opp = sprintf("%.2f", cor(d$prox, d$opp_close, use = "pairwise")),
  q1_principles = sapply(c("free_media", "indep_judiciary", "scrutiny", "demo_best"), function(k) pct(q_share(k, 1))),
  q5_principles = sapply(c("free_media", "indep_judiciary", "scrutiny", "demo_best"), function(k) pct(q_share(k, 5))),
  q5_media_and_censor = pct(with(subset(d, prox_quintile == 5 & !is.na(free_media) & !is.na(censor)),
                                 mean(free_media >= 4 & censor >= 4))),
  q5_media_among_censors = pct(with(subset(d, prox_quintile == 5 & censor >= 4 & !is.na(free_media)), mean(free_media >= 4))),
  sd_effect = sprintf("%.2f", s_base$b * sd(d$prox, na.rm = TRUE) / sd(d$tea, na.rm = TRUE)),
  std_prox = sprintf("%.2f", std_coefs[["prox"]]), std_next = sprintf("%.2f", std_coefs[2]),
  std_ratio = num(std_coefs[["prox"]] / std_coefs[2]),
  base_in_sd = num(s_base$b / sd(d$tea, na.rm = TRUE)),
  slope_ratio = num(mean(slopes_df$b[slopes_df$interest >= 3]) / mean(slopes_df$b[slopes_df$interest <= 2])),
  bloc_gov = inl(est(m_bloc$tea, "prox")), bloc_opp = inl(est(m_bloc$tea, "opp_close")),
  bloc_p = p_txt(wald_diff(m_bloc$tea, "prox", "opp_close")),
  tan = inl(est(m_partner$tea, "tan_close")), lib = inl(est(m_partner$tea, "lib_close")),
  gov_voters = inl(est(m_within$gov_voters$tea, "prox")), opp_voters = inl(est(m_within$opp_voters$tea, "prox")),
  no_reminder = inl(est(m_within$no_reminder$tea, "prox")), n_no_reminder = nobs(m_within$no_reminder$tea),
  vote_only = inl(est(m_vote_only$tea, "gov_voter")), vote_joint = inl(est(m_vote_joint$tea, "gov_voter")),
  nine = setNames(sprintf("%.2f", nine_df$b), nine_df$party), n_nine = format(nobs(m_nine), big.mark = ","),
  int = inl(s_int), int_bal = inl(s_int_bal), int_range = range_txt(int_robust_b),
  int_pmax = p_txt(max(int_robust_p)),
  slopes = setNames(sprintf("%.2f", slopes_df$b), slopes_df$interest),
  order = inl(s_order),
  cd_q1 = pct(cd_courts$share[cd_courts$prox_quintile == 1]), cd_q5 = pct(cd_courts$share[cd_courts$prox_quintile == 5]),
  share_cd = pct(mean(d$committed_democrat, na.rm = TRUE)),
  beyond = sapply(beyond, function(y) inl(est(ols(y, "prox"), "prox"))),
  weighted = inl(est(m_weighted, "prox")),
  n_by_party_min = min(by_party$n),
  by_party_range = range_txt(by_party$b),
  gov_mean_tea = sprintf("%.2f", mean(d$tea[d$gov_voter %in% 1], na.rm = TRUE)),
  opp_mean_tea = sprintf("%.2f", mean(d$tea[d$gov_voter %in% 0], na.rm = TRUE)),
  n_gov_voters = sum(d$gov_voter %in% 1), n_opp_voters = sum(d$gov_voter %in% 0),
  n_none = sum(d$reminder == "None")
)

# Abstract: abstract.txt may contain \Sexpr{} calls; fill them in here.
fill_sexpr <- function(file, env = parent.frame()) {
  s <- paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = " ")
  m <- gregexpr("\\\\Sexpr\\{[^}]*\\}", s)
  regmatches(s, m) <- list(vapply(regmatches(s, m)[[1]], function(e)
    as.character(eval(parse(text = sub("^\\\\Sexpr\\{(.*)\\}$", "\\1", e)), envir = env)), ""))
  s
}
abstract_tex <- fill_sexpr("abstract.txt")

## ---- word-count -------------------------------------------------------------

# Dynamic word count. Each time the .rnw is knitted, a knitr document hook counts
# the words of the finished LaTeX and fills in \wordcount on the cover page; the
# counts are also written to build/word_count.txt.
#   Main text: Introduction to Conclusion, with section titles, footnotes,
#     in-text citations as printed (names and year), figure and table captions,
#     table notes and the tables themselves (read from build/).
#   Display equations are not counted; each piece of inline math counts as one word.
#   References: the reference list from the .bbl of the last biber run.

wc_tokens <- function(s) {
  s <- gsub("\\\\\\\\", " ", s)                       # line breaks
  s <- gsub("---", " ", s, fixed = TRUE)              # em dashes join no words
  s <- gsub("\\\\[a-zA-Z@]+\\*?", " ", s)             # remaining commands (arguments kept)
  s <- gsub("\\\\.", " ", s)                          # escaped characters: \% \& \,
  s <- gsub("[{}&~]", " ", s)
  tok <- strsplit(s, "[[:space:]]+")[[1]]
  sum(grepl("[[:alnum:]]", tok))
}

# Number of words a citation of each bibliography key prints (authoryear style,
# at most two names): "Bermeo 2016", "Levitsky and Ziblatt 2018", "Luo et al. 2023".
wc_cite_words <- local({
  bib <- paste(readLines("Dem_Backsliding_2.bib", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  entries <- strsplit(bib, "\n@", fixed = TRUE)[[1]]
  brace_value <- function(e, field) {
    st <- regexpr(paste0("\\b", field, "\\s*=\\s*\\{"), e, perl = TRUE)
    if (st < 0) return(NA_character_)
    i <- st + attr(st, "match.length"); depth <- 1; j <- i
    while (depth > 0 && j <= nchar(e)) {
      ch <- substr(e, j, j); depth <- depth + (ch == "{") - (ch == "}"); j <- j + 1
    }
    substr(e, i, j - 2)
  }
  out <- vapply(entries, function(e) {
    who <- brace_value(e, "author"); if (is.na(who)) who <- brace_value(e, "editor")
    if (is.na(who)) return(3)
    nm <- trimws(strsplit(who, "\\s+and\\s+")[[1]])
    fam <- vapply(nm, function(x) if (grepl("^\\{.*\\}$", x)) x else if (grepl(",", x)) sub(",.*", "", x)
                  else sub(".*\\s", "", x), "")
    fw <- vapply(fam, wc_tokens, 1)
    unname(if (length(nm) == 1) fw[1] + 1 else if (length(nm) == 2) fw[1] + fw[2] + 2 else fw[1] + 3)
  }, 1)
  names(out) <- sub("^@?[A-Za-z]+\\{([^,]+),.*", "\\1", sub("\n.*", "", entries))
  out
})

wc_text <- function(s) {
  s <- gsub("(?<!\\\\)%[^\n]*", "", s, perl = TRUE)                                    # comments
  s <- gsub("\\\\begin\\{(equation|align|gather|multline)(\\*?)\\}.*?\\\\end\\{\\1\\2\\}", " ", s, perl = TRUE)
  s <- gsub("\\\\\\[.*?\\\\\\]", " ", s, perl = TRUE)                                  # display math
  s <- gsub("\\$[^$]+\\$", " M ", s)                                                    # inline math
  # Tables: count the cells of every \input{build/...} table.
  m <- gregexpr("\\\\input\\{(build/[^}]+)\\}", s)
  regmatches(s, m) <- list(vapply(regmatches(s, m)[[1]], function(x) {
    f <- sub("\\\\input\\{(.*)\\}", "\\1", x)
    n <- if (file.exists(f)) wc_text(paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = " ")) else 0
    paste(rep("w", n), collapse = " ")
  }, ""))
  # Citations, as printed.
  cite_re <- "\\\\(?:[pP]aren|[tT]ext|foot|)cite(\\*?)((?:\\[[^]]*\\]){0,2})\\{([^}]*)\\}"
  m <- gregexpr(cite_re, s, perl = TRUE)
  regmatches(s, m) <- list(vapply(regmatches(s, m)[[1]], function(x) {
    p <- regmatches(x, regexec(cite_re, x, perl = TRUE))[[1]]
    keys <- trimws(strsplit(p[4], ",")[[1]])
    n <- if (p[2] == "*") length(keys) else sum(ifelse(is.na(wc_cite_words[keys]), 3, wc_cite_words[keys]))
    n <- n + wc_tokens(gsub("[][]", " ", p[3]))
    paste(rep("w", n), collapse = " ")
  }, ""))
  s <- gsub("\\\\[cC]ref\\{([^}]*)\\}", " w w ", s)                                     # "Table 1"
  s <- gsub("\\\\(eq)?ref\\{[^}]*\\}", " w ", s)
  s <- gsub("\\\\(label|includegraphics|input|setlength|setcounter|vspace|hspace|thispagestyle)\\*?(\\[[^]]*\\])?(\\{[^}]*\\})*", " ", s)
  s <- gsub("\\\\(begin|end)\\{[^}]*\\}(\\[[^]]*\\])?(\\{[^}]*\\})?", " ", s)
  wc_tokens(s)
}

wc_refs <- function(bbl) {
  if (!file.exists(bbl)) return(NA_integer_)
  l <- readLines(bbl, encoding = "UTF-8", warn = FALSE)
  l <- gsub("\\\\bibrangedash\\s*", "-", l); l <- gsub("\\\\bibnamedelim[a-z]*", " ", l)
  keep <- c(sub(".*\\b(family|given)=\\{(.*)\\},?\\}*%?$", "\\2", grep("^\\s*(family|given)=\\{", l, value = TRUE)),
            sub("^\\s*\\\\field\\{[a-z]+\\}\\{(.*)\\}$", "\\1",
                grep("^\\s*\\\\field\\{(title|subtitle|journaltitle|booktitle|maintitle|volume|number|year|pages|edition|note|howpublished|type|series)\\}", l, value = TRUE)),
            sub("^\\s*\\{(.*)\\}%$", "\\1", grep("^\\s*\\{[^{}]*\\}%$", l, value = TRUE)))
  sum(vapply(keep, wc_tokens, 1))
}

word_count <- function(doc) {
  between <- function(a, b) {
    i <- regexpr(a, doc, fixed = TRUE); j <- regexpr(b, doc, fixed = TRUE)
    if (i < 0 || j < 0) "" else substr(doc, i, j - 1)
  }
  wc <- c(abstract = wc_text(between("\\begin{abstract}", "\\end{abstract}")),
          main = wc_text(between("\\section{Introduction}", "\\printbibliography")),
          references = wc_refs("Dem_Backsliding_2.bbl"),
          appendix = wc_text(between("\\appendix", "\\end{document}")))
  wc
}

local({
  # The .rnw defines \wcmain, \wcrefs, \wcabstract and \wcappendix as "--";
  # this hook replaces those definitions with the counts.
  macro <- function(name, value) sprintf("\\newcommand{\\%s}{%s}", name, value)
  old_doc <- knitr::knit_hooks$get("document")
  knitr::knit_hooks$set(document = function(x) {
    if (is.function(old_doc)) x <- old_doc(x)
    doc <- paste(x, collapse = "\n")
    if (!grepl(macro("wcmain", "--"), doc, fixed = TRUE)) return(x)
    wc <- word_count(doc)
    f <- function(n) if (is.na(n)) "n/a" else format(n, big.mark = ",")
    vals <- c(wcmain = f(wc[["main"]]), wcrefs = f(wc[["main"]] + wc[["references"]]),
              wcabstract = f(wc[["abstract"]]), wcappendix = f(wc[["appendix"]]))
    for (k in names(vals)) doc <- sub(macro(k, "--"), macro(k, vals[[k]]), doc, fixed = TRUE)
    writeLines(c(paste0("Word count (", format(Sys.time(), "%Y-%m-%d %H:%M"), ")"),
                 paste(names(wc), wc, sep = ": "),
                 paste("main + references:", wc[["main"]] + wc[["references"]])), "build/word_count.txt")
    message("Word count: main ", vals[["wcmain"]], "; with references ", vals[["wcrefs"]],
            "; abstract ", vals[["wcabstract"]], "; appendix ", vals[["wcappendix"]])
    doc
  })
})
## ----
