cat("\014")
rm(list = ls())


## ---- loadings

project_dir <- "/Users/hectorbahamonde/research/democratic_backsliding/2025"
setwd(project_dir)

required_packages <- c(
  "dplyr", "ggplot2", "modelsummary",
  "knitr", "tibble", "MASS", "tinytable"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop(
    "Missing required packages: ",
    paste(missing_packages, collapse = ", "),
    ". Install them before running this script."
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})

# Deterministic modelsummary backend and plain LaTeX numerals (no \num{}).
options(
  modelsummary_factory_latex = "tinytable",
  modelsummary_format_numeric_latex = "plain"
)

load(file.path(project_dir, "dat_t.RData"))
if (!exists("dat.t") || !is.data.frame(dat.t)) {
  stop("dat_t.RData must contain a data frame named dat.t")
}

# Normalize literal missing-value strings.
dat.t <- dat.t %>%
  mutate(across(where(is.character), ~ na_if(.x, "<NA>")))

# Validated 0--10 recoder which preserves text-labelled endpoints.
recode_0_10 <- function(x, variable, zero_labels = character(),
                        ten_labels = character()) {
  z <- trimws(as.character(x))
  z[z %in% c("I don't know", "I dont know", "", "NA", "<NA>", "12")] <-
    NA_character_
  z[z %in% zero_labels] <- "0"
  z[z %in% ten_labels] <- "10"

  unexpected <- setdiff(unique(stats::na.omit(z)), as.character(0:10))
  if (length(unexpected)) {
    stop(
      "Unexpected values in ", variable, ": ",
      paste(unexpected, collapse = ", ")
    )
  }

  out <- suppressWarnings(as.numeric(z))
  if (any(!is.na(out) & (out < 0 | out > 10 | out != floor(out)))) {
    stop(variable, " contains values outside the integer 0--10 scale")
  }
  out
}

# Democratic satisfaction.
dat.t$Q8_1 <- recode_0_10(dat.t$Q8_1, "Q8_1")

# Institutional-trust items. The raw export stores 0 and 10 as labelled text.
q9_cols <- paste0("Q9_", 1:7)
dat.t[q9_cols] <- lapply(
  q9_cols,
  function(v) {
    recode_0_10(
      dat.t[[v]],
      variable = v,
      zero_labels = "I don't trust at all 0",
      ten_labels = "I have full confidence in 10"
    )
  }
)

# Party-closeness items. Again, explicitly retain the labelled endpoints.
q27_old <- paste0("Q27_", 1:9)
q27_new <- c(
  "q27_sdp", "q27_ps", "q27_kok", "q27_kesk", "q27_vihr",
  "q27_vas", "q27_rkp", "q27_kd", "q27_liike"
)
dat.t[q27_old] <- lapply(
  q27_old,
  function(v) {
    recode_0_10(
      dat.t[[v]],
      variable = v,
      zero_labels = "Not at all close to 0",
      ten_labels = "Very close to 10"
    )
  }
)
names(dat.t)[match(q27_old, names(dat.t))] <- q27_new

# Orpo cabinet parties and parliamentary-seat weights.
gov_cols <- c("q27_kok", "q27_ps", "q27_rkp", "q27_kd")
w_named <- c(kok = 48, ps = 46, rkp = 9, kd = 5)

renorm_wmean <- function(x, w) {
  observed <- !is.na(x)
  if (!any(observed)) return(NA_real_)
  sum(x[observed] * w[observed]) / sum(w[observed])
}

# Seat-weighted closeness and distance, renormalized over rated parties.
dat.t <- dat.t %>%
  rowwise() %>%
  mutate(
    gov_closeness_w = {
      x <- c_across(all_of(gov_cols))
      w <- w_named[sub("^q27_", "", gov_cols)]
      renorm_wmean(x, w)
    },
    gov_distance_w = 10 - gov_closeness_w
  ) %>%
  ungroup()

# Equal-weight and closest-governing-party alternatives.
Xg <- as.matrix(dat.t[, gov_cols, drop = FALSE])
answered <- rowSums(!is.na(Xg))
closeness_u <- rowSums(Xg, na.rm = TRUE) / pmax(answered, 1L)
closeness_u[answered == 0] <- NA_real_
dat.t$gov_closeness_u <- closeness_u
dat.t$gov_distance_u <- 10 - dat.t$gov_closeness_u

max_close <- do.call(
  pmax,
  c(dplyr::select(dat.t, all_of(gov_cols)), list(na.rm = TRUE))
)
all_missing <- answered == 0
dat.t$gov_distance_min <- ifelse(all_missing, NA_real_, 10 - max_close)

dat.t <- dat.t %>%
  mutate(
    gov_distance_w_01 = gov_distance_w / 10,
    gov_distance_u_01 = gov_distance_u / 10,
    gov_distance_min_01 = gov_distance_min / 10
  )

# Outcomes.
outcome_levels <- c(
  "Totally disagree", "Somewhat disagree",
  "Neither agree nor disagree", "Somewhat agree", "Totally agree"
)

dat.t <- dat.t %>%
  mutate(
    q13_6_chr = na_if(as.character(Q13_6), "I don't know"),
    techno_ord = factor(q13_6_chr, levels = outcome_levels, ordered = TRUE),
    techno5 = as.numeric(techno_ord)
  )

# Demographic controls.
education_levels <- c(
  "Less than primary school (grades 1-9)",
  "Primary school (grades 1-9)",
  "Professional qualification",
  "Matriculation examination",
  "Upper secondary school or polytechnic degree",
  "University degree"
)
age_levels <- c("18-24", "25-34", "35-44", "45-54", "55+")

gender_chr <- as.character(dat.t$Q4)
gender_chr[gender_chr == "Other/do not want to say"] <- NA_character_
unexpected_gender <- setdiff(unique(stats::na.omit(gender_chr)), c("Female", "Male"))
if (length(unexpected_gender)) {
  stop("Unexpected Q4 values: ", paste(unexpected_gender, collapse = ", "))
}

dat.t <- dat.t %>%
  mutate(
    educ_chr = na_if(as.character(Q6), "Other/Don't know"),
    educ_ord = factor(educ_chr, levels = education_levels, ordered = TRUE),
    age_ord = factor(as.character(Q3), levels = age_levels, ordered = TRUE),
    gender = factor(gender_chr, levels = c("Female", "Male")),
    region = factor(as.character(Q5))
  )

# Base-R HC1 covariance estimator used throughout the OLS analysis.
vcov_hc1 <- function(model) {
  if (!inherits(model, "lm")) stop("vcov_hc1 requires an lm object")

  X <- stats::model.matrix(model)
  # model$residuals is always restricted to the estimation sample; using
  # residuals(model) can reinsert omitted rows under na.exclude.
  residual <- model$residuals
  n <- nrow(X)
  k <- model$rank
  if (k != ncol(X)) stop("HC1 helper does not support rank-deficient models")

  bread <- solve(crossprod(X))
  meat <- crossprod(X * as.numeric(residual))
  out <- (n / (n - k)) * bread %*% meat %*% bread
  dimnames(out) <- list(colnames(X), colnames(X))
  out
}

# Helper for deterministic LaTeX modelsummary output.
write_modelsummary_tabular <- function(models, path, vcov = NULL,
                                       coef_map = NULL, add_rows = NULL,
                                       gof_map = c("nobs", "r.squared",
                                                   "adj.r.squared", "rmse")) {
  tab <- modelsummary::modelsummary(
    models,
    output = "latex_tabular",
    fmt = 3,
    stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
    estimate = "{estimate}{stars}",
    statistic = "({std.error})",
    vcov = vcov,
    coef_map = coef_map,
    add_rows = add_rows,
    gof_map = gof_map,
    escape = TRUE
  )
  tex <- enc2utf8(as.character(tab))
  writeLines(tex, con = path, useBytes = TRUE)
  invisible(tex)
}

write_full_table <- function(tabular_tex, path, caption, label) {
  writeLines(
    c(
      "\\begin{table}[!htbp]",
      "\\centering",
      paste0("\\caption{", caption, "}"),
      paste0("\\label{", label, "}"),
      tabular_tex,
      "\\end{table}"
    ),
    con = path,
    useBytes = TRUE
  )
}

write_kable_tabular <- function(x, path, align = NULL) {
  tab <- knitr::kable(
    x,
    format = "latex",
    booktabs = TRUE,
    escape = TRUE,
    row.names = FALSE,
    align = align,
    linesep = ""
  )
  writeLines(enc2utf8(as.character(tab)), con = path, useBytes = TRUE)
  invisible(tab)
}

dir.create("build", showWarnings = FALSE, recursive = TRUE)

# Baseline adjusted OLS models.
m_w <- lm(
  techno5 ~ gov_distance_w_01 + Q8_1 + Q9_4 +
    educ_ord + age_ord + gender + region,
  data = dat.t
)
m_u <- lm(
  techno5 ~ gov_distance_u_01 + Q8_1 + Q9_4 +
    educ_ord + age_ord + gender + region,
  data = dat.t
)
m_min <- lm(
  techno5 ~ gov_distance_min_01 + Q8_1 + Q9_4 +
    educ_ord + age_ord + gender + region,
  data = dat.t
)

# Nested seat-weighted specifications expose adjustment dependence.
m_nested_bivariate <- lm(techno5 ~ gov_distance_w_01, data = dat.t)
m_nested_demographics <- lm(
  techno5 ~ gov_distance_w_01 + educ_ord + age_ord + gender + region,
  data = dat.t
)
m_nested_attitudes <- lm(
  techno5 ~ gov_distance_w_01 + Q8_1 + Q9_4,
  data = dat.t
)
m_nested_full <- m_w

# Marginal-standardized prediction curve with HC1 confidence intervals.
avg_pred_curve <- function(model, var, grid = seq(0, 1, length.out = 101),
                           covariance = vcov_hc1(model)) {
  mf <- stats::model.frame(model)
  TT <- stats::delete.response(stats::terms(model))
  beta <- stats::coef(model)

  dplyr::bind_rows(lapply(grid, function(g) {
    nd <- mf
    nd[[var]] <- g
    # Recompute transformed terms from the changed raw predictor; retaining
    # cached I(x^2) columns in a model frame would hold the square fixed.
    nd <- nd[, !grepl("^I\\(", names(nd)), drop = FALSE]
    X <- stats::model.matrix(TT, data = nd)
    a <- colMeans(X)[names(beta)]
    estimate <- sum(a * beta)
    se <- sqrt(drop(t(a) %*% covariance %*% a))
    tibble::tibble(
      x = g,
      estimate = estimate,
      conf.low = estimate - 1.96 * se,
      conf.high = estimate + 1.96 * se
    )
  }))
}

ap_w <- avg_pred_curve(m_w, "gov_distance_w_01") %>%
  mutate(spec = "Seat-weighted")
ap_u <- avg_pred_curve(m_u, "gov_distance_u_01") %>%
  mutate(spec = "Unweighted")
ap_min <- avg_pred_curve(m_min, "gov_distance_min_01") %>%
  mutate(spec = "Closest-party")

ap_all <- bind_rows(ap_w, ap_u, ap_min) %>%
  mutate(spec = factor(
    spec,
    levels = c("Seat-weighted", "Unweighted", "Closest-party")
  ))

# A transparent zoom retains every prediction and confidence limit. Rugs mark
# the observed estimation samples rather than suggesting uniform support.
stopifnot(all(ap_all$conf.low >= 2), all(ap_all$conf.high <= 4))
distance_rugs <- bind_rows(
  tibble::tibble(x = model.frame(m_w)$gov_distance_w_01, spec = "Seat-weighted"),
  tibble::tibble(x = model.frame(m_u)$gov_distance_u_01, spec = "Unweighted"),
  tibble::tibble(x = model.frame(m_min)$gov_distance_min_01, spec = "Closest-party")
) %>%
  mutate(spec = factor(spec, levels = levels(ap_all$spec)))

pred_plot_3panel <- ggplot(ap_all, aes(x, estimate)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.20) +
  geom_line(linewidth = 1) +
  geom_rug(data = distance_rugs, aes(x = x), inherit.aes = FALSE,
           sides = "b", alpha = 0.10, length = grid::unit(0.025, "npc")) +
  facet_grid(. ~ spec) +
  labs(
    x = "Government distance (0 = very close, 1 = far)",
    y = "Predicted support for expert delegation (1-5)",
    title = NULL,
    subtitle = "Adjusted predictions and 95% confidence intervals; displayed y-axis: 2-4"
  ) +
  coord_cartesian(ylim = c(2, 4)) +
  scale_y_continuous(breaks = seq(2, 4, by = 0.5)) +
  theme_minimal(base_size = 12) +
  theme(
    panel.spacing = grid::unit(1, "lines"),
    strip.text = element_text(face = "bold")
  )

# Fieldwork dates used by the manuscript.
dates_fieldwork <- as.Date(dat.t$EndDate)
fieldwork_months <- unique(format(sort(dates_fieldwork), "%B"))
fieldwork_years <- unique(format(dates_fieldwork, "%Y"))
fieldwork_months_txt <- paste(fieldwork_months, collapse = " and ")
fieldwork_year_txt <- paste(fieldwork_years, collapse = " and ")
## ----


################
#### reg_table
################

## ---- reg_table

mods <- list(
  `Tech: Seat-wt` = m_w,
  `Tech: Unwt` = m_u,
  `Tech: Closest` = m_min
)

coef_map <- c(
  "gov_distance_w_01" = "Government distance (seat-weighted)",
  "gov_distance_u_01" = "Government distance (unweighted)",
  "gov_distance_min_01" = "Government distance (closest-party)",
  "Q8_1" = "Democratic satisfaction",
  "Q9_4" = "Trust in politicians",
  "(Intercept)" = "Constant"
)

fe_rows <- data.frame(
  term = c(
    "Education controls", "Age-group controls",
    "Gender control", "Region FE"
  ),
  `Tech: Seat-wt` = rep("Yes", 4),
  `Tech: Unwt` = rep("Yes", 4),
  `Tech: Closest` = rep("Yes", 4),
  check.names = FALSE
)

vc_main <- lapply(mods, vcov_hc1)
tex_main <- write_modelsummary_tabular(
  models = mods,
  path = "build/table_models_tabular.tex",
  vcov = vc_main,
  coef_map = coef_map,
  add_rows = fe_rows
)
write_full_table(
  tex_main,
  "build/table_models_full.tex",
  "OLS estimates: Technocracy and government distance",
  "tab:ols-models-generated"
)

# Four nested seat-weighted models.
nested_models <- list(
  `Bivariate` = m_nested_bivariate,
  `Demographics` = m_nested_demographics,
  `Political attitudes` = m_nested_attitudes,
  `Full` = m_nested_full
)
nested_coef_map <- c(
  "gov_distance_w_01" = "Government distance (seat-weighted)",
  "Q8_1" = "Democratic satisfaction",
  "Q9_4" = "Trust in politicians",
  "(Intercept)" = "Constant"
)
nested_rows <- data.frame(
  term = c(
    "Education controls", "Age-group controls",
    "Gender control", "Region FE"
  ),
  `Bivariate` = c("No", "No", "No", "No"),
  `Demographics` = rep("Yes", 4),
  `Political attitudes` = rep("No", 4),
  `Full` = rep("Yes", 4),
  check.names = FALSE
)
write_modelsummary_tabular(
  models = nested_models,
  path = "build/table_nested_models_tabular.tex",
  vcov = lapply(nested_models, vcov_hc1),
  coef_map = nested_coef_map,
  add_rows = nested_rows
)
## ----


################
#### reg table ologit
################

## ---- reg_table_ologit

t_w <- MASS::polr(
  techno_ord ~ gov_distance_w_01 + Q8_1 + Q9_4 +
    educ_ord + age_ord + gender + region,
  data = dat.t, Hess = TRUE, method = "logistic"
)
t_u <- MASS::polr(
  techno_ord ~ gov_distance_u_01 + Q8_1 + Q9_4 +
    educ_ord + age_ord + gender + region,
  data = dat.t, Hess = TRUE, method = "logistic"
)
t_min <- MASS::polr(
  techno_ord ~ gov_distance_min_01 + Q8_1 + Q9_4 +
    educ_ord + age_ord + gender + region,
  data = dat.t, Hess = TRUE, method = "logistic"
)

mods_ologit <- list(
  `Tech (OL): Seat-wt` = t_w,
  `Tech (OL): Unwt` = t_u,
  `Tech (OL): Closest` = t_min
)

coef_map_ologit <- c(
  "gov_distance_w_01" = "Government distance (seat-weighted)",
  "gov_distance_u_01" = "Government distance (unweighted)",
  "gov_distance_min_01" = "Government distance (closest-party)",
  "Q8_1" = "Democratic satisfaction",
  "Q9_4" = "Trust in politicians"
)

fe_rows_ologit <- data.frame(
  term = c(
    "Education controls", "Age-group controls",
    "Gender control", "Region FE"
  ),
  `Tech (OL): Seat-wt` = rep("Yes", 4),
  `Tech (OL): Unwt` = rep("Yes", 4),
  `Tech (OL): Closest` = rep("Yes", 4),
  check.names = FALSE
)

tex_ologit <- write_modelsummary_tabular(
  models = mods_ologit,
  path = "build/table_models_ologit_tabular.tex",
  vcov = lapply(mods_ologit, stats::vcov),
  coef_map = coef_map_ologit,
  add_rows = fe_rows_ologit,
  gof_map = c("nobs", "aic", "bic")
)
write_full_table(
  tex_ologit,
  "build/table_models_ologit_full.tex",
  "Ordered-logit estimates: Technocracy and government distance",
  "tab:ologit-models-generated"
)
## ----


################
#### Align var
################

## ---- align

# Government minus Bank of Finland trust. Zero is theoretical indifference.
dat.t <- dat.t %>%
  mutate(
    Align_raw = Q9_3 - Q9_7,
    Align_01 = 0.5 + Align_raw / 20,
    Align_01_c = Align_raw / 20,
    Trust_sum = Q9_3 + Q9_7,
    Trust_sum_c = Trust_sum - mean(Trust_sum, na.rm = TRUE)
  )

t_w_i <- lm(
  techno5 ~ gov_distance_w_01 * Align_01_c + Trust_sum_c +
    Q8_1 + Q9_4 + educ_ord + age_ord + gender + region,
  data = dat.t
)
t_u_i <- lm(
  techno5 ~ gov_distance_u_01 * Align_01_c + Trust_sum_c +
    Q8_1 + Q9_4 + educ_ord + age_ord + gender + region,
  data = dat.t
)
t_min_i <- lm(
  techno5 ~ gov_distance_min_01 * Align_01_c + Trust_sum_c +
    Q8_1 + Q9_4 + educ_ord + age_ord + gender + region,
  data = dat.t
)

# Marginal-standardized interaction predictions with HC1 intervals.
avg_pred_interaction <- function(model, distance_var,
                                 moderator_values = c(-0.30, -0.10, 0),
                                 grid = seq(0, 1, length.out = 101),
                                 covariance = vcov_hc1(model)) {
  mf <- stats::model.frame(model)
  TT <- stats::delete.response(stats::terms(model))
  beta <- stats::coef(model)

  dplyr::bind_rows(lapply(moderator_values, function(z) {
    dplyr::bind_rows(lapply(grid, function(g) {
      nd <- mf
      nd[[distance_var]] <- g
      nd$Align_01_c <- z
      X <- stats::model.matrix(TT, data = nd)
      a <- colMeans(X)[names(beta)]
      estimate <- sum(a * beta)
      se <- sqrt(drop(t(a) %*% covariance %*% a))
      tibble::tibble(
        x = g,
        moderator = z,
        predicted = estimate,
        conf.low = estimate - 1.96 * se,
        conf.high = estimate + 1.96 * se
      )
    }))
  }))
}

pred_dat <- avg_pred_interaction(t_w_i, "gov_distance_w_01") %>%
  mutate(
    group = factor(
      moderator,
      levels = c(-0.30, -0.10, 0),
      labels = c("Bank +6", "Bank +2", "Equal trust")
    )
  )

interaction_colors <- c(
  "Bank +6" = "#0072B2",
  "Bank +2" = "#009E73",
  "Equal trust" = "#D55E00"
)

pint <- ggplot(
  pred_dat,
  aes(x = x, y = predicted, color = group, fill = group)
) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high),
    alpha = 0.14,
    color = NA
  ) +
  geom_line(linewidth = 1) +
  labs(
    x = "Government distance (0 = close, 1 = far)",
    y = "Predicted technocracy",
    color = "Government-Bank trust gap",
    fill = "Government-Bank trust gap"
  ) +
  scale_color_manual(values = interaction_colors) +
  scale_fill_manual(values = interaction_colors) +
  coord_cartesian(ylim = c(1, 5)) +
  theme_light() +
  theme(legend.position = "bottom", legend.direction = "horizontal") +
  guides(
    color = guide_legend(nrow = 1, byrow = TRUE),
    fill = guide_legend(nrow = 1, byrow = TRUE)
  )

models_interact <- list(
  `Tech (OLS): Seat-wt` = t_w_i,
  `Tech (OLS): Unwt` = t_u_i,
  `Tech (OLS): Closest` = t_min_i
)

coef_map_interact <- c(
  "gov_distance_w_01" = "Government distance (seat-weighted)",
  "gov_distance_u_01" = "Government distance (unweighted)",
  "gov_distance_min_01" = "Government distance (closest-party)",
  "Align_01_c" = "Government-Bank trust gap",
  "gov_distance_w_01:Align_01_c" = "Distance x trust gap (seat-weighted)",
  "gov_distance_u_01:Align_01_c" = "Distance x trust gap (unweighted)",
  "gov_distance_min_01:Align_01_c" = "Distance x trust gap (closest-party)",
  "Trust_sum_c" = "Overall government/Bank trust (centered)",
  "Q8_1" = "Democratic satisfaction",
  "Q9_4" = "Trust in politicians",
  "(Intercept)" = "Constant"
)

interaction_rows <- data.frame(
  term = c(
    "Education controls", "Age-group controls",
    "Gender control", "Region FE"
  ),
  `Tech (OLS): Seat-wt` = rep("Yes", 4),
  `Tech (OLS): Unwt` = rep("Yes", 4),
  `Tech (OLS): Closest` = rep("Yes", 4),
  check.names = FALSE
)

write_modelsummary_tabular(
  models = models_interact,
  path = "build/table_models_interact_tabular.tex",
  vcov = lapply(models_interact, vcov_hc1),
  coef_map = coef_map_interact,
  add_rows = interaction_rows
)
## ----


################
#### Direct vote status
################

## ---- vote_status

government_vote_parties <- c(
  "National Coalition Party (NCP)",
  "True Finns (PS)",
  "Swedish People's Party of Finland (RKP)",
  "Christian Democrats of Finland (KD)"
)
opposition_vote_parties <- c(
  "Social Democratic Party of Finland (SDP)",
  "Centre Party of Finland (KESK)",
  "Green Alliance (VIHR)",
  "Left Alliance (VAS)",
  "Movement Now"
)

dat.t <- dat.t %>%
  mutate(
    opposition_voter = case_when(
      Q15 %in% opposition_vote_parties ~ 1,
      Q15 %in% government_vote_parties ~ 0,
      TRUE ~ NA_real_
    ),
    vote_group = factor(
      opposition_voter,
      levels = c(0, 1),
      labels = c("Government-party voter", "Opposition-party voter")
    )
  )

vote_main <- lm(
  techno5 ~ opposition_voter + Q8_1 + Q9_4 +
    educ_ord + age_ord + gender + region,
  data = dat.t
)
vote_interaction <- lm(
  techno5 ~ opposition_voter * Align_01_c + Trust_sum_c +
    Q8_1 + Q9_4 + educ_ord + age_ord + gender + region,
  data = dat.t
)

models_vote <- list(
  `Adjusted main` = vote_main,
  `Trust-gap interaction` = vote_interaction
)

vote_coef_map <- c(
  "opposition_voter" = "Opposition-party voter",
  "Align_01_c" = "Government-Bank trust gap",
  "opposition_voter:Align_01_c" = "Opposition voter x trust gap",
  "Trust_sum_c" = "Overall government/Bank trust (centered)",
  "Q8_1" = "Democratic satisfaction",
  "Q9_4" = "Trust in politicians",
  "(Intercept)" = "Constant"
)

vote_rows <- data.frame(
  term = c(
    "Education controls", "Age-group controls",
    "Gender control", "Region FE"
  ),
  `Adjusted main` = rep("Yes", 4),
  `Trust-gap interaction` = rep("Yes", 4),
  check.names = FALSE
)

write_modelsummary_tabular(
  models = models_vote,
  path = "build/table_models_vote_status_tabular.tex",
  vcov = lapply(models_vote, vcov_hc1),
  coef_map = vote_coef_map,
  add_rows = vote_rows
)

vote_group_descriptives <- dat.t %>%
  filter(!is.na(vote_group)) %>%
  group_by(vote_group) %>%
  summarise(
    Respondents = n(),
    `Technocracy N` = sum(!is.na(techno5)),
    `Technocracy mean` = mean(techno5, na.rm = TRUE),
    `Technocracy SD` = sd(techno5, na.rm = TRUE),
    `Seat-weighted distance mean` = mean(gov_distance_w_01, na.rm = TRUE),
    `Trust gap mean` = mean(Align_01_c, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    across(
      c(
        `Technocracy mean`, `Technocracy SD`,
        `Seat-weighted distance mean`, `Trust gap mean`
      ),
      ~ formatC(.x, format = "f", digits = 3)
    )
  ) %>%
  rename(`Vote group` = vote_group)

write_kable_tabular(
  vote_group_descriptives,
  "build/table_vote_group_descriptives.tex",
  align = c("l", "r", "r", "r", "r", "r", "r")
)
## ----


################
#### Descriptive tables and correlations
################

## ---- descriptives

continuous_specs <- tibble::tribble(
  ~variable, ~label, ~coding,
  "techno5", "Support for technocratic delegation", "1--5",
  "gov_distance_w_01", "Government distance (seat-weighted)", "0--1",
  "gov_distance_u_01", "Government distance (unweighted)", "0--1",
  "gov_distance_min_01", "Government distance (closest-party)", "0--1",
  "Q9_3", "Trust in Government of Finland", "0--10",
  "Q9_7", "Trust in Bank of Finland", "0--10",
  "Align_01_c", "Government-Bank trust gap", "(government - Bank trust) / 20",
  "Trust_sum_c", "Overall government/Bank trust", "sum; mean-centered",
  "Q8_1", "Satisfaction with democracy", "0--10",
  "Q9_4", "Trust in Finnish politicians", "0--10"
)

desc_cont <- bind_rows(lapply(seq_len(nrow(continuous_specs)), function(i) {
  x <- dat.t[[continuous_specs$variable[[i]]]]
  if (!any(!is.na(x))) stop("All observations are missing for ", continuous_specs$variable[[i]])
  tibble::tibble(
    Variable = continuous_specs$label[[i]],
    Coding = continuous_specs$coding[[i]],
    N = sum(!is.na(x)),
    Missing = sum(is.na(x)),
    Mean = mean(x, na.rm = TRUE),
    SD = sd(x, na.rm = TRUE),
    Min = min(x, na.rm = TRUE),
    Max = max(x, na.rm = TRUE)
  )
})) %>%
  mutate(
    across(
      c(Mean, SD, Min, Max),
      ~ formatC(ifelse(abs(.x) < 0.0005, 0, .x), format = "f", digits = 3)
    )
  )

write_kable_tabular(
  desc_cont,
  "build/table_descriptives_continuous.tex",
  align = c("l", "l", "r", "r", "r", "r", "r", "r")
)

make_cat_panel <- function(x, label) {
  lev <- levels(x)
  counts <- vapply(lev, function(z) sum(x == z, na.rm = TRUE), integer(1))
  tibble::tibble(
    Variable = c(label, rep("", length(lev) - 1L)),
    Category = lev,
    N = counts,
    Percent = formatC(100 * counts / sum(counts), format = "f", digits = 1),
    Missing = c(as.character(sum(is.na(x))), rep("", length(lev) - 1L))
  )
}

desc_cat <- bind_rows(
  make_cat_panel(dat.t$techno_ord, "Technocracy response"),
  make_cat_panel(dat.t$educ_ord, "Education"),
  make_cat_panel(dat.t$age_ord, "Age"),
  make_cat_panel(dat.t$gender, "Gender"),
  make_cat_panel(dat.t$region, "Region"),
  make_cat_panel(dat.t$vote_group, "Reported 2023 vote group")
)

write_kable_tabular(
  desc_cat,
  "build/table_descriptives_categorical.tex",
  align = c("l", "l", "r", "r", "r")
)

cor_specs <- c(
  techno5 = "(1) Technocracy",
  gov_distance_w_01 = "(2) Seat-weighted distance",
  gov_distance_u_01 = "(3) Unweighted distance",
  gov_distance_min_01 = "(4) Closest-party distance",
  Align_01_c = "(5) Government-Bank trust gap",
  Trust_sum_c = "(6) Overall government/Bank trust",
  Q8_1 = "(7) Democratic satisfaction",
  Q9_4 = "(8) Trust in politicians",
  opposition_voter = "(9) Opposition-party voter"
)

core_cor <- stats::cor(
  dat.t[, names(cor_specs), drop = FALSE],
  use = "pairwise.complete.obs",
  method = "pearson"
)
core_cor_print <- data.frame(
  Variable = unname(cor_specs),
  apply(core_cor, 2, formatC, format = "f", digits = 3),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
names(core_cor_print)[-1] <- paste0("(", seq_along(cor_specs), ")")

write_kable_tabular(
  core_cor_print,
  "build/table_core_correlations.tex",
  align = c("l", rep("r", length(cor_specs)))
)
## ----


################
#### ABSTRACT
################

################
#### Bounded exploratory specification audit
################

## ---- audit

# This audit was added after seeing the corrected baseline results. It is
# exploratory, not a preregistered search or a rule for choosing the baseline.
# Keep all fitted specifications below, including null and contrary estimates.
# Audit OLS tests use HC1 covariance, normal-reference two-sided p-values and
# 95% confidence intervals consistently. Holm adjustments apply to explicitly
# named families, not to a selectively retained subset of results.

q26_cols <- paste0("Q26_", 1:9)
dat.t[q26_cols] <- lapply(q26_cols, function(v) {
  recode_0_10(dat.t[[v]], v,
              zero_labels = "I do not like at all 0",
              ten_labels = "I like very much 10")
})
q26_government <- c("Q26_3", "Q26_2", "Q26_7", "Q26_8")
liking_matrix <- as.matrix(dat.t[q26_government])
liking_answered <- rowSums(!is.na(liking_matrix))
liking_seat_closeness <- apply(liking_matrix, 1, renorm_wmean,
                              w = unname(w_named))
liking_equal_closeness <- rowSums(liking_matrix, na.rm = TRUE) /
  pmax(liking_answered, 1L)
liking_equal_closeness[liking_answered == 0] <- NA_real_
liking_max <- apply(liking_matrix, 1, function(x) {
  if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
})
dat.t$like_distance_w_01 <- 1 - liking_seat_closeness / 10
dat.t$like_distance_u_01 <- 1 - liking_equal_closeness / 10
dat.t$like_distance_min_01 <- 1 - liking_max / 10

opinion_distances <- c(
  `Seat-weighted` = "gov_distance_w_01",
  `Unweighted` = "gov_distance_u_01",
  `Closest-party` = "gov_distance_min_01"
)
liking_distances <- c(
  `Seat-weighted` = "like_distance_w_01",
  `Unweighted` = "like_distance_u_01",
  `Closest-party` = "like_distance_min_01"
)
demo_terms <- c("educ_ord", "age_ord", "gender", "region")
attitude_terms <- c("Q8_1", "Q9_4")
audit_adjustments <- list(
  Bivariate = character(),
  Demographics = demo_terms,
  Attitudes = attitude_terms,
  Full = c(attitude_terms, demo_terms)
)
audit_formula <- function(outcome, predictors) {
  stats::reformulate(predictors, response = outcome)
}
audit_term <- function(model, term) {
  beta <- stats::coef(model)[[term]]
  se <- sqrt(vcov_hc1(model)[term, term])
  tibble::tibble(
    estimate = beta, SE = se,
    low = beta - 1.96 * se, high = beta + 1.96 * se,
    p = 2 * stats::pnorm(-abs(beta / se)), N = stats::nobs(model)
  )
}
format_audit_p <- function(x) {
  ifelse(is.na(x), "", ifelse(x < 0.001, "<0.001",
                             formatC(x, format = "f", digits = 3)))
}
audit_wald <- function(model, terms) {
  beta <- stats::coef(model)[terms]
  V <- vcov_hc1(model)[terms, terms, drop = FALSE]
  W <- drop(t(beta) %*% solve(V, beta))
  tibble::tibble(
    estimate = NA_real_, SE = NA_real_, low = NA_real_, high = NA_real_,
    p = stats::pchisq(W, df = length(terms), lower.tail = FALSE),
    N = stats::nobs(model), Wald = W, df = length(terms)
  )
}

audit_models <- list()
audit_distance_rows <- list()
audit_distance_data <- list()
measurement_families <- list(`Q27 opinions` = opinion_distances,
                             `Q26 liking` = liking_distances)
for (measurement in names(measurement_families)) {
  distances <- measurement_families[[measurement]]
  # All 12 specifications in a measurement family use the identical cases.
  audit_vars <- c("techno5", unname(distances), attitude_terms, demo_terms)
  common <- dat.t[stats::complete.cases(dat.t[audit_vars]), , drop = FALSE]
  audit_distance_data[[measurement]] <- common
  for (aggregation in names(distances)) {
    distance <- distances[[aggregation]]
    for (adjustment in names(audit_adjustments)) {
      id <- paste(measurement, aggregation, adjustment, sep = " | ")
      model <- lm(audit_formula("techno5", c(distance,
                          audit_adjustments[[adjustment]])), data = common)
      audit_models[[id]] <- model
      audit_distance_rows[[id]] <- audit_term(model, distance) %>%
        mutate(Measurement = measurement, Aggregation = aggregation,
               Adjustment = adjustment, .before = 1)
    }
  }
}
audit_distance <- bind_rows(audit_distance_rows) %>%
  mutate(p_Holm24 = stats::p.adjust(p, method = "holm"))
stopifnot(nrow(audit_distance) == 24L)
audit_distance_print <- audit_distance %>%
  transmute(Measurement, Aggregation, Adjustment, b = estimate, SE,
            `95% CI` = sprintf("[%.3f, %.3f]", low, high),
            p, `Holm p (24)` = p_Holm24, N = as.integer(N)) %>%
  mutate(across(c(b, SE), ~ formatC(.x, format = "f", digits = 3)),
         across(c(p, `Holm p (24)`), format_audit_p))
write_kable_tabular(audit_distance_print,
                   "build/table_audit_distance.tex")

# Cabinet and Bank are entered separately. Centering changes lower-order
# reference points, but cannot create or remove an interaction coefficient.
dat.t <- dat.t %>% mutate(
  cabinet_trust_c = (Q9_3 - mean(Q9_3, na.rm = TRUE)) / 10,
  bank_trust_c = (Q9_7 - mean(Q9_7, na.rm = TRUE)) / 10,
  bank_politician_gap = (Q9_7 - Q9_4) / 20,
  bank_politician_mean = (Q9_7 + Q9_4) / 20
)
trust_vars <- c("techno5", unname(opinion_distances),
                "Q9_3", "Q9_7", attitude_terms, demo_terms)
audit_trust_data <- dat.t[stats::complete.cases(dat.t[trust_vars]), , drop = FALSE]
audit_trust_rows <- list()
add_audit_test <- function(id, model, label, terms, joint = FALSE,
                           aggregation = "Seat-weighted") {
  audit_models[[id]] <<- model
  result <- if (joint) audit_wald(model, terms) else audit_term(model, terms)
  audit_trust_rows[[paste(id, label, sep = " | ")]] <<- result %>%
    mutate(Specification = id, Aggregation = aggregation,
           `Term / test` = label, .before = 1)
}
for (aggregation in names(opinion_distances)) {
  d <- opinion_distances[[aggregation]]
  main <- c(d, "cabinet_trust_c", "bank_trust_c", attitude_terms, demo_terms)
  additive <- lm(audit_formula("techno5", main), data = audit_trust_data)
  id <- paste(aggregation, "Separate trust additive", sep = " | ")
  add_audit_test(id, additive, "Cabinet trust", "cabinet_trust_c",
                 aggregation = aggregation)
  add_audit_test(id, additive, "Bank trust", "bank_trust_c",
                 aggregation = aggregation)
  for (institution in c("cabinet", "bank")) {
    interaction <- paste0(d, ":", institution, "_trust_c")
    model <- lm(audit_formula("techno5", c(main, interaction)),
                data = audit_trust_data)
    id <- paste(aggregation, paste("Distance x", institution), sep = " | ")
    add_audit_test(id, model, paste("Distance x", institution), interaction,
                   aggregation = aggregation)
  }
  interactions <- paste0(d, ":", c("cabinet", "bank"), "_trust_c")
  both <- lm(audit_formula("techno5", c(main, interactions)),
             data = audit_trust_data)
  id <- paste(aggregation, "Distance x both institutions", sep = " | ")
  add_audit_test(id, both, "Both interactions (joint Wald)", interactions,
                 joint = TRUE, aggregation = aggregation)

  # Gap and mean together are a reparameterization of the two trust scores;
  # omitting Q9_4 prevents an exactly redundant control in this model.
  bp_main <- c(d, "bank_politician_gap", "bank_politician_mean", "Q8_1",
                demo_terms)
  bp_add <- lm(audit_formula("techno5", bp_main), data = audit_trust_data)
  id <- paste(aggregation, "Bank-politician additive", sep = " | ")
  add_audit_test(id, bp_add, "Bank-politician gap", "bank_politician_gap",
                 aggregation = aggregation)
  bp_term <- paste0(d, ":bank_politician_gap")
  bp_int <- lm(audit_formula("techno5", c(bp_main, bp_term)),
                data = audit_trust_data)
  id <- paste(aggregation, "Bank-politician interaction", sep = " | ")
  add_audit_test(id, bp_int, "Distance x Bank-politician gap", bp_term,
                 aggregation = aggregation)

  # A bounded second-order expansion defined within this post hoc audit.
  # Test curvature jointly rather than scanning cut points or subsets.
  distance_square <- paste0("I(", d, "^2)")
  quadratic <- lm(audit_formula("techno5", c(d, distance_square,
       "Align_01_c", "I(Align_01_c^2)", paste0(d, ":Align_01_c"),
       "Trust_sum_c", attitude_terms, demo_terms)), data = audit_trust_data)
  id <- paste(aggregation, "Quadratic distance/trust", sep = " | ")
  add_audit_test(id, quadratic, "Distance curvature", distance_square,
                 aggregation = aggregation)
  add_audit_test(id, quadratic, "Trust-gap curvature", "I(Align_01_c^2)",
                 aggregation = aggregation)
  add_audit_test(id, quadratic, "Curvature (joint Wald)",
                 c(distance_square, "I(Align_01_c^2)"), joint = TRUE,
                 aggregation = aggregation)
}

vote_audit_vars <- c("opposition_voter", trust_vars)
audit_vote_data <- dat.t[stats::complete.cases(dat.t[vote_audit_vars]), , drop = FALSE]
vote_terms <- c("opposition_voter", "cabinet_trust_c", "bank_trust_c",
                 attitude_terms, demo_terms)
vote_add <- lm(audit_formula("techno5", vote_terms), data = audit_vote_data)
add_audit_test("Vote | Separate trust additive", vote_add,
               "Opposition voter", "opposition_voter", aggregation = "Vote")
for (institution in c("cabinet", "bank")) {
  term <- paste0("opposition_voter:", institution, "_trust_c")
  model <- lm(audit_formula("techno5", c(vote_terms, term)), data = audit_vote_data)
  add_audit_test(paste("Vote | Vote x", institution), model,
                 paste("Vote x", institution), term, aggregation = "Vote")
}
vote_int_terms <- paste0("opposition_voter:", c("cabinet", "bank"), "_trust_c")
vote_both <- lm(audit_formula("techno5", c(vote_terms, vote_int_terms)),
                data = audit_vote_data)
add_audit_test("Vote | Vote x both institutions", vote_both,
               "Both interactions (joint Wald)", vote_int_terms,
               joint = TRUE, aggregation = "Vote")
vote_gap <- lm(techno5 ~ opposition_voter * Align_01_c + Trust_sum_c +
                 Q8_1 + Q9_4 + educ_ord + age_ord + gender + region,
                 data = audit_vote_data)
add_audit_test("Vote | Government-Bank gap", vote_gap,
               "Vote x Government-Bank gap", "opposition_voter:Align_01_c",
               aggregation = "Vote")
vote_bp <- lm(techno5 ~ opposition_voter * bank_politician_gap +
                 bank_politician_mean + Q8_1 + educ_ord + age_ord + gender + region,
                 data = audit_vote_data)
add_audit_test("Vote | Bank-politician gap", vote_bp,
               "Vote x Bank-politician gap", "opposition_voter:bank_politician_gap",
               aggregation = "Vote")
audit_trust <- bind_rows(audit_trust_rows) %>%
  mutate(Family = "Trust/vote (36)",
         p_Holm = stats::p.adjust(p, method = "holm"))
stopifnot(nrow(audit_trust) == 36L)

# A separately disclosed exploratory interaction concerns generic political
# trust itself. These six tests form their own Holm family (2 ratings x 3 rules).
# They address a different question from the Cabinet--Bank alignment hypothesis.
audit_politician_rows <- list()
audit_politician_ordered <- list()
for (measurement in names(measurement_families)) {
  distances <- measurement_families[[measurement]]
  common <- audit_distance_data[[measurement]]
  for (aggregation in names(distances)) {
    d <- distances[[aggregation]]
    interaction <- paste0(d, ":Q9_4")
    terms <- c(d, attitude_terms, demo_terms, interaction)
    model <- lm(audit_formula("techno5", terms), data = common)
    id <- paste(measurement, aggregation, "Distance x politician trust", sep = " | ")
    audit_models[[id]] <- model
    audit_politician_rows[[id]] <- audit_term(model, interaction) %>%
      mutate(Measurement = measurement, Aggregation = aggregation,
              Specification = id, `Term / test` = paste(measurement,
                  "Distance x politician trust"), .before = 1)
    sensitivity <- lm(audit_formula("techno5", c(terms,
                               "cabinet_trust_c", "bank_trust_c")), data = dat.t)
    audit_models[[paste(id, "Plus Cabinet/Bank")]] <- sensitivity
    if (measurement == "Q27 opinions") {
      audit_politician_ordered[[aggregation]] <- MASS::polr(
        audit_formula("techno_ord", terms), data = common,
        Hess = TRUE, method = "logistic")
    }
  }
}
audit_politician_interactions <- bind_rows(audit_politician_rows) %>%
  mutate(p_Holm6 = stats::p.adjust(p, method = "holm"))
audit_trust <- bind_rows(audit_trust,
      audit_politician_interactions %>%
        mutate(Family = "Politician (6)", p_Holm = p_Holm6))
short_audit_tests <- c(
  "Cabinet trust" = "Cabinet trust",
  "Bank trust" = "Bank trust",
  "Distance x cabinet" = "D x Cabinet trust",
  "Distance x bank" = "D x Bank trust",
  "Both interactions (joint Wald)" = "Both trust ints: joint",
  "Bank-politician gap" = "Bank-politician gap",
  "Distance x Bank-politician gap" = "D x Bank-politician",
  "Distance curvature" = "Distance curvature",
  "Trust-gap curvature" = "Trust-gap curvature",
  "Curvature (joint Wald)" = "Curvature: joint",
  "Opposition voter" = "Opposition voter",
  "Vote x cabinet" = "Vote x Cabinet trust",
  "Vote x bank" = "Vote x Bank trust",
  "Vote x Government-Bank gap" = "Vote x Cabinet-Bank",
  "Vote x Bank-politician gap" = "Vote x Bank-politician",
  "Q27 opinions Distance x politician trust" = "Q27 D x pol. trust",
  "Q26 liking Distance x politician trust" = "Q26 D x pol. trust"
)
stopifnot(all(audit_trust$`Term / test` %in% names(short_audit_tests)),
          all(nchar(short_audit_tests) <= 22))
audit_trust_print <- audit_trust %>%
  transmute(Aggregation, `Term / test` = unname(short_audit_tests[`Term / test`]),
            b = estimate, SE,
            p, `Holm p` = p_Holm, N = as.integer(N)) %>%
  mutate(across(c(b, SE), ~ ifelse(is.na(.x), "",
                      formatC(.x, format = "f", digits = 3))),
         across(c(p, `Holm p`), format_audit_p))
write_kable_tabular(audit_trust_print, "build/table_audit_trust.tex")

# Substantive ordered-logit contrasts use the original Q27 full specifications.
# P(Y >= 4) is averaged over each model's observed covariates. We compare the
# 25th and 75th distance percentiles and propagate beta AND threshold uncertainty.
ordered_support_contrast <- function(model, distance, aggregation) {
  mf <- stats::model.frame(model)
  qq <- stats::quantile(mf[[distance]], c(0.25, 0.75), names = FALSE)
  theta <- c(stats::coef(model), model$zeta)
  V <- stats::vcov(model)[names(theta), names(theta), drop = FALSE]
  TT <- stats::delete.response(stats::terms(model))
  support_at <- function(parameters, value) {
    nd <- mf
    nd[[distance]] <- value
    X <- stats::model.matrix(TT, nd)[, names(stats::coef(model)), drop = FALSE]
    eta <- drop(X %*% parameters[names(stats::coef(model))])
    mean(stats::plogis(eta - parameters[names(model$zeta)[3]]))
  }
  contrast <- function(parameters) {
    support_at(parameters, qq[2]) - support_at(parameters, qq[1])
  }
  gradient <- vapply(seq_along(theta), function(j) {
    h <- 1e-5 * (1 + abs(theta[j]))
    plus <- minus <- theta
    plus[j] <- plus[j] + h
    minus[j] <- minus[j] - h
    (contrast(plus) - contrast(minus)) / (2 * h)
  }, numeric(1))
  est <- contrast(theta)
  se <- sqrt(drop(t(gradient) %*% V %*% gradient))
  tibble::tibble(Measurement = "Q27 opinions", Aggregation = aggregation,
      Outcome = "P(support >= 4), percentage points", q25 = qq[1], q75 = qq[2],
      at_q25 = 100 * support_at(theta, qq[1]),
      at_q75 = 100 * support_at(theta, qq[2]),
      contrast = 100 * est, SE = 100 * se,
      low = 100 * (est - 1.96 * se), high = 100 * (est + 1.96 * se),
      p = 2 * stats::pnorm(-abs(est / se)), N = stats::nobs(model))
}
ordered_models <- list(`Seat-weighted` = t_w, Unweighted = t_u,
                       `Closest-party` = t_min)
audit_ordered_contrasts <- bind_rows(lapply(names(ordered_models), function(a) {
  ordered_support_contrast(ordered_models[[a]], opinion_distances[[a]], a)
}))
audit_liking_models <- lapply(names(liking_distances), function(a) {
  audit_models[[paste("Q26 liking", a, "Full", sep = " | ")]]
})
names(audit_liking_models) <- names(liking_distances)
audit_liking_full <- audit_distance %>%
  filter(Measurement == "Q26 liking", Adjustment == "Full")
audit_liking_contrasts <- bind_rows(lapply(names(audit_liking_models), function(a) {
  model <- audit_liking_models[[a]]
  d <- liking_distances[[a]]
  qq <- stats::quantile(model.frame(model)[[d]], c(.25, .75), names = FALSE)
  result <- audit_term(model, d)
  beta <- result$estimate
  se <- result$SE
  multiplier <- qq[2] - qq[1]
  curve <- avg_pred_curve(model, d, grid = qq)
  tibble::tibble(Measurement = "Q26 liking", Aggregation = a,
      Outcome = "Expert-support scale (1-5)", q25 = qq[1], q75 = qq[2],
      at_q25 = curve$estimate[1], at_q75 = curve$estimate[2],
      contrast = beta * multiplier, SE = se * multiplier,
      low = (beta - 1.96 * se) * multiplier,
      high = (beta + 1.96 * se) * multiplier,
      p = result$p, N = result$N)
}))
audit_contrasts <- bind_rows(audit_ordered_contrasts, audit_liking_contrasts)
audit_contrasts_print <- audit_contrasts %>%
  transmute(Measure = ifelse(Measurement == "Q27 opinions", "Q27", "Q26"),
      Aggregation, Units = ifelse(Measurement == "Q27 opinions", "pp", "scale points"),
      `D25 / D75` = sprintf("%.3f / %.3f", q25, q75),
      `Pred25 / Pred75` = sprintf("%.2f / %.2f", at_q25, at_q75),
      Change = formatC(contrast, format = "f", digits = 3),
      `95% CI` = sprintf("[%.3f, %.3f]", low, high), p = format_audit_p(p))
write_kable_tabular(audit_contrasts_print, "build/table_audit_contrasts.tex")

# Follow-up validation of the distance curvature flagged in the already listed
# quadratic audit. The family is fixed at 2 ratings x 3 rules x 2 adjustments.
# It cannot establish a confirmatory claim from a post hoc functional form.
audit_curvature_rows <- list()
audit_curvature_predictions <- list()
audit_curvature_ordered <- list()
for (measurement in names(measurement_families)) {
  distances <- measurement_families[[measurement]]
  common <- audit_distance_data[[measurement]]
  for (aggregation in names(distances)) {
    d <- distances[[aggregation]]
    square <- paste0("I(", d, "^2)")
    for (adjustment in c("Bivariate", "Full")) {
      terms <- c(d, square, audit_adjustments[[adjustment]])
      id <- paste(measurement, aggregation, adjustment, "Distance quadratic",
                   sep = " | ")
      model <- lm(audit_formula("techno5", terms), data = common)
      audit_models[[id]] <- model
      joint <- audit_wald(model, c(d, square))
      audit_curvature_rows[[id]] <- audit_term(model, square) %>%
        mutate(Measurement = measurement, Aggregation = aggregation,
                Adjustment = adjustment, Linear_b = coef(model)[[d]],
                Joint_Wald = joint$Wald, Joint_df = joint$df,
                Joint_p = joint$p, .before = 1)
      if (adjustment == "Full") {
        qq <- unique(stats::quantile(common[[d]], c(.05, .25, .5, .75, .95),
                                      names = FALSE))
        audit_curvature_predictions[[id]] <- avg_pred_curve(model, d, qq) %>%
          mutate(Measurement = measurement, Aggregation = aggregation,
                  .before = 1)
      }
    }
    if (measurement == "Q27 opinions") {
      model <- MASS::polr(audit_formula("techno_ord", c(d, square,
                                         attitude_terms, demo_terms)),
                          data = common, Hess = TRUE, method = "logistic")
      beta <- coef(model)[c(d, square)]
      V <- vcov(model)[c(d, square), c(d, square), drop = FALSE]
      W <- drop(t(beta) %*% solve(V, beta))
      mf <- model.frame(model)
      support_at <- function(g) {
        nd <- mf
        nd[[d]] <- g
        probs <- predict(model, newdata = nd, type = "probs")
        mean(rowSums(probs[, 4:5, drop = FALSE]))
      }
      qq <- quantile(common[[d]], c(.05, .25, .5, .75, .95), names = FALSE)
      audit_curvature_ordered[[aggregation]] <- list(
        model = model, Wald = W, df = 2L,
        p_joint = pchisq(W, df = 2L, lower.tail = FALSE),
        support = data.frame(percentile = c(.05, .25, .5, .75, .95),
                              distance = qq,
                              support_percent = 100 * vapply(qq, support_at, numeric(1)))
      )
    }
  }
}
audit_curvature <- bind_rows(audit_curvature_rows) %>%
  mutate(p_Holm12 = stats::p.adjust(p, method = "holm"))
stopifnot(nrow(audit_curvature) == 12L)
audit_curvature_predictions <- bind_rows(audit_curvature_predictions)
audit_curvature_print <- audit_curvature %>%
  transmute(Measure = ifelse(Measurement == "Q27 opinions", "Q27", "Q26"),
      Aggregation, Adjustment, b = estimate, SE, p, `Holm p (12)` = p_Holm12,
      N = as.integer(N)) %>%
  mutate(across(c(b, SE), ~ formatC(.x, format = "f", digits = 3)),
         across(c(p, `Holm p (12)`), format_audit_p))
write_kable_tabular(audit_curvature_print, "build/table_audit_curvature.tex")

# Plot only the fixed Q27 bivariate/full quadratic validation family. Curves
# recompute D^2 from each new D via avg_pred_curve, and rugs show common cases.
curvature_curve_rows <- list()
for (aggregation in names(opinion_distances)) {
  for (adjustment in c("Bivariate", "Full")) {
    id <- paste("Q27 opinions", aggregation, adjustment,
                  "Distance quadratic", sep = " | ")
    curvature_curve_rows[[id]] <- avg_pred_curve(audit_models[[id]],
            opinion_distances[[aggregation]]) %>%
      mutate(Aggregation = aggregation, Adjustment = adjustment)
  }
}
curvature_curve_data <- bind_rows(curvature_curve_rows) %>%
  mutate(Aggregation = factor(Aggregation, levels = names(opinion_distances)),
         Adjustment = factor(Adjustment, levels = c("Bivariate", "Full")))
curvature_rugs <- bind_rows(lapply(names(opinion_distances), function(a) {
  tibble::tibble(x = audit_distance_data[["Q27 opinions"]][[opinion_distances[[a]]]],
                  Aggregation = factor(a, levels = names(opinion_distances)))
}))
curvature_zoom_fits <- all(curvature_curve_data$conf.low >= 2) &&
  all(curvature_curve_data$conf.high <= 4)
curvature_ylim <- if (curvature_zoom_fits) c(2, 4) else c(1, 5)
pred_curvature_plot <- ggplot(curvature_curve_data,
    aes(x, estimate, color = Adjustment, fill = Adjustment)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = .14, color = NA) +
  geom_line(linewidth = .9) +
  geom_rug(data = curvature_rugs, aes(x = x), inherit.aes = FALSE,
              sides = "b", alpha = .10, length = grid::unit(.025, "npc")) +
  facet_grid(. ~ Aggregation) +
  scale_color_manual(values = c(Bivariate = "#666666", Full = "#0072B2")) +
  scale_fill_manual(values = c(Bivariate = "#666666", Full = "#0072B2")) +
  coord_cartesian(ylim = curvature_ylim) +
  labs(x = "Government distance (0 = very close, 1 = far)",
       y = "Predicted support for expert delegation (1-5)",
       color = "Specification", fill = "Specification",
       subtitle = paste0("Exploratory quadratic curves and 95% HC1 intervals; y-axis: ",
                           curvature_ylim[1], "-", curvature_ylim[2])) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold"),
          panel.spacing = grid::unit(1, "lines"))

# Additional probes already examined while evaluating the paper are retained
# in a readable report. Their full results are supplied without turning them
# into additional headline hypotheses or selecting a replacement outcome.
extended_models <- list()
keep_extended <- function(id, predictors, outcome = "techno5", data = dat.t) {
  extended_models[[id]] <<- lm(audit_formula(outcome, predictors), data = data)
}
bp_adjustments <- list(
  Bivariate = character(),
  `Plus mean` = "bank_politician_mean",
  `Plus mean/demographics` = c("bank_politician_mean", demo_terms),
  `Plus mean/distance/demographics` = c("bank_politician_mean",
                                      "gov_distance_w_01", demo_terms),
  Full = c("bank_politician_mean", "gov_distance_w_01", "Q8_1", demo_terms),
  `Full without mean` = c("gov_distance_w_01", "Q8_1", demo_terms)
)
for (a in names(bp_adjustments)) {
  keep_extended(paste("Bank-politician gap", a, sep = " | "),
                 c("bank_politician_gap", bp_adjustments[[a]]))
}
for (aggregation in names(opinion_distances)) {
  d <- opinion_distances[[aggregation]]
  keep_extended(paste(aggregation, "Separate Bank/politician interactions", sep = " | "),
      c(d, "Q9_7", "Q9_4", paste0(d, ":Q9_7"), paste0(d, ":Q9_4"),
         "Q8_1", demo_terms), data = audit_trust_data)
}
for (family in c("Q27", "Q26")) {
  party_vars <- if (family == "Q27") gov_cols else q26_government
  names(party_vars) <- c("KOK", "PS", "RKP", "KD")
  for (party in names(party_vars)) {
    keep_extended(paste(family, party, "separate adjusted", sep = " | "),
                   c(party_vars[[party]], attitude_terms, demo_terms))
  }
  keep_extended(paste(family, "four-party joint adjusted", sep = " | "),
                 c(unname(party_vars), attitude_terms, demo_terms))
}
named_vote <- as.character(dat.t$Q15)
named_vote[!named_vote %in% c(government_vote_parties, opposition_vote_parties)] <- NA
named_vote[named_vote %in% opposition_vote_parties] <- "Opposition (pooled)"
dat.t$vote_party_audit <- stats::relevel(factor(named_vote), ref = "Opposition (pooled)")
keep_extended("Detailed governing-party vote vs pooled opposition",
               c("vote_party_audit", attitude_terms, demo_terms))
opinion_opposition <- c("q27_sdp", "q27_kesk", "q27_vihr", "q27_vas", "q27_liike")
liking_opposition <- c("Q26_1", "Q26_4", "Q26_5", "Q26_6", "Q26_9")
opposition_seats <- c(43, 23, 13, 11, 1)
all_party_seats <- c(43, 46, 48, 23, 13, 11, 9, 5, 1)
for (family in c("Q27", "Q26")) {
  ov <- if (family == "Q27") opinion_opposition else liking_opposition
  gv <- if (family == "Q27") gov_cols else q26_government
  allv <- if (family == "Q27") q27_new else q26_cols
  opp_matrix <- as.matrix(dat.t[ov])
  gov_matrix <- as.matrix(dat.t[gv])
  opp_w <- apply(opp_matrix, 1, renorm_wmean, w = opposition_seats) / 10
  opp_u <- apply(opp_matrix, 1, function(x) if (all(is.na(x))) NA_real_ else
                   mean(x, na.rm = TRUE)) / 10
  gov_w <- apply(gov_matrix, 1, renorm_wmean, w = unname(w_named)) / 10
  gov_u <- apply(gov_matrix, 1, function(x) if (all(is.na(x))) NA_real_ else
                   mean(x, na.rm = TRUE)) / 10
  dat.t[[paste0(family, "_opp_w")]] <- opp_w
  dat.t[[paste0(family, "_gov_w")]] <- gov_w
  dat.t[[paste0(family, "_adv_w")]] <- opp_w - gov_w
  dat.t[[paste0(family, "_adv_u")]] <- opp_u - gov_u
  dat.t[[paste0(family, "_mean")]] <- (opp_w + gov_w) / 2
  dat.t[[paste0(family, "_all_affinity")]] <-
    apply(as.matrix(dat.t[allv]), 1, renorm_wmean, w = all_party_seats) / 10
  for (aggregation in c("w", "u")) {
    for (adjustment in c("Bivariate", "Full")) {
      keep_extended(paste(family, "Opposition proximity advantage",
                           aggregation, adjustment, sep = " | "),
                     c(paste0(family, "_adv_", aggregation),
                       audit_adjustments[[adjustment]]))
    }
  }
  for (adjustment in c("Demographics", "Attitudes")) {
    keep_extended(paste(family, "Opposition proximity advantage w", adjustment,
                         sep = " | "), c(paste0(family, "_adv_w"),
                                         audit_adjustments[[adjustment]]))
  }
  keep_extended(paste(family, "Government and opposition closeness additive"),
                 c(paste0(family, c("_gov_w", "_opp_w")), attitude_terms, demo_terms))
  keep_extended(paste(family, "All-nine-party seat affinity"),
                 c(paste0(family, "_all_affinity"), attitude_terms, demo_terms))
  keep_extended(paste(family, "Mean and gap decomposition"),
                 c(paste0(family, c("_mean", "_adv_w")), attitude_terms, demo_terms))
}
dat.t$business_ord <- factor(as.character(dat.t$Q13_7), levels = outcome_levels,
                             ordered = TRUE)
dat.t$business5 <- as.numeric(dat.t$business_ord)
dat.t$expert_business_difference <- dat.t$techno5 - dat.t$business5
audit_descriptive_specs <- tibble::tribble(
  ~variable, ~label, ~coding,
  "like_distance_w_01", "Party-liking distance (seat-weighted)", "0--1",
  "like_distance_u_01", "Party-liking distance (unweighted)", "0--1",
  "like_distance_min_01", "Party-liking distance (closest-party)", "0--1",
  "cabinet_trust_c", "Cabinet trust (scaled, centered)", "0--10 rating / 10",
  "bank_trust_c", "Bank trust (scaled, centered)", "0--10 rating / 10",
  "bank_politician_gap", "Bank-minus-politician trust", "difference / 20",
  "bank_politician_mean", "Mean Bank/politician trust", "sum / 20",
  "business5", "Business-leader delegation support", "1--5",
  "expert_business_difference", "Expert-minus-business support", "difference"
)
audit_descriptives <- bind_rows(lapply(seq_len(nrow(audit_descriptive_specs)), function(i) {
  x <- dat.t[[audit_descriptive_specs$variable[[i]]]]
  tibble::tibble(
    Variable = audit_descriptive_specs$label[[i]],
    Coding = audit_descriptive_specs$coding[[i]],
    N = sum(!is.na(x)), Missing = sum(is.na(x)),
    Mean = mean(x, na.rm = TRUE), SD = sd(x, na.rm = TRUE),
    Min = min(x, na.rm = TRUE), Max = max(x, na.rm = TRUE)
  )
})) %>% mutate(across(c(Mean, SD, Min, Max),
                     ~ formatC(.x, format = "f", digits = 3)))
write_kable_tabular(audit_descriptives, "build/table_audit_descriptives.tex",
                   align = c("l", "l", rep("r", 6)))
for (aggregation in names(opinion_distances)) {
  for (adjustment in c("Bivariate", "Full")) {
    for (outcome in c("business5", "expert_business_difference")) {
      keep_extended(paste(outcome, aggregation, adjustment, sep = " | "),
                     c(opinion_distances[[aggregation]],
                       audit_adjustments[[adjustment]]), outcome = outcome)
    }
  }
}
for (outcome in c("business5", "expert_business_difference")) {
  keep_extended(paste(outcome, "Vote Full", sep = " | "),
                 c("opposition_voter", attitude_terms, demo_terms), outcome = outcome)
}
business_ordered <- MASS::polr(business_ord ~ gov_distance_w_01 + Q8_1 + Q9_4 +
                 educ_ord + age_ord + gender + region,
                 data = dat.t, Hess = TRUE, method = "logistic")
all_audit_models <- c(audit_models, extended_models)
model_report <- function(id, model) {
  beta <- stats::coef(model)
  se <- sqrt(diag(vcov_hc1(model)))
  result <- data.frame(Term = names(beta), b = unname(beta), SE = unname(se),
       low = unname(beta - 1.96 * se), high = unname(beta + 1.96 * se),
       p = unname(2 * stats::pnorm(-abs(beta / se))))
  c("", id, paste("Formula:", paste(deparse(stats::formula(model)), collapse = " ")),
     paste("N:", stats::nobs(model)), capture.output(print(result, row.names = FALSE,
                                                         digits = 6)))
}
audit_report <- c(
  "BOUNDED EXPLORATORY AUDIT: added after corrected baseline was inspected.",
  "All models in this report are exploratory; this is not a preregistered multiverse.",
  "Every OLS coefficient uses HC1 SE, a normal-reference two-sided p, and 1.96 CI.",
  "The 24 distance tests use one identical complete-case sample within each Q family.",
  "Holm24 adjusts all 24 distance tests. It is not a baseline model selection rule.",
  "Trust/curvature/vote focal family: 36 tests; politician-interaction family: 6 tests.",
  "Holm p in table_audit_trust.tex adjusts within the separately labelled family.",
  "Curvature validation: 12 quadratic-distance tests (2 ratings x 3 rules x 2 adjustments).",
  "Holm12 corrects the second-order coefficient family; joint D/D2 tests are supplementary.",
  "Additional individual-party, bloc, trust, and business probes have unadjusted p-values.",
  "These additional probes are retained for disclosure; they do not replace the primary outcome.",
  "", "24 COMMON-SAMPLE DISTANCE COEFFICIENTS:",
  capture.output(print(as.data.frame(audit_distance), row.names = FALSE, digits = 6)),
  "", "TRUST / NONLINEARITY / VOTE FOCAL TESTS:",
  capture.output(print(as.data.frame(audit_trust), row.names = FALSE, digits = 6)),
  "", "SUBSTANTIVE CONTRASTS (ordered logit uses beta and threshold covariance):",
  capture.output(print(as.data.frame(audit_contrasts), row.names = FALSE, digits = 6)),
  "", "12-TEST DISTANCE-CURVATURE VALIDATION (fixed follow-up family):",
  capture.output(print(as.data.frame(audit_curvature), row.names = FALSE, digits = 6)),
  "", "ADJUSTED QUADRATIC OLS PREDICTIONS AT OBSERVED 5/25/50/75/95 PERCENTILES:",
  capture.output(print(as.data.frame(audit_curvature_predictions),
                        row.names = FALSE, digits = 6)),
  unlist(lapply(names(all_audit_models), function(id) {
    model_report(id, all_audit_models[[id]])
  }), use.names = FALSE),
  "", "BUSINESS-LEADER ORDERED LOGIT (exploratory):",
  capture.output(print(coef(summary(business_ordered)), digits = 6)),
  "", "POLITICIAN-TRUST ORDERED-LOGIT INTERACTION SENSITIVITY (exploratory):",
  unlist(lapply(names(audit_politician_ordered), function(a) {
    model <- audit_politician_ordered[[a]]
    results <- coef(summary(model))
    p <- 2 * stats::pnorm(-abs(results[, "t value"]))
    c(a, paste("N:", stats::nobs(model)),
       capture.output(print(cbind(results, p = p), digits = 6)))
  }), use.names = FALSE),
  "", "QUADRATIC ORDERED-LOGIT SENSITIVITY (Q27, full adjustment):",
  unlist(lapply(names(audit_curvature_ordered), function(a) {
    result <- audit_curvature_ordered[[a]]
    c(a, paste("N:", nobs(result$model)),
       paste("Joint D/D2 Wald:", result$Wald, "df:", result$df,
               "p:", result$p_joint),
       capture.output(print(coef(summary(result$model)), digits = 6)),
       capture.output(print(result$support, row.names = FALSE, digits = 6)))
  }), use.names = FALSE)
)
writeLines(audit_report, "build/audit_details.txt", useBytes = TRUE)
## ----

## ---- abstract ----
# Keep the manuscript's edited abstract canonical; analysis does not overwrite it.
abstract.c <- paste(readLines("abstract.txt", encoding = "UTF-8", warn = FALSE),
                    collapse = " ")
## ----


## ---- abstract.length ----
abstract.c.l <- length(strsplit(trimws(abstract.c), "\\s+")[[1]])
## ----


## ---- missingness ----

make_missingness_summary <- function(data, vars, pretty_names) {
  miss <- vapply(data[, vars, drop = FALSE], function(x) sum(is.na(x)), integer(1))
  excluded <- sum(!stats::complete.cases(data[, vars, drop = FALSE]))
  txt <- paste0(
    paste0(unname(pretty_names[names(miss)]), " = ", miss, collapse = "; "),
    ". Total excluded due to missingness in at least one variable: ",
    excluded,
    "."
  )
  list(miss = miss, excluded = excluded, txt = txt)
}

vars_main <- c(
  "techno5", "gov_distance_w_01", "Q8_1", "Q9_4",
  "educ_ord", "age_ord", "gender", "region"
)
pretty_names_main <- c(
  techno5 = "Support for technocratic delegation",
  gov_distance_w_01 = "Government distance (seat-weighted)",
  Q8_1 = "Democratic satisfaction",
  Q9_4 = "Trust in politicians",
  educ_ord = "Education",
  age_ord = "Age",
  gender = "Gender",
  region = "Region"
)

vars_int <- c(
  "techno5", "gov_distance_w_01", "Align_01_c", "Trust_sum_c",
  "Q8_1", "Q9_4", "educ_ord", "age_ord", "gender", "region"
)
pretty_names_int <- c(
  techno5 = "Support for technocratic delegation",
  gov_distance_w_01 = "Government distance (seat-weighted)",
  Align_01_c = "Government-Bank trust gap",
  Trust_sum_c = "Overall government/Bank trust",
  Q8_1 = "Democratic satisfaction",
  Q9_4 = "Trust in politicians",
  educ_ord = "Education",
  age_ord = "Age",
  gender = "Gender",
  region = "Region"
)

vars_vote <- c(
  "techno5", "opposition_voter", "Q8_1", "Q9_4",
  "educ_ord", "age_ord", "gender", "region"
)
pretty_names_vote <- c(
  techno5 = "Support for technocratic delegation",
  opposition_voter = "Opposition-party voter",
  Q8_1 = "Democratic satisfaction",
  Q9_4 = "Trust in politicians",
  educ_ord = "Education",
  age_ord = "Age",
  gender = "Gender",
  region = "Region"
)

miss_main <- make_missingness_summary(dat.t, vars_main, pretty_names_main)
miss_int <- make_missingness_summary(dat.t, vars_int, pretty_names_int)
miss_vote <- make_missingness_summary(dat.t, vars_vote, pretty_names_vote)

n_excluded_main <- miss_main$excluded
n_excluded_int <- miss_int$excluded
n_excluded_vote <- miss_vote$excluded
txt_missing_main <- miss_main$txt
txt_missing_int <- miss_int$txt
txt_missing_vote <- miss_vote$txt
## ----
