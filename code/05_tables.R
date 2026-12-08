# All regression tables, numbered as in the paper (Tables 2-6) and its appendix (Tables A2-A6).
# Standard errors are clustered by province of birth throughout.
# Outputs (output/): table2_main.csv, table3_iv_diagnostics.csv, table4_robustness.csv, table5_parity.csv,
#   table6_mechanisms.csv, tableA2_province_correlates.csv, tableA3_province_controls.csv, tableA4_strictness_direct.csv,
#   tableA5_A6_strictness_interactions.csv, text_numbers.csv
# Runtime: about 10-15 minutes (300 bootstrap replications for Tables 2 and 6; 999 wild bootstrap replications for Table 4).
if (!exists("ROOT")) source("code/00_setup.R")
obj <- readRDS(file.path(DERIVED, "analysis_objects.rds"))
df3 <- obj$df3; old <- obj$old; pc <- obj$pc; grad <- obj$grad; college <- obj$college

FE <- "tb1y_a_p + provd_born[trend]"        # birth-cohort FE, birth-province FE, province-specific linear trends
stars <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "***", ifelse(p < .05, "**", ifelse(p < .1, "*", ""))))
fmt <- function(b, s, p) sprintf("%.3f%s (%.3f)", b, stars(p), s)
samp <- function(y, extra = character(0), data = df3) data[complete.cases(data[, c(y, "cfps2020eduy", "qv04", "prov_ratio", extra)]), ]

# ---------- 2SLS and OLS on the same sample; optional individual-level bootstrap ----------
est <- function(y, extra = character(0), boot = 0, fe = FE, data = df3) {
  d <- samp(y, extra, data); rhs <- paste(c("qv04", extra), collapse = " + ")
  f_iv <- as.formula(sprintf("%s ~ %s | %s | cfps2020eduy ~ prov_ratio", y, rhs, fe))
  f_ol <- as.formula(sprintf("%s ~ cfps2020eduy + %s | %s", y, rhs, fe))
  iv <- feols(f_iv, d, cluster = ~provd_born); ol <- feols(f_ol, d, cluster = ~provd_born)
  fs  <- feols(as.formula(sprintf("cfps2020eduy ~ prov_ratio + %s | %s", rhs, fe)), d, cluster = ~provd_born)
  fs0 <- feols(as.formula(sprintf("cfps2020eduy ~ %s | %s", rhs, fe)), d)
  k <- "fit_cfps2020eduy"
  out <- data.frame(outcome = y, N = nobs(iv), mean = mean(d[[y]]),
    IV = coef(iv)[k], IV_se = se(iv)[k], IV_p = pvalue(iv)[k],
    OLS = coef(ol)["cfps2020eduy"], OLS_se = se(ol)["cfps2020eduy"], OLS_p = pvalue(ol)["cfps2020eduy"],
    first_stage = coef(fs)["prov_ratio"], first_stage_se = se(fs)["prov_ratio"],
    F_cluster = (coef(fs)["prov_ratio"] / se(fs)["prov_ratio"])^2,
    partial_R2 = 1 - sum(resid(fs)^2) / sum(resid(fs0)^2), IV_boot_sd = NA_real_, OLS_boot_sd = NA_real_, row.names = NULL)
  if (boot > 0) {
    set.seed(20240624); bi <- bo <- rep(NA_real_, boot)
    for (r in seq_len(boot)) {
      db <- d[sample.int(nrow(d), replace = TRUE), ]
      bi[r] <- tryCatch(coef(feols(f_iv, db, vcov = "iid", notes = FALSE))[k], error = function(e) NA)
      bo[r] <- tryCatch(coef(feols(f_ol, db, vcov = "iid", notes = FALSE))["cfps2020eduy"], error = function(e) NA)
    }
    out$IV_boot_sd <- sd(bi, na.rm = TRUE); out$OLS_boot_sd <- sd(bo, na.rm = TRUE)
  }
  out
}
pretty <- function(t) t %>% mutate(IV_pct_of_mean = 100 * IV / mean, IV_cell = fmt(IV, IV_se, IV_p), OLS_cell = fmt(OLS, OLS_se, OLS_p))

# ---------- Table 2: main results ----------
T3 <- pretty(bind_rows(lapply(c("age_first_birth", "dummy_no_25", "dummy_no_30", "no_of_child", "total_fert_with_intent", "disobey"), est, boot = 300)))
write.csv(T3, file.path(OUT, "table2_main.csv"), row.names = FALSE)
cat("\nTable 2\n"); print(T3 %>% select(outcome, N, IV_cell, IV_boot_sd, OLS_cell, OLS_boot_sd, F_cluster, partial_R2), row.names = FALSE)

# ---------- Table 6: mechanisms ----------
T10 <- pretty(bind_rows(lapply(c("q_c_agree", "qka202", "q_a_agree", "govern_work", "non_agri_work", "be_employed"), est, boot = 300)))
write.csv(T10, file.path(OUT, "table6_mechanisms.csv"), row.names = FALSE)
cat("\nTable 6\n"); print(T10 %>% select(outcome, N, mean, IV_cell, IV_boot_sd, OLS_cell, OLS_boot_sd, F_cluster), row.names = FALSE)

# ---------- Table 5: parity before and after the 2014 relaxation (Panel C: all women; Panel D: births within and above limits) ----------
T7 <- pretty(bind_rows(lapply(c("ge1_before14", "ge2_before14", "ge3_before14", "b_0to1", "b_0to2_exact", "b_1to2_exact", "b_lt3to3",
                                "u_first_post", "u_second_post", "u_third_post", "no_of_child", "within_births", "excess_births"), est)))
write.csv(T7, file.path(OUT, "table5_parity.csv"), row.names = FALSE)
cat("\nTable 5\n"); print(T7 %>% select(outcome, N, mean, IV_cell, OLS_cell, IV_pct_of_mean, F_cluster), row.names = FALSE)

# ---------- Table 3: first stage, weak-IV-robust inference, placebo, plausibly exogenous ----------
# Cluster-robust Anderson-Rubin set. The AR regression of (y - b0*educ) on PCA has coefficient RF - b0*FS and clustered
# variance a - 2*b0*c + b0^2*f, so the set {b0: |t(b0)| < 1.96} solves a quadratic inequality (c from the b0 = 1 regression).
ar_set <- function(y, q = qnorm(.975)) {
  d <- samp(y); d$y_minus_x <- d[[y]] - d$cfps2020eduy
  rg <- function(v) feols(as.formula(sprintf("%s ~ prov_ratio + qv04 | %s", v, FE)), d, cluster = ~provd_born)
  m_rf <- rg(y); m_fs <- rg("cfps2020eduy"); m_1 <- rg("y_minus_x")
  RF <- unname(coef(m_rf)["prov_ratio"]); FS <- unname(coef(m_fs)["prov_ratio"])
  a <- unname(se(m_rf)["prov_ratio"])^2; f <- unname(se(m_fs)["prov_ratio"])^2; cv <- (a + f - unname(se(m_1)["prov_ratio"])^2) / 2
  A <- FS^2 - q^2 * f; B <- -2 * (RF * FS - q^2 * cv); C <- RF^2 - q^2 * a; disc <- B^2 - 4 * A * C
  if (A <= 0 || disc < 0) return(c(ar_lo = NA, ar_hi = NA, bounded = 0))
  r <- sort((-B + c(-1, 1) * sqrt(disc)) / (2 * A)); c(ar_lo = r[1], ar_hi = r[2], bounded = 1)
}
T4B <- bind_rows(T3 %>% filter(outcome != "dummy_no_30"), T7 %>% filter(outcome %in% c("excess_births", "ge2_before14", "b_lt3to3", "u_third_post")))
T4B <- T4B %>% mutate(ci_lo = IV - qnorm(.975) * IV_se, ci_hi = IV + qnorm(.975) * IV_se)
T4B <- bind_cols(T4B, bind_rows(lapply(T4B$outcome, function(y) as.data.frame(t(ar_set(y))))))

# Panel C: placebo. Reduced form of PCA in the main cohorts (number of children) and in women born 1970-79, assigned PCA
# at age 27 (children born at age 27 or later); the difference comes from a stacked regression with sample-specific coefficients.
mainP <- samp("no_of_child") %>% mutate(fert = no_of_child); oldP <- old %>% mutate(fert = n_after27)
g4 <- function(m, k) c(b = unname(coef(m)[k]), se = unname(se(m)[k]), p = unname(pvalue(m)[k]))
rf4 <- function(v, d) g4(feols(as.formula(sprintf("%s ~ prov_ratio + qv04 | %s", v, FE)), d, cluster = ~provd_born), "prov_ratio")
sk <- bind_rows(mainP %>% transmute(provd_born, tb1y_a_p, trend, qv04, z = prov_ratio, fert, educ = cfps2020eduy, main = 1),
                oldP %>% transmute(provd_born, tb1y_a_p, trend, qv04, z = prov_ratio, fert, educ = cfps2020eduy, main = 0)) %>%
  mutate(z_main = z * main, z_old = z * (1 - main), q_main = qv04 * main, q_old = qv04 * (1 - main))
diff4 <- function(v) {
  m <- feols(as.formula(sprintf("%s ~ z_main + z_old + q_main + q_old | main^tb1y_a_p + main^provd_born + main^provd_born[trend]", v)), sk, cluster = ~provd_born)
  d <- unname(coef(m)["z_main"] - coef(m)["z_old"]); s <- sqrt(vcov(m)["z_main", "z_main"] + vcov(m)["z_old", "z_old"] - 2 * vcov(m)["z_main", "z_old"])
  c(b = d, se = s, p = 2 * pnorm(-abs(d / s)))
}
T4C <- rbind(first_stage_main = rf4("cfps2020eduy", mainP), first_stage_placebo = rf4("cfps2020eduy", oldP), first_stage_diff = diff4("educ"),
             reduced_form_main = rf4("fert", mainP), reduced_form_placebo = rf4("fert", oldP), reduced_form_diff = diff4("fert"))
T4C <- data.frame(item = rownames(T4C), T4C, N = c(nrow(mainP), nrow(oldP), NA, nrow(mainP), nrow(oldP), NA),
                  mean = c(NA, NA, NA, mean(mainP$fert), mean(oldP$fert), NA), row.names = NULL)

# Panel D: Conley, Hansen and Rossi (2012) union-of-confidence-intervals. gamma = frac x reduced-form effect of PCA;
# breakdown = smallest |frac| (grid step 0.05) at which the 95% CI for the education effect includes zero.
CTRL <- "qv04 + as.character(tb1y_a_p) + provd_born + provd_born:as.numeric(tb1y_a_p)"
conley_breakdown <- function(y) {
  d <- df3[complete.cases(df3[, c(y, "cfps2020eduy", "qv04", "prov_ratio")]), ]
  delta <- unname(coef(lm(as.formula(paste(y, "~ prov_ratio +", CTRL)), data = d))["prov_ratio"])
  res <- t(sapply(seq(-1, 1, by = 0.05), function(f) {
    d$ytilde <- d[[y]] - f * delta * d$prov_ratio
    m <- ivreg(as.formula(paste("ytilde ~ cfps2020eduy +", CTRL, "| prov_ratio +", CTRL)), data = d)
    s <- unname(sqrt(diag(vcovCL(m, cluster = m$model[["provd_born"]], type = "HC1")))["cfps2020eduy"])
    b <- unname(coef(m)["cfps2020eduy"]); c(frac = f, lo = b - qnorm(.975) * s, hi = b + qnorm(.975) * s) }))
  inc0 <- res[, "lo"] <= 0 & res[, "hi"] >= 0; cand <- res[inc0, "frac"]
  data.frame(outcome = y, reduced_form = delta, breakdown_frac = cand[which.min(abs(cand))])
}
T4D <- bind_rows(lapply(c("age_first_birth", "no_of_child", "disobey"), conley_breakdown))
fsA <- T3 %>% filter(outcome == "no_of_child")
T4 <- bind_rows(
  data.frame(panel = "A", item = c("first_stage", "first_stage_se", "F_cluster"), value = c(fsA$first_stage, fsA$first_stage_se, fsA$F_cluster)),
  T4B %>% transmute(panel = "B", item = outcome, value = IV, ci_lo, ci_hi, ar_lo, ar_hi),
  T4C %>% transmute(panel = "C", item, value = b, se, p, N, mean),
  T4D %>% transmute(panel = "D", item = outcome, value = breakdown_frac, reduced_form))
write.csv(T4, file.path(OUT, "table3_iv_diagnostics.csv"), row.names = FALSE)
cat("\nTable 3\n"); print(T4, row.names = FALSE)

# ---------- Table 4: robustness (specifications, samples, leave one province out, wild cluster bootstrap) ----------
key <- c("age_first_birth", "no_of_child", "disobey", "ge2_before14", "u_third_post")
T6A <- bind_rows(
  bind_rows(lapply(key, est)) %>% mutate(spec = "baseline"),
  bind_rows(lapply(key, est, fe = "tb1y_a_p^region + provd_born[trend]")) %>% mutate(spec = "region x cohort FE"),
  bind_rows(lapply(key, est, fe = "tb1y_a_p + provd_born[trend, trend2]")) %>% mutate(spec = "province quadratic trends"),
  bind_rows(lapply(key, est, data = df3 %>% filter(!provd_born %in% c("Beijing", "Shanghai", "Tianjin", "Chongqing")))) %>% mutate(spec = "excluding municipalities"))
provs <- sort(unique(samp("no_of_child")$provd_born))
L <- bind_rows(lapply(provs, function(p) bind_rows(lapply(key, est, data = df3 %>% filter(provd_born != p))) %>% mutate(dropped = p)))
T6B <- L %>% group_by(outcome) %>% summarise(min_IV = min(IV), max_IV = max(IV), max_p = max(IV_p), .groups = "drop")
webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
wcb <- function(y, B = 999) {        # wild cluster bootstrap-t of the reduced form, null imposed, Webb weights
  d <- samp(y); G <- sort(unique(d$provd_born)); gi <- match(d$provd_born, G)
  full <- feols(as.formula(sprintf("%s ~ prov_ratio + qv04 | %s", y, FE)), d, cluster = ~provd_born)
  t0 <- coef(full)["prov_ratio"] / se(full)["prov_ratio"]
  r0 <- feols(as.formula(sprintf("%s ~ qv04 | %s", y, FE)), d)
  set.seed(20261029); V <- matrix(sample(webb, length(G) * B, replace = TRUE), length(G), B)
  Ys <- fitted(r0) + resid(r0) * V[gi, , drop = FALSE]; colnames(Ys) <- paste0("ys", 1:B)
  ms <- feols(as.formula(sprintf(".[colnames(Ys)] ~ prov_ratio + qv04 | %s", FE)), cbind(d, Ys), cluster = ~provd_born)
  tb <- sapply(ms, function(m) coef(m)["prov_ratio"] / se(m)["prov_ratio"])
  data.frame(outcome = y, p_wild_bootstrap = mean(abs(tb) >= abs(t0)))
}
T6C <- bind_rows(lapply(c(key, "b_lt3to3"), wcb))
T6 <- bind_rows(pretty(T6A) %>% select(spec, outcome, N, IV, IV_se, IV_p, F_cluster, IV_cell),
                T6B %>% mutate(spec = "leave one province out"), T6C %>% mutate(spec = "wild cluster bootstrap"))
write.csv(T6, file.path(OUT, "table4_robustness.csv"), row.names = FALSE)
cat("\nTable 4\n"); print(T6A %>% transmute(spec, outcome, IV = fmt(IV, IV_se, IV_p), F = round(F_cluster, 1), N), row.names = FALSE)
print(T6B, row.names = FALSE); print(T6C, row.names = FALSE)

# ---------- Table A3: province-level controls ----------
specs <- list(`(1)` = character(0), `(2)` = "lag_gdp_percapita", `(3)` = "lag_pop_all_million", `(4)` = "high_grad_pop_chg",
              `(5)` = "hs_pc_age12b", `(6)` = c("ln_hs_age12", "ln_pop_entry"), `(7)` = "prov_pca1")
A1 <- bind_rows(lapply(names(specs), function(s) bind_rows(lapply(
  c("age_first_birth", "dummy_no_25", "no_of_child", "no_of_child_after14", "disobey", "govern_work"),
  function(y) est(y, specs[[s]]) %>% mutate(spec = s)))))
A1 <- pretty(A1); write.csv(A1, file.path(OUT, "tableA3_province_controls.csv"), row.names = FALSE)
cat("\nTable A3\n"); print(A1 %>% select(spec, outcome, IV_cell) %>% pivot_wider(names_from = spec, values_from = IV_cell) %>% as.data.frame(), row.names = FALSE)
print(A1 %>% filter(outcome == "no_of_child") %>% select(spec, N, F_cluster), row.names = FALSE)

# ---------- Tables A5-A6 (strictness interactions) and A4 (direct effect): cohort + province FE ----------
FE2 <- "tb1y_a_p + provd_born"
S <- bind_rows(lapply(c("age_first_birth", "dummy_no_25", "dummy_no_30", "no_of_child", "total_fert_with_intent", "disobey", "q_c_agree", "qka202", "q_a_agree"), function(y) {
  d  <- df3[complete.cases(df3[, c(y, "cfps2020eduy", "prov_ratio", "strict", "qv04")]), ]
  ol <- feols(as.formula(sprintf("%s ~ cfps2020eduy + strict + cfps2020eduy:strict + qv04 | %s", y, FE2)), d, cluster = ~provd_born)
  iv <- feols(as.formula(sprintf("%s ~ strict + qv04 | %s | cfps2020eduy + cfps2020eduy:strict ~ prov_ratio + prov_ratio:strict", y, FE2)), d, cluster = ~provd_born)
  fs <- feols(as.formula(sprintf("cfps2020eduy ~ prov_ratio + prov_ratio:strict + strict + qv04 | %s", FE2)), d, cluster = ~provd_born)
  kk <- c("prov_ratio", "prov_ratio:strict"); bq <- coef(fs)[kk]
  dd <- df3[complete.cases(df3[, c(y, "cfps2020eduy", "strict", "qv04")]), ]
  di <- feols(as.formula(sprintf("%s ~ strict + cfps2020eduy + qv04 | %s", y, FE2)), dd, cluster = ~provd_born)
  g <- function(m, k) fmt(coef(m)[k], se(m)[k], pvalue(m)[k])
  data.frame(outcome = y, N = nobs(iv), F_joint_cluster = as.numeric(t(bq) %*% solve(vcov(fs)[kk, kk]) %*% bq) / 2,
             T8_OLS_interaction = g(ol, "cfps2020eduy:strict"), T8_OLS_strictness = g(ol, "strict"), T8_OLS_education = g(ol, "cfps2020eduy"),
             T9_IV_interaction = g(iv, "fit_cfps2020eduy:strict"), T9_IV_strictness = g(iv, "strict"), T9_IV_education = g(iv, "fit_cfps2020eduy"),
             A2_N = nobs(di), A2_strictness = g(di, "strict"), A2_education = g(di, "cfps2020eduy"))
}))
write.csv(S %>% select(outcome, N, F_joint_cluster, starts_with("T8"), starts_with("T9")), file.path(OUT, "tableA5_A6_strictness_interactions.csv"), row.names = FALSE)
write.csv(S %>% select(outcome, A2_N, A2_strictness, A2_education), file.path(OUT, "tableA4_strictness_direct.csv"), row.names = FALSE)
cat("\nTables A4, A5, A6\n"); print(S, row.names = FALSE)

# ---------- Table A2: PCA and province characteristics (province-year panel, 1998-2010) ----------
pop93 <- pc %>% filter(Year == 1993) %>% select(Province_EN, pop93 = population_all)
hs_lag5 <- grad %>% select(Province_EN, Year, high_grad) %>% left_join(pc %>% select(Province_EN, Year, population_all), by = c("Province_EN", "Year")) %>%
  left_join(pop93, by = "Province_EN") %>% mutate(population_all = ifelse(is.na(population_all) & Year < 1993, pop93, population_all),
  hs_pc = high_grad / (population_all / 100), Year = Year + 5) %>% select(Province_EN, Year, hs_pc_lag5 = hs_pc)
p5 <- pc %>% inner_join(college, by = c("Province_EN" = "Province", "Year")) %>% left_join(hs_lag5, by = c("Province_EN", "Year")) %>%
  mutate(college_ratio = no_college / population_all, pop_all_million = population_all / 100, trend = Year) %>%
  arrange(Province_EN, Year) %>% group_by(Province_EN) %>%
  mutate(across(c(gdp_percapita, pop_all_million, second_share, gov_share, educ_share, tech_share), ~ dplyr::lag(.x), .names = "lag_{.col}")) %>%
  ungroup() %>% filter(Year >= 1998, Year <= 2010)
v5 <- c("gdp_percapita", "pop_all_million", "second_share", "gov_share", "educ_share", "tech_share",
        paste0("lag_", c("gdp_percapita", "pop_all_million", "second_share", "gov_share", "educ_share", "tech_share")), "hs_pc_lag5")
T5 <- bind_rows(lapply(v5, function(x) { m <- feols(as.formula(sprintf("college_ratio ~ %s | Province_EN[trend] + Year", x)), p5, cluster = ~Province_EN)
  data.frame(variable = x, coef = coef(m)[x], se = se(m)[x], p = pvalue(m)[x], N = nobs(m)) }))
write.csv(T5, file.path(OUT, "tableA2_province_correlates.csv"), row.names = FALSE)
cat("\nTable A2\n"); print(T5, row.names = FALSE)

# ---------- Numbers quoted in the text (Section 6.3 and its footnotes) ----------
# q_c: five-point item behind "Subjective Value of Birth"; fertility_gap: desired minus actual number of children;
# q_b, q_b_agree: "it is better for a woman to marry well than to work well" (five-point item; agree or strongly agree);
# govern_work, q_a_agree: Table 6 outcomes whose Anderson-Rubin intervals are quoted in the text.
df3 <- df3 %>% mutate(q_b_agree = ifelse(!is.na(q_b) & q_b %in% c(4, 5), 1, ifelse(!is.na(q_b), 0, NA)))
TX <- pretty(bind_rows(lapply(c("q_c", "fertility_gap", "q_b_agree", "q_b", "govern_work", "q_a_agree"), est)))
TX <- bind_cols(TX, bind_rows(lapply(TX$outcome, function(y) as.data.frame(t(ar_set(y))))))
write.csv(TX, file.path(OUT, "text_numbers.csv"), row.names = FALSE)
cat("\nText: Likert items, desired-minus-actual gap, Anderson-Rubin intervals\n")
print(TX %>% select(outcome, N, IV_cell, OLS_cell, ar_lo, ar_hi), row.names = FALSE)
