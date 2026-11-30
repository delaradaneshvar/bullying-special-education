# Survey-weighted comparison of frequent bullying by special education plan.
suppressMessages({library(survey); library(jsonlite)})
options(survey.lonely.psu = "certainty")
x <- read.csv("data/nsch_2025_selected.csv", colClasses = c(hhid = "character", stratum = "character"))
dir.create("results", showWarnings = FALSE)
x$stratum[x$stratum == "2A"] <- "2"
x$str <- interaction(x$fipsst, x$stratum, drop = TRUE)
x$plan <- NA_character_
x$plan[x$k6q15 == 2] <- "never"
x$plan[x$k6q15 == 1 & x$sescurrsvc == 1] <- "current"
x$plan[x$k6q15 == 1 & x$sescurrsvc == 2] <- "former"
x$plan <- factor(x$plan, levels = c("never", "current", "former"))
x$monthly <- as.integer(x$bullied_r >= 3)
x$weekly  <- as.integer(x$bullied_r >= 4)
x$friend  <- as.integer(x$makefriend >= 2)
x$female <- as.integer(x$sc_sex == 2)
# Hispanic of any race, otherwise race alone (1 White, 2 Black, 3 AIAN, 4 Asian, 5 NHPI, 7 two or more)
x$race <- factor(ifelse(x$sc_hispanic_r == 1, "Hispanic", paste0("race", x$sc_race_r)))
x$edu <- factor(x$higrade)
x$ageband <- factor(ifelse(x$sc_age_years <= 11, "6-11", "12-17"))
x$dom <- x$sc_age_years >= 6 & x$sc_age_years <= 17
for (i in 1:6) {
  f <- x[[paste0("fpl_i", i)]]
  x[[paste0("pov", i)]] <- cut(f, c(-Inf, 99.999, 199.999, 399.999, Inf), labels = c("<100", "100-199", "200-399", "400+"))
}
cov_ok <- !is.na(x$sc_age_years) & !is.na(x$female) & !is.na(x$race) & !is.na(x$edu)
x$cc <- x$dom & cov_ok & !is.na(x$plan) & !is.na(x$monthly)
counts <- list(age6_17 = sum(x$dom), missing_outcome = sum(x$dom & is.na(x$monthly)),
               missing_plan = sum(x$dom & is.na(x$plan)),
               missing_covariate = sum(x$dom & !cov_ok),
               never = sum(x$cc & x$plan == "never"), current = sum(x$cc & x$plan == "current"),
               former = sum(x$cc & x$plan == "former"), analytic_primary = sum(x$cc & x$plan != "former"))
des <- svydesign(ids = ~hhid, strata = ~str, weights = ~fwc, data = x, nest = TRUE)
sub <- subset(des, cc)

# Unadjusted weighted prevalence by plan group with logit intervals
prev <- function(v, g) {
  s <- subset(sub, plan == g & !is.na(sub$variables[[v]]))
  p <- svyciprop(as.formula(paste0("~", v)), s, method = "logit")
  ci <- attr(p, "ci")
  list(p = as.numeric(p), lo = unname(ci[1]), hi = unname(ci[2]))
}
groups <- c("never", "current", "former")
unadj <- lapply(c("monthly", "weekly", "friend"), function(v) setNames(lapply(groups, function(g) prev(v, g)), groups))
names(unadj) <- c("monthly", "weekly", "friend")
by_band <- lapply(c("6-11", "12-17"), function(b) {
  o <- lapply(c("never", "current"), function(g) {
    s <- subset(sub, plan == g & ageband == b); p <- svyciprop(~monthly, s, method = "logit"); ci <- attr(p, "ci")
    list(p = as.numeric(p), lo = unname(ci[1]), hi = unname(ci[2])) })
  setNames(o, c("never", "current")) })
names(by_band) <- c("6-11", "12-17")

# Cross-check: the survey estimate must equal a plain weighted mean on the same domain
for (g in groups) {
  k <- x$cc & x$plan == g & !is.na(x$monthly)
  stopifnot(abs(sum(x$fwc[k] * x$monthly[k]) / sum(x$fwc[k]) - unadj$monthly[[g]]$p) < 1e-6)
}

# Adjusted prevalence difference by marginal standardisation, pooled over 6 poverty implicates
ana <- subset(sub, plan != "former")
ana$variables$current <- as.integer(ana$variables$plan == "current")
adj_one <- function(v, k) {
  fm <- as.formula(paste0(v, " ~ current + factor(sc_age_years) + female + race + edu + pov", k))
  use <- subset(ana, !is.na(ana$variables[[v]]))
  fit <- svyglm(fm, design = use, family = quasibinomial())
  X <- model.matrix(fit); w <- weights(use, "sampling")
  stopifnot(nrow(X) == length(w))
  X1 <- X; X1[, "current"] <- 1; X0 <- X; X0[, "current"] <- 0
  b <- coef(fit); V <- vcov(fit)
  p1 <- plogis(X1 %*% b); p0 <- plogis(X0 %*% b)
  W <- w / sum(w)
  pd <- sum(W * (p1 - p0)); m1 <- sum(W * p1); m0 <- sum(W * p0)
  g1 <- colSums(X1 * as.numeric(W * p1 * (1 - p1))); g0 <- colSums(X0 * as.numeric(W * p0 * (1 - p0)))
  gd <- g1 - g0
  rr <- m1 / m0; grr <- (g1 * m0 - g0 * m1) / (m0^2)
  list(est = c(pd, m1, m0, log(rr)), var = c(t(gd) %*% V %*% gd, t(g1) %*% V %*% g1, t(g0) %*% V %*% g0,
       t(grr / rr) %*% V %*% (grr / rr)), n = nobs(fit))
}
rubin <- function(l) {
  E <- sapply(l, `[[`, "est"); U <- sapply(l, `[[`, "var"); m <- length(l)
  q <- rowMeans(E); ub <- rowMeans(U); b <- apply(E, 1, var); tv <- ub + (1 + 1/m) * b
  nu <- (m - 1) * (1 + ub / ((1 + 1/m) * b))^2
  list(est = q, se = sqrt(tv), lo = q - qt(.975, pmin(nu, 1e6)) * sqrt(tv), hi = q + qt(.975, pmin(nu, 1e6)) * sqrt(tv))
}
adj <- lapply(c("monthly", "weekly", "friend"), function(v) {
  r <- lapply(1:6, function(k) adj_one(v, k)); z <- rubin(r)
  list(pd = z$est[1], pd_lo = z$lo[1], pd_hi = z$hi[1], p_current = z$est[2], p_current_lo = z$lo[2], p_current_hi = z$hi[2],
       p_never = z$est[3], p_never_lo = z$lo[3], p_never_hi = z$hi[3],
       pr = exp(z$est[4]), pr_lo = exp(z$lo[4]), pr_hi = exp(z$hi[4]), n = r[[1]]$n)
})
names(adj) <- c("monthly", "weekly", "friend")
# Model check: adjusted logistic odds ratio, unweighted crude and weighted N
out <- list(counts = counts, unadjusted = unadj, by_ageband = by_band, adjusted = adj,
            weighted_n_current = sum(weights(ana)[ana$variables$current == 1]),
            design = list(strata = nlevels(x$str), weight = "fwc", cluster = "hhid"))
write_json(out, "results/summary.json", auto_unbox = TRUE, digits = 6, pretty = TRUE)
