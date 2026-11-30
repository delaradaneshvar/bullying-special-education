# Figures, made from the saved results.
suppressMessages({library(ggplot2); library(jsonlite)})
s <- fromJSON("results/summary.json", simplifyVector = FALSE)
dir.create("figures", showWarnings = FALSE)
blue <- "#257de0"; orange <- "#f47230"; ink <- "#191919"; ink2 <- "#666666"; grid <- "#e7e7e7"
th <- theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank(),
  panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = grid, linewidth = .3),
  axis.text = element_text(colour = ink2), axis.title = element_text(colour = ink2),
  legend.text = element_text(colour = ink2), legend.position = "top")
lab <- c(monthly = "Bullied monthly or more", weekly = "Bullied weekly or more", friend = "Difficulty making or keeping friends")
gl <- c(never = "Never had a plan", current = "Current plan", former = "Former plan")
rows <- do.call(rbind, lapply(names(lab), function(v) do.call(rbind, lapply(names(gl), function(g) {
  u <- s$unadjusted[[v]][[g]]
  data.frame(outcome = lab[[v]], group = gl[[g]], p = 100 * u$p, lo = 100 * u$lo, hi = 100 * u$hi) }))))
rows$outcome <- factor(rows$outcome, levels = rev(lab)); rows$group <- factor(rows$group, levels = gl)
f1 <- ggplot(rows, aes(p, outcome, colour = group, shape = group)) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0, linewidth = .7, position = position_dodge(width = .55)) +
  geom_point(size = 2.5, position = position_dodge(width = .55)) +
  scale_colour_manual(values = c(ink2, orange, blue), name = NULL) +
  scale_shape_manual(values = c(16, 15, 17), name = NULL) +
  scale_x_continuous(limits = c(0, 63), labels = function(z) paste0(z, "%"), expand = c(.01, 0)) +
  labs(x = "Weighted prevalence (95% CI)", y = NULL) + th
ggsave("figures/figure1.pdf", f1, width = 6.4, height = 3.1)
b <- do.call(rbind, lapply(names(s$by_ageband), function(a) do.call(rbind, lapply(c("never", "current"), function(g) {
  u <- s$by_ageband[[a]][[g]]; data.frame(band = paste("Ages", a), group = gl[[g]], p = 100*u$p, lo = 100*u$lo, hi = 100*u$hi) }))))
b$group <- factor(b$group, levels = gl[c("never", "current")]); b$band <- factor(b$band, levels = paste("Ages", c("6-11", "12-17")))
f2 <- ggplot(b, aes(band, p, colour = group, shape = group)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = .7, position = position_dodge(width = .35)) +
  geom_point(size = 2.7, position = position_dodge(width = .35)) +
  geom_text(aes(label = sprintf("%.0f%%", p)), position = position_dodge(width = .35), hjust = -.6, size = 3.1, colour = ink, show.legend = FALSE) +
  scale_colour_manual(values = c(ink2, orange), name = NULL) + scale_shape_manual(values = c(16, 15), name = NULL) +
  scale_y_continuous(limits = c(0, 40), labels = function(z) paste0(z, "%"), expand = c(.01, 0)) +
  labs(x = NULL, y = "Bullied monthly or more (95% CI)") + th +
  theme(panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = grid, linewidth = .3))
ggsave("figures/figure2.pdf", f2, width = 4.6, height = 3.0)
