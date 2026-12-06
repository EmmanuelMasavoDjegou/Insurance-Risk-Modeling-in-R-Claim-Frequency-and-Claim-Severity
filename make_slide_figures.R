# Slide figures (maroon theme) for the teaching presentation.
# Runs the full case study first, then writes figures/fig_*.png.
# Run from the repository root:  source("make_slide_figures.R")
for (p in c("tidyr", "scales")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
source("insurance_case_study.R", echo = FALSE)
dir.create("figures", showWarnings = FALSE)
maroon <- "#5A0F1E"; gold <- "#BA8C14"; blue <- "#234173"; grey <- "#9A9A9A"
th <- theme_minimal(base_size = 15) + theme(panel.grid.minor = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
f1 <- ggplot(policy, aes(x = factor(pmin(n_claims, 4), labels = c("0","1","2","3","4+")))) +
  geom_bar(fill = maroon, width = 0.7) +
  geom_text(stat = "count", aes(label = scales::percent(after_stat(count)/n, accuracy = 0.1)),
            vjust = -0.4, size = 4.6) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Claims per policy", y = "Policies") + th
ggsave("figures/fig_freq.png", f1, width = 6.4, height = 3.6, dpi = 220, bg = "white")
f2 <- ggplot(claim_rows, aes(x = severity)) +
  geom_histogram(bins = 45, fill = maroon, colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = mean(claim_rows$severity), colour = gold, linewidth = 1) +
  geom_vline(xintercept = median(claim_rows$severity), colour = blue, linewidth = 1, linetype = 2) +
  annotate("text", x = mean(claim_rows$severity) + 400, y = 160, hjust = 0, colour = gold,
           label = "mean $3,046", size = 4.6) +
  annotate("text", x = mean(claim_rows$severity) + 400, y = 140, hjust = 0, colour = blue,
           label = "median $2,592", size = 4.6) +
  scale_x_continuous(labels = scales::dollar) +
  labs(x = "Claim amount", y = "Claims") + th + theme(plot.margin = margin(5, 22, 5, 5))
ggsave("figures/fig_sev.png", f2, width = 6.4, height = 3.6, dpi = 220, bg = "white")
cd <- tidyr::pivot_longer(count_dist[count_dist$k >= 1, c("k","Observed","Poisson","NB","ZINB")],
                          -k, names_to = "src", values_to = "p")
cd$src <- factor(cd$src, levels = c("Observed","Poisson","NB","ZINB"))
f3 <- ggplot(cd, aes(x = factor(k), y = p, fill = src)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  scale_fill_manual(values = c(Observed = grey, Poisson = gold, NB = blue, ZINB = maroon), name = NULL) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Claims per policy (test set)", y = "Share of policies") + th +
  theme(legend.position = "top")
ggsave("figures/fig_countfit.png", f3, width = 6.4, height = 3.6, dpi = 220, bg = "white")
f4 <- ggplot(calibration, aes(x = decile)) +
  geom_col(aes(y = observed, fill = "Observed claim cost"), width = 0.7) +
  geom_line(aes(y = predicted, colour = "Predicted pure premium"), linewidth = 1.1) +
  geom_point(aes(y = predicted, colour = "Predicted pure premium"), size = 2.4) +
  scale_fill_manual(values = grey, name = NULL) + scale_colour_manual(values = maroon, name = NULL) +
  scale_x_continuous(breaks = 1:10) + scale_y_continuous(labels = scales::dollar) +
  labs(x = "Group of policies (1 = lowest predicted cost, 10 = highest)", y = "$ per year insured") + th +
  theme(legend.position = "top")
ggsave("figures/fig_calib.png", f4, width = 6.4, height = 3.6, dpi = 220, bg = "white")

zd <- rbind(data.frame(model = "Poisson regression", T = zeros_pois),
            data.frame(model = "Negative binomial regression", T = zeros_nb))
zd$model <- factor(zd$model, levels = c("Poisson regression", "Negative binomial regression"))
f5 <- ggplot(zd, aes(x = T)) +
  geom_histogram(bins = 40, fill = grey, colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = T_obs, colour = maroon, linewidth = 1.2) +
  facet_wrap(~ model, nrow = 1) +
  labs(x = "Number of zero-claim policies in a simulated training set",
       y = "Simulated data sets") + th +
  theme(strip.text = element_text(face = "bold", size = 13))
ggsave("figures/fig_zerotest.png", f5, width = 7.6, height = 3.0, dpi = 220, bg = "white")
